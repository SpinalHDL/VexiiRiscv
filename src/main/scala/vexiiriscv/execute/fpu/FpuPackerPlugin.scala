package vexiiriscv.execute.fpu

import spinal.core._
import spinal.lib._
import spinal.core.fiber.Retainer
import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.FiberPlugin
import vexiiriscv.Global
import vexiiriscv.decode.Decode
import vexiiriscv.execute._
import vexiiriscv.regfile.{RegFileWriter, RegFileWriterService}
import vexiiriscv.riscv._

import scala.collection.compat._
import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

import vexiiriscv.execute.fpu.FpuUtils.supported


case class FpuPackerCmd(p : FloatUnpackedParam,
                        ats : Seq[Int]) extends Bundle {
  val at = Bits(ats.size bits)
  val value = FloatUnpacked(p)
  val format = FpuUtils.FORMAT()
  val roundMode = FpuRoundMode()
  val hartId = Global.HART_ID()
  val uopId = Decode.UOP_ID()
  val flags = FpuFlags()
}

class FpuPackerPort(_cmd : FpuPackerCmd) extends Area {
  val uopsAt = ArrayBuffer[(UopLayerSpec, Int)]()
  val cmd = _cmd
}

/** Implement the floating point rounding, recode the result into (ieee 754) and
  * then writeback it back into the register file using the WriteBackPlugin.
  * Subnormal recoding will stall the pipeline 2 extra cycles to save FMax.
  */
class FpuPackerPlugin(val lane: ExecuteLanePlugin,
                      var ignoreSubnormal: Boolean = false,
                      var wbAt : Int = 2) extends FiberPlugin with RegFileWriterService {
  val p = FpuUtils


//  override def getCompletions(): Seq[Flow[CompletionPayload]] = List(logic.completion)
  override def getRegFileWriters(): Seq[Flow[RegFileWriter]] = List(logic.s2.fpWriter)

  val elaborationLock = Retainer()

  val ports = ArrayBuffer[FpuPackerPort]()
  def createPort(ats : Seq[Int], p : FloatUnpackedParam): FpuPackerPort = {
    ports.addRet(new FpuPackerPort(FpuPackerCmd(p, ats)))
  }

  val logic = during setup new Area{
    val ffwbp = host.find[FpuFlagsWritebackPlugin](p => p.lane == lane)
    val wbp = host.find[WriteBackPlugin](p => p.lane == lane && p.rf == FloatRegFile)
    val buildBefore = retains(lane.pipelineLock, wbp.elaborationLock, ffwbp.elaborationLock)
    val uopLock = retains(lane.uopLock)
    awaitBuild()
    val latency = wbAt

    elaborationLock.await()

    val wbPorts = mutable.LinkedHashMap[Int, Flow[Bits]]()
    val uopsAt = mutable.LinkedHashMap[Int, ArrayBuffer[UopLayerSpec]]()
    for(port <- ports; (uop, at) <- port.uopsAt) uopsAt.getOrElseUpdate(at, ArrayBuffer[UopLayerSpec]()) += uop
    val flagsWb = ffwbp.createPort(uopsAt.toList.map(_._1 + latency))
    for((at, uops) <- uopsAt) {
      val port = wbp.createPort(at+latency).setName("FpuPackerPlugin_wb_at_" + (at+latency))
      wbPorts(at) = port
      for(uop <- uops) {
        wbp.addMicroOp(port, uop)
        uop.setCompletion(at+latency)
        uop.reserve(FpuPackerPlugin.this, at)
        ffwbp.addUop(flagsWb, uop, at+latency)
      }
    }

    uopLock.release()

    val pip = new StagePipeline()
    val s0 = new pip.Area(0) {
      val exponentMin = ports.map(_.cmd.value.exponentMin).min
      val exponentMax = ports.map(_.cmd.value.exponentMax).max
      val remapped = ports.map(
        _.cmd.value.to(
          FloatUnpackedParam(
            exponentMax = exponentMax,
            exponentMin = exponentMin,
            mantissaWidth = p.mantissaWidth + 2
          )
        )
      )

      val reader = ports.map(_.cmd).reader(ports.map(_.cmd.at.orR))
      val VALUE = insert(OhMux.or(reader.oh.asBits, remapped.toSeq))
      val FORMAT = insert(reader(_.format))
      val ROUNDMODE = insert(reader(_.roundMode))
      val FLAGS = insert(reader(_.flags))
      Global.HART_ID := reader(_.hartId)
      Decode.UOP_ID := reader(_.uopId)
      valid := reader.oh.orR
      val GROUP_OH = Payload(Bits(uopsAt.size bits))
      assert(CountOne(GROUP_OH) <= 1, "Packing GROUP_OH failure")
      for((at, sel) <- uopsAt.keys.lazyZip(GROUP_OH.asBools)){
        sel := (for(port <- ports; (portAt, i) <- port.cmd.ats.zipWithIndex; if portAt == at) yield port.cmd.at(i)).orR
      }

      val EXP_SUBNORMAL = insert(AFix(p.muxFormat[SInt](FORMAT){
        case FpuFormat.FLOAT  => FpuConst.f32.expSubnormal
        case FpuFormat.DOUBLE => FpuConst.f64.expSubnormal
        case FpuFormat.QUAD   => FpuConst.f128.expSubnormal
        case FpuFormat.HALF   => FpuConst.f16.expSubnormal
        case FpuFormat.BHALF  => FpuConst.bf16.expSubnormal
      }))
      val subnormal = !ignoreSubnormal generate new Area{
        val ENABLE = insert(ignoreSubnormal.mux(False, VALUE.exponent <= EXP_SUBNORMAL && VALUE.isNormal))
      }
    }

    import s0._


    val s1 = new pip.Area(1) {
      val MAN_SHIFTED = insert(U(VALUE.mantissa.raw))

      // First we check if we are subnormal, in which case we need to denormalize the mantissa.
      val subnormal = !ignoreSubnormal generate new Area {
        val EXP_DIF_PLUS_ONE = insert(U(EXP_SUBNORMAL - VALUE.exponent) + 1)
        val manShiftNoSat = EXP_DIF_PLUS_ONE
        val manShift = RegNext(manShiftNoSat.sat(widthOf(manShiftNoSat) - log2Up(p.mantissaWidth + 2)))
        val manShifter = RegNext(U(Shift.rightWithScrap(True ## VALUE.mantissa.raw, manShift).dropHigh(1)))
        when(s0.subnormal.ENABLE) {
          MAN_SHIFTED := manShifter
        }
        val counter = Reg(UInt(2 bits)) init(0)
        val freezeIt = isValid && s0.subnormal.ENABLE && counter =/= 2
        lane.freezeWhen(freezeIt)
        when(freezeIt) { counter := counter + 1 }
        when(!lane.isFreezed()){ counter := 0 }
      }


      val f16ManPos = p.mantissaWidth + 2 - FpuConst.f16.manWidth
      val f32ManPos = p.mantissaWidth + 2 - FpuConst.f32.manWidth
      val f64ManPos = p.mantissaWidth + 2 - FpuConst.f64.manWidth
      val f128ManPos = p.mantissaWidth + 2 - FpuConst.f128.manWidth
      val bf16ManPos = p.mantissaWidth + 2 - FpuConst.bf16.manWidth

      def round(pos: Int) = (pos > 2).mux(
        MAN_SHIFTED(pos - 2, 2 bits) | U(MAN_SHIFTED(pos - 2 - 1 downto 0).orR, 2 bits),
        MAN_SHIFTED(pos - 2, 2 bits)
      )

      val roundAdjusted = insert(p.muxFormat(FORMAT){
        case FpuFormat.FLOAT  => round(f32ManPos)
        case FpuFormat.DOUBLE => round(f64ManPos)
        case FpuFormat.QUAD   => round(f128ManPos)
        case FpuFormat.HALF   => round(f16ManPos)
        case FpuFormat.BHALF  => round(bf16ManPos)
      })
      val manLsb = insert(p.muxFormat(FORMAT){
        case FpuFormat.FLOAT  => MAN_SHIFTED(f32ManPos)
        case FpuFormat.DOUBLE => MAN_SHIFTED(f64ManPos)
        case FpuFormat.QUAD   => MAN_SHIFTED(f128ManPos)
        case FpuFormat.HALF   => MAN_SHIFTED(f16ManPos)
        case FpuFormat.BHALF  => MAN_SHIFTED(bf16ManPos)
      })

      // Then we apply the rounding necessary
      val ROUNDING_INCR = insert(VALUE.isNormal && ROUNDMODE.mux(
        FpuRoundMode.RNE -> (roundAdjusted(1) && (roundAdjusted(0) || manLsb)),
        FpuRoundMode.RTZ -> False,
        FpuRoundMode.RDN -> (roundAdjusted =/= 0 && VALUE.sign),
        FpuRoundMode.RUP -> (roundAdjusted =/= 0 && !VALUE.sign),
        FpuRoundMode.RMM -> (roundAdjusted(1))
      ))
      val incrByWidth = p.mantissaWidth - FpuConst.supported.filter { case (format, _) => supported.contains(format) }.map(_._2.manWidth).min + 1
      val incrBy = p.muxFormat(FORMAT) {
        case FpuFormat.FLOAT  => U(BigInt(1) << (p.mantissaWidth - 23), incrByWidth bits)
        case FpuFormat.DOUBLE => U(BigInt(1) << (p.mantissaWidth - 52), incrByWidth bits)
        case FpuFormat.QUAD   => U(BigInt(1) << (p.mantissaWidth - 112), incrByWidth bits)
        case FpuFormat.HALF   => U(BigInt(1) << (p.mantissaWidth - 10), incrByWidth bits)
        case FpuFormat.BHALF  => U(BigInt(1) << (p.mantissaWidth - 7), incrByWidth bits)
      }
      val manIncrWithCarry = (MAN_SHIFTED >> 2) +^ incrBy
      val MAN_CARRY = manIncrWithCarry.msb
      val MAN_INCR = (manIncrWithCarry.dropHigh(1))
      val EXP_INCR = insert(VALUE.exponent + AFix(U(MAN_CARRY)))

      val EXP_RESULT = insert(this(ROUNDING_INCR).mux[AFix](EXP_INCR, VALUE.exponent))
      val MAN_RESULT = insert(this(ROUNDING_INCR).mux(MAN_INCR, B(MAN_SHIFTED >> 2)))
    }
    import s1._

    val s2 = new pip.Area(wbAt) {
      val SUBNORMAL_FINAL = insert(ignoreSubnormal.mux(False, (EXP_SUBNORMAL - EXP_RESULT).isPositive()))
      val EXP = insert(!SUBNORMAL_FINAL ? (EXP_RESULT - EXP_SUBNORMAL) | AFix(0))

      val EXP_MAX = insert(AFix(p.muxFormat[SInt](FORMAT) {
        case FpuFormat.FLOAT  => FpuConst.f32.expMax
        case FpuFormat.DOUBLE => FpuConst.f64.expMax
        case FpuFormat.QUAD   => FpuConst.f128.expMax
        case FpuFormat.HALF   => FpuConst.f16.expMax
        case FpuFormat.BHALF  => FpuConst.bf16.expMax
      }))
      val EXP_MIN = insert(AFix(p.muxFormat[SInt](FORMAT) {
        FpuConst.supported.map { case (e, c) => e -> S(c.expSubnormal - ignoreSubnormal.mux(0, c.manWidth + 1)) }
      }))
      val EXP_OVERFLOW = insert(EXP_RESULT > EXP_MAX)
      val EXP_UNDERFLOW = insert(EXP_RESULT < EXP_MIN)

      val mr = VALUE.mantissa.raw
      val tinyRound = p.muxFormat(FORMAT) {
        case FpuFormat.FLOAT  => mr.dropHigh(23).msb ## mr.dropHigh(24).orR
        case FpuFormat.DOUBLE => mr.dropHigh(52).msb ## mr.dropHigh(53).orR
        case FpuFormat.QUAD   => mr.dropHigh(112).msb ## mr.dropHigh(113).orR
        case FpuFormat.HALF   => mr.dropHigh(10).msb ## mr.dropHigh(11).orR
        case FpuFormat.BHALF  => mr.dropHigh(7).msb ## mr.dropHigh(8).orR
      }

      val tinyRoundingIncr = VALUE.isNormal && ROUNDMODE.mux(
        FpuRoundMode.RNE -> (tinyRound(1) && (tinyRound(0) || manLsb)),
        FpuRoundMode.RTZ -> False,
        FpuRoundMode.RDN -> (tinyRound =/= 0 && VALUE.sign),
        FpuRoundMode.RUP -> (tinyRound =/= 0 && !VALUE.sign),
        FpuRoundMode.RMM -> (tinyRound(1))
      )
      val tinyOverflow = p.muxFormat(FORMAT) {
        case FpuFormat.FLOAT  => VALUE.mantissa.raw.takeHigh(23).andR
        case FpuFormat.DOUBLE => VALUE.mantissa.raw.takeHigh(52).andR
        case FpuFormat.QUAD   => VALUE.mantissa.raw.takeHigh(112).andR
        case FpuFormat.HALF   => VALUE.mantissa.raw.takeHigh(10).andR
        case FpuFormat.BHALF  => VALUE.mantissa.raw.takeHigh(7).andR
      } && tinyRoundingIncr

      val expSet, expZero, expMax, manZero, manSet, manOne, manQuiet, positive = False
      val nx, of, uf = False
      switch(VALUE.mode) {
        is(FloatMode.ZERO) {
          expZero := True
          manZero := True
        }
        is(FloatMode.INF) {
          expSet := True
          manZero := True
        }
        is(FloatMode.NAN) {
          expSet := True
          positive := True
          manZero := True
          manQuiet := VALUE.quiet
        }
        is(FloatMode.NORMAL) {
          if(!ignoreSubnormal) when(roundAdjusted =/= 0) {
            nx := True
            when(SUBNORMAL_FINAL || s0.subnormal.ENABLE && !tinyOverflow) {
              uf := True
            }
          }
          when(EXP_OVERFLOW) {
            nx := True
            of := True
            val doMax = ROUNDMODE.mux(
              FpuRoundMode.RNE -> (False),
              FpuRoundMode.RTZ -> (True),
              FpuRoundMode.RDN -> (!VALUE.sign),
              FpuRoundMode.RUP -> (VALUE.sign),
              FpuRoundMode.RMM -> (False)
            )
            when(doMax) {
              expMax := True
              manSet := True
            } otherwise {
              expSet := True
              manZero := True
            }
          }.elsewhen(EXP_UNDERFLOW) {
            nx := True
            uf := True
            val doMin = ROUNDMODE.mux(
              FpuRoundMode.RNE -> (False),
              FpuRoundMode.RTZ -> (False),
              FpuRoundMode.RDN -> (VALUE.sign),
              FpuRoundMode.RUP -> (!VALUE.sign),
              FpuRoundMode.RMM -> (False)
            ) || ROUNDING_INCR
            when(doMin) {
              expZero := True
              manOne := True
            } otherwise {
              expZero := True
              manZero := True
            }
          }
        }
      }

      val fwb = new Area {
        val flags = FpuFlags()
        val value = Bits(Riscv.FLEN bits)
      }


      for((port, i) <- wbPorts.values.zipWithIndex){
        port.valid := GROUP_OH(i)
        port.payload := fwb.value
      }

      val fpWriter = Flow(RegFileWriter(FloatRegFile))
      fpWriter.valid := GROUP_OH.orR && valid
      fpWriter.data := fwb.value
      fpWriter.uopId := Decode.UOP_ID

      val csr = host[FpuCsrPlugin]
      flagsWb.ats := GROUP_OH.andMask(valid)
      flagsWb.flags.NX := FLAGS.NX || nx
      flagsWb.flags.UF := FLAGS.UF || uf
      flagsWb.flags.OF := FLAGS.OF || of
      flagsWb.flags.DZ := FLAGS.DZ
      flagsWb.flags.NV := FLAGS.NV

      val value = fwb.value.getAllTrue
      value.allowOverride()
      p.whenFormat(FORMAT) {
        case FpuFormat.FLOAT  => {
          value(31 downto 0) := VALUE.sign ## EXP.raw.takeLow(8) ## MAN_RESULT.takeHigh(23)
        }
        case FpuFormat.DOUBLE => {
          value(63 downto 0) := VALUE.sign ## EXP.raw.takeLow(11) ## MAN_RESULT.takeHigh(52)
        }
        case FpuFormat.QUAD   => {
          value(127 downto 0) := VALUE.sign ## EXP.raw.takeLow(15) ## MAN_RESULT.takeHigh(112)
        }
        case FpuFormat.HALF   => {
          value(15 downto 0) := VALUE.sign ## EXP.raw.takeLow(5) ## MAN_RESULT.takeHigh(10)
        }
        case FpuFormat.BHALF  => {
          value(15 downto 0) := VALUE.sign ## EXP.raw.takeLow(8) ## MAN_RESULT.takeHigh(7)
        }
      }
      fwb.value := value

      val wb = fwb.value
      p.whenFormat(FORMAT) {
        case FpuFormat.FLOAT  => {
          when(expZero)  { wb(23, 8 bits).clearAll() }
          when(expSet)   { wb(23, 8 bits).setAll() }
          when(expMax)   { wb(23, 8 bits) := 0xFE }
          when(manZero)  { wb(0, 23 bits).clearAll() }
          when(manOne)   { wb(0, 23 bits) := 1 }
          when(manSet)   { wb(0, 23 bits).setAll() }
          when(manQuiet) { wb(22) := True }
          when(positive) { wb(31) := False }
        }
        case FpuFormat.DOUBLE => {
          when(expZero)  { wb(52, 11 bits).clearAll() }
          when(expSet)   { wb(52, 11 bits).setAll() }
          when(expMax)   { wb(52, 11 bits) := 0x7FE }
          when(manZero)  { wb(0, 52 bits).clearAll() }
          when(manOne)   { wb(0, 52 bits) := 1 }
          when(manSet)   { wb(0, 52 bits).setAll() }
          when(manQuiet) { wb(51) := True }
          when(positive) { wb(63) := False }
        }
        case FpuFormat.QUAD => {
          when(expZero)  { wb(112, 15 bits).clearAll() }
          when(expSet)   { wb(112, 15 bits).setAll() }
          when(expMax)   { wb(112, 15 bits) := 0x7FFE }
          when(manZero)  { wb(0, 112 bits).clearAll() }
          when(manOne)   { wb(0, 112 bits) := 1 }
          when(manSet)   { wb(0, 112 bits).setAll() }
          when(manQuiet) { wb(111) := True }
          when(positive) { wb(127) := False }
        }
        case FpuFormat.HALF => {
          when(expZero)  { wb(10, 5 bits).clearAll() }
          when(expSet)   { wb(10, 5 bits).setAll() }
          when(expMax)   { wb(10, 5 bits) := 0x1E }
          when(manZero)  { wb(0, 10 bits).clearAll() }
          when(manOne)   { wb(0, 10 bits) := 1 }
          when(manSet)   { wb(0, 10 bits).setAll() }
          when(manQuiet) { wb(9) := True }
          when(positive) { wb(15) := False }
        }
        case FpuFormat.BHALF => {
          when(expZero)  { wb(7, 8 bits).clearAll() }
          when(expSet)   { wb(7, 8 bits).setAll() }
          when(expMax)   { wb(7, 8 bits) := 0xFE }
          when(manZero)  { wb(0, 7 bits).clearAll() }
          when(manOne)   { wb(0, 7 bits) := 1 }
          when(manSet)   { wb(0, 7 bits).setAll() }
          when(manQuiet) { wb(6) := True }
          when(positive) { wb(15) := False }
        }
      }

      ready := !lane.isFreezed()
    }

    pip.build(withoutCollapse = true)
    buildBefore.release()
  }
}
