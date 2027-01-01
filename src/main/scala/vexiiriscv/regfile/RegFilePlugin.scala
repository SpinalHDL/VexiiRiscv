// SPDX-FileCopyrightText: 2023 "Everybody"
//
// SPDX-License-Identifier: MIT

package vexiiriscv.regfile

import spinal.core._
import spinal.core.fiber._
import spinal.core.sim._
import spinal.lib._
import spinal.lib.eda.bench.{Bench, Rtl, XilinxStdTargets}
import spinal.lib.misc.plugin.FiberPlugin
import vexiiriscv.Global
import vexiiriscv.decode.Decode
import vexiiriscv.fetch.InitService
import vexiiriscv.riscv.RegfileSpec

import scala.collection.compat._
import scala.collection.mutable.ArrayBuffer

/**
 * Implement a register file in the CPU and provide an API for other plugins to create read and write access ports
 */
class RegFilePlugin(var spec : RegfileSpec,
                    var physicalDepth : Int,
                    var preferedWritePortForInit : String,
                    var asyncReadBySyncReadRevertedClk : Boolean = false,
                    var allOne : Boolean = false,
                    var syncRead : Boolean = true,
                    var dualPortRam : Boolean = true,
                    var regBasedRam : Boolean = false,
                    var latchBased : Boolean = false,
                    var maskReadDuringWrite : Boolean = false) extends FiberPlugin with RegfileService with InitService {
  withPrefix(spec.getName())
  lazy val rfpp = RegFilePortParam(addressWidth, dataWidth, Global.HART_ID_WIDTH, Decode.UOP_ID_WIDTH)

  override def writeLatency: Int = 1
  override def readLatency: Int = syncRead.toInt

  override def getPhysicalDepth = physicalDepth
  override def rfSpec = spec

  case class WriteSpec(port : RegFileWrite,
                       withReady : Boolean,
                       sharingKey : Any,
                       priority : Int) //Higher first

  def addressWidth = log2Up(physicalDepth)
  def dataWidth = spec.width
  val reads = ArrayBuffer[RegFileRead]()
  val writes = ArrayBuffer[WriteSpec]()

  override def newRead(withReady : Boolean) = reads.addRet(RegFileRead(rfpp, withReady))
  override def newWrite(withReady : Boolean, sharingKey : Any = new{}, priority : Int = 0) = writes.addRet(
    WriteSpec(
      port       = RegFileWrite(rfpp, withReady),
      withReady  = withReady,
      sharingKey = sharingKey,
      priority   = priority
    )
  ).port

  override def getWrites() = {
    logic.await()
    writes.map(_.port)
  }

  override def simSetRegister(id: Int, value : BigInt) = {
    require(!latchBased)
    require(id >= 0 && id < physicalDepth)

    if (!spec.x0AlwaysZero || id != 0) {
      val written = value & ((BigInt(1) << rfpp.dataWidth) - 1)
      val regfile = logic.regfile.fpga

      if (regfile.asMem != null) {
        regfile.asMem.ram.setBigInt(id, written)
      } else if (regfile.asReg != null) {
        regfile.asReg.ram(id) #= written
      } else if (regfile.asAsyncDp != null) {
        regfile.asAsyncDp.logic.ram.head.setBigInt(id, written)
        regfile.asAsyncDp.logic.location.ram(id) #= 0
      } else if (regfile.asSyncDp != null) {
        regfile.asSyncDp.logic.ram.head.setBigInt(id, written)
        regfile.asSyncDp.logic.location.ram(id) #= 0
      } else {
        assert(false, "Current register file backend does not support simulated register writes")
      }
    }
  }

  override def initHold(): Bool = !logic.initalizer.done

  val logic = during build new Area{
    elaborationLock.await()

    val writeGroups = writes.groupByLinked(_.sharingKey)
    val writeMerges = for((key, elements) <- writeGroups) yield new Area{
      val bus = RegFileWrite(rfpp , false)
      bus.valid   := elements.map(_.port.valid).orR

      val one = (elements.size == 1) generate new Area{
        val h = elements.head
        bus.address := h.port.address
        bus.data    := h.port.data
        bus.hartId  := h.port.hartId
        bus.uopId  := h.port.uopId
        if(h.withReady) h.port.ready := True
      }

      val multiple = (elements.size > 1) generate new Area {
        assert(elements.count(!_.withReady) <= 1)
        val sorted = elements.sortWith((a, b) => if(!a.withReady && b.withReady) true else a.priority > b.priority)
        assert(sorted.map(_.priority).indices.size == sorted.size, "Conflicting priorities for regfile writes")

        val mask = sorted.map(_.port.valid)
        val oh = OHMasking.firstV2(Vec(mask))
        bus.address := OhMux.or(oh, sorted.map(_.port.address))
        bus.data    := OhMux.or(oh, sorted.map(_.port.data))
        bus.hartId  := OhMux.or(oh, sorted.map(_.port.hartId))
        bus.uopId   := OhMux.or(oh, sorted.map(_.port.uopId))
        for((element, enable) <- sorted.zip(oh)){
          if(element.withReady) element.port.ready := enable
        }
      }
    }

    val regfile = new Area{
      val readsParameter = reads.map(e => RegFileReadParameter(withReady = e.withReady))
      val writesParameter = writeMerges.map(e => RegFileWriteParameter(withReady = false)).toList
      val fpga = !latchBased generate new RegFileMem(
        rfpp = rfpp,
        readsParameter = readsParameter,
        writesParameter = writesParameter,
        headZero = spec.x0AlwaysZero,
        syncRead = syncRead,
        dualPortRam = dualPortRam,
        regBasedRam = regBasedRam,
        asyncReadBySyncReadRevertedClk = asyncReadBySyncReadRevertedClk,
        maskReadDuringWrite = maskReadDuringWrite
      )
      val io = !latchBased generate fpga.io
    }

    regfile.io.reads.lazyZip(reads).foreach(_ <> _)
    regfile.io.writes.lazyZip(writeMerges.map(_.bus)).foreach(_ <> _)

    val masker = maskReadDuringWrite generate new Area{
      for(r <- regfile.io.reads) {
        r.valid clearWhen(regfile.io.writes.map(w => w.valid && w.address === r.address).orR)
      }
    }
    val initalizer = new Area {
      val port = regfile.io.writes(writeGroups.zipWithIndex.find(_._1._2.exists(_.port.getName().contains(preferedWritePortForInit))).map(_._2).getOrElse(0))
      val counter = Reg(UInt(addressWidth + 1 bits)) init (0)
      val done = counter.msb.simPublic()
      when(!done) {
        port.valid := True
        port.address := counter.resized
        port.data := spec.initialValue
        counter := counter + 1
      }
    }

    //Used for tracing in verilator sim
    val writeEvents = Vec(writeMerges.map(e => CombInit(e.bus)))
    writeEvents.setName(spec.getName()+"_write").addAttribute(Verilator.public)
  }
}
