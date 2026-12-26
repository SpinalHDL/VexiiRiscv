package vexiiriscv.misc

import spinal.core.{Bool, _}
import spinal.core.fiber.Retainer
import spinal.lib._
import spinal.lib.cpu.riscv.debug.{DebugDmToHartOp, DebugHartBus, DebugModule}
import spinal.lib.fsm._
import spinal.lib.misc.pipeline.Payload
import spinal.lib.misc.plugin.FiberPlugin
import vexiiriscv.Global._
import vexiiriscv.execute.{CsrAccessPlugin, CsrCondFilter, CsrListFilter, CsrRamPlugin, CsrRamService, ExecuteLanePlugin}
import vexiiriscv.riscv._
import vexiiriscv.riscv.Riscv._
import vexiiriscv._
import vexiiriscv.decode.{AlignerPlugin, Decode, DecodePipelinePlugin, InjectorService}
import vexiiriscv.execute.fpu.FpuDirtyService
import vexiiriscv.fetch.{Fetch, PcService}
import vexiiriscv.schedule.{Ages, ScheduleService}

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer


object PrivilegedParam{
  def base = PrivilegedParam(
    withSupervisor = false,
    withUser       = false,
    withUserTrap   = false,
    withHypervisor = false,
    withRdTime     = false,
    withSSTC       = false,
    withSmaia      = false,
    withSsaia      = false,
    withDebug      = false,
    withXs         = false,
    mstatusFsInit  = 0,
    vendorId       = 0,
    archId         = 46, //As spike
    impId          = 0,
    imsicInterrupts = 0,
    guestExternalInterruptFiles = 0,
    injectedInterruptWidth = 6,
    debugTriggers  = 0,
    debugTriggersLsu = false,
    withHartIdInputDefaulted = false,
    withExternalInterrupt = true,
  )
}

class LsuTriggerBus(triggers : Int) extends Bundle {
  val hartId = Global.HART_ID()
  val load, store = Bool()
  val virtual = Global.MIXED_ADDRESS()
  val size = UInt(Riscv.LSU_SIZE_WIDTH bits)
  val hits = Bits(triggers bits)
}

trait LsuTriggerService{
  def getLsuTriggerBus() : LsuTriggerBus
}

case class PrivilegedParam(var withSupervisor : Boolean,
                           var withUser: Boolean,
                           var withUserTrap: Boolean,
                           var withHypervisor : Boolean,
                           var withRdTime : Boolean,
                           var withSSTC : Boolean,
                           var withDebug: Boolean,
                           var withXs : Boolean,
                           var withSmaia : Boolean,
                           var withSsaia : Boolean,
                           var mstatusFsInit : Int,
                           var debugTriggers : Int,
                           var debugTriggersLsu : Boolean,
                           var vendorId: Int,
                           var archId: Int,
                           var impId: Int,
                           var imsicInterrupts: Int,
                           var injectedInterruptWidth: Int,
                           var guestExternalInterruptFiles: Int,
                           var withHartIdInputDefaulted : Boolean,
                           var withExternalInterrupt: Boolean){
  def withImsic = imsicInterrupts > 0
  def withGuestImsic = withImsic && guestExternalInterruptFiles > 0
  def externalInterruptPriorityWidth = log2Up(imsicInterrupts)

  def check(): Unit = {
    assert(!(withSupervisor && !withUser))

    /* SSTC check */
    if (withSupervisor) {
      if (withSSTC) assert(withRdTime)
    }

    /* Hypervisor check */
    assert(!withHypervisor || withSupervisor)

    /* IMSIC check */
    assert((imsicInterrupts == 0) || (isPow2(imsicInterrupts) && imsicInterrupts >= 64 && imsicInterrupts <= 2048))
    assert(withExternalInterrupt || withImsic)
    assert(guestExternalInterruptFiles < 64)
    if (withHypervisor && withSsaia) {
      assert(injectedInterruptWidth >= 6 && injectedInterruptWidth <= 12)
      if (withImsic) assert(guestExternalInterruptFiles > 0)
    }
  }
}

case class Delegator(var enable: Bool, privilege: Int)
case class InterruptSpec(var cond: Bool, id: Int, privilege: Int, priority: Int, delegators: List[Delegator])
case class InjectInterruptSpec(var cond: Bool, id: UInt, privilege: Int, priority: extendedInterruptPriority)
case class ExceptionSpec(id: Int, delegators: List[Delegator])

/**
 * This implements the large majority of the RISC-V privileged spec :
 * - Most CSR
 * - Interrupts
 * - Debug interface (RISC-V debug spec)
 */
class PrivilegedPlugin(val p : PrivilegedParam, val hartIds : Seq[Int]) extends FiberPlugin with CommitService with LsuTriggerService{
  def implementHypervisor = p.withHypervisor
  def implementSupervisor = p.withSupervisor
  def implementUser = p.withUser
  def implementUserTrap = p.withUserTrap

  def getPrivilege(hartId : UInt) : SInt = logic.harts.map(_.privilege).read(hartId)
  def isMachine(hartId : UInt) : Bool = getPrivilege(hartId) === PrivilegeMode.M
  def isSupervisor(hartId : UInt) : Bool = getPrivilege(hartId) === PrivilegeMode.S
  def isUSer(hartId : UInt) : Bool = getPrivilege(hartId) === PrivilegeMode.U


  override def getCommitMask(hartId: Int): Bits = logic.harts(hartId).commitMask

  val misaIds = mutable.LinkedHashSet[Int]()
  def addMisa(id: Char): Unit = addMisa(id - 'A')
  def addMisa(id: Int) = {
    misaIds += id
  }

  def hart(id : Int) = logic.harts(id)

  val PC_TRIGGER_HITS = Payload(Bits(p.debugTriggers bits))


  override def getLsuTriggerBus(): LsuTriggerBus = api.lsuTriggerBus

  val api = during build new Area{
    val lsuTriggerBus = new LsuTriggerBus(p.debugTriggers)
    val harts = for(_ <- 0 until HART_COUNT) yield new Area{
      val allowInterrupts      = True
      val allowException       = True
      val allowEbreakException = True
      val fpuEnable = False
      val hartId = (hartIds == null) generate in(UInt(32 bits))
    }
  }

  def inhibateInterrupts(hartId : Int): Unit = api.harts(hartId).allowInterrupts := False
  def inhibateException(hartId : Int): Unit = api.harts(hartId).allowException := False
  def inhibateEbreakException(hartId : Int): Unit = api.harts(hartId).allowEbreakException := False
  def fpuEnable(hartId : Int) = api.harts(hartId).fpuEnable

  val logic = during setup new Area {
    val cap = host[CsrAccessPlugin]
    val pp = host[PipelineBuilderPlugin]
    val ap = host[AlignerPlugin]
    val pcs = host[PcService]
    val tp = host[TrapPlugin]
    val ss = host[ScheduleService]
    val dpp = host[DecodePipelinePlugin]
    val withRam = host.get[CsrRamService].nonEmpty
    val crs = withRam generate host[CsrRamService]
    val injs = host[InjectorService]
    val withIndirectCsr = host.get[IndirectCsrPlugin].nonEmpty
    val indirectCsrPlugin = withIndirectCsr generate host[IndirectCsrPlugin]
    val imsicPlugin = p.withImsic generate host[ImsicPlugin]
    val buildBefore = retains(List(cap.csrLock, injs.injectRetainer, pcs.elaborationLock, tp.trapLock, dpp.elaborationLock, ss.elaborationLock) ++ withRam.option(crs.csrLock))

    awaitBuild()
    p.check()

    addMisa('I')
    if (RVC) addMisa('C')
    if (RVF) addMisa('F')
    if (RVD) addMisa('D')
    if (RVQ) addMisa('Q')
    if (RVA) addMisa('A')
    if (RVM) addMisa('M')
    if (RVB) addMisa('B')
    if (p.withUser) addMisa('U')
    if (p.withSupervisor) addMisa('S')
    if (p.withHypervisor) addMisa('H')

    val codeWidths = ArrayBuffer[Int](5)
    codeWidths ++= host.list[CauseUser].map(_.getCauseWidthMin())
    if (p.withSsaia && p.withHypervisor) codeWidths += p.injectedInterruptWidth
    CODE_WIDTH.set(codeWidths.max)
    val trapIprioWidths = ArrayBuffer[Int](log2Up(InterruptInfo.defaultOrder.size + 1))
    if (p.withImsic) trapIprioWidths += p.externalInterruptPriorityWidth
    if (p.withSsaia && p.withHypervisor) trapIprioWidths += 9
    TRAP_IPRIO_WIDTH.set(trapIprioWidths.max)

    assert(HART_COUNT.get == 1)
    assert(XLEN.get == 64 || p.guestExternalInterruptFiles < 32)
    api.get

    val rdtime = in UInt (64 bits)
    val harts = for (hartId <- 0 until HART_COUNT) yield new Area {
      val xretAwayFromMachine = False
      val commitMask = Bits(host.list[ExecuteLanePlugin].size bits)
      val int = new Area {
        val pending = False
        val m = new Area {
          val timer = Verilator.public(in Bool())
          val software = Verilator.public(in Bool())
          val external = p.withExternalInterrupt generate Verilator.public(in Bool())
        }
        val s = p.withSupervisor generate new Area {
          val external = p.withExternalInterrupt generate Verilator.public(in Bool())
        }
        val u = p.withUserTrap generate new Area {
          val external = Verilator.public(in Bool())
        }
      }
      val spec = new Area {
        val interrupt = ArrayBuffer[InterruptSpec]()
        val injectedInterrupt = ArrayBuffer[InjectInterruptSpec]()
        val exception = ArrayBuffer[ExceptionSpec]()

        def addInterrupt(cond: Bool, id: Int, privilege: Int, priority: Int, delegators: List[Delegator]): Unit = interrupt += InterruptSpec(cond, id, privilege, priority, delegators)

        def addInterrupt(cond: Bool, id: Int, privilege: Int, delegators: List[Delegator]): Unit = {
          val iprio = InterruptInfo.defaultOrder.indexOf(id)
          require(iprio != -1, "New registered interrupt must be added to InterruptPrio.defaultOrder")
          addInterrupt(cond, id, privilege, iprio + 1, delegators)
        }
        def addInjectInterrupt(cond: Bool, id: UInt, privilege: Int, priority: extendedInterruptPriority): Unit = injectedInterrupt += InjectInterruptSpec(cond, id, privilege, priority)
      }

      val api = cap.hart(hartId)
      val withFs = RVF || p.withSupervisor
      val privilege = Reg(PrivilegeMode.TYPE()) init(PrivilegeMode.M)
      val privilegeMode = PrivilegeMode.mode(privilege)
      val withMachinePrivilege = privilege >= PrivilegeMode.M
      val withHostSupervisorPrivilege = privilege >= PrivilegeMode.S
      val withVirtualSupervisorPrivilege = privilege >= PrivilegeMode.VS
      val withSupervisorPrivilege = privilegeMode >= PrivilegeMode.S
      val isGuestMode = PrivilegeMode.isGuest(privilege)
      val isHostMode = !isGuestMode

      val hartRunning = RegInit(True).allowUnsetRegToAvoidLatch()
      val debugMode = !hartRunning

      val debug = p.withDebug generate new Area{
        val injector = p.withDebug generate injs.injectPort()
        val bus = slave(DebugHartBus())

        val fetchHold = pcs.newHoldPort(hartId)
        fetchHold := !hartRunning

        bus.resume.rsp.valid := False

        val reseting = RegNext(False) init (True)
        bus.haveReset := RegInit(False) setWhen (reseting) clearWhen (bus.ackReset)
        bus.running := hartRunning
        bus.halted := !hartRunning
        bus.unavailable := reseting

        when(debugMode) {
          inhibateInterrupts(hartId)
        }



        val enterHalt = hartRunning.getAheadValue().fall(False)
        val doHalt = RegInit(False) setWhen (bus.haltReq && bus.running && !debugMode) clearWhen (enterHalt)
        val forceResume = False
        val doResume = forceResume || bus.resume.isPending(1)

        val dataCsrr = new Area {
          val state = RegInit(U(0, log2Up(XLEN / 32) bits))
          bus.hartToDm.valid := False
          bus.hartToDm.address := state.resized
          bus.hartToDm.data := cap.bus.write.bits.subdivideIn(32 bits).read(state)
          api.onWrite(DebugModule.CSR_DATA, onlyOnFire = false) {
            when(state =/= state.maxValue) {
              cap.bus.write.doHalt()
            }
            bus.hartToDm.valid := True
            state := (state + 1).resized
          }
        }

        val withDebugFpuAccess = false //withPrivilegedDebug && pipeline.config.FLEN == 64 && XLEN == 32
        val dataCsrw = new Area {
          val value = Vec.fill(1 + withDebugFpuAccess.toInt)(Reg(Bits(XLEN bits)))

          val fromDm = new Area {
            when(bus.dmToHart.valid && bus.dmToHart.op === DebugDmToHartOp.DATA) {
              value((bus.dmToHart.address >> (XLEN/32-1)).resized).subdivideIn(32 bits).onSel(bus.dmToHart.address, relaxedWidth = true) { chunk =>
                chunk := bus.dmToHart.data
              }
            }
          }

          val toHart = new Area {
            api.read(value(0), DebugModule.CSR_DATA)
          }
        }

        val inject = new Area {
          val cmd = bus.dmToHart.takeWhen(bus.dmToHart.op === DebugDmToHartOp.EXECUTE || bus.dmToHart.op === DebugDmToHartOp.REG_READ || bus.dmToHart.op === DebugDmToHartOp.REG_WRITE)
          val buffer = cmd.toStream.stage
          injector.valid := buffer.valid && buffer.op === DebugDmToHartOp.EXECUTE
          injector.payload := buffer.data

          buffer.ready := injector.fire
          val fpu = withDebugFpuAccess generate new Area {
            ???
          }

          if (!withDebugFpuAccess) bus.regSuccess := False

          val pending = RegInit(False) setWhen (cmd.valid && bus.dmToHart.op === DebugDmToHartOp.EXECUTE) clearWhen (bus.exception || bus.commit || bus.ebreak || bus.redo)
          bus.redo := pending && tp.api.harts(hartId).redo

          val commited = Reg(Bool()) clearWhen(cmd.fire) setWhen(commitMask.orR)
          bus.commit := pending && commited && !tp.api.harts(hartId).fsmBusy
        }

        // CSRs 0x7B0-0x7BF (dcsr, dpc and the debug module data CSR) are only accessible in Debug Mode
        api.allowCsr(CsrListFilter(List(CSR.DCSR, CSR.DPC, DebugModule.CSR_DATA)), debugMode)

        val dpc = crs.readWriteRam(CSR.DPC)
        cap.onWrite(CSR.DPC, false) {
          cap.bus.write.bits(0, log2Up(Fetch.SLICE_BYTES) bits) := 0
        }

        val dcsr = new Area {
          val prv       = Reg(PrivilegeMode.TYPE()) init(PrivilegeMode.M)
          val step      = RegInit(False) //TODO
          val nmip      = False
          val mprven    = True
          val cause     = RegInit(U"000")
          val stoptime  = RegInit(True)
          val stopcount = RegInit(False)
          val stepie    = RegInit(False) //TODO
          val ebreaku   = p.withUser generate RegInit(False)
          val ebreaks   = p.withSupervisor generate RegInit(False)
          val ebreakm   = RegInit(False)
          val ebreakvu  = p.withHypervisor generate RegInit(False)
          val ebreakvs  = p.withHypervisor generate RegInit(False)
          val xdebugver = U(4, 4 bits)

          val stepLogic = new StateMachine {
            val IDLE, SINGLE, WAIT_IT = new State()
            setEntry(IDLE)

            val stepped = Reg(Bool()) setWhen(commitMask.orR || tp.api.harts(hartId).rvTrap)
            val counter = Reg(UInt(2 bits)) init(0)
            host[AlignerPlugin].api.singleFetch setWhen(step)

            IDLE whenIsActive {
              when(step && bus.resume.rsp.valid) {
                goto(SINGLE)
              }
            }
            SINGLE whenIsActive {
              when(ap.api.downMoving) {
                stepped := False
                counter := 0
                goto(WAIT_IT)
              }
            }

            WAIT_IT whenIsActive {
              ap.api.haltIt := True
              when(tp.api.harts(hartId).redo) {
                goto(SINGLE)
              }
              when(stepped && !tp.api.harts(hartId).fsmBusy) {
                doHalt := True
                counter := counter + 1
                when(counter.andR) {
                  goto(IDLE)
                }
              }
            }
            always {
              when(enterHalt) {
                goto(IDLE)
              }
            }
            build()
          }


          api.read(CSR.DCSR, 3 -> nmip, 6 -> cause, 28 -> xdebugver, 4 -> mprven)
          api.readWrite(CSR.DCSR, 2 -> step, 9 -> stoptime, 10 -> stopcount, 11 -> stepie, 15 -> ebreakm)
          api.read(CSR.DCSR, 0 -> prv(1 downto 0))
          if (p.withSupervisor) api.readWrite(CSR.DCSR, 13 -> ebreaks)
          if (p.withUser) api.readWrite(CSR.DCSR, 12 -> ebreaku)
          if (p.withHypervisor) api.readWrite(CSR.DCSR, 5 -> prv(2), 16 -> ebreakvu, 17 -> ebreakvs)

          when(debugMode || step || bus.haltReq) {
            tp.askWake(hartId)
          }

          api.onWrite(CSR.DCSR, false) {
            val targetVirtual = cap.bus.write.bits(5)
            val targetPrivilege = cap.bus.write.bits(1 downto 0)
            when ((targetVirtual && targetPrivilege.andR) || targetPrivilege === B"10") {
              prv := PrivilegeMode.M
            } otherwise {
              prv := (targetVirtual ## targetPrivilege).asSInt
            }
          }
        }
        val needDebugTime = debugMode && dcsr.stoptime
        val stoptime = out(RegNext(needDebugTime) init(False))
      }

      val trigger = (p.debugTriggers > 0) generate new Area {
        require(p.debugTriggers <= TVAL_WIDTH.get, "debugTriggers exceeds the DEBUG_TRIGGER tval bitmap width")
        val tselect = new Area {
          val index = Reg(UInt(log2Up(p.debugTriggers) bits)) init(0)
          api.readWrite(index, CSR.TSELECT)

          val outOfRange = if (isPow2(p.debugTriggers)) False else index > (p.debugTriggers - 1)
        }

        //TODO may remove tinfo, as it is optional
        val tinfo = new Area {
          api.read(CSR.TINFO, 0 -> tselect.outOfRange, 2 -> !tselect.outOfRange)
        }

        val pcBreakMatchAt = 0
        val pcBreakTrapAt = 1

        val pcBreaks = for(laneId <- 0 until Decode.LANES) yield new dpp.LaneArea(pcBreakTrapAt, laneId) {
          val doIt = isValid && PC_TRIGGER_HITS.orR && !(0 until laneId).map(dpp.ctrl(pcBreakTrapAt).lane).map(lane => lane.isValid && lane.up(TRAP)).orR
          when(doIt) {
            bypass(Global.TRAP) := True
          }

          val trapPort = tp.newTrap(dpp.getAge(pcBreakTrapAt), Decode.LANES, subAge = 1)
          trapPort.valid     := doIt
          trapPort.exception := False
          trapPort.tval      := PC_TRIGGER_HITS.resized
          trapPort.tval2     := 0
          trapPort.code      := TrapReason.DEBUG_TRIGGER
          trapPort.arg       := 0
          trapPort.laneAge   := laneId
          trapPort.hartId    := HART_ID

          val flushPort = ss.newFlushPort(dpp.getAge(pcBreakTrapAt), log2Up(Decode.LANES), true)
          flushPort.valid   := doIt
          flushPort.hartId  := Global.HART_ID
          flushPort.uopId   := Decode.UOP_ID
          flushPort.laneAge := laneId
          flushPort.self    := False
        }

        val slots = for (slotId <- 0 until p.debugTriggers) yield new Area {
          val selected = tselect.index === slotId

          def csrw(csrId: Int, thats: (Int, Data)*): Unit = {
            api.onWrite(csrId, false) {
              when(selected) {
                for ((offset, data) <- thats) {
                  data.assignFromBits(cap.bus.write.bits(offset, widthOf(data) bits))
                }
              }
            }
          }

          def csrr(csrId: Int, read: Bits, thats: (Int, Data)*): Unit = {
            when(selected) {
              for ((offset, data) <- thats) {
                read(offset, widthOf(data) bits) := data.asBits
              }
            }
          }

          def csrrw(csrId: Int, read: Bits, thats: (Int, Data)*): Unit = {
            csrw(csrId, thats: _*)
            csrr(csrId, read, thats: _*)
          }

          val tdata1 = new Area {
            val read = B(0, XLEN bits)
            val tpe = U(2, 4 bits)
            val dmode = Reg(Bool()) init (False) //TODO

            val execute = RegInit(False)
            val m, s, u = RegInit(False)
            val action = RegInit(U(0, p.withDebug.toInt bits))
            val privilegeHit = !debugMode && privilege.mux(
              PrivilegeMode.U -> u,
              PrivilegeMode.S -> s,
              PrivilegeMode.M -> m,
              default -> False
            )
            val hit = RegInit(False)
            val size = Reg(UInt((XLEN.get == 32).mux(2, 4) bits)) init (0)
            val doEbreak = action === 0

            csrrw(CSR.TDATA1, read, 2 -> execute, 3 -> u, 4 -> s, 6 -> m, XLEN - 5 -> dmode, 12 -> action, 20 -> hit, 16 -> size(1 downto 0))
            if(size.getWidth > 2) csrrw(CSR.TDATA1, read, 21 -> size(3 downto 2))
            csrr(CSR.TDATA1, read, XLEN - 4 -> tpe)

            val load, store = RegInit(False)
            val chain = RegInit(False).allowUnsetRegToAvoidLatch
            val select = False
            val matcher = Reg(Bits(4 bits)) init (0)
            if (slotId < p.debugTriggers - 1) csrrw(CSR.TDATA1, read, 11 -> chain)
            if (p.debugTriggersLsu) {
              csrrw(CSR.TDATA1, read, 0 -> load, 1 -> store, 7 -> matcher)
              csrr(CSR.TDATA1, read, 18 -> (load && select))
            }
          }

          val chainBroken = Bool()
          val tdata2 = new Area {
            val value = Reg(Bits(Global.MIXED_WIDTH bits))
            csrw(CSR.TDATA2, 0 -> value)
            val enabled = !debugMode && tdata1.privilegeHit// && !chainBroken


            val execute = for (laneId <- 0 until Decode.LANES) yield new dpp.LaneArea(pcBreakMatchAt, laneId) {
              val chainBroken = Bool()
              val hitNoChain = enabled && tdata1.execute && Global.expendPc(value.asUInt, Global.PC_WIDTH) === Global.PC && !chainBroken
              PC_TRIGGER_HITS(slotId) := hitNoChain && !tdata1.chain
            }

            val lsu = p.debugTriggersLsu generate new Area {
              val lsuTrigger = getLsuTriggerBus()
              val sizeSpec = ArrayBuffer[(Any, Bool)](
                0 -> True,
                1 -> (lsuTrigger.size === 0),
                2 -> (lsuTrigger.size === 1),
                3 -> (lsuTrigger.size === 2),
              )
              if(XLEN.get >= 64) {
                sizeSpec += 5 -> (lsuTrigger.size === 3)
                if (Riscv.LSU_SIZE_WIDTH > 2) sizeSpec += 9 -> (lsuTrigger.size === 4)
                sizeSpec += (default -> False)
              }

              val sizeOk = tdata1.size.muxList(sizeSpec)
              val matcher = new Area {
                val cpu = B(lsuTrigger.virtual)
                val cmp = U(cpu) < U(value)

                val mask = B(Global.MIXED_WIDTH - 12 bits, default -> true) ## Napot(value(12 - 2 downto 0)).orMask(tdata1.matcher =/= 1)
                val cpuMasked = CombInit(cpu)
                //                  when(tdata1.matcher === 4 || tdata1.matcher === 5) {
                //                    cpuMasked(15 downto 0) := cpu.subdivideIn(2 slices)(U(tdata1.matcher.lsb)) & value(31 downto 16)
                //                  }
                val maskHit = (~((B(cpuMasked) & mask) ^ (value & mask))).andR

                val ok = tdata1.matcher.mux(
                  0 -> maskHit,
                  1 -> maskHit,
                  2 -> !cmp,
                  3 -> cmp,
                  //                    4 -> maskHits(0),
                  //                    5 -> maskHits(0),
                  default -> False
                )
              }
              val virtualTrigger = (tdata1.store && lsuTrigger.store || tdata1.load && lsuTrigger.load)
              val hitNoChain = enabled && !chainBroken && sizeOk && matcher.ok && virtualTrigger
              val hit = hitNoChain && !tdata1.chain
            }
          }
        }

        for (slotId <- slots.indices) {
          val slot = slots(slotId)
          slotId match {
            case 0 => {
              slot.chainBroken := False
              for (laneId <- 0 until Decode.LANES) {
                val execute = slot.tdata2.execute(laneId)
                execute.chainBroken := False
              }
            }
            case _ => {
              val prev = slots(slotId - 1)
              slot.chainBroken := prev.tdata1.chain && (prev.chainBroken || p.debugTriggersLsu.mux(!prev.tdata2.lsu.hitNoChain, False))
              for (laneId <- 0 until Decode.LANES) {
                val execute = slot.tdata2.execute(laneId)
                execute.chainBroken := prev.tdata1.chain && !prev.tdata2.execute(laneId).hitNoChain
              }
            }
          }

          val lsuTrigger = getLsuTriggerBus()
          lsuTrigger.hits(slotId) := p.debugTriggersLsu.mux(slot.tdata2.lsu.hit, False)
        }

        api.read(CSR.TDATA1, 0 -> slots.map(_.tdata1.read).read(tselect.index))
        api.read(CSR.TDATA2, 0 -> S(slots.map(_.tdata2.value).read(tselect.index)).resize(XLEN))
      }

      /* For debug mode, use cached time source when stoptime is set */
      val rdtimeInternal = if(p.withDebug && p.withRdTime) {
        val debugRdtime = RegNextWhen(rdtime, !debugMode, init = U(0, 64 bits))
        debug.needDebugTime.mux(debugRdtime, rdtime)
      } else {
        rdtime
      }

      val m = new Area {
        api.read(U(p.vendorId), CSR.MVENDORID) // MRO Vendor ID.
        api.read(U(p.archId), CSR.MARCHID) // MRO Architecture ID.
        api.read(U(p.impId), CSR.MIMPID) // MRO Implementation ID.
        hartIds match {
          case null => {
            assert(HART_COUNT.get == 1)
            api.read(PrivilegedPlugin.this.api.harts(hartId).hartId, CSR.MHARTID)
          }
          case _ => {
            if(p.withHartIdInputDefaulted){
              val hartIdDefaulted = in UInt(32 bits)
              hartIdDefaulted.default(hartIds(hartId))
              hartIdDefaulted.setName("hartId_" + hartId)
              api.read(hartIdDefaulted, CSR.MHARTID)
            } else {
              api.read(U(hartIds(hartId)), CSR.MHARTID)
            }

          } // MRO Hardware thread ID.Machine Trap Setup
        }

        val misaExt = misaIds.map(1l << _).reduce(_ | _)
        val misaMxl = XLEN.get match {
          case 32 => BigInt(1) << XLEN.get - 2
          case 64 => BigInt(2) << XLEN.get - 2
        }
        val misa = misaMxl | misaExt
        api.read(U(misa, XLEN bits), CSR.MISA) // MRW ISA and extensions

        api.allowCsr(CSR.MCONFIGPTR, True)

        val status = new api.Csr(CSR.MSTATUS) {
          val mie, mpie = RegInit(False)
          val mpp = p.withUser.mux(RegInit(U"00"), U"11")
          val mpv = p.withHypervisor.mux(RegInit(False), False)
          val fs = withFs generate RegInit(U(p.mstatusFsInit, 2 bits))
          val sd = False
          val tsr, tvm = p.withSupervisor generate RegInit(False)
          val tw = p.withUser.mux(RegInit(False), False)
          val mprv = RegInit(False) clearWhen(xretAwayFromMachine)
          val xs = p.withXs generate RegInit(U(p.mstatusFsInit, 2 bits))
          val gva = p.withHypervisor generate RegInit(False)

          if (RVF) {
            fpuEnable(hartId) setWhen (fs =/= 0 && p.withHypervisor.mux(isHostMode, True))
            when(isHostMode && host.list[FpuDirtyService].map(_.gotDirty()).orR){
              fs := 3
            }
          }
          if (withFs) sd setWhen (fs === 3)
          if (p.withXs) sd setWhen (xs === 3)


          readWrite(7 -> mpie, 3 -> mie)
          read(11 -> mpp)
          if (p.withUser) {
            onWrite(true) {
              switch(cap.bus.write.bits(12 downto 11)) {
                is(PrivilegeMode.M) { mpp := PrivilegeMode.M }
                if (p.withSupervisor) is(PrivilegeMode.S) { mpp := PrivilegeMode.S }
                is(PrivilegeMode.U) { mpp := PrivilegeMode.U }
              }
            }
          }
          read(XLEN - 1 -> sd)
          readWrite(17 -> mprv)
          if (withFs) readWrite(13 -> fs)
          if (p.withXs) readWrite(15 -> xs)
          if (p.withUser && XLEN.get == 64) read(32 -> U"10")
          if (p.withSupervisor && XLEN.get == 64) read(34 -> U"10")
          if (p.withSupervisor) readWrite(22 -> tsr, 20 -> tvm)
          if (p.withUser) readWrite(21 -> tw)
          if (p.withHypervisor && XLEN.get == 64) readWrite(38 -> gva, 39 -> mpv)

          cap.trapNextOnWrite += CsrListFilter(List(CSR.MSTATUS)) // Status can have various side effect on the MMU and FPU
        }

        val statush = (XLEN.get == 32) generate new api.Csr(CSR.MSTATUSH) {
          import status._

          if (p.withHypervisor) readWrite(6 -> gva, 7 -> mpv)

          cap.trapNextOnWrite += CsrListFilter(List(CSR.MSTATUSH)) // Status can have various side effect on the MMU and FPU
        }

        val cause = new api.Csr(CSR.MCAUSE) {
          val interrupt = RegInit(False)
          val code = Reg(CODE) init (0)
          readWrite(XLEN - 1 -> interrupt, 0 -> code)
        }

        val imsic = p.withImsic generate imsicPlugin.logic.harts(hartId).m

        val ip = new api.Csr(CSR.MIP) {
          val fromExternalCtrl = p.withExternalInterrupt.option(int.m.external)
          val mext = if (p.withImsic) imsic.deliveryArbiter(fromExternalCtrl) else fromExternalCtrl.get

          val meip = RegNext(mext) init (False)
          val mtip = RegNext(int.m.timer) init (False)
          val msip = RegNext(int.m.software) init (False)
          read(11 -> meip, 7 -> mtip, 3 -> msip)
        }

        val ie = new api.Csr(CSR.MIE) {
          val meie, mtie, msie = RegInit(False)
          readWrite(11 -> meie, 7 -> mtie, 3 -> msie)
        }

        // Interrupt conditions must be re-evaluated before the next instruction after a write.
        cap.trapNextOnWrite += CsrListFilter(List(CSR.MIP, CSR.MIE))

        val edeleg = p.withSupervisor generate new api.Csr(CSR.MEDELEG) {
          val iam = !RVC generate RegInit(False)
          val iaf, ii, bp, lam, laf, sam, saf, eu, es, ipf, lpf, spf, he = RegInit(False)
          val eh, vi, igpf, lgpf, sgpf = p.withHypervisor generate RegInit(False)
          val mapping = mutable.LinkedHashMap(1 -> iaf, 2 -> ii, 3 -> bp, 4 -> lam, 5 -> laf, 6 -> sam, 7 -> saf, 8 -> eu, 9 -> es, 12 -> ipf, 13 -> lpf, 15 -> spf, 19 -> he)
          if (!RVC) mapping += 0 -> iam
          if (p.withHypervisor) mapping ++= mutable.LinkedHashMap(10 -> eh, 20 -> igpf, 21 -> lgpf, 22 -> vi, 23 -> sgpf)

          for ((id, enable) <- mapping) readWrite(id -> enable)
        }

        val ideleg = p.withSupervisor generate new api.Csr(CSR.MIDELEG) {
          val st, se, ss = RegInit(False)
          readWrite(9 -> se, 5 -> st, 1 -> ss)

          if (p.withHypervisor) readWrite(10 -> True, 6 -> True, 2 -> True)
          if (p.withHypervisor && p.withGuestImsic) readWrite(12 -> True)
        }
        if (p.withSupervisor) cap.trapNextOnWrite += CsrListFilter(List(CSR.MIDELEG))

        val tvec = crs.readWriteRam(CSR.MTVEC)
        val tval = crs.readWriteRam(CSR.MTVAL)
        val epc  = crs.readWriteRam(CSR.MEPC)
        val scratch = crs.readWriteRam(CSR.MSCRATCH)

        val tval2 = p.withHypervisor generate crs.readWriteRam(CSR.MTVAL2)
        val tinst = p.withHypervisor generate crs.readWriteRam(CSR.MTINST)

        if (XLEN.get == 32) api.allowCsr(CsrListFilter(Seq(CSR.MIDELEGH,CSR.MEDELEGH, CSR.MSTATUSH)), True)

        spec.addInterrupt(ip.mtip && ie.mtie, id = 7, privilege = PrivilegeMode.M, delegators = Nil)
        spec.addInterrupt(ip.msip && ie.msie, id = 3, privilege = PrivilegeMode.M, delegators = Nil)
        spec.addInterrupt(ip.meip && ie.meie, id = 11, privilege = PrivilegeMode.M, delegators = Nil)

        /* interrupt information before interrupt injection */
        val candidate = new Area {
          val interrupt = Global.CODE().assignDontCare()
          val priority = Global.TRAP_IPRIO().assignDontCare()
        }

        val topi = new Area {
          val interrupt = Global.CODE().assignDontCare()
          val priority = Mux(interrupt === B(0), B(0), B(1))
          api.read(CSR.MTOPI, 0 -> priority, 16 -> interrupt)
        }

        // AIA major interrupt priorities (iprio array), implemented as read-only zeros.
        // When XLEN = 64, only the even-numbered iprio registers exist.
        if (withIndirectCsr && p.withSmaia) {
          val indirect = indirectCsrPlugin.logic.harts(hartId).m
          val exists = if (XLEN.get == 64) !indirect.iselect(0) else True
          api.allowCsr(indirect.csrRangeFilter((IndirectCSR.iprio0, IndirectCSR.iprio15), CSR.MIREG, exists), True)
        }

        val envcfg = new Area {
          val fiom = RegInit(False)
          api.readWrite(fiom, CSR.MENVCFG, 0)

          val stce = p.withSSTC.mux(RegInit(False), False)

          if (XLEN.get == 32) {
            api.read(stce, CSR.MENVCFGH, 31)
            if (p.withSSTC) api.write(stce, CSR.MENVCFGH, 31)
          } else {
            api.read(stce, CSR.MENVCFG, 63)
            if (p.withSSTC) api.write(stce, CSR.MENVCFG, 63)
          }
        }
        api.allowCsr(CSR.MENVCFG, True)
        if (XLEN.get == 32) api.allowCsr(CSR.MENVCFGH, True)

        val counteren = p.withRdTime generate new Area {
          val tm = RegInit(True)
          api.readWrite(tm, CSR.MCOUNTEREN, 1)
        }
      }

      val h = p.withHypervisor generate new Area {
        val status = new api.Csr(CSR.HSTATUS) {
          val vtsr, vtvm = RegInit(False)
          val vtw = RegInit(False)
          val hu = RegInit(False)
          val gva = RegInit(False)
          val spv, spvp = RegInit(False)

          readWrite(6 -> gva, 7 -> spv, 8 -> spvp, 9 -> hu, 20 -> vtvm, 21 -> vtw, 22 -> vtsr)
          if (XLEN.get == 64) read(32 -> U"10")
        }

        val envcfg = new Area {
          val fiom = RegInit(False)
          api.readWrite(fiom, CSR.HENVCFG, 0)

          val stce = p.withSSTC.mux(RegInit(False), False)
          val stceOr = stce && m.envcfg.stce

          val stceMap = new Area {
            if (XLEN.get == 32) {
              api.read(stceOr, CSR.HENVCFGH, 31)
              if (p.withSSTC) api.writeWhen(stce, m.envcfg.stce, CSR.HENVCFGH, 31)
            } else {
              api.read(stceOr, CSR.HENVCFG, 63)
              if (p.withSSTC) api.writeWhen(stce, m.envcfg.stce, CSR.HENVCFG, 63)
            }
          }
        }
        api.allowCsr(CSR.HENVCFG, True)
        if (XLEN.get == 32) api.allowCsr(CSR.HENVCFGH, True)

        val counteren = p.withRdTime generate new Area {
          val tm = RegInit(False)
          api.readWrite(tm, CSR.HCOUNTEREN, 1)
        }

        val timedelta = p.withRdTime generate new Area {
          val delta = RegInit(U(0, 64 bits))
          val calibrated = rdtimeInternal + delta

          XLEN.get match {
            case 32 => {
              api.readWrite(delta(31 downto 0), CSR.HTIMEDELTA)
              api.readWrite(delta(63 downto 32), CSR.HTIMEDELTAH)
            }
            case 64 => {
              api.readWrite(delta, CSR.HTIMEDELTA)
            }
          }
        }

        val victl = p.withSsaia generate new api.Csr(CSR.HVICTL) {
          val vti = RegInit(False)
          val ipriom = RegInit(False)
          val dpr = RegInit(False)
          val iid = RegInit(U(0, p.injectedInterruptWidth bits))
          val iprio = RegInit(U(0, 8 bits))

          readWrite(0 -> iprio, 8 -> ipriom, 9 -> dpr, 16 -> iid, 30 -> vti)
        }
        val injectCheck = p.withSsaia.mux(!victl.vti, True)
        if (p.withSsaia) cap.trapNextOnWrite += CsrListFilter(List(CSR.HVICTL))

        val sstc = new Area {
          val logic = p.withSSTC generate new Area {
            val cmp = RegInit(U(64 bits, default -> true))
            val ip = RegNext(timedelta.calibrated >= cmp)

            val hostCheck = (m.counteren.tm && m.envcfg.stce) || withMachinePrivilege
            val hcheck = counteren.tm && envcfg.stce
            val accessable = withHostSupervisorPrivilege || (withVirtualSupervisorPrivilege && hcheck && injectCheck)

            if (XLEN.get == 32) {
              api.readWrite(cmp(31 downto 0), CSR.VSTIMECMP)
              api.readWrite(cmp(63 downto 32), CSR.VSTIMECMPH)
              api.allowCsr(CsrListFilter(Seq(CSR.VSTIMECMP, CSR.VSTIMECMPH)), accessable)
              api.allowHostCsr(CsrListFilter(Seq(CSR.VSTIMECMP, CSR.VSTIMECMPH)), hostCheck)

              api.remapWhen(CSR.STIMECMP, CSR.VSTIMECMP, isGuestMode)
              api.remapWhen(CSR.STIMECMPH, CSR.VSTIMECMPH, isGuestMode)
            } else {
              api.readWrite(cmp, CSR.VSTIMECMP)
              api.allowCsr(CSR.VSTIMECMP, accessable)
              api.allowHostCsr(CSR.VSTIMECMP, hostCheck)

              api.remapWhen(CSR.STIMECMP, CSR.VSTIMECMP, isGuestMode)
            }
          }

          val interrupt = if (p.withSSTC) logic.ip else False
        }

        val edeleg = new api.Csr(CSR.HEDELEG) {
          val iam, iaf, ii, bp, lam, laf, sam, saf, eu, ipf, lpf, spf, sc, he = RegInit(False)
          val mapping = mutable.LinkedHashMap(0 -> iam, 1 -> iaf, 2 -> ii, 3 -> bp, 4 -> lam, 5 -> laf, 6 -> sam, 7 -> saf, 8 -> eu, 12 -> ipf, 13 -> lpf, 15 -> spf, 18 -> sc, 19 -> he)
          for ((id, enable) <- mapping) readWrite(id -> enable)
        }
        if (XLEN.get == 32) api.allowCsr(CSR.HEDELEGH, True)

        val imsic = p.withGuestImsic generate imsicPlugin.logic.harts(hartId).vs
        if (p.withGuestImsic) {
          api.remapWhen(CSR.STOPEI, CSR.VSTOPEI, isGuestMode)
          api.read(CSR.HSTATUS, 12 -> imsic.mux)
          api.onWrite(CSR.HSTATUS, true) {
            val vgein = cap.bus.write.bits(12, 6 bits).asUInt
            val isFullEncode = p.guestExternalInterruptFiles == 63
            imsic.mux := isFullEncode.mux(vgein, Mux(vgein < p.guestExternalInterruptFiles + 1, vgein, U(0))).resized
          }
          cap.trapNextOnWrite += CsrListFilter(List(CSR.HSTATUS, CSR.HGEIE))
        }

        val gei = p.withGuestImsic generate new Area {
          val ie = Vec.fill(p.guestExternalInterruptFiles)(RegInit(False))
          val ip = Vec(imsic.files.zip(imsic.eidelivery).map{case (file, eidelivery) => file.identity =/= 0 && eidelivery})
          val iep = Vec(ie.zip(ip).map{case (ie, ip) => ie & ip})

          api.readWrite(CSR.HGEIE, 1 -> ie)
          api.read(CSR.HGEIP, 1 -> ip)

          val current = Mux(imsic.deliveryArbiter(), ip(imsic.currentMux), False)
        }

        val ideleg = new api.Csr(CSR.HIDELEG) {
          val vst, vse, vss = RegInit(False)
          readWrite(10 -> vse, 6 -> vst, 2 -> vss)
        }

        val ie = new api.Csr(CSR.HIE) {
          val vseie, vstie, vssie = RegInit(False)
          val geie = RegInit(False)

          readWrite(10 -> vseie, 6 -> vstie, 2 -> vssie)
          api.readWrite(CSR.MIE, 10 -> vseie, 6 -> vstie, 2 -> vssie)

          if (p.withGuestImsic) {
            readWrite(12 -> geie)
            api.readWrite(CSR.MIE, 12 -> geie)
          }
        }

        cap.trapNextOnWrite += CsrListFilter(List(CSR.HIDELEG, CSR.HIE, CSR.HIP, CSR.HVIP))

        val ip = new Area {
          val vstipSoft = RegInit(False)
          val vstipOr = vstipSoft || Mux(envcfg.stceOr, sstc.interrupt, False)
          val vseipInput = p.withGuestImsic.mux(RegNext(gei.current), False)
          val vseipSoft = RegInit(False)
          val vseipOr = vseipSoft || vseipInput
          val vssip = RegInit(False)
          val geip = p.withGuestImsic.mux(gei.iep.orR, False)
        }

        if (p.withSsaia) {
          api.allowCsr(CsrListFilter(List(CSR.HVIPRIO1, CSR.HVIPRIO2)), True)
          if (XLEN.get == 32) api.allowCsr(CsrListFilter(List(CSR.HVIPRIO1H, CSR.HVIPRIO2H)), True)
        }

        // sgeip
        api.read(ip.geip, CsrListFilter(List(CSR.MIP, CSR.HIP)), 12)
        api.read(False, CSR.HVIP, 12)
        api.allowCsr(CsrListFilter(List(CSR.HGEIE, CSR.HGEIP)), True)

        // vseip
        api.write(ip.vseipSoft, CSR.HVIP, 10)
        api.read(ip.vseipOr, CsrListFilter(List(CSR.MIP, CSR.HVIP, CSR.HIP)), 10)

        // vstip
        api.readWrite(ip.vstipSoft, CSR.HVIP, 6)
        api.read(ip.vstipOr, CsrListFilter(List(CSR.MIP, CSR.HIP)), 6)

        // vssip
        api.readWrite(ip.vssip, CsrListFilter(List(CSR.MIP, CSR.HVIP, CSR.HIP)), 2)

        val tval = crs.readWriteRam(CSR.HTVAL)
        val tinst = crs.readWriteRam(CSR.HTINST)

        if (p.withGuestImsic) spec.addInterrupt(ie.geie && ip.geip, id = 12, privilege = PrivilegeMode.S, delegators = List(Delegator(True, PrivilegeMode.M)))
        spec.addInterrupt(ie.vseie && ip.vseipOr && !ideleg.vse, id = 10, privilege = PrivilegeMode.S, delegators = List(Delegator(True, PrivilegeMode.M)))
        spec.addInterrupt(ie.vstie && ip.vstipOr && !ideleg.vst, id = 6, privilege = PrivilegeMode.S, delegators = List(Delegator(True, PrivilegeMode.M)))
        spec.addInterrupt(ie.vssie && ip.vssip && !ideleg.vss, id = 2, privilege = PrivilegeMode.S, delegators = List(Delegator(True, PrivilegeMode.M)))
      }

      val s = p.withSupervisor generate new Area {
        val envcfg = new Area {
          val fiom = RegInit(False)
          api.readWrite(fiom, CSR.SENVCFG, 0)
        }

        val cause = new api.Csr(CSR.SCAUSE) {
          val interrupt = RegInit(False)
          val code = Reg(CODE) init (0)
          readWrite(XLEN - 1 -> interrupt, 0 -> code)
        }

        val status = new Area {
          val sie, spie = RegInit(False)
          val spp = RegInit(U"0")

          api.read(CSR.SSTATUS, XLEN - 1 -> m.status.sd)
          for (offset <- List(CSR.MSTATUS, CSR.SSTATUS)) {
            api.readWrite(offset, 8 -> spp, 5 -> spie, 1 -> sie)
          }
          if (XLEN.get == 64) api.read(CSR.SSTATUS, 32 -> U"10")
          cap.trapNextOnWrite += CsrListFilter(List(CSR.SSTATUS))
        }

        val sstc = new Area {
          val logic = p.withSSTC generate new Area {
            val cmp = RegInit(U(64 bits, default -> true))
            val ip = RegNext(rdtimeInternal >= cmp)

            val accessable =  withMachinePrivilege || (m.counteren.tm && m.envcfg.stce)

            if (XLEN.get == 32) {
              api.readWrite(cmp(31 downto 0), CSR.STIMECMP)
              api.readWrite(cmp(63 downto 32), CSR.STIMECMPH)
              api.allowCsr(CSR.STIMECMP, accessable)
              api.allowCsr(CSR.STIMECMPH, accessable)
            } else {
              api.readWrite(cmp, CSR.STIMECMP)
              api.allowCsr(CSR.STIMECMP, accessable)
            }
          }

          val interrupt = if (p.withSSTC) logic.ip else False
        }

        val imsic = p.withImsic generate imsicPlugin.logic.harts(hartId).s

        val ip = new Area {
          val fromExternalCtrl = p.withExternalInterrupt.option(int.s.external)
          val sext = if (p.withImsic) imsic.deliveryArbiter(fromExternalCtrl) else fromExternalCtrl.get

          val seipSoft = RegInit(False)
          val seipInput = RegNext(sext)
          val seipOr = seipSoft || seipInput
          val stipSoft = RegInit(False)
          val stipOr = Mux(m.envcfg.stce, sstc.interrupt, stipSoft)
          val ssip = RegInit(False)

          val seipMasked = seipOr && m.ideleg.se
          val stipMasked = stipOr && m.ideleg.st
          val ssipMasked = ssip && m.ideleg.ss
        }

        val ie = new Area {
          val seie, stie, ssie = RegInit(False)
        }

        // IE bits when mideleg = 0 and mvien = 1
        val ieShadow = p.withSsaia generate new Area {
          val seie, ssie = RegInit(False)
        }

        val vie = p.withSsaia generate new api.Csr(CSR.MVIEN) {
          val seie, ssie = RegInit(False)
          readWrite(9 -> seie, 1 -> ssie)
        }

        val vip = p.withSsaia generate new Area {
          val seip, ssip = RegInit(False)

          api.readWrite(seip, CsrCondFilter(CSR.MVIP, vie.seie), 9)
          api.read(ip.seipOr, CsrCondFilter(CSR.MVIP, !vie.seie), 9)
          api.write(ip.seipSoft, CsrCondFilter(CSR.MVIP, !vie.seie), 9)
          api.readWrite(ssip, CsrCondFilter(CSR.MVIP, vie.ssie), 1)
          api.readWrite(ip.ssip, CsrCondFilter(CSR.MVIP, !vie.ssie), 1)
          api.read(ip.stipOr, CSR.MVIP, 5)
          api.writeWhen(ip.stipSoft, !m.envcfg.stce, CSR.MVIP, 5)

          cap.trapNextOnWrite += CsrListFilter(List(CSR.MVIEN, CSR.MVIP))
        }

        val tvec = crs.readWriteRam(CSR.STVEC)
        val tval = crs.readWriteRam(CSR.STVAL)
        val epc = crs.readWriteRam(CSR.SEPC)
        val scratch = crs.readWriteRam(CSR.SSCRATCH)

        if (withFs) api.readWrite(CSR.SSTATUS, 13 -> m.status.fs)
        if (p.withXs) api.readWrite(CSR.SSTATUS, 15 -> m.status.xs)

        val iepNoFilter = !p.withSsaia generate new Area {
          def mapSie(supervisorCsr: Int, bitId: Int, reg: Bool, machineDeleg: Bool, sWrite: Boolean = true): Unit = {
            api.read(reg && machineDeleg, supervisorCsr, bitId)
            if (sWrite) api.writeWhen(reg, machineDeleg, supervisorCsr, bitId)
          }

          mapSie(CSR.SIE, 9, ie.seie, m.ideleg.se)
          mapSie(CSR.SIE, 5, ie.stie, m.ideleg.st)
          mapSie(CSR.SIE, 1, ie.ssie, m.ideleg.ss)

          api.read(ip.seipOr && m.ideleg.se, CSR.SIP, 9)
          mapSie(CSR.SIP, 1, ip.ssip, m.ideleg.ss)
        }

        val iepFilter = p.withSsaia generate new Area {
          def mapSie(supervisorCsr: Int, bitId: Int, reg: Bool, machineDeleg: Bool, sWrite: Boolean = true): Unit = {
            api.read(reg, CsrCondFilter(supervisorCsr, machineDeleg), bitId)
            if (sWrite) api.write(reg, CsrCondFilter(supervisorCsr, machineDeleg), bitId)
          }

          def mapVie(supervisorCsr: Int, bitId: Int, reg: Bool, machineDeleg: Bool, virtualEnable: Bool, sWrite: Boolean = true): Unit = {
            api.read(reg && virtualEnable, CsrCondFilter(supervisorCsr, !machineDeleg), bitId)
            if (sWrite) api.writeWhen(reg, virtualEnable, CsrCondFilter(supervisorCsr, !machineDeleg), bitId)
          }

          mapSie(CSR.SIE, 9, ie.seie, m.ideleg.se)
          mapVie(CSR.SIE, 9, ieShadow.seie, m.ideleg.se, vie.seie)
          // mapMie(CSR.MIE, CSR.SIE, 5, ie.stie, m.ideleg.st)
          api.read(ie.stie && m.ideleg.st, CSR.SIE, 5)
          api.writeWhen(ie.stie, m.ideleg.st, CSR.SIE, 5)
          mapSie(CSR.SIE, 1, ie.ssie, m.ideleg.ss)
          mapVie(CSR.SIE, 1, ieShadow.ssie, m.ideleg.ss, vie.ssie)

          // seip
          api.read(ip.seipOr, CsrCondFilter(CSR.SIP, m.ideleg.se), 9)
          api.read(vip.seip && vie.seie, CsrCondFilter(CSR.SIP, !m.ideleg.se), 9)
          api.writeWhen(vip.seip, vie.seie, CsrCondFilter(CSR.SIP, !m.ideleg.se), 9)

          // ssip
          mapSie(CSR.SIP, 1, ip.ssip, m.ideleg.ss)
          api.read(vip.ssip && vie.ssie, CsrCondFilter(CSR.SIP, !m.ideleg.ss), 1)
          api.writeWhen(vip.ssip, vie.ssie, CsrCondFilter(CSR.SIP, !m.ideleg.ss), 1)
          mapVie(CSR.SIP, 1, vip.ssip, m.ideleg.ss, vie.ssie)
        }

        api.readWrite(CSR.MIE, 9 -> ie.seie, 5 -> ie.stie, 1 -> ie.ssie)
        api.read(ip.seipOr, CSR.MIP, 9)
        api.write(ip.seipSoft, CSR.MIP, 9)
        api.read(ip.stipOr, CSR.MIP, 5)
        api.writeWhen(ip.stipSoft, !m.envcfg.stce, CSR.MIP, 5)
        api.read(ip.stipOr && m.ideleg.st, CSR.SIP, 5)
        api.readWrite(ip.ssip, CSR.MIP, 1)
        api.readToWrite(ip.seipSoft, CSR.MIP, 9) //Avoid an external interrupt value to propagate to the soft external interrupt register.

        cap.trapNextOnWrite += CsrListFilter(List(CSR.SIP, CSR.SIE))

        spec.addInterrupt(ip.ssip && ie.ssie, id = 1, privilege = PrivilegeMode.S, delegators = List(Delegator(m.ideleg.ss, PrivilegeMode.M)))
        spec.addInterrupt(ip.stipOr && ie.stie, id = 5, privilege = PrivilegeMode.S, delegators = List(Delegator(m.ideleg.st, PrivilegeMode.M)))
        spec.addInterrupt(ip.seipOr && ie.seie, id = 9, privilege = PrivilegeMode.S, delegators = List(Delegator(m.ideleg.se, PrivilegeMode.M)))
        if (p.withSsaia) {
          spec.addInterrupt(!m.ideleg.se && vip.seip && vie.seie && ieShadow.seie, id = 9, privilege = PrivilegeMode.S, delegators = List(Delegator(True, PrivilegeMode.M)))
          spec.addInterrupt(!m.ideleg.ss && vip.ssip && vie.ssie && ieShadow.ssie, id = 1, privilege = PrivilegeMode.S, delegators = List(Delegator(True, PrivilegeMode.M)))
        }

        /* interrupt information before interrupt injection */
        val candidate = new Area {
          val interrupt = Global.CODE().assignDontCare()
          val priority = Global.TRAP_IPRIO().assignDontCare()
        }

        val topi = new Area {
          val interrupt = Global.CODE().assignDontCare()
          val priority = Mux(interrupt === B(0), B(0), B(1))
          api.read(CSR.STOPI, 0 -> priority, 16 -> interrupt)
        }

        // AIA major interrupt priorities (iprio array), implemented as read-only zeros.
        // When XLEN = 64, only the even-numbered iprio registers exist.
        if (withIndirectCsr && p.withSsaia) {
          val indirect = indirectCsrPlugin.logic.harts(hartId).s
          val exists = if (XLEN.get == 64) !indirect.iselect(0) else True
          api.allowCsr(indirect.csrRangeFilter((IndirectCSR.iprio0, IndirectCSR.iprio15), CSR.SIREG, exists), True)
        }

        api.allowCsr(CSR.SENVCFG, True)

        val counteren = p.withRdTime generate new Area {
          val tm = RegInit(True)
          api.readWrite(tm, CSR.SCOUNTEREN, 1)
        }
      }

      val vs = p.withHypervisor generate new Area {
        val status = new api.Csr(CSR.VSSTATUS) {
          val sie, spie = RegInit(False)
          val spp = RegInit(U"0")
          val fs = withFs generate RegInit(U(p.mstatusFsInit, 2 bits))
          val xs = p.withXs generate RegInit(U(p.mstatusFsInit, 2 bits))
          val sd = False

          if (RVF) {
            fpuEnable(hartId) setWhen (isGuestMode && fs =/= 0 && m.status.fs =/= 0)
            when(isGuestMode && host.list[FpuDirtyService].map(_.gotDirty()).orR){
              fs := 3
              m.status.fs := 3
            }
          }

          if (withFs) sd setWhen (fs === 3)
          if (p.withXs) sd setWhen (xs === 3)

          readWrite(8 -> spp, 5 -> spie, 1 -> sie)
          read(XLEN - 1 -> sd)
          if (withFs) readWrite(13 -> fs)
          if (p.withXs) readWrite(15 -> xs)
          if (XLEN.get == 64) read(32 -> U"10")
          cap.trapNextOnWrite += CsrListFilter(List(CSR.VSSTATUS))
        }
        api.remapWhen(CSR.SSTATUS, CSR.VSSTATUS, isGuestMode)

        val cause = new api.Csr(CSR.VSCAUSE) {
          val interrupt = RegInit(False)
          val code = Reg(CODE) init (0)
          readWrite(XLEN - 1 -> interrupt, 0 -> code)
        }
        api.remapWhen(CSR.SCAUSE, CSR.VSCAUSE, isGuestMode)

        def mapVSie(guestCsr: Int, bitId: Int, reg: Bool, hypervisorDeleg: Bool, sWrite: Boolean = true): Unit = {
          api.read(reg && hypervisorDeleg, guestCsr, bitId)
          if (sWrite) api.writeWhen(reg, hypervisorDeleg, guestCsr, bitId)
        }

        mapVSie(CSR.VSIE, 9, h.ie.vseie, h.ideleg.vse)
        mapVSie(CSR.VSIE, 5, h.ie.vstie, h.ideleg.vst)
        mapVSie(CSR.VSIE, 1, h.ie.vssie, h.ideleg.vss)
        api.remapWhen(CSR.SIE, CSR.VSIE, isGuestMode)

        mapVSie(CSR.VSIP, 9, h.ip.vseipOr, h.ideleg.vse, sWrite = false)
        mapVSie(CSR.VSIP, 5, h.ip.vstipOr, h.ideleg.vst, sWrite = false)
        mapVSie(CSR.VSIP, 1, h.ip.vssip, h.ideleg.vss)
        api.remapWhen(CSR.SIP, CSR.VSIP, isGuestMode)

        cap.trapNextOnWrite += CsrListFilter(List(CSR.VSIE, CSR.VSIP))

        if (p.withSsaia) api.allowCsr(CsrListFilter(List(CSR.VSIP, CSR.VSIE)), withHostSupervisorPrivilege || (isGuestMode && h.injectCheck))

        if (!p.withSsaia) spec.addInterrupt(h.ie.vseie && h.ip.vseipOr && h.ideleg.vse, id = 9, privilege = PrivilegeMode.VS, delegators = List(Delegator(True, PrivilegeMode.M), Delegator(True, PrivilegeMode.S)))
        spec.addInterrupt(h.ie.vstie && h.ip.vstipOr && h.ideleg.vst, id = 5, privilege = PrivilegeMode.VS, delegators = List(Delegator(True, PrivilegeMode.M), Delegator(True, PrivilegeMode.S)))
        spec.addInterrupt(h.ie.vssie && h.ip.vssip && h.ideleg.vss, id = 1, privilege = PrivilegeMode.VS, delegators = List(Delegator(True, PrivilegeMode.M), Delegator(True, PrivilegeMode.S)))

        /* interrupt information before interrupt injection */
        val candidate = new Area {
          val interrupt = Global.CODE().assignDontCare()
          val priority = Global.TRAP_IPRIO().assignDontCare()
        }

        val injectInterrupt = p.withSsaia generate new Area {
          val vseiPriority = extendedInterruptPriority()
          vseiPriority.high := False
          vseiPriority.external := False
          vseiPriority.default := InterruptInfo.defaultOrder.indexOf(9)
          val vseiCandidates = WhenBuilder()
          if (p.withGuestImsic) vseiCandidates.when(h.imsic.valid && h.imsic.identity =/= 0) {
            vseiPriority.local := h.imsic.identity.resized
          }
          vseiCandidates.when(p.withGuestImsic.mux(h.imsic.mux === 0, True) && h.victl.iid === 9 && h.victl.iprio =/= 0) {
            vseiPriority.local := h.victl.iprio.resized
          }
          vseiCandidates.otherwise {
            vseiPriority.local := 256
          }

          spec.addInjectInterrupt(
            h.ie.vseie && h.ip.vseipOr && h.ideleg.vse,
            id = 9,
            privilege = PrivilegeMode.VS,
            priority = vseiPriority,
          )

          val candidatePriority = extendedInterruptPriority()
          val candidateHighPriority = candidate.priority < InterruptInfo.defaultOrder.indexOf(9)
          candidatePriority.default := candidate.priority.resized
          candidatePriority.local := 0
          candidatePriority.local(8) := !candidateHighPriority
          candidatePriority.external := False
          candidatePriority.high := candidateHighPriority

          spec.addInjectInterrupt(
            !h.victl.vti && candidate.interrupt.orR,
            id = candidate.interrupt.asUInt,
            privilege = PrivilegeMode.VS,
            priority = candidatePriority,
          )

          val viPriority = extendedInterruptPriority()
          val viHighPriority = !h.victl.iprio.orR && h.victl.dpr
          viPriority.local(0, 8 bits) := h.victl.iprio.resized
          viPriority.local(8) := !(h.victl.iprio.orR || h.victl.dpr)
          viPriority.default := Mux(viHighPriority, U(0), U(InterruptInfo.defaultOrder.size -1))
          viPriority.external := h.victl.iprio.orR
          viPriority.high := viHighPriority
          spec.addInjectInterrupt(
            h.victl.vti && h.victl.iid =/= 9,
            id = h.victl.iid,
            privilege = PrivilegeMode.VS,
            priority = viPriority,
          )
        }

        val topi = new Area {
          val interrupt = Global.CODE().assignDontCare()
          val priority = UInt(8 bits)
          val rectifiedPriority = Mux(interrupt.orR, p.withSsaia.mux(Mux(h.victl.ipriom, priority, U(1)), priority), U(0))

          api.read(CSR.VSTOPI, 0 -> rectifiedPriority, 16 -> interrupt)
          api.remapWhen(CSR.STOPI, CSR.VSTOPI, isGuestMode)
        }

        val tval = crs.readWriteRam(CSR.VSTVAL)
        api.remapWhen(CSR.STVAL, CSR.VSTVAL, isGuestMode)

        val epc = crs.readWriteRam(CSR.VSEPC)
        api.remapWhen(CSR.SEPC, CSR.VSEPC, isGuestMode)

        val scratch = crs.readWriteRam(CSR.VSSCRATCH)
        api.remapWhen(CSR.SSCRATCH, CSR.VSSCRATCH, isGuestMode)

        val tvec = crs.readWriteRam(CSR.VSTVEC)
        api.remapWhen(CSR.STVEC, CSR.VSTVEC, isGuestMode)

        if (withIndirectCsr) {
          val iregs = Seq(CSR.VSIREG, CSR.VSIREG2, CSR.VSIREG3, CSR.VSIREG4, CSR.VSIREG5, CSR.VSIREG6)
          for (ireg <- iregs) {
            api.remapWhen(ireg - 0x100, ireg, isGuestMode)
          }
          api.remapWhen(CSR.SISELECT, CSR.VSISELECT, isGuestMode)
        }
      }

      val time = p.withRdTime generate new Area {
        val time = p.withHypervisor.mux(
          isGuestMode.mux(h.timedelta.calibrated, rdtimeInternal),
          rdtimeInternal
        )

        def check(timeCsr: Int) = {
          api.allowHostCsr(timeCsr, withMachinePrivilege || m.counteren.tm)
          if (p.withHypervisor) api.allowCsr(timeCsr, isHostMode || h.counteren.tm)
          if (p.withSupervisor) api.allowCsr(timeCsr, withSupervisorPrivilege || s.counteren.tm)
        }

        XLEN.get match {
          case 32 => {
            api.read(time(31 downto 0), CSR.UTIME)
            api.read(time(63 downto 32), CSR.UTIMEH)
            check(CSR.UTIME)
            check(CSR.UTIMEH)
          }
          case 64 => {
            api.read(time, CSR.UTIME)
            check(CSR.UTIME)
          }
        }
      }

      val exception = p.withSupervisor generate new Area {
        for ((id, enable) <- m.edeleg.mapping) {
          var delegator = List(Delegator(enable, PrivilegeMode.M))

          if (p.withHypervisor && h.edeleg.mapping.contains(id)) delegator = delegator ++ List(Delegator(h.edeleg.mapping(id), PrivilegeMode.S))

          spec.exception += ExceptionSpec(id, delegator)
        }
      }

      def HostCsrFilter(id: Int): Any = p.withHypervisor.mux(HostCsrFilter(id, True), id)
      def HostCsrFilter(id: Int, cond: Bool) = CsrCondFilter(id, isHostMode && cond)
      def GuestCsrFilter(id: Int, cond: Bool = True) = CsrCondFilter(id, isGuestMode && cond)
    }

    val defaultTrap = new Area {
      val csrPrivilege = cap.bus.decode.privilege.asUInt
      val csrReadOnly = cap.bus.decode.address(10, 2 bits) === U"11"
      // todo
      val hartPrivilege = harts.reader(cap.bus.decode.hartId)(_.privilege)
      val adjustPrivilege = UInt(2 bits)

      p.withHypervisor generate {
        adjustPrivilege := Mux(hartPrivilege === S(PrivilegeMode.S), U"10", hartPrivilege(1 downto 0).asUInt)
      }

      !p.withHypervisor generate {
        adjustPrivilege := hartPrivilege(1 downto 0).asUInt
      }

      when(csrPrivilege > adjustPrivilege) {
        cap.bus.decode.doException()
      }

      when(csrReadOnly && cap.bus.decode.write) {
        cap.bus.decode.doHostDenied()
      }
    }

    val defaultVirtual = p.withHypervisor generate new Area {
      val csrPrivilege = cap.bus.decode.address(8, 2 bits)
      val hartPrivilege = harts.reader(cap.bus.decode.hartId)(_.privilege)

      when(PrivilegeMode.isGuest(hartPrivilege) && csrPrivilege =/= PrivilegeMode.M) {
        cap.bus.decode.doVirtual()
      }
    }

    val readAnyWriteLegal = new Area {
      val tvecFilter = CsrListFilter(List(CSR.MTVEC) ++ p.withSupervisor.option(CSR.STVEC) ++ p.withHypervisor.option(CSR.VSTVEC))
      val epcFilter = CsrListFilter(List(CSR.MEPC) ++ p.withSupervisor.option(CSR.SEPC) ++ p.withHypervisor.option(CSR.VSEPC))
      cap.onWrite(tvecFilter, false) {
        cap.bus.write.bits(0, 2 bits) := 0
      }
      cap.onWrite(epcFilter, false) {
        cap.bus.write.bits(0, log2Up(Fetch.SLICE_BYTES) bits) := 0
      }
    }

    buildBefore.release()
  }
}
