package vexiiriscv.soc

import net.fornwall.jelf.{ElfFile, ElfSection, ElfSectionHeader}
import spinal.core
import spinal.core._
import spinal.lib.misc._
import spinal.core.fiber._
import spinal.lib.{DataCc, Stream, StreamCCByToggle}
import spinal.lib.bus.tilelink.fabric._
import spinal.lib.cpu.riscv.RiscvHart
import spinal.lib.cpu.riscv.debug.DebugHartBus
import spinal.lib.misc.aia._
import spinal.lib.misc.InterruptCtrlFiber
import spinal.lib.misc.plugin.Hostable
import spinal.lib.misc.{ClintPort, Elf, InterruptCtrl, InterruptNode, TilelinkClintFiber}
import spinal.lib.sim.SparseMemory
import spinal.lib.system.tag.{MemoryConnection, PMA, PmaRegion}
import spinal.sim.{Signal, SimManagerContext}
import vexiiriscv.{ParamSimple, VexiiRiscv}
import vexiiriscv.execute.lsu.{LsuCachelessPlugin, LsuCachelessTileLinkPlugin, LsuL1Plugin, LsuL1TileLinkPlugin, LsuPlugin, LsuTileLinkPlugin}
import vexiiriscv.fetch.{FetchCachelessPlugin, FetchCachelessTileLinkPlugin, FetchL1TileLinkPlugin, FetchL1Plugin}
import vexiiriscv.memory.AddressTranslationService
import vexiiriscv.misc.{ImsicPlugin, PrivilegedPlugin}
import vexiiriscv.riscv.{PrivilegeMode, Riscv}

import java.io.{BufferedWriter, File, FileWriter}
import java.nio.file.Files
import scala.collection.mutable.ArrayBuffer

/**
 * Integration layer of VexiiRiscv into the fiber / tilelink framework
 * See the MicroSoc for a simple integration example.
 */
class TilelinkVexiiRiscvFiber(val plugins : ArrayBuffer[Hostable]) extends Area with RiscvHart{
  val iBus = Node.down()
  val dBus = Node.down()
  val lsuL1Bus = plugins.exists(_.isInstanceOf[LsuL1Plugin]) generate Node.down()

  def buses = List(iBus, dBus) ++ lsuL1Bus.nullOption

  val priv = plugins.collectFirst {
    case p: PrivilegedPlugin => new Area {
      val plugin = p
      val mti, msi, mei = InterruptNode.slave()
      val sei = p.p.withSupervisor generate InterruptNode.slave()
      val stoptime = Bool()
      val rdtime = p.p.withRdTime generate UInt(64 bits)
    }
  }

  val imsic = plugins.collectFirst {
    case p: ImsicPlugin => new Area {
      val plugin = p
      val priv = plugins.collectFirst { case p: PrivilegedPlugin => p}.get
      val mmsi = Stream(UInt(ImsicTriggerMapper.registerWidth bits))
      val smsi = p.p.withSupervisor generate Stream(UInt(ImsicTriggerMapper.registerWidth bits))
      val vsmsi = (p.p.withHypervisor && p.p.withGuestImsic) generate Vec.fill(p.p.guestExternalInterruptFiles)(Stream(UInt(ImsicTriggerMapper.registerWidth bits)))
    }
  }

  def bind(ctrl: InterruptCtrlFiber) = priv match {
    case Some(priv) => new Area {
      val pp = priv.plugin
      val intIdBase = pp.hartIds(0) * (1 + pp.p.withSupervisor.toInt)
      ctrl.mapDownInterrupt(intIdBase, priv.mei)
      if(pp.p.withSupervisor) ctrl.mapDownInterrupt(intIdBase + 1, priv.sei)
    }
  }


  def bind(clint: TilelinkClintFiber): Unit = priv match {
    case Some(priv) => new Area {
      val pp = priv.plugin
      val up = clint.createPort(pp.hartIds(0))
      priv.mti << up.mti
      priv.msi << up.msi
      DataCc(up.stoptime, priv.stoptime.clockDomain(RegNext(priv.stoptime)))(False)
      val time = priv.plugin.p.withRdTime generate new Area{
        val timeBuffer = priv.rdtime.clockDomain(Reg(UInt(64 bits)))
        DataCc(timeBuffer, clint.time)(U(0, 64 bits))
        priv.rdtime := timeBuffer
      }
    }
  }

  def bind(aplic: TilelinkAPlicFiber) = priv match {
    case Some(priv) => new Area {
      val pp = priv.plugin
      val intIdBase = pp.hartIds(0)
      aplic.domainParam.isMDomain match {
        case true => aplic.mapDownInterrupt(intIdBase, priv.mei)
        case false => aplic.mapDownInterrupt(intIdBase, priv.sei)
      }
    }
  }

  def bind(msi: TilelinkImsicTriggerFiber, mode: Int) = imsic match {
    case Some(imsic) => new Area {
      val pp = imsic.priv
      val intIdBase = pp.hartIds(0)
      val intNum = pp.p.imsicInterrupts
      val sourceIds = 1 until intNum
      val guestIds = 1 to pp.p.guestExternalInterruptFiles

      mode match {
        case PrivilegeMode.M => imsic.mmsi << msi.addImsicFileinfo(ImsicFileInfo(intIdBase, sourceIds))
        case PrivilegeMode.S => imsic.smsi << msi.addImsicFileinfo(ImsicFileInfo(intIdBase, sourceIds))
        case PrivilegeMode.VS => {
          val vsmsi = guestIds.map(geid => msi.addImsicFileinfo(ImsicFileInfo(intIdBase, geid, sourceIds)))
          imsic.vsmsi.zip(vsmsi).foreach(msi => msi._1 << msi._2)
        }
      }
    }
  }

  // Add the plugins to bridge the CPU toward Tilelink
  plugins.toList.foreach {
    case p: FetchCachelessPlugin => plugins += new FetchCachelessTileLinkPlugin(iBus)
    case p: FetchL1Plugin => plugins += new FetchL1TileLinkPlugin(iBus)
    case p: LsuCachelessPlugin => plugins += new LsuCachelessTileLinkPlugin(dBus)
    case p: LsuPlugin => plugins += new LsuTileLinkPlugin(dBus)
    case p: LsuL1Plugin => plugins += new LsuL1TileLinkPlugin(lsuL1Bus)
    case _ =>
  }


  val logic = Fiber setup new Area{
    val core = VexiiRiscv(plugins)
    Fiber.awaitBuild()
    def getRegion(node : Node) = MemoryConnection.getMemoryTransfers(node).asInstanceOf[ArrayBuffer[PmaRegion]]
    plugins.foreach {
      case p: FetchCachelessPlugin => p.regions.load(getRegion(iBus))
      case p: FetchL1Plugin => p.regions.load(getRegion(iBus))
      case p: LsuCachelessPlugin => p.regions.load(getRegion(dBus))
      case p: LsuPlugin => p.ioRegions.load(getRegion(dBus))
      case p: LsuL1Plugin => p.regions.load(getRegion(lsuL1Bus))
      case _ =>
    }

    //Connect stuff
    plugins.foreach {
      case p: PrivilegedPlugin => {
        val hart = p.logic.harts(0)
        hart.int.m.timer := priv.get.mti.flag
        hart.int.m.software := priv.get.msi.flag
        hart.int.m.external := priv.get.mei.flag
        priv.get.stoptime := p.p.withDebug.mux(hart.debug.stoptime, False)
        if (p.p.withSupervisor) hart.int.s.external := priv.get.sei.flag
        if (p.p.withRdTime) p.logic.rdtime := priv.get.rdtime
      }
      case p: ImsicPlugin => {
        val hart = p.logic.harts(0)
        hart.m.trigger << imsic.get.mmsi
        if (p.p.withSupervisor) hart.s.trigger << imsic.get.smsi
        if (p.p.withGuestImsic) hart.vs.triggers.zip(imsic.get.vsmsi).foreach(t => t._1 << t._2)
      }
      case _ =>
    }
  }

  override def getXlen(): Int = logic.core.database(Riscv.XLEN)
  override def getFlen(): Int = logic.core.database(Riscv.FLEN)
  override def getHartId(): Int = ???
  override def getIntMachineTimer(): Bool = ???
  override def getIntMachineSoftware(): Bool = ???
  override def getIntMachineExternal(): Bool = ???
  override def getIntSupervisorExternal(): Bool = ???
  override def getDebugBus(): DebugHartBus = plugins.collectFirst {case p : PrivilegedPlugin => p.logic.harts(0).debug.bus}.get
}
