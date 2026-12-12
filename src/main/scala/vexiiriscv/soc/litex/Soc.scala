package vexiiriscv.soc.litex

import rvls.spinal.{FileBackend, RvlsBackend}
import spinal.core.fiber.{Fiber, hardFork}
import spinal.lib._
import spinal.core._
import spinal.core.blackboxByteEnables.generateUnblackboxableError
import spinal.core.internals.{MemTopology, PhaseContext, PhaseNetlist}
import spinal.core.sim.{SimDataPimper, killRandom}
import spinal.lib.bus.amba4.axi.sim.{Axi4ReadOnlyMonitor, Axi4ReadOnlySlaveAgent, Axi4WriteOnlyMonitor, Axi4WriteOnlySlaveAgent}
import spinal.lib.bus.amba4.axi.{Axi4, Axi4Config, Axi4SpecRenamer, Axi4ToTilelinkFiber}
import spinal.lib.bus.amba4.axilite.AxiLite4SpecRenamer
import spinal.lib.bus.amba4.axilite.sim.{AxiLite4ReadOnlySlaveAgent, AxiLite4WriteOnlySlaveAgent}
import spinal.lib.bus.misc.args.{PeriphSpecs, PeriphTilelinkFiber}
import spinal.lib.bus.misc.{AddressMapping, SizeMapping}
import spinal.lib.bus.tilelink
import spinal.lib.bus.tilelink.coherent.{CacheFiber, FlushArbiter, FlushParam, HubFiber, SelfFLush}
import spinal.lib.bus.tilelink.{coherent, fabric}
import spinal.lib.bus.tilelink.fabric.Node
import spinal.lib.com.eth.sg.{MacSgFiber, MacSgFiberSpec, MacSgParam}
import spinal.lib.com.jtag.sim.JtagRemote
import spinal.lib.cpu.riscv.debug.{DebugModuleFiber, DebugModuleSocFiber}
import spinal.lib.cpu.riscv.interrupt.{APlicDomainParam, APlicGenParam, TilelinkAPlicFiber, TilelinkAPlicMsiSenderFiber, TilelinkClintFiber, TilelinkImsicTriggerFiber, TilelinkPlicFiber}
import spinal.lib.eda.bench.{Bench, Rtl}
import spinal.lib.graphic.YcbcrConfig
import spinal.lib.graphic.vga.{TilelinkVgaCtrlFiber, TilelinkVgaCtrlSpec, Vga, VgaRgbToYcbcr, VgaYcbcrPix2}
import spinal.lib.misc.{Elf, PathTracer}
import spinal.lib.misc.test.DualSimTracer
import spinal.lib.misc.{InterruptNode, InterruptCtrlFiber}
import spinal.lib.sim.SparseMemory
import spinal.lib.{AnalysisUtils, Delay, Flow, ResetCtrlFiber, StreamPipe, master, memPimped, slave, traversableOncePimped}
import spinal.lib.system.tag.{MemoryConnection, MemoryEndpoint, MemoryEndpointTag, MemoryTransferTag, MemoryTransfers, PMA, VirtualEndpoint}
import vexiiriscv.ParamSimple
import vexiiriscv.compat.{EnforceSyncRamPhase, MultiPortWritesSymplifier}
import vexiiriscv.execute.ExecuteLanePlugin
import vexiiriscv.execute.lsu.{LsuL1Plugin, LsuPlugin}
import vexiiriscv.fetch.{Fetch, FetchL1Plugin, FetchPipelinePlugin, PcPlugin}
import vexiiriscv.misc.{PrivilegedPlugin, TrapPlugin}
import vexiiriscv.prediction.GSharePlugin
import vexiiriscv.riscv.Riscv
import vexiiriscv.schedule.DispatchPlugin
import vexiiriscv.soc.TilelinkVexiiRiscvFiber
import vexiiriscv.soc.micro.MicroSocSim.{elfFile, traceKonata, withRvlsCheck}
import vexiiriscv.test.{VexiiRiscvProbe, WhiteboxerPlugin}
import vexiiriscv.tester.{FsmHal, FsmHalGen, FsmOption, FsmTask}

import java.awt.{Dimension, Graphics}
import java.awt.image.BufferedImage
import java.io.File
import javax.swing.{JFrame, JPanel, WindowConstants}
import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

/**
 * Because VexiiRiscv implement PMA (Physical Memory Access) checking statically, we need to know what is mapped behind the Litex memory busses.
 */
case class LitexMemoryRegion(mapping : SizeMapping, mode : String, bus : String){
  def isExecutable = mode.contains("x")
  def isCachable = mode.contains("c")
  def onPeripheral = bus match {
    case "m" => false
    case "p" => true
  }
  def onMemory = !onPeripheral
}

/**
 * Litex SoC configuration object.
 */
class SocConfig(){
  var vexiiParam = new ParamSimple()
  val regions = ArrayBuffer[LitexMemoryRegion]()
  var withJtagTap = false
  var withJtagInstruction = false
  var withSwd = false
  var withDebugProbePc0 = false
  def withDebug = withJtagInstruction || withJtagTap || withSwd || withDebugProbePc0
  var withDma = false
  var mBusWidth = 64
  var l2Bytes = 0
  var l2Ways = 0
  var cpuCount = 1
  var debugSysBus = false
  var litedramWidth = 32
  var withAxi3 = false
  var withPeripheralCd = false
  var selfFlush : SelfFLush = null
  val periph = new PeriphSpecs
  val video = ArrayBuffer[TilelinkVgaCtrlSpec]()
  val macSg = ArrayBuffer[MacSgFiberSpec]()
  var withCpuCd = false
  var withAPlic = false
  var axiLiteForce32 = true
  var deviceMapping = mutable.LinkedHashMap[String, BigInt](
    "clint"   -> 0xF0010000l,
    "plic"    -> 0xF0C00000l,
    "aplic_m" -> 0xF0C00000l,
    "aplic_s" -> 0xF0E00000l,
    "imsic_m" -> 0xF1000000l,
    "imsic_s" -> 0xF1200000l,
  )

  def dmaAddressWidth = if(vexiiParam.physicalWidth <= 32) 32 else 64
  def externalAddressWidth = if(withDma) dmaAddressWidth else vexiiParam.physicalWidth

  def addOptions(parser: scopt.OptionParser[Unit]): Unit = {
    import parser._
    vexiiParam.addOptions(parser)
    periph.addOptions(parser)
    TilelinkVgaCtrlSpec.addOption(parser, video)
    MacSgFiberSpec.addOption(parser, macSg)
    opt[Int]("litedram-width").action { (v, c) => litedramWidth = v }
      .text("Set the LiteDRAM data width in bits; default: 32.")
    opt[Seq[String]]("l2-self-flush").action { (v, c) =>
      selfFlush = coherent.SelfFLush(BigInt(v(0), 16), BigInt(v(1), 16), BigInt(v(2)))
    }
      .text("Configure L2 self-flush as START,END,CYCLES; addresses are hexadecimal.")
    opt[Int]("cpu-count").action { (v, c) => cpuCount = v }
      .text("Set the number of VexiiRiscv harts; default: 1.")
    opt[Int]("l2-bytes").action { (v, c) => l2Bytes = v }
      .text("Set the L2 cache capacity in bytes; 0 disables L2; default: 0.")
    opt[Int]("l2-ways").action { (v, c) => l2Ways = v }
      .text("Set the L2 cache associativity in ways.")
    opt[Boolean]("debug-sysbus").action { (v, c) => debugSysBus = v }
      .text("Enable the debug module system bus; default: false.")
    opt[Unit]("with-dma").action { (v, c) => withDma = true }
      .text("Enable the coherent DMA bus.")
    opt[Unit]("with-cpu-clk").action { (v, c) => withCpuCd = true }
      .text("Use a separate clock domain for the CPU.")
    opt[Unit]("with-axi3").action { (v, c) => withAxi3 = true }
      .text("Use AXI3 for the memory interface.")
    opt[Unit]("with-jtag-tap").action { (v, c) => withJtagTap = true; vexiiParam.privParam.withDebug = true }
      .text("Enable the embedded JTAG TAP.")
    opt[Unit]("with-jtag-instruction").action { (v, c) => withJtagInstruction = true; vexiiParam.privParam.withDebug = true }
      .text("Enable the embedded JTAG instruction transport.")
    opt[Unit]("with-swd").action { (v, c) => withSwd = true; vexiiParam.privParam.withDebug = true }
      .text("Add an SWD debug transport; do not combine it with the JTAG options.")
    opt[Unit]("with-debug-probe-pc0").action { (v, c) => withDebugProbePc0 = true }
      .text("Profile the CPU via JTAG; see ElfMapper.")
    opt[Unit]("with-aplic").action { (v, c) => withAPlic = true }
      .text("Use the APLIC interrupt controller.")
    opt[Unit]("with-axilite-xlen").action { (v, c) => axiLiteForce32 = false }
      .text("Use an XLEN-wide AXI-Lite data path instead of the default 32-bit path.")
    opt[Map[String, BigInt]]("device-region").unbounded().action { (v, c) => deviceMapping ++= v }
      .text("Override a device base address using NAME=ADDRESS; repeatable.")
    opt[Seq[String]]("memory-region").unbounded().action { (v, c) =>
      assert(v.length == 4, "--memory-region need 4 parameters")
      val r = new LitexMemoryRegion(SizeMapping(BigInt(v(0)), BigInt(v(1))), v(2), v(3))
      regions += r
      assert(!(r.onMemory && !r.isCachable), s"Region $r isn't supported by VexiiRiscv, data cache will always cache memory")
    }
      .text("Define a region as BASE,SIZE,MODE,BUS; BUS is m for memory or p for peripheral; repeatable.")
  }

  def withL2 = l2Bytes > 0
}

/**
 * This is the VexiiRiscv SoC toplevel used with Litex.
 * - Based on tilelink for its memory interconnect
 * - Integrate the PLIC and CLINT peripherals
 * - Access the main memory through a dedicated AXI bus instead of the regular Litex wishbone (for performance reasons)
 * - Can be multi-core
 * - Implement memory coherency between the code and a AXI DMA access bus
 * - Has an option L2 cache
 * - Supports JTAG debug
 * - Supports a SpinalHDL HDMI and Ethernet controller
 *
 * The SpinalHDL RGMII ethernet linux driver is implemented here :
 * - https://github.com/Dolu1990/litex-linux/tree/spinal-sgmac/drivers/net/ethernet/spinal
 *
 * It can be enabled in linux DTS via for instance :
 *          mac0: mac@f1000000 {
 *             compatible = "spinal,sgeth";
 *             reg = <0xf1000000 0x100>,
 *                   <0xf1000100 0x100>,
 *                   <0xf1000200 0x100>;
 *             reg-names = "mac", "tx-dma", "rx-dma";
 *             interrupts = <40 41>;
 *             interrupt-names = "tx-dma", "rx-dma";
 *             status = "okay";
 *         };
 *
 *
 * Also, be sure the the PLIC's riscv,ndev is set high enough (ex riscv,ndev = <64>; )
 */
class Soc(c : SocConfig) extends Component {

  import c._

  // Let's define all the clock domains and reset controllers of the SoC
  val litexCd = ClockDomain.external("litex")
  val cpuClk = withCpuCd.mux(ClockDomain.external("cpu", withReset = false), litexCd)
  val cpuResetCtrl = cpuClk(new ResetCtrlFiber())
  cpuResetCtrl.addAsyncReset(litexCd.isResetActive, HIGH)
  val cpuCd = cpuResetCtrl.cd

  val debugReset = c.withDebug generate in.Bool()
  // RISC-V debug spec Ch. 6 : using several DTM at once isn't supported, SWD replaces the JTAG ones.
  assert(!(withSwd && (withJtagTap || withJtagInstruction)), "--with-swd can't be combined with --with-jtag-tap / --with-jtag-instruction")
  assert(!(withDebugProbePc0 && !withJtagTap), "--with-debug-probe-pc0 needs --with-jtag-tap")
  val debug = c.withDebug generate ClockDomain(cpuCd.clock, debugReset)(new DebugModuleSocFiber(withJtagTap, withJtagInstruction) {
    // SWCLK is a pin of the transport itself, so unlike the JTAG instruction port no clock domain is needed.
    val swd = withSwd generate dm.withSwdTransport()
    out(dm.ndmreset)
    dm.dmp.withSysBus = c.debugSysBus
  })
  val debugSysBus = c.debugSysBus generate cpuCd(debug.dm.makeSysbusTilelink())

  val system = cpuCd on new AreaRoot {
    val mainDataWidth = vexiiParam.memDataWidth
    val withCoherency = vexiiParam.lsuL1Coherency
    val withSupervisor = vexiiParam.privParam.withSupervisor
    val withHypervisor = vexiiParam.privParam.withHypervisor
    val vexiis = for (hartId <- 0 until cpuCount) yield new TilelinkVexiiRiscvFiber(vexiiParam.plugins(hartId))
    for (vexii <- vexiis) {
      if (vexiiParam.fetchL1Enable) vexii.iBus.setDownConnection { (down, up) =>
        down.a << up.a.halfPipe().halfPipe()
        up.d << down.d.m2sPipe()
      }
      if (vexiiParam.lsuL1Enable) {
        vexii.lsuL1Bus.setDownConnection(a = withCoherency.mux(StreamPipe.HALF, StreamPipe.FULL), b = StreamPipe.HALF_KEEP, c = StreamPipe.FULL, d = StreamPipe.M2S_KEEP, e = StreamPipe.HALF)
        vexii.dBus.setDownConnection(a = StreamPipe.HALF, d = StreamPipe.M2S_KEEP)
      }
    }

    val ioBus = fabric.Node()

    val memRegions = regions.filter(e => e.onMemory && e.isCachable)

    val withMem = memRegions.nonEmpty
    val mem = withMem generate new Area {
      val toAxi4 = withMem generate new fabric.Axi4Bridge(withAxi3 = withAxi3)
      toAxi4.up.forceDataWidth(litedramWidth)
      toAxi4.down.addTag(PMA.MAIN)
      toAxi4.down.addTag(PMA.EXECUTABLE)
      for (region <- memRegions) {
        toAxi4.down.addTag(new MemoryEndpointTag(region.mapping))
      }
    }

    // Implement a memory coherent video output, based on https://www.digikey.fr/fr/products/detail/efinix-inc/EFX-HDMI/17084519
    val video = for (spec <- c.video) yield new Area {
      setName(spec.name)
      val cd = ClockDomain.external(spec.name, withReset = false)
      val resetCtrl = cd(new ResetCtrlFiber())
      resetCtrl.addAsyncReset(ClockDomain.current.isResetActive, HIGH)
      spec.param.dmaParam.dataWidth = mainDataWidth
      val ctrl = new TilelinkVgaCtrlFiber(spec.param, resetCtrl.cd)

      val phy = Fiber build new ClockingArea(resetCtrl.cd) {
        setName(spec.name)
        val vga = ctrl.logic.ctrl.io.vga
        vga.simPublic()

        val ycbcrConfig = YcbcrConfig(8, 8, 8)
        val toYcbcr = new VgaRgbToYcbcr(spec.param.rgbConfig, ycbcrConfig)
        toYcbcr.io.up <> vga

        val pix2 = new VgaYcbcrPix2(ycbcrConfig)
        pix2.io.up <> toYcbcr.io.down

        val vSync, hSync, colorEn = out(Bool())
        val color = out Bits (16 bits)
        vSync := pix2.io.down.vSync
        hSync := pix2.io.down.hSync
        colorEn := pix2.io.down.colorEn
        color := pix2.io.down.color.asBits
      }
    }


    val withLowLatencyPeriph = !withMem
    val peripheral = new ClockingArea(litexCd) {
      val bus = Node()
      bus << ioBus
      if (vexiiParam.lsuL1Enable && !withLowLatencyPeriph) bus.setDownConnection(a = StreamPipe.HALF, d = StreamPipe.HALF)
      bus.forceDataWidth(32)

      val clint = new TilelinkClintFiber()
      clint.node at deviceMapping("clint") of bus

      for (vexii <- vexiis) {
        vexii.bind(clint)
      }

      val aplic = withAPlic generate new Area {
        val param = if(vexiiParam.privParam.withImsic) APlicGenParam.full else APlicGenParam.direct

        val m = new Area {
          val intc = new TilelinkAPlicFiber(APlicDomainParam.root(param))
          intc.node at deviceMapping("aplic_m") of bus

          for (vexii <- vexiis) {
            vexii.bind(intc)
          }
        }

        val s = withSupervisor generate new Area {
          val intc = new TilelinkAPlicFiber(APlicDomainParam.S(param))
          intc.node at deviceMapping("aplic_s") of bus

          m.intc.addChildCtrl(intc)

          intc.mmsiaddrcfg := m.intc.mmsiaddrcfg
          intc.smsiaddrcfg := m.intc.smsiaddrcfg

          for (vexii <- vexiis) {
            vexii.bind(intc)
          }
        }
      }

      val sender = vexiiParam.privParam.withImsic && withAPlic generate new Area {
        val m = new Area {
          val sender = TilelinkAPlicMsiSenderFiber()
          ioBus << sender.node
          sender.createMsiStreamConsumer() << aplic.m.intc.createMsiStreamProducer()
        }

        val s = withSupervisor generate new Area {
          val sender = TilelinkAPlicMsiSenderFiber()
          ioBus << sender.node
          sender.createMsiStreamConsumer() << aplic.s.intc.createMsiStreamProducer()
        }
      }

      val imsic = vexiiParam.privParam.withImsic generate new Area {
        assert(withAPlic, s"Imsic rely on aplic, but --with-aplic is $withAPlic.")

        val m = new Area {
          val msi = TilelinkImsicTriggerFiber()
          msi.node at deviceMapping("imsic_m") of bus

          for (vexii <- vexiis) {
            vexii.bind(msi, 3)
          }
        }

        val s = withSupervisor generate new Area {
          val msi = TilelinkImsicTriggerFiber()
          msi.node at deviceMapping("imsic_s") of bus

          for (vexii <- vexiis) {
            vexii.bind(msi, 1)
            if (withHypervisor && vexiiParam.privParam.withGuestImsic) vexii.bind(msi, -3)
          }
        }
      }

      val plic = !withAPlic generate new Area {
        val intc = new TilelinkPlicFiber()
        intc.node at deviceMapping("plic") of bus

        for (vexii <- vexiis) {
          vexii.bind(intc)
        }
      }

      val intc: InterruptCtrlFiber = if (withAPlic) aplic.m.intc else plic.intc
      val externalInterrupts = new Area {
        val port = in Bits (32 bits)
        val toPlic = for (i <- 0 to 31) yield (i != 0) generate new Area {
          val node = intc.createInterruptSlave(i)
          node.withUps = false
          node.flag := port(i)
        }
      }

      val fromArgs = new PeriphTilelinkFiber(periph, bus, intc)

      val toAxiLite4 = new fabric.AxiLite4Bridge
      toAxiLite4.up << axiLiteForce32.mux(bus, ioBus)
      if(!axiLiteForce32) toAxiLite4.up.forceDataWidth(vexiiParam.xlen)

      val axiLiteRegions = regions.filter(e => e.onPeripheral)
      val virtualRegions = for (region <- axiLiteRegions) yield new VirtualEndpoint(toAxiLite4.down, region.mapping) {
        if (region.isCachable) self.addTag(PMA.MAIN)
        if (region.isExecutable) self.addTag(PMA.EXECUTABLE)
      }
    }

    // Implement a memory coherent AXI bus that the Litex DMA's can use.
    val dma = c.withDma generate new ClockingArea(litexCd){
      val bus = slave(
        Axi4(
          Axi4Config(
            addressWidth = dmaAddressWidth,
            dataWidth = mainDataWidth,
            idWidth = 4
          )
        )
      )

      val bridge = new Axi4ToTilelinkFiber(64, 4)
      bridge.up load bus.pipelined(ar = StreamPipe.HALF, aw = StreamPipe.HALF, w = StreamPipe.FULL, b = StreamPipe.HALF, r = StreamPipe.FULL)

      // Because the DMA may generate illegal addresses, and tilelink doesn't supports that
      // we need to filter all memory transactions via this TransactionFilter before it goes any further
      val filter = new fabric.TransferFilter()
      filter.up << bridge.down

      //As Litex reset will release before our one, we need to ensure that we don't eat a transaction
      Fiber build {
        bridge.read.get
        bridge.write.get
        when(ClockDomain.current.isResetActive) {
          bus.ar.ready := False
          bus.aw.ready := False
          bus.w.ready := False
        }
      }
    }

    val dmaFilter = (c.macSg.nonEmpty) generate new fabric.TransferFilter()

    // Implement a RGMII ethernet peripheral, which use a memory coherent DMA to send/receive packets.
    val macSg = for (spec <- c.macSg) yield new Area {
      setName(spec.name)
      val txCd = ClockDomain.external(spec.name + "_tx_ref", withReset = false)
      val txResetCtrl = txCd(new ResetCtrlFiber())
      txResetCtrl.addAsyncReset(ClockDomain.current.isResetActive, HIGH)

      val rxCd = ClockDomain.external(spec.name + "_rx", withReset = false)
      val rxResetCtrl = rxCd(new ResetCtrlFiber())
      rxResetCtrl.addAsyncReset(ClockDomain.current.isResetActive, HIGH)

      spec.txDmaParam.dataWidth = mainDataWidth
      spec.rxDmaParam.dataWidth = mainDataWidth
      val fiber = new MacSgFiber(
        p = new MacSgParam(
          phyParam = spec.phyParam,
          txDmaParam = spec.txDmaParam,
          txBufferBytes = 1024*16,
          rxDmaParam = spec.rxDmaParam,
          rxBufferBytes = 2048,
          rxUpsizedBytes = 2
        ),
        txCd = txResetCtrl.cd,
        rxCd = rxResetCtrl.cd
      )
      fiber.ctrl at spec.ctrlAddress of ioBus

      peripheral.intc.mapUpInterrupt(spec.txInterruptId, fiber.txInterrupt)
      peripheral.intc.mapUpInterrupt(spec.rxInterruptId, fiber.rxInterrupt)

      dmaFilter.up << fiber.txMem
      dmaFilter.up << fiber.rxMem
      dmaFilter.down.setDownConnection(a = StreamPipe.M2S, d = StreamPipe.M2S)

      hardFork(fiber.logic.phy.setName(spec.name))
    }

    // Implement the main interconnect of the SoC when VexiiRiscv has a data cache (io and cached accesses are on independent busses)
    val splited = vexiiParam.lsuL1Enable generate new Area{
      val mBus = Node()
      mBus.forceDataWidth(mainDataWidth)

      ioBus.setUpConnection(a = StreamPipe.HALF, d = StreamPipe.NONE)
      if(withMem) mem.toAxi4.up << mBus
      peripheral.bus << mBus
      if(!axiLiteForce32) peripheral.toAxiLite4.up << mBus

      val nc = !withCoherency generate new Area {
        for (vexii <- vexiis) {
          mBus << List(vexii.iBus, vexii.lsuL1Bus)
          ioBus << List(vexii.dBus)
        }
        if(c.debugSysBus) mBus << debugSysBus.filter.down
      }

      val wc = withCoherency generate new Area {
        val cBus = fabric.Node()

        for (vexii <- vexiis) {
          cBus << List(vexii.iBus, vexii.lsuL1Bus)
          ioBus << List(vexii.dBus)
        }

        if(c.debugSysBus) cBus << debugSysBus.filter.down

        for (video <- video) cBus << video.ctrl.dma
        if(dmaFilter != null) cBus << dmaFilter.down

        if(withDma) {
          (cBus << dma.filter.down).setDownConnection(a = StreamPipe.FULL)
        }

        val llcLsuPlugins = vexiis.flatMap(_.plugins.collect {
          case p : LsuPlugin if p.withLlcFlush => p
        })
        assert(llcLsuPlugins.isEmpty || withL2, "Hub-only coherent Zicbom is unsupported; enable L2 so CBO can use the coherent CacheFiber FlushBus.")
        val llcFlushAddressWidth = vexiiParam.xlen max vexiiParam.physicalWidth
        val flushParam = llcLsuPlugins.nonEmpty generate FlushParam(llcFlushAddressWidth, log2Up(llcLsuPlugins.size))

        val hub = (withCoherency && !withL2) generate new Area {
          val hub = new HubFiber()
          hub.up << cBus
          hub.up.setUpConnection(a = StreamPipe.FULL, c = StreamPipe.FULL)
          hub.down.forceDataWidth(mainDataWidth)
          mBus << hub.down
        }

        val l2 = (withCoherency && withL2) generate new Area {
          val cache = new CacheFiber(withCtrl = false, flushBusParam = flushParam)
          cache.parameter.cacheWays = l2Ways
          cache.parameter.cacheBytes = l2Bytes
          cache.parameter.selfFlush = selfFlush
          cache.parameter.readProcessAt = 2+(l2Bytes >= 512*1024).toInt
//          cache.parameter.generalSlotCount = 12
//          cache.parameter.downPendingMax = 8

          cache.up << cBus
          cache.up.setUpConnection(a = StreamPipe.FULL, c = StreamPipe.FULL, d = StreamPipe.FULL)
          cache.down.setDownConnection(d = StreamPipe.S2M)
          cache.down.forceDataWidth(mainDataWidth)
          if(llcLsuPlugins.nonEmpty) {
            val arbiter = new FlushArbiter(flushParam, llcLsuPlugins.size)
            cache.flush.cmd << arbiter.io.output.cmd
            arbiter.io.output.rsp << cache.flush.rsp

            Fiber build new Area {
              val llcBuses = llcLsuPlugins.map(_.logic.llcBus)
              for((input, bus) <- (arbiter.io.inputs, llcBuses).zipped) {
                input.cmd << bus.cmd
                bus.rsp << input.rsp
              }
            }
          }
          mBus << cache.down
        }

        assert(!(!withCoherency && withL2))
      }
    }

    // Fix up a few things, like additional pipelining, naming and bridges.
    val patcher = Fiber build new AreaRoot {
      val mBusAxi = withMem generate mem.toAxi4.down.expendId(8)
      val mBus = withMem generate Axi4SpecRenamer(master(
        mBusAxi.pipelined(ar = StreamPipe.FULL, aw = StreamPipe.FULL, w = StreamPipe.FULL, b = StreamPipe.FULL, r = StreamPipe.FULL) //(ar = StreamPipe.FULL, aw = StreamPipe.FULL, w = StreamPipe.FULL, b = StreamPipe.FULL, r = StreamPipe.FULL).pipelined(ar = StreamPipe.FULL, aw = StreamPipe.FULL, w = StreamPipe.FULL, b = StreamPipe.FULL, r = StreamPipe.FULL)
      ))

      val pBus = litexCd on AxiLite4SpecRenamer(master(
        (vexiiParam.lsuL1Enable && !withLowLatencyPeriph).mux(
          peripheral.toAxiLite4.down.pipelined(
            ar = StreamPipe.HALF, aw = StreamPipe.HALF, w = StreamPipe.HALF, b = StreamPipe.HALF, r = StreamPipe.HALF
          ),
          peripheral.toAxiLite4.down.pipelined(),
        )
      ))
      if (c.withDma) Axi4SpecRenamer(dma.bus)

      if(withCoherency && withL2){
        for (bank <- splited.wc.l2.cache.logic.cache.cache.data.banks) {
          bank.ram.preventAsBlackBox() // Some synthesis tools have issues inferring efficient layout when byte mask is used.
        }
      }

      val debugIn = Bits(8 bits)
      val debug = out(Delay(debugIn, 2))
      debugIn := 0

      println("DBUS => ")
      println(MemoryConnection.getMemoryTransfers(vexiis(0).lsuL1Bus).mkString("\n"))
      println("PBUS => ")
      println(MemoryConnection.getMemoryTransfers(vexiis(0).dBus).mkString("\n"))
      println("IBUS => ")
      println(MemoryConnection.getMemoryTransfers(vexiis(0).iBus).mkString("\n"))
    }
  }

  if(c.withDebug) system.vexiis.foreach(debug.bindHart)

  if(c.withDebugProbePc0) {
    debug.dm.p.probeWidth = 32
    val globalPatcher = Fiber build new AreaRoot {
      debug.tap.logic.logic.jtagLogic.rework(debug.tap.logic.logic.jtagLogic.probe.input := system.vexiis(0).logic.core.host[PcPlugin].logic.harts(0).self.pc.pull.asBits.resized)
    }
  }
}


object blackboxPolicy extends MemBlackboxingPolicy{
  override def translationInterest(topology: MemTopology): Boolean = {
    if(topology.writes.exists(e => e.mask != null && e.getSymbolWidth == 8) && topology.mem.initialContent == null) return true
    if (topology.readWriteSync.exists(e => e.mask != null && e.getSymbolWidth == 8) && topology.mem.initialContent == null) return true
    if (topology.readsAsync.size != 0 && topology.mem.initialContent == null) return true
    false
  }

  override def onUnblackboxable(topology: MemTopology, who: Any, message: String): Unit = generateUnblackboxableError(topology, who, message)
}

// Used by Litex to generate the SoC verilog
object SocGen extends App{
  var netlistDirectory = "."
  var netlistName = "VexiiRiscvLitex"
  val socConfig = new SocConfig()
  val analysis = new AnalysisUtils
  var reducedIo = false
  import socConfig._

  vexiiParam.privParam.withRdTime = true

  assert(new scopt.OptionParser[Unit]("VexiiRiscv") {
    help("help").text("prints this usage text")
    socConfig.addOptions(this)
    analysis.addOption(this)
    opt[String]("netlist-directory").action { (v, c) => netlistDirectory = v }
      .text("Set the generated Verilog output directory; default: current directory.")
    opt[String]("netlist-name").action { (v, c) => netlistName = v }
      .text("Set the generated top-level netlist module name; default: VexiiRiscvLitex.")
    opt[Unit]("reduced-io").action { (v, c) => reducedIo = true }
      .text("Reduce the generated top-level input and output ports.")
  }.parse(args, ()).nonEmpty)

  vexiiParam.lsuL1Coherency = cpuCount > 1 || withDma

  val spinalConfig = SpinalConfig(inlineRom = true, targetDirectory = netlistDirectory)
  spinalConfig.addTransformationPhase(new MultiPortWritesSymplifier)
  spinalConfig.addStandardMemBlackboxing(blackboxPolicy)
//  spinalConfig.addTransformationPhase(new EnforceSyncRamPhase)

  val report = spinalConfig.generateVerilog {
    val soc = new Soc(socConfig).setDefinitionName(netlistName)
    if(reducedIo) Fiber patch{
      Rtl.xorOutputs(soc, soc.litexCd)
      Rtl.compactInputs(soc, soc.litexCd)
    }
    soc
  }

  analysis.report(report)
}

/**
 * Utility used by the litex integration of VexiiRiscv to extract a few informations from a list of VexiiRiscv arguments
 * and propagate them to the python environnement by generating some sort of python "header"
 */
object PythonArgsGen extends App{
  val socConfig = new SocConfig()
  val vexiiParam = socConfig.vexiiParam
  import vexiiParam._
  var pythonPath ="miaou.py"
  assert(new scopt.OptionParser[Unit]("Vexii") {
    help("help").text("prints this usage text")
    socConfig.addOptions(this)
    opt[String]("python-file").action { (v, c) => pythonPath = v }
      .text("Set the generated Python argument file path; default: miaou.py.")

  }.parse(args, ()).nonEmpty)

  vexiiParam.lsuL1Coherency = socConfig.cpuCount > 1 || socConfig.withDma

  val isaMap = extension.getIsaNameArray(includeIgnored = true).map(s => s"'$s'").mkString("{", ", ", "}")

  import java.io.PrintWriter

  new PrintWriter(pythonPath) {
    write(
      s"""
         |VexiiRiscv.xlen = $xlen
         |VexiiRiscv.isa_map = ${isaMap}
         |VexiiRiscv.with_lsu_software_prefetch = ${lsuSoftwarePrefetch.toInt}
         |VexiiRiscv.with_lsu_hardware_prefetch = "${lsuHardwarePrefetch}"
         |VexiiRiscv.internal_bus_width = ${memDataWidth}
         |VexiiRiscv.pbus_address_width = ${socConfig.externalAddressWidth}
         |VexiiRiscv.pbus_data_width = ${if(socConfig.axiLiteForce32) 32 else xlen}
         |VexiiRiscv.mbus_address_width = ${socConfig.externalAddressWidth}
         |VexiiRiscv.mbus_id_width = 8
         |VexiiRiscv.dma_address_width = ${socConfig.dmaAddressWidth}
         |VexiiRiscv.dma_data_width = ${memDataWidth}
         |VexiiRiscv.dma_id_width = 4
         |""".stripMargin)
    close()
  }

}


/*
!! Here are quite a few memo/notes/references used durring the developpment !!

report_path -to  VexiiRiscvLitex_44a81283d17b029c539716862d04b1a0/vexiis_3_iBus_bus_a_rValid~FF|CE -nworst 100

make CROSS_COMPILE=riscv-none-embed-      PLATFORM=generic      PLATFORM_RISCV_XLEN=64      PLATFORM_RISCV_ISA=rv64gc      PLATFORM_RISCV_ABI=lp64d      FW_FDT_PATH=../linux.dtb      FW_JUMP_ADDR=0x41000000       FW_JUMP_FDT_ADDR=0x46000000      -j20
scp build/platform/generic/firmware/fw_jump.bin root@nexys.local:/boot/opensbi.bin

# debian 4c
python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv --cpu-variant=debian --with-jtag-tap  --bus-standard axi-lite \
--vexii-args="--lsu-software-prefetch --lsu-hardware-prefetch rpt --performance-counters 9 --regfile-async --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 4 --lsu-l1-writeback-count 4 --lsu-l1-store-buffer-slots=4" \
--cpu-count=4 --with-jtag-tap  --with-video-framebuffer --l2-self-flush=40c00000,40dd4c00,1666666  --with-sdcard --with-ethernet --with-coherent-dma --l2-byte=262144  --sys-clk-freq 100000000 \
--update-repo=no --soc-json build/csr.json --build   --load

# debian 4c perf
python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv --cpu-variant=debian --with-jtag-tap  --bus-standard axi-lite \
--vexii-args="--fetch-l1-hardware-prefetch=nl --fetch-l1-refill-count=2 --fetch-l1-mem-data-width-min=128 --lsu-l1-mem-data-width-min=128 --lsu-software-prefetch --lsu-hardware-prefetch rpt --performance-counters 9 --regfile-async --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 4 --lsu-l1-writeback-count 4 --lsu-l1-store-buffer-slots=4" \
--cpu-count=4 --with-jtag-tap  --with-video-framebuffer --l2-self-flush=40c00000,40dd4c00,1666666  --with-sdcard --with-ethernet --with-coherent-dma --l2-byte=262144  --sys-clk-freq 100000000 \
--update-repo=no --soc-json build/csr.json --build   --load

--vivado-synth-directive=performanceoptimized --vivado-route-directive=aggressiveexplore
 --fetch-l1-mem-data-width-min=128 --lsu-l1-mem-data-width-min=128
 --fetch-l1-hardware-prefetch=nl --fetch-l1-refill-count=2
 --lsu-software-prefetch --lsu-hardware-prefetch rpt


python3 -m litex.tools.litex_json2dts_linux build/csr.json --root-device=mmcblk0p2 > build/linux.dts
dtc -o dtb -o build/linux.dtb build/linux.dts

vex 1 =>
memspeed at 0x40000000 (sequential, 8.0kib)...
  write speed: 1.6mib/s
   read speed: 867.6kib/s


write speed: 647.4kib/s
 read speed: 689.3kib/s

write speed: 811.9kib/s
 read speed: 833.5kib/s

write speed: 1.3mib/s
 read speed: 833.5kib/s

write speed: 1.3mib/s
 read speed: 1.0mib/s


python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --vexii-args="--allow-bypass-from=0 --debug-privileged" --with-jtag-tap --build --load
--with-video-framebuffer --with-spi-sdcard --with-ethernet

litex_sim --cpu-type=vexiiriscv  --with-sdram --sdram-data-width=64 --bus-standard axi-lite --vexii-args="--allow-bypass-from=0 --with-mul --with-div --with-rva --with-btb --with-ras --with-gshare --fetch-l1 --fetch-l1-sets=64 --fetch-l1-ways=4 --lsu-l1 --lsu-l1-sets=64 --lsu-l1-ways=4 --lsu-l1-store-buffer-slots=2 --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --with-supervisor --with-user --performance-counters 0 --debug-privileged --debug-triggers=4 --fetch-l1-mem-data-width-min=64 --lsu-l1-mem-data-width-min=64" --with-jtag-tap --trace-fst --with-jtagremote


litex_sim --cpu-type=vexiiriscv  --with-sdram --sdram-data-width=64 --bus-standard axi-lite --vexii-args="--allow-bypass-from=0 --with-mul --with-div --with-rva --with-btb --with-ras --with-gshare --fetch-l1-sets=64 --fetch-l1-ways=4 --lsu-l1-sets=64 --lsu-l1-ways=4 --lsu-l1-store-buffer-slots=2 --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --with-supervisor --with-user --performance-counters 0" --trace-fst --sdram-init /media/data2/proj/vexii/litex/buildroot/rv32ima/images/boot.json --trace-start 120000000000000 --trace-end 122000000000000 --trace

litex_sim --cpu-type=vexiiriscv  --with-sdram --sdram-data-width=64 --bus-standard axi-lite --vexii-args="--allow-bypass-from=0 --with-mul --with-div --with-rva --with-btb --with-ras --with-gshare --fetch-l1-sets=64 --fetch-l1-ways=4 --lsu-l1-sets=64 --lsu-l1-ways=4 --lsu-l1-store-buffer-slots=2 --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --with-supervisor --with-user --performance-counters 0" --trace-fst --sdram-init /media/data2/proj/vexii/litex/buildroot/rv32ima/images/boot.json --trace-start 120000000000000 --trace-end 122000000000000 --trace

litex_sim --cpu-type=vexiiriscv  --with-sdram --sdram-data-width=64  \
--vexii-args=" \
--allow-bypass-from=0 --debug-privileged --with-mul --with-div --div-ipc --with-rva --with-supervisor --performance-counters 0 \
--regfile-async --xlen=64 --with-rvc --with-rvf --with-rvd \
--fetch-l1 --fetch-l1-ways=4 --fetch-l1-mem-data-width-min=64 \
--lsu-l1 --lsu-l1-ways=4  --lsu-l1-mem-data-width-min=64 --lsu-l1-refill-count 1 --lsu-l1-writeback-count 1 --with-lsu-bypass \
--relaxed-branch"  --cpu-count=2 --with-jtag-tap  --with-jtagremote  --sdram-init boot.json

--sdram-init /media/data2/proj/vexii/litex/buildroot/rv32ima/images/boot.json

--decoders=2 --lanes=2 --with-dispatcher-buffer"

--trace
--trace-start 600000000000
60000000000000
--sdram-init images/sim.json


/media/data2/proj/upstream/openocd_riscv_up/src/openocd -f ft2232h_breakout.cfg -f vexiiriscv_jtag.tcl -c "load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/images/rootfs.cpio 0x40000000" -c exit
(* mark_debug = "true" *)

/media/data2/proj/upstream/openocd_riscv_up/src/openocd \
-f ft2232h_breakout.cfg  \
-f vexiiriscv_jtag.tcl \
-c "load_image /media/data2/proj/vexii/VexiiRiscv/ext/NaxSoftware/baremetal/macSg/build/rv32ima/macSg.bin 0x40000000" \
-c "reg pc 0x40000000" \
-c "resume"

// minimal linux
python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --vexii-args="--allow-bypass-from=0 --debug-privileged --with-mul --with-div --with-rva --with-supervisor --performance-counters 0" --with-jtag-tap  --load
load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/images/image 0x40000000
load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/images/rv32.dtb 0x40ef0000
load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/images/rootfs.cpio 0x41000000
load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/images/opensbi.bin 0x40f00000
load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/opensbi/build/platform/litex/vexriscv/firmware/fw_jump.bin 0x40f00000
resume

//linux++ single issue 1.77
python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --bus-standard axi-lite --vexii-args="--allow-bypass-from=0 --debug-privileged --with-mul --with-div --div-ipc --with-rva --with-supervisor --performance-counters 0 --fetch-l1 --fetch-l1-ways=4 --lsu-l1 --lsu-l1-ways=4 --fetch-l1-mem-data-width-min=64 --lsu-l1-mem-data-width-min=64  --with-btb --with-ras --with-gshare --relaxed-branch --regfile-async --lsu-l1-store-buffer-slots=2 --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --with-lsu-bypass" --with-jtag-tap  --build --load

//linux++ dual issue
python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --bus-standard axi-lite --vexii-args="--allow-bypass-from=0 --debug-privileged --with-mul --with-div --div-ipc --with-rva --with-supervisor --performance-counters 0 --fetch-l1 --fetch-l1-ways=4 --lsu-l1 --lsu-l1-ways=4 --fetch-l1-mem-data-width-min=64 --lsu-l1-mem-data-width-min=64  --with-btb --with-ras --with-gshare --relaxed-branch --regfile-async --lsu-l1-store-buffer-slots=2 --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --with-lsu-bypass --decoders=2 --lanes=2" --with-jtag-tap  --build --load

//linux++ 64 bits fpu
python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --with-jtag-tap  --bus-standard axi-lite --vexii-args=" \
--allow-bypass-from=0 --debug-privileged --with-mul --with-div --div-ipc --with-rva --with-supervisor --performance-counters 0 \
--regfile-async --xlen=64 --with-rvc --with-rvf --with-rvd --fma-reduced-accuracy \
--fetch-l1 --fetch-l1-ways=4 --fetch-l1-mem-data-width-min=64 \
--lsu-l1 --lsu-l1-ways=4  --lsu-l1-mem-data-width-min=64 --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --lsu-l1-store-buffer-slots=2  --with-lsu-bypass \
--with-btb --with-ras --with-gshare --relaxed-branch --relaxed-btb"  --cpu-count=2 --with-jtag-tap  --with-video-framebuffer --with-sdcard --with-ethernet --with-coherent-dma --l2-byte=131072 --update-repo=no  --sys-clk-freq 100000000 --build   --load

python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --with-jtag-tap  --bus-standard axi-lite --vexii-args=" \
--allow-bypass-from=0 --debug-privileged --with-mul --with-div --div-ipc --with-rva --with-supervisor --performance-counters 9 \
--regfile-async --xlen=64 --with-rvc --with-rvf --with-rvd --fma-reduced-accuracy \
--fetch-l1 --fetch-l1-ways=4 --fetch-l1-mem-data-width-min=64 \
--lsu-l1 --lsu-l1-ways=4  --lsu-l1-mem-data-width-min=64 --lsu-l1-store-buffer-ops=32 --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --lsu-l1-store-buffer-slots=2  --with-lsu-bypass \
--with-btb --with-ras --with-gshare --relaxed-branch --relaxed-btb"  --cpu-count=4 --with-jtag-tap  --with-video-framebuffer --with-sdcard --with-ethernet --with-coherent-dma --l2-byte=262144 --update-repo=no  --sys-clk-freq 100000000 --build   --load


debian boot :
- 1c => 164s log
- 4c => 77s log

python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --vexii-args="--debug-privileged" --with-jtag-tap --build --load
export hart_count=2
/media/data2/proj/upstream/openocd_riscv_up/src/openocd -f ft2232h_breakout.cfg -f vexiiriscv_jtag.tcl

python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --vexii-args="--debug-privileged" --with-jtag-instruction --build --load
openocd -f digilent_nexys_video.tcl -f vexiiriscv_jtag_tunneled.tcl


python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv  --vexii-args="--allow-bypass-from=0 --debug-privileged --with-mul --with-div --with-rva --with-supervisor --performance-counters 0 --fetch-l1 --fetch-l1-ways=4 --lsu-l1 --lsu-l1-ways=4  --with-btb --with-ras --with-gshare" --with-jtag-tap  --load



opensbi =>
git clone https://github.com/dolu1990/opensbi.git --branch vexii-debian
cd opensbi
make platform_riscv_xlen=64 platform_riscv_abi=lp64d platform_riscv_isa=rv64gc cross_compile=riscv-none-embed- platform=litex/vexriscv

git clone https://github.com/dolu1990/opensbi.git --branch upstream
cd opensbi
make CROSS_COMPILE=riscv-none-embed- \
     PLATFORM=generic \
     FW_FDT_PATH=../linux.dtb \
     FW_JUMP_ADDR=0x41000000  \
     FW_JUMP_FDT_ADDR=0x46000000 \
     -j20

arm semihosting enable

//linux ++ dual core
make O=build/full  BR2_EXTERNAL=../config litex_vexriscv_full_defconfig
(cd build/full/ && make -j20)

litex_sim --cpu-type=vexiiriscv  --cpu-variant=linux --with-sdram --sdram-data-width=64 --bus-standard axi-lite --cpu-count=1  --with-jtag-tap --sdram-init /media/data2/proj/vexii/litex/buildroot/rv32ima/images_full/boot.json
python3 -m litex_boards.targets.digilent_nexys_video --soc-json build/digilent_nexys_video/csr.json --cpu-type=vexiiriscv  --vexii-args="--allow-bypass-from=0 --debug-privileged --with-mul --with-div --div-ipc --with-rva --with-supervisor --performance-counters 0 --fetch-l1 --fetch-l1-ways=4 --lsu-l1 --lsu-l1-ways=4 --fetch-l1-mem-data-width-min=64 --lsu-l1-mem-data-width-min=64  --with-btb --with-ras --with-gshare --relaxed-branch --regfile-async --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --with-lsu-bypass" --cpu-count=2 --with-jtag-tap  --with-video-framebuffer --with-spi-sdcard --with-ethernet  --build --load
python3 -m litex_boards.targets.digilent_nexys_video --soc-json build/digilent_nexys_video/csr.json --cpu-type=vexiiriscv  --vexii-args="--allow-bypass-from=0 --debug-privileged --with-mul --with-div --div-ipc --with-rva --with-supervisor --performance-counters 0 --fetch-l1 --fetch-l1-ways=4 --lsu-l1 --lsu-l1-ways=4 --fetch-l1-mem-data-width-min=64 --lsu-l1-mem-data-width-min=64  --with-btb --with-ras --with-gshare --relaxed-branch --regfile-async --lsu-l1-refill-count 2 --lsu-l1-writeback-count 2 --with-lsu-bypass" --cpu-count=2 --with-jtag-tap  --with-video-framebuffer --with-sdcard --with-ethernet --with-coherent-dma --l2-bytes=131072 --load
--lsu-l1-store-buffer-slots=2 --lsu-l1-store-buffer-ops=32

export hart_count=2
/media/data2/proj/upstream/openocd_riscv_up/src/openocd -f ft2232h_breakout.cfg -f vexiiriscv_jtag.tcl -f dev.tcl

load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/images_full/image 0x40000000
load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/images_full/linux_2c.dtb 0x40ef0000
load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/images_full/rootfs.cpio 0x41000000
load_image /media/data2/proj/vexii/litex/buildroot/rv32ima/opensbi/build/platform/litex/vexriscv/firmware/fw_jump.bin 0x40f00000
targets riscv.cpu.1; resume
targets riscv.cpu.0; resume

boot 0x40f00000

udhcpc
cat >> /etc/x11/xorg.conf << eof
> section "module"
>   load "fb"
>   load "shadow"
>   load "fbdevhw"
> endsection
> eof

export SDL_VIDEODRIVER=directfb
export SDL_DIRECTFB_X11_CHECK=0

https://github.com/zielmicha/sdl2/blob/master/readme.directfb
https://bbs.archlinux.org/viewtopic.php?id=243100

--dfb:system=fbdev

systemctl disable lightdm.service
weston --backend=drm-backend.so --use-pixman
weston --use-pixman

https://www.brendangregg.com/perf.html
perf stat  md5sum /home/miaou/readonly/mp3/01-long_distance_calling-metulsky_curse_revisited.mp3
perf record md5sum /home/miaou/readonly/mp3/01-long_distance_calling-metulsky_curse_revisited.mp3
perf record -g  -e cpu-clock  md5sum /home/miaou/readonly/mp3/01-long_distance_calling-metulsky_curse_revisited.mp

perf report
perf report --stdio

video capture => qv4l2

openssl speed -provider legacy -provider default aes-128-cbc

pmu hardware doesn't support sampling/overflow-interrupts

branch-instructions or branches                    [hardware event]
branch-misses                                      [hardware event]
bus-cycles                                         [hardware event]
cache-misses                                       [hardware event]
cache-references                                   [hardware event]
cpu-cycles or cycles                               [hardware event]
instructions                                       [hardware event]
ref-cycles                                         [hardware event]
stalled-cycles-backend or idle-cycles-backend      [hardware event]
stalled-cycles-frontend or idle-cycles-frontend    [hardware event]
alignment-faults                                   [software event]
bpf-output                                         [software event]
cgroup-switches                                    [software event]
context-switches or cs                             [software event]
cpu-clock                                          [software event]
cpu-migrations or migrations                       [software event]
dummy                                              [software event]
emulation-faults                                   [software event]
major-faults                                       [software event]
minor-faults                                       [software event]
page-faults or faults                              [software event]
task-clock                                         [software event]
duration_time                                      [tool event]
user_time                                          [tool event]
system_time                                        [tool event]


cpu:
l1-dcache-loads or cpu/l1-dcache-loads/
l1-dcache-load-misses or cpu/l1-dcache-load-misses/
l1-dcache-stores or cpu/l1-dcache-stores/
l1-dcache-store-misses or cpu/l1-dcache-store-misses/
l1-dcache-prefetches or cpu/l1-dcache-prefetches/
l1-dcache-prefetch-misses or cpu/l1-dcache-prefetch-misses/
l1-icache-loads or cpu/l1-icache-loads/
l1-icache-load-misses or cpu/l1-icache-load-misses/
l1-icache-prefetches or cpu/l1-icache-prefetches/
l1-icache-prefetch-misses or cpu/l1-icache-prefetch-misses/
llc-loads or cpu/llc-loads/
llc-load-misses or cpu/llc-load-misses/
llc-stores or cpu/llc-stores/
llc-store-misses or cpu/llc-store-misses/
llc-prefetches or cpu/llc-prefetches/
llc-prefetch-misses or cpu/llc-prefetch-misses/
dtlb-loads or cpu/dtlb-loads/
dtlb-load-misses or cpu/dtlb-load-misses/
dtlb-stores or cpu/dtlb-stores/
dtlb-store-misses or cpu/dtlb-store-misses/
dtlb-prefetches or cpu/dtlb-prefetches/
dtlb-prefetch-misses or cpu/dtlb-prefetch-misses/
itlb-loads or cpu/itlb-loads/
itlb-load-misses or cpu/itlb-load-misses/
branch-loads or cpu/branch-loads/
branch-load-misses or cpu/branch-load-misses/
node-loads or cpu/node-loads/
node-load-misses or cpu/node-load-misses/
node-stores or cpu/node-stores/
node-store-misses or cpu/node-store-misses/
node-prefetches or cpu/node-prefetches/
node-prefetch-misses or cpu/node-prefetch-misses/

bluetooth modem
nmcli connection show
nmcli connection up "abcd"

pulseaudio --dump-resample-methods
nano /etc/pulse/daemon.conf
pacmd list-sink-inputs


bluetooth :
killall bluealsa
bluealsa -p a2dp-source -p a2dp-sink --a2dp-force-audio-cd &
bluetoothctl
connect 88:c9:e8:e6:2a:69
pulseaudio --start
systemctl status bluetooth
speaker-test -t wav -c 6
speaker-test -t wav -c 6 -d btheadset
pacmd list-sinks
aplay -d bluealsa piano2.wav
mpg123 -a bluealsa -b 1024 http://stream.radioparadise.com/mp3-192

https://agl-gsod-2020-demo-mkdocs.readthedocs.io/en/latest/icefish/apis_services/reference/audio/audio/bluez-alsa/

connman-wait-online.service
systemd-networkd-wait-online.service
systemctl restart bluetooth

pulseaudio-module-bluetooth naaaaa

mpg123 -a bluealsa mp3/01-long_distance_calling-metulsky_curse_revisited.mp3
--sbc-quality=low

ffplay  -f v4l2 -framerate 10 -video_size 160x120  /dev/video0


perf stat -p $! --timeout 1000 -e branch-misses,branches,l1-dcache-loads,l1-dcache-load-misses,l1-icache-loads,l1-icache-load-misses,cycles,instructions
perf stat -p $! --timeout 1000 -e r12,r13,r1a,r1b,stalled-cycles-frontend,stalled-cycles-backend,cycles,instructions,branch-misses,branches


perf stat -p $! --timeout 1000 -e r12,r13,r1a,r1b,cycles,instructions,branch-misses,branches
perf stat -p $! --timeout 1000 -e stalled-cycles-frontend,stalled-cycles-backend,cycles,instructions



perf stat -p $! --timeout 1000 -e cycles,instructions,stalled-cycles-frontend,branch-misses,branches,r12,r13
perf stat -p $! --timeout 1000 -e cycles,instructions,stalled-cycles-backend,r1a,r1b


r8000000000000000,r8000000000000001,r8000000000000004

~/c/libsdl2/libsdl2-2.30.2+dfsg/debian/build-tests# make -j1 check "testsuiteflags=-j1 --verbose" verbose=1 v=1 &> testlog.txt

export deb_build_options="nocheck parallel=4"
fakeroot debian/rules binary

python3 -m litex_boards.targets.digilent_nexys_video --cpu-type=vexiiriscv --cpu-variant=debian  --with-jtag-tap --cpu-count=1 --with-jtag-tap  --with-video-framebuffer --with-sdcard --with-ethernet --with-coherent-dma --l2-byte=262144 --update-repo=no --build --load

todo debug :
[ 9576.106084] cpu: 0 pid: 4072 comm: gmain not tainted 6.1.0-rc2+ #11
[ 9576.109440] watchdog: bug: soft lockup - cpu#1 stuck for 22s! [gdbus:4073]
[ 9576.111128] epc : find_vma+0x14/0x44
[ 9576.116689] cpu: 1 pid: 4073 comm: gdbus not tainted 6.1.0-rc2+ #11
[ 9576.119598]  ra : do_page_fault+0xf2/0x31a
[ 9576.124672] epc : handle_mm_fault+0x3c/0xd6
[ 9576.128004] epc : ffffffff8010b100 ra : ffffffff800073d8 sp : ffffffc800ecb880
[ 9576.131406]  ra : handle_mm_fault+0x36/0xd6
[ 9576.137241]  gp : ffffffff810c9240 tp : ffffffd802923480 t0 : ffffffff800072e6
[ 9576.140644] epc : ffffffff8010580a ra : ffffffff80105804 sp : ffffffc800ed3870
[ 9576.146478]  t1 : ffffffff80c00208 t2 : ffffffff80c00288 s0 : ffffffc800ecb8a0
[ 9576.152313]  gp : ffffffff810c9240 tp : ffffffd80435b480 t0 : 0000000000000001
[ 9576.158148]  s1 : ffffffc800ecb920 a0 : ffffffd8008f0f00 a1 : 0000002ac1f46b36
[ 9576.163982]  t1 : 000000000000000e t2 : 0000000000000002 s0 : ffffffc800ed38a0
[ 9576.169818]  a2 : ffffffff810c8a68 a3 : 0000000000040000 a4 : 0000000000000000
[ 9576.175651]  s1 : 0000000000000215 a0 : 0000000000000400 a1 : 0000000000000002
[ 9576.181486]  a5 : 0000002ac1f46b36 a6 : ffffffc800ecba88 a7 : 0000000000000002
[ 9576.187321]  a2 : 0000000000000008 a3 : 0000000000000007 a4 : 0000000000000000
[ 9576.193156]  s2 : ffffffd8008f0f00 s3 : ffffffd802923480 s4 : 0000002ac1f46b36
[ 9576.198990]  a5 : 0000000000001000 a6 : 0000000000001000 a7 : 00000000000000fd
[ 9576.204825]  s5 : ffffffd802923480 s6 : 0000000000000215 s7 : 000000000000000c
[ 9576.210659]  s2 : 0000000000000400 s3 : 0000003f94000b96 s4 : ffffffc800ed3920
[ 9576.216495]  s8 : 000000000000000f s9 : 000000000000000d s10: ffffffd8008f0f60
[ 9576.222329]  s5 : ffffffd8008442a8 s6 : 0000000000000215 s7 : 000000000000000c
[ 9576.228164]  s11: 000000000000000f t3 : 0000000000000001 t4 : 0000000000000340
[ 9576.233998]  s8 : 000000000000000f s9 : 000000000000000d s10: ffffffd8008f0f60
[ 9576.239833]  t5 : 0000000000000000 t6 : 0000000000000000
[ 9576.245667]  s11: 000000000000000f t3 : 0000003f94000000 t4 : ffffffd803d5e10c
[ 9576.249974] status: 0000000200000120 badaddr: 0000000000000000 cause: 8000000000000005
[ 9576.255808]  t5 : 0000000000000000 t6 : 0000003fa3b98fff
[ 9576.262205] [<ffffffff800073d8>] do_page_fault+0xf2/0x31a
[ 9576.266506] status: 0000000200000120 badaddr: 0000000000000000 cause: 8000000000000005
[ 9576.270884] [<ffffffff80002f76>] ret_from_exception+0x0/0xc
[ 9576.277276] [<ffffffff80007402>] do_page_fault+0x11c/0x31a
[ 9576.281789] [<ffffffff80144a98>] do_sys_poll+0x144/0x42c
[ 9576.286235] [<ffffffff80002f76>] ret_from_exception+0x0/0xc
[ 9576.295073] [<ffffffff80144a98>] do_sys_poll+0x144/0x42c

perf stat  --timeout 1000 -e r12,r13,r1a,r1b,stalled-cycles-frontend,stalled-cycles-backend,cycles,instructions,branch-misses,branches -p $!


perf stat  --timeout 1000 -p $! -e stalled-cycles-frontend,stalled-cycles-backend,cycles,instructions,branch-misses,branches
perf stat  --timeout 1000 -p $! -e r12,r13,r1a,r1b,cycles,instructions,stalled-cycles-frontend,stalled-cycles-backend

https://www.elecard.com/videos
https://download.blender.org/peach/bigbuckbunny_movies/
ffmpeg -re -i BigBuckBunny_320x180.mp4  -c:v rawvideo -pix_fmt rgba -f fbdev /dev/fb0
ffplay -vf "scale=640:360" -sws_flags neighbor -an BigBuckBunny_320x180.mp4
nohup mplayer video/BigBuckBunny_320x180.mp4 &
perf stat  --timeout 1000 -p $! -e r12,r13,r1a,r1b,cycles,instructions,branch-misses,branches
export LD_DEBUG=statistics
https://www.ducea.com/2008/03/06/howto-recompile-debian-packages/
apt-get source  mplayer
apt-get build-dep mplayer
cd <package-ver>
debuild -us -uc


systemctl --user stop pulseaudio.service pulseaudio.socket
systemctl --user disable pulseaudio.service pulseaudio.socket
systemctl --user mask pulseaudio.service
/etc/asound.conf

relaxed btb =>
startup finished in 9.108s (kernel) + 1min 17.848s (userspace) = 1min 26.956s
graphical.target reached after 1min 13.470s in userspace.
timed 5026 gametics in 9474 realtics (18.567659 fps)

stressed btb + late store
startup finished in 8.510s (kernel) + 1min 11.652s (userspace) = 1min 20.162s
graphical.target reached after 1min 10.586s in userspace.
timed 5026 gametics in 8885 realtics (19.798536 fps)
12084250      stalled-cycles-frontend          #   14.50% frontend cycles idle
16944058      stalled-cycles-backend           #   20.33% backend cycles idle

stressed btb + late alu + late store
startup finished in 9.098s (kernel) + 1min 9.677s (userspace) = 1min 18.776s
graphical.target reached after 1min 8.574s in userspace.

16 kb i$d$ relaxed btb
startup finished in 8.219s (kernel) + 1min 5.727s (userspace) = 1min 13.946s
graphical.target reached after 1min 4.705s in userspace.
timed 5026 gametics in 8999 realtics (19.547728 fps

16 kb i$d$ relaxed btb 64 bits bus
startup finished in 8.237s (kernel) + 1min 753ms (userspace) = 1min 8.991s
graphical.target reached after 59.891s in userspace.
timed 5026 gametics in 8943 realtics (19.670134 fps)

16 kb i$d$ stressed btb 64 bits bus
startup finished in 8.806s (kernel) + 1min 213ms (userspace) = 1min 9.019s
graphical.target reached after 59.298s in userspace.
timed 5026 gametics in 8742 realtics (20.122398 fps)



slice_x122y49        fdre (prop_fdre_c_q)         0.456    11.240 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/vexiis_1_logic_core_toplevel_execute_ctrl1_up_float_rs2_lane0_reg[52]/q
                     net (fo=7, routed)           0.824    12.064    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuunpack_rs2_f64_exponent[0]
slice_x133y48        lut3 (prop_lut3_i0_o)        0.124    12.188 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_inserter_rs2_exponent[4]_i_3__0/o
                     net (fo=1, routed)           0.615    12.803    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuunpack_rs2_expraw[0]
slice_x134y46        carry4 (prop_carry4_cyinit_o[1])
                                                  0.598    13.401 f  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_inserter_rs2_exponent_reg[4]_i_2__0/o[1]
                     net (fo=7, routed)           1.162    14.563    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/_zz_vexiis_1_logic_core_toplevel_execute_ctrl1_down_fpuunpack_rs2_rs_pre_norm_lane0_exponent[2]
slice_x149y49        lut6 (prop_lut6_i4_o)        0.303    14.866 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat[3]_i_13__0/o
                     net (fo=4, routed)           0.622    15.489    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat[3]_i_13__0_n_0
slice_x149y50        lut5 (prop_lut5_i0_o)        0.124    15.613 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat[3]_i_9__0/o
                     net (fo=1, routed)           0.000    15.613    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat[3]_i_9__0_n_0
slice_x149y50        carry4 (prop_carry4_s[2]_co[3])
                                                  0.398    16.011 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat_reg[3]_i_2__0/co[3]
                     net (fo=1, routed)           0.000    16.011    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat_reg[3]_i_2__0_n_0
slice_x149y51        carry4 (prop_carry4_ci_o[3])
                                                  0.313    16.324 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat_reg[5]_i_4__0/o[3]
                     net (fo=1, routed)           1.281    17.605    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/_zz_fpuaddsharedplugin_logic_pip_node_0_adder_preshift_exp21_1[7]
slice_x148y55        lut6 (prop_lut6_i2_o)        0.306    17.911 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat[5]_i_8/o
                     net (fo=1, routed)           0.295    18.206    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat[5]_i_8_n_0
slice_x149y56        lut6 (prop_lut6_i3_o)        0.124    18.330 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat[5]_i_3__0_comp_1/o
                     net (fo=1, routed)           1.084    19.414    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpusqrtplugin_logic_sqrt/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat_reg[0]
slice_x130y60        lut6 (prop_lut6_i1_o)        0.124    19.538 r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpusqrtplugin_logic_sqrt/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat[5]_i_1/o
                     net (fo=6, routed)           0.756    20.294    vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat
slice_x137y55        fdse                                         r  vexiiriscvlitex_2f3ff2b95842595a3b7d75e26dfd301e/vexiis_1_logic_core/fpuaddsharedplugin_logic_pip_node_1_adder_preshift_expdifabssat_reg[3]/s


reg [32:0] miaou;

always@(posedge sys_clk, negedge crg_locked) begin
  if(!crg_locked) miaou <= 0;
  else miaou <= miaou + 1;
end

assign xilinxasyncresetsynchronizerimpl0 = (~crg_locked) || !miaou[32];
assign rx_rx = regs1;
assign xilinxasyncresetsynchronizerimpl1 = (~zynq_ps7_rst_n);

 */
