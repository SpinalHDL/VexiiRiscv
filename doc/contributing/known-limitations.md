# Known Limitations

## Debug

Hart-side debug and trigger support is based on RISC-V Debug Specification
0.13. Active development is currently on hold. The
[SpinalHDL Debug Module](../../src/main/scala/vexiiriscv/misc/EmbeddedJtagPlugin.scala)
already targets version 1.0.

Known specification deviations are temporarily tolerated. Only observed
crashes are currently accepted as standalone Debug reports or fixes.
All other contributions should prioritize a complete migration to Debug
Specification 1.0, including the necessary interface changes.

See the NaxSoftware [debugger test](../../ext/NaxSoftware/baremetal/debugger/tcl/test.tcl)
and [trigger example](../../ext/NaxSoftware/baremetal/trigger/src/crt.S)
for usage examples.

## Hypervisor Extension (H)

Hypervisor extension support is experimental.

The [RV64 Sv39 configuration](../../src/main/scala/vexiiriscv/memory/MmuCtrlPlugin.scala)
intentionally limits guest physical addresses (GPAs) to 39 bits to meet
current practical requirements. Proposals for wider GPA support should
describe a concrete use case.

## Advanced Interrupt Architecture (AIA)

Support for the RISC-V Advanced Interrupt Architecture (AIA) is
[experimental](../../README.md#various-features-status).

VexiiRiscv will continue to provide `mtopi`, `stopi` (with S), and
`vstopi` (with H) even when AIA is disabled. These
[CSRs](../../src/main/scala/vexiiriscv/misc/PrivilegedPlugin.scala) require
minimal additional hardware and allow software to reuse the same
interrupt handling code across configurations. Their presence alone
does not imply AIA support.

## Cache-Block Management (Zicbom)

Zicbom 1.0 allows a flush in place of `cbo.clean` or `cbo.inval`.
With the L1 data cache enabled, [VexiiRiscv](../../src/main/scala/vexiiriscv/Param.scala)
selects the LLC `FlushBus` when L1 coherency or `--with-rvZcbm-llc` is
enabled. The [LSU](../../src/main/scala/vexiiriscv/execute/lsu/LsuPlugin.scala)
then sends all three instructions, including `cbo.flush`, as block flush
requests. A [non-coherent L1](../../src/main/scala/vexiiriscv/execute/lsu/LsuL1Plugin.scala)
normally handles these operations locally.

TestBench and [TestBenchServer](../../src/main/scala/vexiiriscv/tester/TestbenchServer.scala)
automatically enable coherency for the L1 data cache when `--cpu-count`
exceeds one. Their shared
[`FlushBus` model](../../src/main/scala/vexiiriscv/tester/TestBench.scala)
acknowledges requests without acting on the addressed cache block.
Tests using this path cannot verify writeback, invalidation or data
visibility across cores.

The coherent [LiteX integration](../../src/main/scala/vexiiriscv/soc/litex/Soc.scala)
requires an L2 cache to service Zicbom requests. Reports demonstrating
incorrect behavior with a coherent cache implementation are welcome.
