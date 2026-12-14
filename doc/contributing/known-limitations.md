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
