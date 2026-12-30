---
name: vexiiriscv-mill-build-and-test
description: Run isolated Mill builds, RTL generation, TestBench, TestBenchServer and regression for VexiiRiscv. Capture reproducible simulation arguments, traces and RVLS check settings.
---

# VexiiRiscv builds and simulation

Run from the repository root. Check `.mill-version`, [build.mill](../../../build.mill)
and [project/version.conf](../../../project/version.conf). The Mill build uses
the SpinalHDL submodule and RVLS bindings. Check out dependencies recursively
when cloning. Inspect existing submodules before changing them.

`Test[]` uses the first configured Scala version. Derive explicit selectors
such as `Test.2_12_18` from the checkout. Quote selectors containing brackets in
shell commands. For CI parity, follow the sbt matrix and regression settings
in [Scala CI](../../../.github/workflows/scala.yml) and the dependency recipes
in [tools.sh](../../../.github/workflows/tools.sh).

## Build isolation

- Run `mill --no-server` in a private temporary workspace. Reuse outputs only
  within the same task.
- Do not use the developer's Mill, Metals, BSP, Bloop or simulation caches.
  Reuse installed tools, JDKs and downloaded dependencies only in read-only
  mode.
- On completion, failure or cancellation, stop only this task's processes,
  keep requested artifacts and essential diagnostics, and remove its workspace.

## Choose the smallest relevant check

```sh
mill --no-server 'Test[].compile'
mill --no-server 'Test[].runMain' vexiiriscv.Generate --xlen=64 --with-isa=g,c
mill --no-server 'Test[].runMain' vexiiriscv.soc.litex.SocGen --netlist-name=VexiiRiscvLitex
```

Use `Generate` for core elaboration and `SocGen` for LiteX. The latter also
accepts `--netlist-directory`. Use `vexiiriscv.soc.litex.PythonArgsGen` with
`--python-file` for LiteX Python arguments. Check the target's `--help` or
option parser before using an unfamiliar flag.

## Run one test

This smoke test uses the small ELF supplied by the RVLS submodule. Substitute
the [program built for your case](../vexiiriscv-naxsoftware-baremetal-build/SKILL.md)
and match its ISA and execution environment.

```sh
mill --no-server 'Test[].runMain' vexiiriscv.tester.TestBench \
  --xlen=32 --with-isa=m,a --load-elf ext/rvls/example/simple/simple.elf \
  --seed=2 --fail-after=100000 --with-rvls-log
```

For a raw binary use `--load-bin=ADDRESS,FILE`. For ELF tests check the
`pass` and `fail` symbols or supply the program's own `--pass-symbol` and
`--fail-symbol`. Record any start address override, per-hart settings and
pass/fail policies. A timeout alone cannot establish the cause of failure.

## Reuse one compiled configuration

```sh
mill --no-server 'Test[].runMain' vexiiriscv.tester.TestBenchServer \
  --xlen=32 --with-isa=m,a
```

Wait for the listener. From another terminal in the same environment, send
one line per connection to the default loopback endpoint.

```sh
printf '%s\n' '--load-elf ext/rvls/example/simple/simple.elf --seed=2 --fail-after=100000 --with-rvls-log' | nc 127.0.0.1 8189
```

Use `--host=HOST:PORT` or `--socket=PATH` to select another listener. Choose
an unused Unix socket path because the server removes that path on startup.
Requests are split on whitespace and parsed by `TestOptions`. Put hardware
options including `--cpu-count` on the server command. Restart after changing
RTL, compiled settings or hardware options. Record both the launch command
and the exact request line, plus the simulation result from the server.

## Record configuration and checks

- Record the revision, relevant submodules and edits, backend, tool versions,
  input, seed and command. Capture the effective ISA printed after option
  processing. Check `VEXIIRISCV_DEBUG_PARAM` for unexpected overrides.
- Inspect [ParamSimple](../../../src/main/scala/vexiiriscv/Param.scala) for
  `--pmp-size`, fetch/LSU caches, refill counts, bypass, branch prediction,
  prefetch, store buffers and bus widths. Record all non-default settings.
- [TestOptions](../../../src/main/scala/vexiiriscv/tester/TestBench.scala)
  enables live RVLS checking when `ext/rvls/build/apps/rvls.so` is present.
  Record whether checking and the probe actually ran. Explain any
  `--no-rvls-check` or `--no-probe`. `--with-rvls-log` writes `tracer.log`
  independently of live checking. See [Spike and RVLS comparison](../vexiiriscv-isa-conformance-review/SKILL.md#compare-rtl-with-spike-using-rvls)
  for version checks and trace replay.
- Capture the first divergence. Use `--with-wave`, `--with-konata`,
  `--with-spike-log` (requires live RVLS) or `--trace-all` as needed.
  Include key output and portable inputs for replay.

## Verilator threads and caching

Set `SPINAL_VERILATOR_FLAGS='--threads 4'` before starting Mill to request a
four-thread simulation model. This is separate from C++ build parallelism.
Use a distinct `SPINALSIM_WORKSPACE` for each flag set, including a return to
defaults. The pinned backend can reuse cached binaries across changes to
these flags. Restart any running server to pick up the new model.

## Regression

```sh
mill --no-server 'Test[].test.runMain' vexiiriscv.tester.RegressionSingle --xlen=64 --with-isa=g,c
mill --no-server 'Test[].testOnly' vexiiriscv.tester.Regression
mill --no-server 'Test[].test'
```

Use `RegressionSingle` for one configuration, `Regression` for randomized
configurations, and the full test target for the ScalaTest suite. Check
[RegressionSingle](../../../src/test/scala/vexiiriscv/tester/RegressionSingle.scala)
for category switches and required software images. Report skipped categories.
`--without-all-tests` disables all categories and
`VEXIIRISCV_REGRESSION_SIM=0` only checks elaboration.
