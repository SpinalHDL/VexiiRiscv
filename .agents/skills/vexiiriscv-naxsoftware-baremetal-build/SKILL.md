---
name: vexiiriscv-naxsoftware-baremetal-build
description: Build a NaxSoftware bare-metal program or reproducer for VexiiRiscv. Select an app-specific Make target, RISC-V toolchain, XLEN, extensions and ABI, or check an all_arch build matrix.
---

# VexiiRiscv bare-metal programs

Read `.agents/LOCAL.md` at the repository root first if it exists.
Its instructions take precedence over conflicting guidance in this skill.

## Inspect the application

Start under `ext/NaxSoftware/baremetal`. Read the selected app's `makefile` or
`Makefile`, included rules and sources. Check startup code, linker script,
required instructions, test symbols and any app-specific compiler flags.
Most apps use `common/app.mk` or `common/asm.mk`. Verify the actual interface
before assuming that the examples below apply.

For the shared rules, the compiler is `$RISCV_PATH/bin/$RISCV_NAME-gcc`.
Use the requested toolchain or the configured environment. Otherwise inspect
the Makefile defaults and installed cross-compilers. Set `RISCV_PATH` to the installation
prefix and `RISCV_NAME` to the executable prefix without `-gcc` if needed.
Check for the matching `objcopy`, `objdump` and libraries.

## Build one profile

Choose XLEN and extensions from the program and the target hardware. The
compiler name alone cannot tell you which profiles it supports. From the
VexiiRiscv root with the toolchain configured, these are alternative examples
for the shared-rule `play` app.

```sh
make -C ext/NaxSoftware/baremetal/play compile MARCH=rv32ima MABI=ilp32 OBJDIR=build/rv32ima
make -C ext/NaxSoftware/baremetal/play rv64ima
```

Use a fresh `OBJDIR` when changing flags or toolchains to avoid stale objects.
The named architecture targets already use per-profile subdirectories.
Check the build output for the ELF path. For a reproducer, supply the source,
Makefile or exact build command, toolchain version, effective flags, and the
[simulation command](../vexiiriscv-mill-build-and-test/SKILL.md) including
program entry and pass/fail conditions.

## Match ISA and ABI

| Intended profile | RV32 `MARCH` / `MABI` | RV64 `MARCH` / `MABI` |
| --- | --- | --- |
| Integer base | `rv32i` / `ilp32` | `rv64i` / `lp64` |
| M and A | `rv32ima` / `ilp32` | `rv64ima` / `lp64` |
| M, A and C | `rv32imac` / `ilp32` | `rv64imac` / `lp64` |
| Single precision | `rv32imaf` / `ilp32f` | `rv64imaf` / `lp64f` |
| Single precision with C | `rv32imafc` / `ilp32f` | `rv64imafc` / `lp64f` |
| Double precision | `rv32imafd` / `ilp32d` | `rv64imafd` / `lp64d` |
| Double precision with C | `rv32imafdc` / `ilp32d` | `rv64imafdc` / `lp64d` |
| Shared Zb profile | — | `rv64gc_zicsr_zba_zbb_zbc_zbs` / `lp64d` |

- `MARCH` controls instruction selection. Omit C when compressed instructions
  are unavailable. Omit F, D and the G shorthand for a target without an FPU.
- `MABI` controls the calling convention. A soft-float ABI alone still permits
  F/D instructions if the ISA enables them. An F ABI needs F and a D ABI
  needs D (which includes F). Match linked objects and libraries.
- The shared rules append `_zicsr` with GCC 12 or newer. Inspect the effective
  compiler and linker flags. For library mismatches check GCC's
  `-print-multi-lib` and `-print-file-name=libc.a` with the actual ISA and ABI.
  Verify the resulting ELF class, flags and architecture with `readelf -hA`.

## Build multiple profiles only when requested

Check the app's `all_arch` rule and its expansion with `make -n all_arch` in
that directory. The top-level bare-metal makefile builds a fixed subset of
apps. Inspect `common/all_arch.mk` and the app's settings. `RV32=no` or
`RV64=no` excludes that XLEN. `NEED_FPU=yes` removes non-FPU rows but retains
F-only rows.

Verify every expanded profile against the source, runtime and available
libraries before running the matrix. For example, `coherency` needs M/A
operations even though the shared matrix also offers I-only builds.
If the matrix is absent or incompatible, build just the requested compatible
targets with explicit flags or supported architecture names.
