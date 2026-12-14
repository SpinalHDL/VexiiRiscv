---
name: vexiiriscv-isa-conformance-review
description: Assess VexiiRiscv RTL, software, Spike/RVLS, Sail or testbench behavior against RISC-V requirements. Use to investigate divergences and identify which component needs a fix.
---

# VexiiRiscv ISA conformance review

## Establish the expected behavior

Start with the tested revision and effective configuration. Trace `ParamSimple`
to the active plugins. Compare their target versions and reachable behavior
with [known limitations](../../../doc/contributing/known-limitations.md). Separate an observed
behavior, a violation of the target version and a documented design tradeoff.
An empty list or an experimental feature settles none of these questions.

1. [Locate the applicable specification](../vexiiriscv-spec-lookup/SKILL.md#find-the-applicable-text).
   Include any extension or protocol that changes the base rule. Track the
   version the design implements, including draft differences.
2. Derive the legal starting state and software sequence. Check privilege,
   enabled extensions, CSR settings, address translation, memory attributes
   and ordering as relevant. Work out checks in order, traps, side effects
   and allowed final states. Include defined behavior for invalid operations.
3. Follow the active plugins to their consumers. Check that the conditions can
   coexist. Inspect the test code, ELF, initialization and testbench verdict
   independently. Compare RTL, Spike/RVLS and Sail against the applicable rule
   wherever used. Agreement by majority cannot establish correctness.
4. Identify the first meaningful difference. Distinguish an RTL fault from a
   reference-model limitation, checker error, bad test, configuration mismatch
   or specification ambiguity. A difference within the allowed set is legal.
   If the specification leaves the behavior unconstrained, record that
   limitation and exclude it from the correctness judgment.

Before proposing a fix, summarize the requirement, expected sequence,
observations and responsible component. Fix only the established cause.
Never weaken checks or change the expected result just to obtain agreement.

## Reproduce a failure

[Run a minimal case](../vexiiriscv-mill-build-and-test/SKILL.md) with TestBench
or TestBenchServer. Compare the first observed divergence with the expected
state transition. Investigate timeouts and tool errors before attributing them
to the processor. When checking a fix, rerun the same case with the same
configuration, dependencies, inputs, seed and checks.

## Compare RTL with Spike using RVLS

Use [SpinalHDL's Spike and RVLS](../../../.gitmodules) pinned by the **tested
VexiiRiscv commit**. From the root, set `revision` to that commit and compare
the recorded submodule IDs with the actual inputs.

```sh
git ls-tree "$revision" -- ext/riscv-isa-sim ext/rvls
git -C ext/riscv-isa-sim rev-parse HEAD
git -C ext/rvls rev-parse HEAD
git -C ext/riscv-isa-sim status --short
git -C ext/rvls status --short
```

RVLS links Spike libraries at build time. Verify the provenance of the loaded
`rvls.so` or replay executable. If uncertain, build both from clean pinned
sources in an isolated checkout, following the Spike and RVLS recipes in
[CI](../../../.github/workflows/tools.sh). Preserve the developer's working
trees. Keep results from other revisions, local patches and standalone
Spike runs separate from the pinned baseline.

Reproduce the divergence with live RVLS lockstep or replay a captured RTL trace.
Start the replay tool in `ext/rvls` so it can load `build/apps/rvls.so`.
For example, from the VexiiRiscv root with the default test workspace, run

```sh
trace="$PWD/simWorkspace/TestBenchDut/test/tracer.log"
(cd ext/rvls && build/apps/rvls -f "$trace")
```

Adjust the trace path for the actual workspace and test name. When moving
a trace, copy the referenced ELF or binary inputs and update the paths in a
copy of the trace relative to the replay directory.
Record the first RVLS mismatch, hart, PC, instruction, privilege level and
differing state. Trace logging by itself does not perform the check.

## Check a Sail counterexample

Check the [RISC-V Sail](https://github.com/riscv/sail-riscv) revision and
configuration, verification tool version, property, assumptions and initial
state. Map RTL observations to Sail states, replay the counterexample with
the original harness and inputs, and locate the first divergent step.
Check that the counterexample is reachable under the stated assumptions.
Running an ELF with the Sail emulator alone cannot establish a formal result.
