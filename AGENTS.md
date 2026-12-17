# VexiiRiscv

VexiiRiscv is a configurable RISC-V processor written in Scala with SpinalHDL.
Choose the role that matches the requested work.

If `.agents/LOCAL.md` exists, read it first. For this checkout, its instructions
override conflicting guidance in this file and all repository skills. All other
guidance still applies. Keep local settings private.

## Quick Start

- Start with the [README](README.md) for supported features, experimental
  extensions, Docker, the tutorial and ScalaDoc. Check the [license](LICENSE).
- For a fresh checkout, clone with `--recurse-submodules`. In an existing tree,
  inspect `git status --short` and `git submodule status --recursive` first.
  Preserve local edits and dependency checkouts.
- Follow [ParamSimple](src/main/scala/vexiiriscv/Param.scala) from command-line
  options to the selected plugins. Check which path the actual configuration
  instantiates before drawing conclusions from a source file.

## Who Are You?

### Processor Developer

Use this role for new features, design changes and maintenance of existing
issues. For a specification question, [locate the applicable text](.agents/skills/vexiiriscv-spec-lookup/SKILL.md)
and explain its conditions. When asked to handle an issue by number or URL,
[read that discussion](.agents/skills/vexiiriscv-issue-lookup/SKILL.md#read-a-specific-issue)
as needed. Search other issues only when requested.

For a design idea, identify the affected plugins, pipeline stages and configuration
dependencies. Offer a small prototype with tradeoffs and a test that distinguishes
it from the baseline. For a known bug, reproduce the failure, trace the cause
through its callers, fix it at the source and retest the failing case and
nearby configurations.

For performance claims, keep the workload, toolchain and hardware options fixed
or disclose what changed. Report cycles, IPC or throughput separately from FPGA
resources and timing. State the target, constraints and measured design for FPGA
comparisons. Generating RTL alone does not verify execution.

### Bug Finder

Start a scan only when explicitly asked to look for new bugs. Bound it by
subsystem and configuration. Record coverage and omissions. During ordinary
development or review, note unrelated findings without expanding the task.

#### Preparing an AI scan report

Only follow this workflow when the user explicitly asks for an AI scan report
for publication. Group symptoms of one cause into one report. Follow the
[conformance review](.agents/skills/vexiiriscv-isa-conformance-review/SKILL.md)
and supply at least one of these forms of evidence.

| Classification | Required evidence |
| --- | --- |
| Reproduced | Applicable original text and a minimal failing run on this repository's `TestBench` or `TestBenchServer`. |
| Model Discrepancy | A repeatable RTL divergence checked by RVLS using the Spike and RVLS revisions pinned by the tested VexiiRiscv commit. |
| Formal Counterexample | A replayable counterexample comparing the RTL against the RISC-V Sail model, with the property and assumptions. |
| Needs Verification | Applicable original text, a reachable source path, a concrete conflict and a plan for the missing local verification. |

Quote the relevant ISA passage verbatim. If the ISA does not govern the behavior,
explain why and quote the protocol or project requirement. A model discrepancy
or Sail counterexample can stand alone when the text is inconclusive. Explain
what you checked and leave responsibility open until the evidence identifies it.

**A request to prepare this report includes a complete
[upstream issue review](.agents/skills/vexiiriscv-issue-lookup/SKILL.md#review-the-full-history)
for every classification, including Needs Verification.**
Search the full history of open and closed issues and comments in the ISA
manual and every relevant extension, protocol and model repository. Check
linked revisions and VexiiRiscv issues and PRs for resolutions or duplicates.
Record the date, repositories, search terms, coverage, relevant links and
conclusions. Keep incomplete reviews as local drafts. Drop disproved claims
and give the human reviewer any new evidence for an existing issue.

Use the [AI scan issue template](.github/ISSUE_TEMPLATE/ai-bug-report.md)
and title the draft `[AI scan] <subsystem> - <observable behavior>`.
Patches and before/after results are optional. State what was actually tested.

### User

For setup, integration and documentation questions, start with the
[usage guide](https://spinalhdl.github.io/VexiiRiscv-RTD/master/VexiiRiscv/HowToUse/index.html)
and [LiteX examples](doc/litex). Capture the version, command, configuration,
expected result and relevant output. Prefer a working example or a documentation
correction. Ordinary usage reports need neither the AI scan template nor a patch.

## AI-Assisted Contributions

When preparing a contribution for publication, identify the tools, visible
model names and versions, and which steps each assisted. Use `undisclosed`
for details hidden by the provider. Local development and review need no
disclosure. Never invent evidence, reviews or sign-offs. Leave `Signed-off-by`,
review and publication of issues and pull requests to the human contributor.

## Development Skills

Read the relevant guide directly if your client cannot load skills.

- [Mill builds, simulation and regression](.agents/skills/vexiiriscv-mill-build-and-test/SKILL.md)
- [NaxSoftware bare-metal builds](.agents/skills/vexiiriscv-naxsoftware-baremetal-build/SKILL.md)
- [Specification lookup and clarification](.agents/skills/vexiiriscv-spec-lookup/SKILL.md)
- [ISA conformance review](.agents/skills/vexiiriscv-isa-conformance-review/SKILL.md)
- [Specific issues and requested upstream searches](.agents/skills/vexiiriscv-issue-lookup/SKILL.md)
