# VexiiRiscv

VexiiRiscv is a configurable RISC-V processor written in Scala with SpinalHDL.
Choose the role that matches the requested work.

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

#### Preparing a Fuzzer report

Start this workflow only when explicitly asked to prepare a public report
of findings from a deliberate search with AI or automated tools. Follow the
[contribution policy](doc/contributing/ai-policy.md).

1. Check the tested revision, active plugins and target specification against
   [known limitations](doc/contributing/known-limitations.md). Compare existing VexiiRiscv
   issues, PRs and maintainer decisions with the actual conditions. Drop
   disproved claims and duplicates without new evidence.
2. Before drafting, give the user a short local screening table. For each
   item list its group, reason for merging or separating it, prior records,
   new value, evidence level and recommended destination. Keep the table
   local. [Group related findings](doc/contributing/ai-policy.md#grouping-related-findings)
   across plugins and keep multiple cases of one cause together.
3. For every retained finding, including Needs Verification, complete the
   [conformance review](.agents/skills/vexiiriscv-isa-conformance-review/SKILL.md)
   and [full upstream review](.agents/skills/vexiiriscv-issue-lookup/SKILL.md#review-the-full-history).
   Share the index across the batch and record each finding's results.
   Keep incomplete searches local.
4. Draft only the new evidence for an existing thread. For a new group, use
   the [report guide](doc/contributing/ai-scan-report.md) and [Fuzzer report](.github/ISSUE_TEMPLATE/fuzzer-report.yml).
   Record the discovery sources and tools. A warning alone is insufficient.
   Leave the human assessment empty and all confirmations unchecked.
5. Before handing off a report or follow-up for publication, [check the
   current upstream revision](doc/contributing/ai-scan-report.md#check-the-upstream-revision).
   Keep it local if the check fails. [Ask for personal review](#contributions-using-ai-or-automated-tools).
   Whoever posts must repeat the check immediately before posting.

### User

For setup, integration and documentation questions, start with the
[usage guide](https://spinalhdl.github.io/VexiiRiscv-RTD/master/VexiiRiscv/HowToUse/index.html)
and [LiteX examples](doc/litex). Capture the version, command, configuration,
expected result and relevant output. Prefer a working example or a documentation
correction.

For failures during use, routine builds or existing regression tests,
collect the available details for a [bug report](.github/ISSUE_TEMPLATE/bug-report.yml).
Later use of tools for diagnosis, reproduction or translation does not
change the route. A PR is optional.

Use [Feature request](.github/ISSUE_TEMPLATE/feature-request.yml) for new
capabilities, [Discussion](.github/ISSUE_TEMPLATE/discussion.yml) for ideas
and design tradeoffs, and [Questions](.github/ISSUE_TEMPLATE/questions.yml)
for help using VexiiRiscv. Choose [Others](.github/ISSUE_TEMPLATE/other.yml)
only if none of these four categories fits.

## Contributions using AI or automated tools

Before drafting a public bug report, establish how the problem was first
found. If unclear, ask the reporter. Route deliberate searches with AI
or automated tools through the [Fuzzer report workflow](#preparing-a-fuzzer-report),
even after independent reproduction or a rewrite.

Follow the [contribution policy](doc/contributing/ai-policy.md) when preparing
work for publication. Record [tool use](doc/contributing/ai-policy.md#disclosure),
actual tests and gaps. Never fabricate evidence.

Show the user a local draft of any issue, pull request, comment or review.
Flag conclusions and uncertainties. Explicitly ask the user to review the
draft, verify the evidence and complete any personal declarations. Never
write their assessment, check boxes for them or sign on their behalf.
`Signed-off-by` is optional.

You may file one issue unchanged only after the user supplies any required
assessment and checked declarations and explicitly approves submission of
that exact title and body. Ask again after any change. Never file in bulk
or reopen automatically. Leave pull requests, comments, reviews and follow-up
to the contributor.

## Development Skills

Read the relevant guide directly if your client cannot load skills.

- [Mill builds, simulation and regression](.agents/skills/vexiiriscv-mill-build-and-test/SKILL.md)
- [NaxSoftware bare-metal builds](.agents/skills/vexiiriscv-naxsoftware-baremetal-build/SKILL.md)
- [Specification lookup and clarification](.agents/skills/vexiiriscv-spec-lookup/SKILL.md)
- [ISA conformance review](.agents/skills/vexiiriscv-isa-conformance-review/SKILL.md)
- [Specific issues and requested upstream searches](.agents/skills/vexiiriscv-issue-lookup/SKILL.md)
