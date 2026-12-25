# Contribution policy for AI and automated tools

## Scope

Use AI to investigate, write tests, translate, organize evidence or draft changes.
When reporting a bug, choose the form by **how you found the problem**.

- For a failure during normal use, a routine build or an existing regression
  test, use the [Bug report](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=bug-report.yml).
  Later use of tools to reproduce, diagnose or describe it does not change
  the reporting route.
- Use the [Fuzzer report](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=fuzzer-report.yml)
  if you deliberately used AI or an automated tool to look for unknown bugs.
  In this project, `[Fuzzer]` covers LLMs, static analyzers, fuzzers,
  differential testing, formal verification and other automated searches.
  Independent reproduction, new tests or a human rewrite do not change
  how you found the problem.

Use [Feature request](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=feature-request.yml)
for new capabilities, [Discussion](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=discussion.yml)
for ideas and design tradeoffs, and [Questions](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=questions.yml)
for help using VexiiRiscv. Choose [Others](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=other.yml)
only if none of the other forms fits.

Only Fuzzer reports require the full history review, grouping and shared quota.
Ordinary reports are welcome with whatever details you have. You can report
a problem without a patch, a full regression run or FPGA access.

## Human responsibility

Scanning, preparing a public draft and publishing it are separate decisions.
Agents may scan only on explicit request. Start the full report workflow only
when explicitly asked to prepare a report for publication. Agents may check for
duplicates, group findings, reproduce problems and draft reports or patches
locally. Clearly mark any included tool output.

Agents must show you the draft and explicitly ask you to review it.
Verify the evidence, conclusions and gaps. For each Fuzzer finding, check
the applicable versions, prior discussions and added value. Be ready to
explain each conclusion independently and follow up personally.

Write any required assessment and check all declarations yourself. You
can supply the checked text directly. An agent may file **one issue**
unchanged only after you explicitly approve submission of the exact final
title and body, including your completed fields. Any change requires fresh
approval. Publish pull requests, comments and reviews yourself.

Agents must never invent results, sign, fill in your assessment, check
boxes for you, file issues in bulk, reopen them automatically or answer
maintainers for you. Project triage notices speak only for the workflow.

For Fuzzer reports, use one **Human review declaration** section with
exactly the three current items checked. The workflow checks the declaration
whenever anyone opens, edits or reopens a report. A missing, empty, outdated,
incomplete or ambiguous declaration closes the report before quota checks.
Only a **missing section** automatically adds `bad issue`.

The workflow comments only when closing an issue. Adding `fuzzer` alone
does not trigger a check. Other fields, including **Human assessment**,
remain required in the form. If your report is closed for a declaration
problem, correct the original post and ask a maintainer to review any
label and reopen the issue. The workflow never reopens issues or removes labels.

## Disclosure

For published contributions, name each AI tool, its visible model and version,
and the steps it helped with. Use `undisclosed` for details the provider hides.
For Fuzzer reports, also [identify the discovery tools](ai-scan-report.md#shared-details)
and their limitations, even if no AI was involved. Local work needs no disclosure.

## Before opening a Fuzzer report

Check the tested revision, active configuration, target specifications and
[known limitations](known-limitations.md). Check existing issues, PRs and
maintainer decisions for their actual scope. Distinguish confirmed defects,
deferred tradeoffs, unsupported features or versions and experimental support.
Experimental status alone does not rule out a finding.

Stop if a record already covers the behavior and you have nothing new.
Prefer a short update to the original thread for new evidence. Explain what
changed, such as a regression, a newly affected configuration or impact,
an independent cause, a cheaper design or comparable timing and resource
measurements. A shared module name alone does not establish a duplicate.

Tool output alone does not establish a defect. For each remaining finding,
meet one of the [four evidence classes](ai-scan-report.md#findings) and
complete the [upstream review](ai-scan-report.md#shared-details) before
submission. Keep incomplete reviews local. Coordinate with maintainers
before submitting a batch supported only by **Needs Verification**.

Immediately before sharing these findings in a new or existing thread,
[check the upstream revision](ai-scan-report.md#check-the-upstream-revision).
Your local HEAD must include the latest commit on the official default
branch. Show that each finding applies to that unmodified upstream revision.
Keep the draft local until you can confirm both.

## Grouping related findings

- Use one finding for one cause. Show different instructions, exceptions,
  fields, parameters, XLENs or seeds as cases. Leave unknown causes open.
- Put related findings about one mechanism in one issue, even across plugins.
  Number them F1, F2, etc. Each needs its own evidence. Fixes can be separate
  patches by cause.
- Prefer one report for a scan of a subsystem when the findings share a
  configuration, verification steps and review context. Keep unrelated work
  in separate local drafts, even when it shares a file or test setup.

## Submission limits

Each reporter may have **up to three open Fuzzer reports awaiting initial
review** across all discovery sources. The `fuzzer` label or a title starting
with `[Fuzzer]` or `[AI scan]` identifies a report, even in free form. The
workflow ignores leading whitespace and capitalization in these prefixes
and adds `fuzzer` to reports identified by title.

Closing a report frees its slot. Maintainers can also release a slot while
keeping the report open by applying any of these decision labels.

| Label | Maintainer decision |
| --- | --- |
| `bug` | Confirmed defect |
| `duplicate` | Already tracked elsewhere |
| `invalid` | Invalid report |
| `wontfix` | No fix planned |
| `delayed` | Can not fix due to the limitation of this design or SpinalHDL library. |

The decision stands through edits and reopening while any decision label
remains. Removing the last one returns an open report to the count.
Other labels, including `question`, do not release a slot. Decision labels
affect only this quota. The declaration and author restrictions still apply.

The three longest-open pending reports have priority. Reopened pending
reports go to the back of the queue. The workflow closes excess reports
and lists the three with priority. Exceeding the limit never adds `bad issue`.

Keep one pending thread per mechanism across reporters where possible.
Aim for **at most five independent findings** per report. Coordinate larger
reports or splits with a maintainer first. Submit any split reports in turn.

Do not bypass limits by bundling unrelated work, adding it to old threads,
renaming reports or closing and resubmitting. Add related evidence to the
existing thread. For a separate report closed over quota, wait for a slot
and ask a maintainer to reopen the original issue.

## Code, tests, documentation and reviews

Review and understand everything you contribute, including PR descriptions
and review comments. Explain the changes, what you actually verified and
what remains untested. Follow the existing commit practices and
[license](../../LICENSE). You take responsibility for your contribution.
`Signed-off-by` is optional. Only the contributor may add it.

## Repository contribution restrictions

Maintainers can mark abusive or repeatedly noncompliant submissions with
`bad issue`. Labels applied by maintainers and by the workflow count equally.
If **six or more of your issues** in this repository currently carry that
label, pause all contributions. Each issue counts once, open or closed.
Pull requests do not count. This rule applies to all forms and tools.

The workflow explains the restriction and closes new or reopened issues.
It leaves existing threads in place. Maintainers handle pull requests,
comments and reviews manually. Ask for a correction in the original thread
if a label is mistaken. Once at most five issues carry the label, the
restriction lifts for future submissions. Closed issues stay closed.

## Maintainer discretion

Maintainers may request evidence, combine reports or ask for a split.
They may close duplicates, reports without new information, unreviewed
submissions or repeated attempts to bypass these rules. Correct the
original post and request reconsideration. Maintainers handle repeated
abuse manually.

Writing style, tool choice, length, posting frequency and AI use alone are
never grounds for automatic rejection. [Issue triage](../../.github/ISSUE_TRIAGE.md)
checks labels, form completion and queue status. It cannot verify how a
problem was discovered, identity, human judgment or technical correctness.
