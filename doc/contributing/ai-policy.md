# AI contribution policy

## Scope

Use AI to investigate, write tests, translate, organize evidence or draft changes.
When reporting a bug, choose the form by **how you found the problem**.

- If you encountered a failure while using VexiiRiscv, use the
  [bug report](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=bug-report.yml),
  even if you later used AI to diagnose or describe it.
- If you deliberately used AI to look for unknown defects, use the
  [AI scan report](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=ai-bug-report.yml).
  Reproducing the finding yourself, writing a new test or rewriting the
  report does not change how you found it.

Use [Feature request](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=feature-request.yml)
for new capabilities, [Discussion](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=discussion.yml)
for ideas and design tradeoffs, and [Questions](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=questions.yml)
for help using VexiiRiscv. Choose [Others](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=other.yml)
only if none of the other forms fits.

Only scan reports require the full history review, grouping and scan quota.
Ordinary reports are welcome with whatever details you have. You can report
a problem without a patch, a full regression run or FPGA access.

## Human responsibility

Scanning, preparing a public draft and publishing it are separate decisions.
Agents may scan only on explicit request. Start the full report workflow only
when explicitly asked to prepare a report for publication. Agents may check for
duplicates, group findings, reproduce problems and draft reports or patches
locally. Clearly mark any included tool output.

Personally check each finding's evidence, applicable versions, gaps, prior
discussions and added value. Write the human assessment yourself, complete
the declaration, submit the report and follow up in your own words.
Be ready to explain each conclusion independently.

All three items in **Human review declaration** are required. A missing
check closes a recognized scan form on opening, editing or reopening.
Correct the original post and request another review there. The workflow
never reopens issues.
Missing details, including the separate **Human assessment**, prompt a
request for corrections only.

Agents must leave the assessment and confirmations to you. They must never
invent results, sign, post on your behalf, create issues in bulk, reopen them
automatically or answer maintainers for you. Project triage notices speak
only for the workflow.

## Disclosure

For published contributions, name each AI tool, its visible model and version,
and the steps it helped with. Use `undisclosed` for details the provider hides.
Local work needs no disclosure.

## Before opening a scan report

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

For each remaining finding, complete the [evidence and upstream review](ai-scan-report.md)
before submission. Keep incomplete reviews local. Coordinate with maintainers
before submitting a batch supported only by **Needs Verification**.

Immediately before posting a scan report or adding scan findings to an
existing thread, [check the upstream revision](ai-scan-report.md#check-the-upstream-revision).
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

Each reporter may have **up to three open scan reports**. A report that
maintainers classify with `ai-scan` counts even while you are converting
it to the scan form. Update the original post. Only closure frees
a slot, even for confirmed defects, known limitations or deferred work.
There are no exemptions. The three reports open longest have priority.
Reopened reports go to the back of the queue. Excess reports get a reminder
and stay open if the declaration is complete.

Keep one pending thread per mechanism across reporters where possible.
Aim for **at most five independent findings** per report. Coordinate larger
reports or splits with a maintainer first. Submit any split reports in turn.

Do not bypass limits by bundling unrelated work, adding it to old threads,
renaming reports or closing and resubmitting. If asked to coordinate, update
the existing thread or wait for a slot, then edit the original report or ask
for another review.

## Code, tests, documentation and reviews

Review and understand everything you contribute, including PR descriptions
and review comments. Explain the changes, what you actually verified and
what remains untested. Follow the existing commit practices and
[license](../../LICENSE). You take responsibility for your contribution. Add any
`Signed-off-by` line yourself.

## Repository contribution restrictions

Maintainers can mark abusive or repeatedly noncompliant submissions with
`bad issue`. If **six or more of your issues** in this repository currently
carry that label, pause all contributions. Each issue counts once, open
or closed. Pull requests do not count. This rule applies regardless of the
form used or whether AI was involved.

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

Writing style, model brand, length, posting frequency and AI use alone are
never grounds for automatic rejection. [Issue triage](../../.github/ISSUE_TRIAGE.md)
checks labels, form completion and queue status. It cannot verify how a
problem was discovered, identity, human judgment or technical correctness.
