# Preparing a Fuzzer report

Use the [Fuzzer report](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=fuzzer-report.yml)
for deliberate searches with AI or automated tools. Follow the
[contribution policy](ai-policy.md) before drafting. Title the report
`[Fuzzer] <subsystem or mechanism> - <observed behavior>`. The reporter
completes **Human assessment** and **Human review declaration** personally.
In machine drafts, leave the assessment blank and all three boxes unchecked.
An agent may file the completed issue unchanged with the reporter's
[explicit approval](ai-policy.md#human-responsibility). If the final
upstream check changes the report, obtain approval again.

## First screen

Summarize the impact and uncertainty in a few sentences. Put one row per
finding in **Finding overview**. For example, this hypothetical report
shares one mechanism but gives each finding its own evidence.

| ID | Mechanism | Conditions | Observation | Evidence | Prior work |
| --- | --- | --- | --- | --- | --- |
| F1 | Queue drain | Stall, two seeds | Last entry repeats | Reproduced | Regression since a fix |
| F2 | Queue flush | Flush during drain | A stale entry may survive | Needs Verification | New case |

## Shared details

- **Discovery source**. Select every method that helped uncover the findings.
  Select **Fuzzer** only if fuzzing contributed. If the sources differ by
  finding, identify them by finding ID.
- **Tool disclosure**. Name each tool and version, including any **Other**
  selection. Describe the method, configuration, coverage and limitations.
  For AI assistance, include the visible model, version and steps it helped
  with. Mark hidden details `undisclosed`.
- **Environment and commands**. Include the [upstream check](#check-the-upstream-revision)
  once for the report. Give the tested commit and edits, submodule
  revisions and edits, tools and versions, environment overrides, XLEN,
  effective ISA, privileges, hart count and relevant hardware settings.
  Include the build and base run commands once. Record the simulator,
  seed, probe, RVLS and other checks actually enabled. Explain disabled checks.
  For TestBenchServer include both startup arguments and the request line.
  See the [simulation guide](../../.agents/skills/vexiiriscv-mill-build-and-test/SKILL.md).
- **Upstream review**. All four evidence classes require the
  [full history review](../../.agents/skills/vexiiriscv-issue-lookup/SKILL.md#review-the-full-history).
  Cover open and closed issues and comments across all dates in the ISA
  manual and each relevant extension, protocol and model repository. Check
  related PRs, errata, linked revisions and VexiiRiscv issues and PRs.
  Record date, repositories, terms, method and coverage once. For each ID,
  link relevant records and explain their effect on this version. Report
  no matches only after a complete search. Keep gaps in a local draft.

## Check the upstream revision

For all four evidence classes, check the official default branch just before
handing off a public draft and again immediately before posting. This
read-only remote lookup applies only when preparing or posting Fuzzer reports.

```sh
git ls-remote --symref https://github.com/SpinalHDL/VexiiRiscv.git HEAD
git rev-parse HEAD
git status --short
git submodule status --recursive
```

Use only output rows whose final field is exactly `HEAD`. Read the default
branch from the `ref:` row and set `upstream_sha` to the full SHA from the
other row. A cached tracking ref alone cannot establish the current tip.

```sh
GIT_NO_LAZY_FETCH=1 git merge-base --is-ancestor "$upstream_sha" HEAD
```

Only exit status 0 confirms that your branch includes that commit.

Record the UTC check time, upstream branch, upstream SHA and local HEAD
in **Environment and commands**. If ahead, list local commits with
`git log --oneline "$upstream_sha"..HEAD` and disclose relevant changes,
including working tree and submodule differences. Separate any local test
harness or candidate fix from the upstream behavior.

If the tip moved, recheck each finding on that revision and repeat affected
tests. For **Needs Verification**, recheck the rule and reachable path and
state which experiment remains outstanding. Keep the draft local if the
lookup fails, the commit is missing, the branch is behind or diverged, or
upstream applicability is unclear. Do not automatically fetch, switch
branches or update submodules.

## Findings

Classify each finding by its evidence, regardless of how you found it.
A tool warning alone does not qualify, even for **Needs Verification**.

Use a fourth-level heading such as `#### F1 — Queue drain (Reproduced)`
for each entry in **Findings**. Repeat the following details for each ID.

1. **Rule and applicability.** Cite the specification, version, status,
   section number, title and link. Quote the exact applicable text with
   conditions and exceptions. If the ISA does not govern this behavior,
   explain why and quote the relevant protocol or project requirement.
2. **Path and prediction.** Link source at the tested revision. Show how
   the configuration, initial state and triggering sequence reach the path.
   Compare expected transitions with observations or a clearly marked
   prediction. Identify the first divergence and explain alternatives.
3. **Cases.** Give each minimal input, configuration and command changes,
   pass/fail criterion, result and evidence link. Make every case runnable
   from the shared commands plus these changes. For instance, name each
   ELF and seed explicitly when reusing a simulator.
4. **Evidence and gaps.** Supply the details for the selected class below.
   State what remains uncertain. A successful reproduction for F1 does
   not establish F2.

### Reproduced

Include the governing text and a minimal failing run on this repository's
TestBench or TestBenchServer. Supply source, input, actual commands, active
checks and the key failure output.

### Model Discrepancy

Use the [Spike and RVLS revisions pinned by the tested commit](../../.agents/skills/vexiiriscv-isa-conformance-review/SKILL.md#compare-rtl-with-spike-using-rvls).
Record both pins and the actual sources of the binaries and loaded libraries.
Provide a lockstep reproducer or portable trace, inputs and RVLS replay
command. Identify the first mismatch by hart, PC, instruction, privilege
and differing state. Standalone Spike results are supplementary.

### Formal Counterexample

Give the RISC-V Sail revision and configuration, verification tool and
version, property, assumptions, initial state, RTL-to-Sail mapping and
reachability argument. Include the harness, counterexample, replay command
and first divergent step. A Sail emulator run alone is insufficient.

A model discrepancy or formal counterexample can stand on its own when
the text is inconclusive. List the sources checked and the unresolved rule.
Leave responsibility open until the evidence identifies it.

### Needs Verification

Show the exact rule, reachable path and predicted conflict. Describe the
verification attempted, the specific obstacle and the experiment that would
settle the question, including the configuration and decisive observation.

## Attachments and fixes

Keep key observations inline. Put long logs and sources in folded sections
or accessible attachments. Label tool output and remove secrets and private
paths. Patches and before/after results are optional. If supplied, separate
fixes by cause, disclose untested changes and record comparable reruns and
any regressions tested.
