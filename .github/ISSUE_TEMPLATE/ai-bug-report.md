---
name: AI scan report
about: Report one finding from AI-assisted scanning of VexiiRiscv
title: "[AI scan] "
---

<!-- Add the subsystem and observable behavior to the title.
For ordinary usage questions, open a blank issue.
Keep the common sections and at least one evidence section. Delete unused sections.
Complete the upstream review before submission. Leave the final checkboxes to a human. -->

## Summary

<!-- What happens, under which conditions, and who is affected?
State what is established and what remains uncertain. -->

## AI disclosure

- AI-assisted discovery: Yes
- Scan method, scope and omissions:

<!-- Repeat for each tool. Use "undisclosed" for model details hidden by the provider. -->
- Tool:
- Model and version:
- Steps assisted by this tool:

## Evidence classification

- [ ] Reproduced with TestBench or TestBenchServer
- [ ] Model Discrepancy verified with the project's pinned Spike and RVLS
- [ ] Formal Counterexample against RISC-V Sail
- [ ] Needs Verification based on a specific requirement and reachable code

## Environment

- VexiiRiscv commit and local changes:
- Relevant submodule commits and local changes:
- XLEN, effective ISA, privilege modes, hart count and other relevant options:
- Tools, versions and relevant environment settings:

## Specification analysis

- Specification, version, status, section number and title:
- Link to the cited version:

<!-- Quote the exact applicable passage with its conditions and exceptions.
For non-ISA behavior, explain why and quote the governing protocol or project rule.
For a model discrepancy or Sail counterexample with no decisive text, replace
the quote with the sources checked and why they leave the question open. -->

> Original text

**Expected behavior and applicability**

## Upstream issue review

<!-- Mandatory for every classification. Cover all relevant repositories and both
open and closed issues, including discussion and linked revisions. If coverage is
incomplete, keep this as a draft. Check VexiiRiscv for duplicates too. -->

- Review date and repositories:
- Search terms, method and coverage:
- Relevant issues, comments, PRs and errata, or explicit no-match result:
- Effect on the interpretation for this version:

## Implementation analysis

- Source links at the tested revision and reachable path:
- Preconditions, triggering sequence and expected state transitions:
- Observed behavior or predicted conflict, with the first divergence:
- Alternatives checked and responsibility, if known:

## Evidence

<!-- Include runnable commands, minimal sources or replay inputs, and key output
inline or as accessible attachments. Remove private paths and secrets. -->

### TestBench reproduction

- Minimal source, build command and input:
- Simulator backend, seed, RVLS status and reasons for disabled checks:
- Full TestBench command, or TestBenchServer startup command and request line:
- Pass/fail criterion, actual result and relevant log excerpt:

### Spike / RTL discrepancy

- Spike and RVLS commits pinned by VexiiRiscv, actual builds and provenance:
- Lockstep reproducer or portable trace and RVLS replay command:
- First RVLS mismatch, including hart, PC, instruction, privilege and differing state:

### Sail formal counterexample

- RISC-V Sail revision, configuration, verification tool and version:
- Property, assumptions, initial state and mapping between RTL and Sail:
- Counterexample, replay command and first divergence:

### Needs verification

- Why the cited rule and reachable path predict a conflict:
- What prevented local reproduction and what has been tried:
- Proposed test, configuration and observable result that would settle it:

## Proposed fix and verification (optional)

<!-- Attach a patch if available. Include comparable before/after results and
regressions if run. Explicitly mark any untested fix. -->

## Human review

- [ ] I reviewed the AI disclosure, evidence and limitations.
- [ ] I checked the upstream review and existing VexiiRiscv issues for duplicates.
