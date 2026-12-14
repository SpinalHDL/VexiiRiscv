---
name: vexiiriscv-issue-lookup
description: Read a GitHub issue when asked to handle it by number or URL, or search upstream issue discussions on explicit request.
---

# VexiiRiscv issue lookup

## Read a specific issue

Resolve a bare issue number against [VexiiRiscv](https://github.com/SpinalHDL/VexiiRiscv/issues)
unless the user identifies another repository. Read only the requested issue,
its comments and directly related PR discussions as needed. Extract the
affected revisions, configuration, reproduction steps and observed behavior.
Return to the requested task without searching other issues.

## Search upstream issues

Search only when requested. Stay within the requested repositories, topic
and time range. Try instruction names, CSR fields, exception types, historical
names and descriptions of the behavior. Read relevant threads in full and
check whether the resolution applies to the target version. A proposal or
closed issue alone does not change the normative text.

Distinguish no matches from incomplete results caused by permissions, rate
limits, stale data or truncation. A local source checkout alone has no
issue history.

### Review the full history

Use these steps only when the task calls for full coverage. First compare
the tested commit, active configuration and target version with
[known limitations](../../../doc/contributing/known-limitations.md), then check VexiiRiscv
[issues](https://github.com/SpinalHDL/VexiiRiscv/issues),
[PRs](https://github.com/SpinalHDL/VexiiRiscv/pulls) and maintainer decisions.
Match the mechanism and conditions.
Distinguish a repeat from new evidence, a regression or a different cause.
An empty list or a shared filename cannot settle the question.

1. Identify the relevant trackers within scope. For a cross-project review,
   include the [ISA manual](https://github.com/riscv/riscv-isa-manual/issues),
   affected extensions, protocols and implementations. For example, IMSIC
   also involves [AIA](https://github.com/riscv/riscv-aia/issues). For Spike
   comparisons check [RVLS](https://github.com/SpinalHDL/rvls),
   [the project fork](https://github.com/SpinalHDL/riscv-isa-sim) and
   [upstream Spike](https://github.com/riscv-software-src/riscv-isa-sim).
   Include [Sail](https://github.com/riscv/sail-riscv) when applicable.
   Account for historical, disabled or redirected trackers.
2. Cover open and closed issues, titles, bodies and comments across all dates.
   Use a complete, current index or enumerate
   [issues](https://docs.github.com/en/rest/issues/issues#list-repository-issues)
   with `state=all` and [comments](https://docs.github.com/en/rest/issues/comments#list-issue-comments-for-a-repository)
   in each repository. Follow [pagination](https://docs.github.com/en/rest/using-the-rest-api/using-pagination-in-the-rest-api)
   to the end for both. Distinguish PRs by the `pull_request` field.
3. Check related PR discussions, errata and revisions. A batch can share
   a current index. Record the date, repositories, terms, method and gaps
   once, then record applicable matches and conclusions for each item.
   Claim no match only for a complete search.
