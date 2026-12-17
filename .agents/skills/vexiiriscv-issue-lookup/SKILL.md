---
name: vexiiriscv-issue-lookup
description: Read a GitHub issue when asked to handle it by number or URL, or search upstream issue discussions on explicit request.
---

# VexiiRiscv issue lookup

Read `.agents/LOCAL.md` at the repository root first if it exists.
Its instructions take precedence over conflicting guidance in this skill.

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

Use these steps only when the task calls for full coverage.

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
3. Check related PR discussions, errata and revisions. For VexiiRiscv
   duplicates, check both [issues](https://github.com/SpinalHDL/VexiiRiscv/issues)
   and [pull requests](https://github.com/SpinalHDL/VexiiRiscv/pulls).
