# Deploying issue triage

Read the [contribution policy](../doc/contributing/ai-policy.md) before deployment.

## Setup

Check the repository labels before deployment. No repository variables are required.

- **`fuzzer`** identifies reports from automated searches.
  The form applies it and the [workflow](workflows/issue-triage.yml) adds
  it to reports identified by title. Maintainers can apply it to a misfiled
  report to request conversion in place.
- **`bad issue`** counts toward the author restriction whether applied by
  maintainers or by the workflow. The workflow adds it only when the entire
  human review section is absent. Check existing uses before deployment.
  Only maintainers decide when to remove it, including after corrections.
- Maintainers use `bug`, `duplicate`, `invalid`, `wontfix` or `delayed` to
  [record an initial decision](../doc/contributing/ai-policy.md#submission-limits).
  Keep `fuzzer` on these reports. The workflow never applies decision labels.

Allow GitHub-hosted runners with `contents: read` and `issues: write` for
`GITHUB_TOKEN`. No PAT is needed. Deploy the forms, workflow and script
together on the default branch. The workflow runs after issue creation, so
it cannot suppress the first notification. It loads the script from the
event's default-branch commit and never runs issue content or visits links.

## Repository restrictions

Opening or reopening triggers a check of the original author's issues in
this repository unless a missing or invalid declaration already requires
closure.
If at least six distinct issues currently carry `bad issue`, open or closed,
the workflow posts a notice, rechecks the count and closes the incoming
issue regardless of its template. Below six, the restriction no longer
applies. Edits and label changes do not trigger this closure. Existing
issues are never swept.

On creation, a sixth or later issue by the same author within one hour
also prompts manual review in the run summary only. Frequency alone never
triggers a comment, label or closure. Neither count includes pull requests.
The workflow cannot block an account. Handle other contributions manually.

## Fuzzer reports

On opening, editing or reopening by anyone, an open issue qualifies if it
has the `fuzzer` label or its title starts with `[Fuzzer]` or `[AI scan]`.
Prefix matching ignores case and leading whitespace. The workflow adds
and verifies `fuzzer` before checking the declaration or author history.
Renaming the issue leaves the label in place. Label changes alone do not
run triage. Each check uses the current repository labels.

Use one level-two or level-three **Human review declaration** heading and
only the three checked items from the [current form](ISSUE_TEMPLATE/fuzzer-report.yml).
The declaration takes priority over author history and quota.

- If the entire section is absent, add and verify `bad issue` before closing.
  Quoted text, code and comments cannot supply a declaration.
- A report with a present but invalid declaration closes without a new
  `bad issue` label. This includes empty or older checklists, malformed
  or duplicate headings, missing, repeated or unchecked items and extra text.
- Unclosed code blocks or comments require manual review. The separate
  author restriction still applies. Other missing fields appear only in
  the run summary.

Runs queue by original author with `queue: max` (up to 100 pending runs).
Only open reports without a decision label count toward the three slots.
This applies to the current issue and all other reports by the same author.
Removing the last decision label restores the report to the count on the
next check. Declaration checks and the six-issue restriction still apply.

The three longest-open pending reports have priority. Use creation or
latest reopening time, with new reports ahead of reopens in the same
second, then issue number. Close later reports without adding `bad issue`.
After a slot opens, a maintainer can reopen the original report.

Before closing an issue, the workflow posts or updates one notice with the
reason and next steps. It then rechecks the issue and labels, including
the three priority reports for a quota closure. If it cannot confirm a
required label or the decision changes, it skips closure and requests
manual review in the run summary. An earlier notice or label may remain.
The workflow never reopens issues, removes labels or announces successful
checks. It cannot verify identity or technical claims.

## Verification

For a live trial, use synthetic issues in a separate test repository.
Check that five labeled issues allow a new issue, six cause closure and
removing the sixth label lets a subsequent issue stay open. Apply
`fuzzer` to a regular report and verify silence. Edit it without a
declaration and verify that `bad issue` appears before closure. Try both
prefixes without a label. An unchecked item or a fourth pending report
should close without adding `bad issue`. Mark one of the first three
`delayed` and reopen the fourth. Both should stay open.

Check the Actions summary for missing labels, unreadable markup or API
errors. After fixing the problem, rerun the failed check on the original
event. Editing a Fuzzer report also refreshes its form checks.
