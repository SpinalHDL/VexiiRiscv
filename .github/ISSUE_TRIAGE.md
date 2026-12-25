# Deploying issue triage

Read the [contribution policy](../doc/contributing/ai-policy.md) before deployment.

## Setup

Create both labels before deployment. No repository variables are required.

- **`fuzzer`** identifies reports that count toward the limit of three.
  The form applies it and the [workflow](workflows/issue-triage.yml) adds
  it to reports identified by title. Maintainers can apply it to a misfiled
  report to request conversion in place.
- **`bad issue`** counts toward the author restriction whether applied by
  maintainers or by the workflow. The workflow adds it only when the entire
  human review section is absent. Check existing uses before deployment.
  Only maintainers decide when to remove it, including after corrections.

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
Renaming the issue leaves the label in place. Adding a label alone does
not run triage. A manually classified issue counts toward the quota.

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

Runs queue by original author with `queue: max` (up to 100 pending).
The three longest-open reports have priority. Use creation or latest
reopening time, with new reports ahead of reopens in the same second,
then issue number. Close later reports without adding `bad issue`.
Only closure frees a slot. After a slot opens, a maintainer can reopen
the original report.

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
prefixes without a label. An unchecked item or a fourth complete report
should close without adding `bad issue`.

Check the Actions summary for missing labels, unreadable markup or API
errors. After fixing the problem, rerun the failed check on the original
event. Editing a Fuzzer report also refreshes its form checks.
