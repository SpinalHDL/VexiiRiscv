# Deploying issue triage

Read the [contribution policy](../doc/contributing/ai-policy.md) before deployment.

## Setup

Create two repository labels. No repository variables are required.

- **`ai-scan`** covers all Fuzzer reports, including those without AI.
  The [workflow](workflows/issue-triage.yml) can add it to a recognized
  report. Maintainers can apply it to a misfiled report to request conversion
  in place and count it toward the limit of three. Applying the label alone
  never closes the issue.
- **`bad issue`** records a maintainer decision. The workflow never adds it.
  Check existing uses before enabling triage. Remove mistaken labels to
  correct the count. If the label is missing, the run summary reports that
  repository restrictions are inactive.

Allow GitHub-hosted runners with `contents: read` and `issues: write` for
`GITHUB_TOKEN`. No PAT is needed. Deploy the forms, workflow and script
together on the default branch. The workflow runs after issue creation, so
it cannot suppress the first notification. It loads the script from the
event's default-branch commit and never runs issue content or visits links.

## Repository restrictions

On opening or reopening, the workflow checks the original author's issues
in this repository. At least six distinct issues currently labeled
`bad issue`, open or closed, trigger a notice and closure of the incoming
issue regardless of its template. The workflow rechecks the count before
closing. Below six, the restriction no longer applies. Edits and label
changes do not trigger this closure. Existing issues are never swept.

On creation, a sixth or later issue by the same author within one hour
also prompts manual review in the run summary only. Frequency alone never
triggers a comment, label or closure. Neither count includes pull requests.
The workflow cannot block an account. Handle other contributions manually.

## Fuzzer reports

The workflow checks the form structure together with the `ai-scan` label
or a title starting with `[Fuzzer]` or `[AI scan]`. Both formats share
the same queue. New reports require **Discovery source** and **Tool disclosure**.
Older reports with **AI disclosure** do not need a **Discovery source**.
If both the old prefix and the **AI disclosure** heading are gone, the
workflow checks a labeled report against the current form.

On opening, editing or reopening a recognized report, the workflow
checks the three items in **Human review declaration**. A missing
check triggers a notice and automatic closure, even for an excess report.
The reporter can correct the original post and request another review.
The workflow never reopens issues.

Other missing fields and excess reports prompt a reminder only. The workflow
maintains one notice per issue. It cannot judge evidence or confirm identity,
discovery method or upstream alignment. It skips the old **Human review**
format and flags mixed formats in the summary.

Runs queue by original author with `queue: max` (up to 100 pending).
Each author has three slots. The workflow orders reports by creation or
latest reopening time and lists the first three in reminders to later
reports. Only closure frees a slot for the next report. Each run updates
only its own issue. An edit refreshes its notice without a backlog sweep.

## Verification

For a live trial, use synthetic issues in a separate test repository.
Check that five labeled issues allow a new issue, six cause closure and
removing the sixth label lets a subsequent issue stay open. Apply
`ai-scan` to a regular report and verify the conversion reminder.
Check the Actions summary for missing labels, ambiguous forms or API
errors. After fixing the problem, rerun the failed check on the original
event. Editing a Fuzzer report also refreshes its form checks.
