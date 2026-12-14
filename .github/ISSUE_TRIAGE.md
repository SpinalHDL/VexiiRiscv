# Deploying issue triage

Read the [AI policy](../doc/contributing/ai-policy.md) and run the offline tests from the
repository root before deployment.

```sh
python3 -B -m unittest discover -s .github/scripts
```

## Setup

Create the **`ai-scan`** label. It is the only label the
[workflow](workflows/issue-triage.yml) requires or adds. Other labels have
no effect on the checks or the per-author limit. No repository variable or
manual label changes are needed.

Allow GitHub-hosted runners with `contents: read` and `issues: write` for
`GITHUB_TOKEN`. No PAT is needed. Deploy the forms, workflow and script
together on the default branch. The workflow runs after issue creation, so
it cannot suppress the first notification. It loads the script from the
event's default-branch commit and never runs issue content or visits links.

## Operation

On opening, editing or reopening a recognized scan report, the workflow
checks the three items in **Human review declaration** first. A missing
check triggers a notice and automatic closure, even for an excess report.
The reporter can correct the original post and request another review.
The workflow never reopens issues.

Missing **Human assessment**, other missing fields and excess reports only
prompt a reminder. The workflow maintains one notice per issue. It does not
judge evidence or confirm identity. It skips legacy reports and flags
mixed review formats for manual review in the run summary.

Runs queue by original author with `queue: max` (up to 100 pending).
Each author has three slots. The workflow orders reports by creation or
latest reopening time and lists the first three in reminders to later
reports. Only closure frees a slot for the next report. Each run updates
only its own issue. An edit refreshes its notice without a backlog sweep.

For a live trial, use synthetic issues in a separate test repository.
Check the Actions summary for missing labels, ambiguous forms or API
errors. Resolve the problem and edit the original issue to recheck it.
