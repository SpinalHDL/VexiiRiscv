"""Apply repository issue restrictions and check Fuzzer reports."""

import json
import os
import re
import subprocess
from dataclasses import dataclass
from datetime import datetime, timedelta
from pathlib import Path
from urllib.parse import urlencode

SCAN = "fuzzer"
OLD_PREFIX = "[ai scan]"
DECISION_LABELS = {"bug", "duplicate", "invalid", "wontfix", "delayed"}
OPEN_LIMIT = 3
BAD_ISSUE = "bad issue"
RESTRICT_AT = 6
REVIEW_RATE_AT = 6
MARKER = "<!-- vexiiriscv-issue-triage -->"

# GitHub renders field labels as level-three headings. Form IDs are absent.
DECLARATION = "Human review declaration"
OVERVIEW_FIELDS = (
    "Human assessment",
    "Summary",
    "Finding overview",
)
DETAIL_FIELDS = (
    "Environment and commands",
    "Upstream review",
    "Findings",
    DECLARATION,
)
FIELDS = OVERVIEW_FIELDS + ("Discovery source", "Tool disclosure") + DETAIL_FIELDS
AI_SCAN_FIELDS = OVERVIEW_FIELDS + ("AI disclosure",) + DETAIL_FIELDS
CHECKS = (
    "I reviewed each finding's evidence and limitations.",
    "I checked for duplicates, known limitations and tradeoffs, then grouped related findings.",
    "I reviewed this report, approve its submission and will follow up personally.",
)


class ManualReview(Exception):
    """The available data does not support an automatic decision."""


def visible_lines(body):
    """Hide examples and comments. Mark code so a commands-only field is valid."""
    fence = end = None
    for raw in body.splitlines():
        line = raw.strip()
        if fence:
            if line.startswith(fence) and not line.strip(fence[0]):
                fence = None
            elif line:
                yield None
            continue
        if end:
            _, found, raw = raw.partition(end)
            if not found:
                continue
            end = None
        if raw.expandtabs(4).startswith("    ") and raw.strip():
            yield None
            continue
        if raw.lstrip().startswith(">"):
            continue
        line = raw.strip()
        opening = re.match(r"^(`{3,}|~{3,})", line)
        if opening:
            fence = opening[1]
            continue
        block = re.match(r"^<(pre|code|blockquote)\b", line, re.I)
        if block:
            tag = f"</{block[1]}>"
            if tag not in line:
                end = tag
            continue
        while "<!--" in line:
            before, _, rest = line.partition("<!--")
            _, closed, after = rest.partition("-->")
            line = before + after
            if not closed:
                end = "-->"
        if line.strip():
            yield " ".join(line.split())
    if fence or end:
        raise ManualReview("Unclosed code block or comment.")


@dataclass(frozen=True)
class Form:
    missing: tuple = ()
    invalid_review: str = ""


def labels(issue):
    return {label["name"] for label in issue["labels"]}


def is_report(issue):
    """A maintainer decision does not change the report's origin."""
    return ("pull_request" not in issue and issue["state"] == "open"
            and (SCAN in labels(issue)
                 or issue["title"].lstrip().casefold().startswith(("[fuzzer]", OLD_PREFIX))))


def counts_toward_quota(issue):
    return is_report(issue) and DECISION_LABELS.isdisjoint(labels(issue))


def scan_form(issue):
    """Check the body of an issue already classified as a Fuzzer report."""
    sections = {}
    current = None
    # Detect unclosed blocks before deciding whether a declaration is invalid.
    for line in list(visible_lines(issue["body"] or "")):
        if line is None:
            if current == "Environment and commands":
                sections[current].append("code")
            continue
        if (line.strip("# *_:`").casefold() in (DECLARATION.casefold(), "human review")
                or re.match(r"^#+\s*[*_`]*\s*human review\b", line, re.I)):
            if line not in (f"## {DECLARATION}", f"### {DECLARATION}"):
                return Form(invalid_review="has an outdated or malformed heading")
            if DECLARATION in sections:
                return Form(invalid_review="has more than one heading")
        heading = re.fullmatch(r"(#{1,3})(?: (.+))?", line)
        if heading:
            current = heading[2] if heading[1] != "#" else None
            if current in FIELDS or current == "AI disclosure":
                sections.setdefault(current, [])
        elif current in sections and line.lower() != "_no response_":
            sections[current].append(line)

    keys = sections.keys()
    if DECLARATION not in keys:
        return Form(missing=(DECLARATION,))
    checked = {}
    review = sections[DECLARATION]
    for line in review:
        item = re.fullmatch(r"[-*+] \[([xX ])\] (.+)", line)
        if item and item[2] in CHECKS:
            if item[2] in checked:
                return Form(invalid_review=f"repeats item {CHECKS.index(item[2]) + 1}")
            checked[item[2]] = item[1] != " "
    unchecked = tuple(i for i, text in enumerate(CHECKS, 1) if not checked.get(text))
    if unchecked:
        noun = "item" if len(unchecked) == 1 else "items"
        items = ", ".join(map(str, unchecked))
        return Form(invalid_review=f"is incomplete ({noun} {items})")
    if len(checked) != len(review):
        return Form(invalid_review="contains extra text or checklist items")

    # Prefer the rendered fields over a title the reporter can change.
    new_fields = {"Discovery source", "Tool disclosure"} & keys
    old_title = issue["title"].lstrip().casefold().startswith(OLD_PREFIX)
    old_form = not new_fields and ("AI disclosure" in keys or old_title)
    fields = AI_SCAN_FIELDS if old_form else FIELDS

    # Pasting the form's table header or example block leaves the field empty.
    overview = sections.get("Finding overview", [])
    if overview and overview[0].startswith("| ID | Mechanism |") and not any(
            row.strip("|- ") for row in overview[1:]):
        del sections["Finding overview"]
    if "#### F1 — Mechanism (evidence class)" in sections.get("Findings", []):
        del sections["Findings"]
    missing = [key for key in fields[:-1] if not sections.get(key)]
    return Form(missing=tuple(missing))


def opening_key(issue, events):
    """A reopened report rejoins the queue at its latest reopening."""
    changes = (e for e in events if e["event"] in {"closed", "reopened"})
    last = max(changes, key=lambda e: (e["created_at"], e["id"]), default=None)
    if last is None:
        return issue["created_at"], False, issue["number"]
    if last["event"] != "reopened" or last["created_at"] < issue["created_at"]:
        raise ManualReview("Open issue and event history disagree.")
    # Within the same second, a reopen must not displace a new report.
    return last["created_at"], True, issue["number"]


class GitHub:
    """Use the hosted runner's authenticated CLI. Never log payloads or stderr."""

    def __init__(self, repository):
        self.root = f"repos/{repository}/"

    def request(self, path, method="GET", data=None, *, pages=False):
        args = ["gh", "api", self.root + path, "--method", method]
        if pages:
            args += ["--paginate", "--slurp"]
        if data is not None:
            args += ["--input", "-"]
        result = subprocess.run(args, input=json.dumps(data) if data else None,
                                capture_output=True, text=True, timeout=60)
        if result.returncode:
            route = path.split("?")[0]
            raise ManualReview(f"GitHub {method} {route} failed. Check permissions, labels and API limits.")
        if method == "GET":
            return json.loads(result.stdout)

    def list(self, path, **params):
        query = urlencode({**params, "per_page": 100})
        pages = self.request(f"{path}?{query}", pages=True)
        if not pages or not all(isinstance(page, list) for page in pages):
            raise ManualReview("Incomplete API pagination.")
        return [item for page in pages for item in page]


def snapshot(issue, expected_labels=None):
    return (issue["number"], issue["user"]["id"], issue["state"],
            issue["title"], issue["body"],
            labels(issue) if expected_labels is None else expected_labels)


def author_issues(api, issue):
    """Read one author's open and closed issues, including the current one."""
    rows = api.list("issues", state="all", creator=issue["user"]["login"],
                    sort="created", direction="asc")
    seen = {}
    for row in rows:
        if "pull_request" in row or row["user"]["id"] != issue["user"]["id"]:
            continue
        if row["number"] in seen:
            raise ManualReview("Duplicate issue during pagination.")
        seen[row["number"]] = row
    if issue["number"] not in seen or snapshot(seen[issue["number"]]) != snapshot(issue):
        raise ManualReview("Issue changed during pagination.")
    return seen.values()


def restricted(history):
    return sum(BAD_ISSUE in labels(row) for row in history) >= RESTRICT_AT


def rate_summary(history, issue):
    # Anchor the window to creation so retries and out-of-order events agree.
    end = datetime.fromisoformat(issue["created_at"])
    start = end - timedelta(hours=1)
    count = 0
    for row in history:
        created = datetime.fromisoformat(row["created_at"])
        if start < created and (created, row["number"]) <= (end, issue["number"]):
            count += 1
    if count >= REVIEW_RATE_AT:
        return f"Manual review suggested. This author opened {count} issues within an hour. "
    return ""


def earlier_reports(api, issue, action, history):
    if not counts_toward_quota(issue):
        return []
    candidates = [row for row in history if counts_toward_quota(row)]
    if len(candidates) <= OPEN_LIMIT:
        return []

    first = []
    for report in sorted(candidates, key=lambda r: (r["created_at"], r["number"])):
        # Reopening can only move a report later in the queue.
        if len(first) == OPEN_LIMIT and report["created_at"] > first[-1][0]:
            break
        events = api.list(f"issues/{report['number']}/events")
        key = opening_key(report, events)
        if action == "reopened" and report["number"] == issue["number"] and not key[1]:
            raise ManualReview("The reopening is not visible in issue history yet.")
        first = sorted([*first, key])[:OPEN_LIMIT]
    numbers = [number for _, _, number in first]
    return [] if issue["number"] in numbers else numbers


def find_notice(comments):
    notices = [c for c in comments if c["user"]["login"] == "github-actions[bot]"
               and c["user"]["type"] == "Bot" and (c["body"] or "").startswith(MARKER)]
    if len(notices) > 1:
        raise ManualReview("Multiple triage notices. Check this issue manually.")
    return notices[0] if notices else None


def recheck(api, issue, added=None):
    expected = labels(issue)
    if added:
        expected.add(added)
    live = api.request(f"issues/{int(issue['number'])}")
    if snapshot(live) != snapshot(issue, expected):
        if expected - labels(live):
            raise ManualReview("Expected labels are missing. Check label writes and manual changes.")
        raise ManualReview("Issue changed during triage. Recheck the current state.")
    return live


def add_label(api, issue, name, catalog):
    if name not in catalog:
        raise ManualReview(f"Create the `{name}` label first.")
    recheck(api, issue)
    api.request(f"issues/{int(issue['number'])}/labels", "POST", {"labels": [name]})
    return recheck(api, issue, added=name)


def close_issue(api, issue, message, *, revalidate=None):
    path = f"issues/{int(issue['number'])}"
    notice = find_notice(api.list(path + "/comments"))
    body = MARKER + "\n" + message
    recheck(api, issue)
    if not notice:
        api.request(path + "/comments", "POST", {"body": body})
    elif notice["body"] != body:
        api.request(f"issues/comments/{int(notice['id'])}", "PATCH", {"body": body})

    if revalidate and not revalidate(author_issues(api, issue)):
        raise ManualReview("Author restriction or report priority changed. Skipping closure.")
    recheck(api, issue)
    api.request(path, "PATCH", {"state": "closed"})
    return f"Closed #{issue['number']}.\n\n{message}"


def triage(api, event):
    action = event["action"]
    if action not in {"opened", "edited", "reopened"}:
        return "No check for this event."
    original = event["issue"]
    issue = api.request(f"issues/{int(original['number'])}")
    if "pull_request" in issue or issue["state"] != "open":
        return "No open issue. No changes."
    author = issue["user"]
    if (not author or not author["id"] or not author["login"] or author["login"] == "ghost"
            or issue["number"] != original["number"] or author["id"] != original["user"]["id"]):
        raise ManualReview("Cannot confirm the original issue and author.")

    report = is_report(issue)
    if not report and action == "edited":
        return "No recognizable Fuzzer report. No changes."

    catalog = {row["name"] for row in api.list("labels")}
    form = review_error = None
    if report:
        if SCAN not in labels(issue):
            issue = add_label(api, issue, SCAN, catalog)
        try:
            form = scan_form(issue)
        except ManualReview as error:
            # Unreadable markup does not override the separate author restriction.
            review_error = error

    if form and (DECLARATION in form.missing or form.invalid_review):
        if DECLARATION in form.missing:
            if BAD_ISSUE not in labels(issue):
                issue = add_label(api, issue, BAD_ISSUE, catalog)
            reason = f"Closing with `{BAD_ISSUE}` because the **{DECLARATION}** section is missing."
            follow_up = "Ask a maintainer to review the label and reopen this issue."
        else:
            reason = f"Closing because **{DECLARATION}** {form.invalid_review}."
            follow_up = "Ask a maintainer to reopen this issue after correction."
        message = (f"{reason} In the original post, use the heading and exactly three items from "
                   f"the current Fuzzer report form. Check them yourself. {follow_up}")
        return close_issue(api, issue, message)

    history = author_issues(api, issue)
    summary = rate_summary(history, issue) if action == "opened" else ""
    if action in {"opened", "reopened"}:
        if BAD_ISSUE not in catalog:
            summary += f"Create the `{BAD_ISSUE}` label to enable repository restrictions. "
        elif restricted(history):
            message = ("This repository closes new and reopened issues from authors with "
                       f"at least {RESTRICT_AT} issues labeled `{BAD_ISSUE}`, including closed issues. "
                       "Ask a maintainer here to review any incorrect labels.")
            return summary + close_issue(api, issue, message, revalidate=restricted)

    if not report:
        return summary + "No recognizable Fuzzer report. No changes."
    if review_error:
        raise review_error

    ahead = earlier_reports(api, issue, action, history)
    if ahead:
        refs = ", ".join(f"#{number}" for number in ahead)
        message = (f"Closing because each author may have only {OPEN_LIMIT} Fuzzer reports awaiting initial review. "
                   f"{refs} have priority. Add related evidence to the relevant report "
                   "or ask a maintainer to reopen this issue once a report is triaged or closed.")
        return summary + close_issue(
            api, issue, message,
            revalidate=lambda current: earlier_reports(api, issue, action, current) == ahead)
    if form.missing:
        return summary + "Missing " + ", ".join(form.missing) + "."
    return summary + "Fuzzer report within quota. No missing fields."


def main():
    try:
        event = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())
        result = triage(GitHub(os.environ["GITHUB_REPOSITORY"]), event)
    except ManualReview as error:
        result = f"Manual review needed. {error}"
    except (OSError, ValueError, KeyError, TypeError, subprocess.TimeoutExpired):
        result = "Manual review needed. Check the event, API responses and runner setup."
    with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as output:
        print(result, file=output)


if __name__ == "__main__":
    main()
