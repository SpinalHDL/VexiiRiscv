"""Apply repository issue restrictions and check Fuzzer reports."""

import json
import os
import re
import subprocess
from dataclasses import dataclass
from datetime import datetime, timedelta
from pathlib import Path
from urllib.parse import urlencode

SCAN = "ai-scan"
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
    "I can explain each finding independently. I am filing this report myself and will follow up.",
)
# A partially updated draft may still contain individual old checkboxes.
LEGACY_CHECKS = (
    "I reviewed the evidence and limitations of each finding.",
    "I checked for duplicates, known limitations and design tradeoffs.",
    "I grouped related findings together.",
    "I can explain each conclusion independently.",
    "I am submitting this report myself and will follow up.",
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
    missing: tuple
    unchecked: tuple
    label_only: bool = False


LABEL_ONLY = Form((), (), label_only=True)


def labels(issue):
    return {label["name"] for label in issue["labels"]}


def scan_form(issue):
    tags = labels(issue)
    if "pull_request" in issue or issue["state"] != "open":
        return None
    old_title = issue["title"].startswith("[AI scan]")
    if SCAN not in tags and not old_title and not issue["title"].startswith("[Fuzzer]"):
        return None

    # A maintainer can classify a report before the author converts it.
    unformatted = LABEL_ONLY if SCAN in tags else None
    sections = {}
    current = None
    for line in visible_lines(issue["body"] or ""):
        if line is None:
            if current == "Environment and commands":
                sections[current].append("code")
            continue
        if line == "## Evidence classification":
            return None
        if (sections and line not in ("### Human review", f"### {DECLARATION}")
                and line.strip("# *_:").lower() in ("human review", DECLARATION.lower())):
            raise ManualReview("Ambiguous review heading.")
        if not sections and SCAN not in tags and not line.startswith("### "):
            return None
        if re.match(r"^#{1,3}( |$)", line):
            current = line[4:] if line.startswith("### ") else None
            # An ordinary form can quote an entire scan in its first field.
            if not sections and current in ("What went wrong?", "Question or suggestion",
                                             "Requested Feature", "Topic", "Question"):
                return unformatted
            if current in FIELDS or current in ("AI disclosure", "Human review"):
                if current in sections:
                    raise ManualReview("Duplicate form heading.")
                sections[current] = []
            elif not sections and SCAN not in tags:
                return None
        elif current in sections and line.lower() != "_no response_":
            sections[current].append(line)

    # A label or title alone cannot establish that a declaration is missing.
    keys = sections.keys()
    if "Human review" in keys:
        if DECLARATION in keys:
            raise ManualReview("Mixed review formats.")
        return None
    new_fields = {"Discovery source", "Tool disclosure"} & keys
    signature = ({"Finding overview", "Findings"} & keys
                 and (new_fields or {"AI disclosure", "Upstream review"} & keys)
                 and {"Human assessment", DECLARATION, "Environment and commands"} & keys)
    if not signature:
        return unformatted
    # Prefer the rendered fields over a title the reporter can change.
    old_form = not new_fields and ("AI disclosure" in keys or old_title)
    fields = AI_SCAN_FIELDS if old_form else FIELDS
    if list(sections) != [key for key in fields if key in sections]:
        raise ManualReview("Mixed forms or ambiguous field order.")

    # Pasting the form's table header or example block leaves the field empty.
    overview = sections.get("Finding overview", [])
    if overview and overview[0].startswith("| ID | Mechanism |") and not any(
            row.strip("|- ") for row in overview[1:]):
        del sections["Finding overview"]
    if "#### F1 — Mechanism (evidence class)" in sections.get("Findings", []):
        del sections["Findings"]
    missing = [key for key in fields[:-1] if not sections.get(key)]
    checked = {}
    review = sections.get(DECLARATION, [])
    for line in review:
        item = re.fullmatch(r"[-*+] \[([xX ])\] (.+)", line)
        if item and item[2] in LEGACY_CHECKS:
            raise ManualReview("Mixed review formats.")
        if item and item[2] in CHECKS:
            if item[2] in checked:
                raise ManualReview("Duplicate review item.")
            checked[item[2]] = item[1] != " "
    if checked and len(checked) != len(review):
        raise ManualReview(f"Unexpected content in {DECLARATION}.")
    unchecked = tuple(i for i, text in enumerate(CHECKS, 1) if not checked.get(text))
    return Form(tuple(missing), unchecked)


def notice_text(form, ahead, action):
    if form.unchecked:
        if action == "labeled":
            return f"Please complete all three items in **{DECLARATION}** in the original post."
        noun = "item" if len(form.unchecked) == 1 else "items"
        items = ", ".join(map(str, form.unchecked))
        return (f"Closing because **{DECLARATION}** is incomplete ({noun} {items}). "
                "Complete all three declarations yourself in the original post, "
                "then request another review here.")

    messages = []
    if form.label_only:
        messages.append("This issue is marked `ai-scan`. Please update the original post "
                        "using the Fuzzer report form and complete the human review yourself.")
    if form.missing:
        messages.append("Please complete " + ", ".join(form.missing) + " in the original post.")
    if ahead:
        refs = ", ".join(f"#{number}" for number in ahead)
        messages.append(f"Keep at most {OPEN_LIMIT} Fuzzer reports open across all tools. "
                        f"{refs} have priority. Add related evidence to the relevant report "
                        "or wait for a slot and edit this issue.")
    return " ".join(messages)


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
    # Changing the body cannot remove a maintainer's classification.
    candidates = [row for row in history if row["state"] == "open"
                  and (SCAN in labels(row) or scan_form(row) is not None)]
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


def update_issue(api, issue, message, *, add_scan=False, close_for=None):
    path = f"issues/{int(issue['number'])}"
    expected = labels(issue)
    notice = find_notice(api.list(path + "/comments"))

    def recheck():
        live = api.request(path)
        if snapshot(live) != snapshot(issue, expected):
            raise ManualReview("Issue changed during triage. Recheck the current state.")

    if add_scan:
        recheck()
        api.request(path + "/labels", "POST", {"labels": [SCAN]})
        expected.add(SCAN)

    if message or notice:
        body = MARKER + "\n" + (message or "Form complete and eligible for review.")
        if not notice:
            recheck()
            api.request(path + "/comments", "POST", {"body": body})
        elif notice["body"] != body:
            recheck()
            api.request(f"issues/comments/{int(notice['id'])}", "PATCH", {"body": body})

    if close_for:
        if close_for == BAD_ISSUE and not restricted(author_issues(api, issue)):
            raise ManualReview("The author restriction no longer applies. Skipping closure.")
        recheck()
        api.request(path, "PATCH", {"state": "closed"})
        if close_for == BAD_ISSUE:
            return f"Closed after notice for reaching the `{BAD_ISSUE}` threshold."
        return f"Closed after notice for an incomplete {DECLARATION}."
    return message or "Form complete and eligible for review."


def triage(api, event):
    action = event["action"]
    if action not in {"opened", "edited", "reopened", "labeled"}:
        return "No check for this event."
    if action == "labeled" and event["label"]["name"] != SCAN:
        return "Unrelated label. No changes."
    original = event["issue"]
    issue = api.request(f"issues/{int(original['number'])}")
    if "pull_request" in issue or issue["state"] != "open":
        return "No open issue. No changes."
    author = issue["user"]
    if (not author or not author["id"] or not author["login"] or author["login"] == "ghost"
            or issue["number"] != original["number"] or author["id"] != original["user"]["id"]):
        raise ManualReview("Cannot confirm the original issue and author.")
    if action == "labeled" and SCAN not in labels(issue):
        return "The `ai-scan` label was removed. No changes."

    summary = ""
    history = None
    catalog = None
    if action in {"opened", "reopened"}:
        history = author_issues(api, issue)
        if action == "opened":
            summary = rate_summary(history, issue)
        catalog = {row["name"] for row in api.list("labels")}
        if BAD_ISSUE not in catalog:
            summary += f"Create the `{BAD_ISSUE}` label to enable repository restrictions. "
        elif restricted(history):
            message = ("This repository closes new and reopened issues from authors with "
                       f"at least {RESTRICT_AT} issues labeled `{BAD_ISSUE}`, including closed issues. "
                       "Ask a maintainer here to review any incorrect labels.")
            return summary + update_issue(api, issue, message, close_for=BAD_ISSUE)

    form = scan_form(issue)
    if form is None and action == "labeled":
        form = LABEL_ONLY
    if form is None:
        return summary + "No recognizable Fuzzer report. No changes."

    add_scan = SCAN not in labels(issue)
    if add_scan:
        if catalog is None:
            catalog = {row["name"] for row in api.list("labels")}
        if SCAN not in catalog:
            raise ManualReview("Create the ai-scan label first.")
    ahead = []
    if not form.unchecked:
        if history is None:
            history = author_issues(api, issue)
        ahead = earlier_reports(api, issue, action, history)
    close_for = DECLARATION if form.unchecked and action != "labeled" else None
    return summary + update_issue(api, issue, notice_text(form, ahead, action),
                                  add_scan=add_scan, close_for=close_for)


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
