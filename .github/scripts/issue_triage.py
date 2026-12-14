"""Check human confirmations and the per-author limit on open scan reports."""

import json
import os
import re
import subprocess
from dataclasses import dataclass
from pathlib import Path
from urllib.parse import urlencode

SCAN = "ai-scan"
OPEN_LIMIT = 3
MARKER = "<!-- vexiiriscv-issue-triage -->"

# GitHub renders field labels as level-three headings. Form IDs are absent.
DECLARATION = "Human review declaration"
FIELDS = (
    "Human assessment",
    "Summary",
    "Finding overview",
    "AI disclosure",
    "Environment and commands",
    "Upstream review",
    "Findings",
    DECLARATION,
)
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


def labels(issue):
    return {label["name"] for label in issue["labels"]}


def scan_form(issue):
    tags = labels(issue)
    if "pull_request" in issue or issue["state"] != "open":
        return None
    if SCAN not in tags and not issue["title"].startswith("[AI scan]"):
        return None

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
                return None
            if current in FIELDS or current == "Human review":
                if current in sections:
                    raise ManualReview("Duplicate form heading.")
                sections[current] = []
            elif not sections and SCAN not in tags:
                return None
        elif current in sections and line.lower() != "_no response_":
            sections[current].append(line)

    # Require the new form structure even when a label or prefix is present.
    keys = sections.keys()
    if "Human review" in keys:
        if DECLARATION in keys:
            raise ManualReview("Mixed review formats.")
        return None
    signature = ({"Finding overview", "Findings"} & keys
                 and {"AI disclosure", "Upstream review"} & keys
                 and {"Human assessment", DECLARATION, "Environment and commands"} & keys)
    if not signature:
        return None
    if list(sections) != [key for key in FIELDS if key in sections]:
        raise ManualReview("Ambiguous form order.")

    # Pasting the form's table header or example block leaves the field empty.
    overview = sections.get("Finding overview", [])
    if overview and overview[0].startswith("| ID | Mechanism |") and not any(
            row.strip("|- ") for row in overview[1:]):
        del sections["Finding overview"]
    if "#### F1 — Mechanism (evidence class)" in sections.get("Findings", []):
        del sections["Findings"]
    missing = [key for key in FIELDS[:-1] if not sections.get(key)]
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


def notice_text(form, ahead):
    if form.unchecked:
        noun = "item" if len(form.unchecked) == 1 else "items"
        items = ", ".join(map(str, form.unchecked))
        return (f"Closing because **{DECLARATION}** is incomplete ({noun} {items}). "
                "Complete all three declarations yourself in the original post, "
                "then request another review here.")

    messages = []
    if form.missing:
        messages.append("Please complete " + ", ".join(form.missing) + " in the original post.")
    if ahead:
        refs = ", ".join(f"#{number}" for number in ahead)
        messages.append(f"Keep at most {OPEN_LIMIT} scan reports open at a time. "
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


def earlier_reports(api, issue, action):
    rows = api.list("issues", state="open", creator=issue["user"]["login"],
                    sort="created", direction="asc")
    seen = {row["number"]: row for row in rows}
    if len(seen) != len(rows) or issue["number"] not in seen:
        raise ManualReview("The open issue list changed or is incomplete.")
    if snapshot(seen.pop(issue["number"])) != snapshot(issue):
        raise ManualReview("Issue changed during pagination.")

    candidates = [issue]
    for other in seen.values():
        if ("pull_request" not in other and other["user"]["id"] == issue["user"]["id"]
                and scan_form(other) is not None):
            candidates.append(other)
    if len(candidates) <= OPEN_LIMIT:
        return []

    first = []
    for report in sorted(candidates, key=lambda r: (r["created_at"], r["number"])):
        # Reopening can only move a report later in the queue.
        if len(first) == OPEN_LIMIT and report["created_at"] > first[-1][0]:
            break
        events = api.list(f"issues/{report['number']}/events")
        key = opening_key(report, events)
        if action == "reopened" and report is issue and not key[1]:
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


def triage(api, event):
    action = event["action"]
    if action not in {"opened", "edited", "reopened"}:
        return "No check for this event."
    original = event["issue"]
    path = f"issues/{int(original['number'])}"
    issue = api.request(path)
    if issue["user"]["id"] != original["user"]["id"]:
        raise ManualReview("Issue author changed.")
    form = scan_form(issue)
    if form is None:
        return "No open, recognizable scan form. No changes."

    expected = labels(issue)
    if SCAN not in expected and not any(row["name"] == SCAN for row in api.list("labels")):
        raise ManualReview("Create the ai-scan label first.")

    # An incomplete checklist is independent of the author's other reports.
    ahead = [] if form.unchecked else earlier_reports(api, issue, action)
    message = notice_text(form, ahead)
    notice = find_notice(api.list(path + "/comments"))

    def recheck():
        live = api.request(path)
        if snapshot(live) != snapshot(issue, expected):
            raise ManualReview("Issue changed during triage. Recheck the current state.")
        return live

    if SCAN not in expected:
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

    if form.unchecked:
        live_form = scan_form(recheck())
        if not live_form or live_form.unchecked != form.unchecked:
            raise ManualReview(f"{DECLARATION} changed. Skipping closure.")
        api.request(path, "PATCH", {"state": "closed"})
        return f"Closed after notice for an incomplete {DECLARATION}."
    return message or "Form complete and eligible for review."


def main():
    try:
        event = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())
        result = triage(GitHub(os.environ["GITHUB_REPOSITORY"]), event)
    except ManualReview as error:
        result = f"Manual review needed. {error}"
    except (OSError, ValueError, KeyError, TypeError, subprocess.TimeoutExpired):
        result = "Manual review needed. Check the event, API responses and runner setup."
    print(result)
    with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as output:
        print(result, file=output)


if __name__ == "__main__":
    main()
