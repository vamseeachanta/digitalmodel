"""P130 (#6867): file a red main-after-merge run without repeating an open main-red issue.

A failing test that an open main-red issue (label main-red, or title starting "main red")
already lists gets one comment per issue: "still red after <sha>; this merge did not add
it". Tests no open issue lists open one issue titled by the first of them. A run with no
test report keeps the "main red after <short sha>" issue. --dry-run prints the actions.
"""

import argparse
import hashlib
import json
from pathlib import Path
import re
import subprocess

LISTED = re.compile(r"^- `([^\n]+)`", re.MULTILINE)


def is_main_red(issue):
    labels = {label.get("name") for label in issue.get("labels") or []}
    return "main-red" in labels or (issue.get("title") or "").lower().startswith("main red")


def display_id(test):
    """Keep long parameterizations distinct when matching a previous issue."""
    if not isinstance(test, str) or not test.strip() or test.splitlines() != [test]:
        raise ValueError("test must be a nonempty single-line ID")
    if len(test) <= 250:
        return test
    suffix = "..." + hashlib.sha256(test.encode()).hexdigest()[:16]
    return test[:250 - len(suffix)] + suffix


def bullets(tests):
    # 200 lines of 250 characters plus five Markdown characters take at most 51,000.
    if not isinstance(tests, list):
        raise ValueError("tests must be a list of test IDs")
    shown = 200
    body = "".join(f"- `{display_id(test)}`\n" for test in tests[:shown])
    if len(tests) > shown:
        body += f"- ... and {len(tests) - shown} more; see the main-after-merge artifact\n"
    return body


def plan(failed, issues, sha, report):
    """Return the comment and create actions for one red merge."""
    if not isinstance(failed, list):
        raise ValueError("failed must be a list of test IDs")
    short = sha[:7]
    header = report.partition("\nFailing tests (")[0] + "\n"
    if not failed:
        title = f"main red after {short}"
        same = [issue["number"] for issue in issues if issue.get("title") == title]
        if same:
            return [{"action": "comment", "issue": min(same), "body": report}]
        return [{"action": "create", "title": title, "body": report}]
    owner = {}
    for issue in sorted((i for i in issues if is_main_red(i)), key=lambda i: i["number"]):
        for test in LISTED.findall(issue.get("body") or ""):
            owner.setdefault(test, issue["number"])
    tracked, new = {}, []
    for test in dict.fromkeys(failed):
        number = owner.get(test) or owner.get(display_id(test))
        if number is not None:
            tracked.setdefault(number, []).append(test)
        else:
            new.append(test)
    actions = [{"action": "comment", "issue": number,
                "body": f"still red after {short}; this merge did not add it.\n\n{header}"
                        f"Failing tests this issue lists ({len(tests)}):\n{bullets(tests)}"}
               for number, tests in sorted(tracked.items())]
    if new:
        actions.append({"action": "create", "title": f"main red: {new[0]}"[:250],
                        "body": f"{header}Failing tests ({len(new)}):\n{bullets(new)}"})
    return actions


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--sha", required=True)
    parser.add_argument("--report", required=True, type=Path)
    parser.add_argument("--failed", required=True, type=Path, help="failing test ids, one per line")
    parser.add_argument("--issues", required=True, type=Path, action="append",
                        help="gh issue list --json number,title,body,labels output")
    parser.add_argument("--dry-run", action="store_true")
    args = parser.parse_args(argv)
    failed = [line.strip() for line in args.failed.read_text(encoding="utf-8").splitlines() if line.strip()]
    issues = {issue["number"]: issue for path in args.issues
              for issue in json.loads(path.read_text(encoding="utf-8"))}
    actions = plan(failed, list(issues.values()), args.sha, args.report.read_text(encoding="utf-8"))
    if args.dry_run:
        print(json.dumps(actions, indent=2))
        return 0
    for action in actions:
        if action["action"] == "comment":
            command = ["gh", "issue", "comment", str(action["issue"]), "--body-file", "-"]
        else:
            command = ["gh", "issue", "create", "--title", action["title"], "--body-file", "-"]
        subprocess.run(command, input=action["body"], text=True, check=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
