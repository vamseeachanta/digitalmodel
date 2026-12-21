#!/usr/bin/env bash
# Open, update or close the single "main health" issue after the nightly full run.
#
# Usage: nightly_health_issue.sh <result> [junit-dir]
#   result     the full-run job result: success, failure or cancelled
#   junit-dir  folder holding the run's JUnit XML files (used to list failures)
#
# On failure: open the issue (or comment on the open one) with the failing tests
# and the run link, and make sure it carries the dispatch:ready label so the work
# feed picks it up first. On success: if the issue is open, comment and close it.
# Anything else (cancelled, skipped) changes nothing.
#
# Needs GH_TOKEN (issues: write) and GH_REPO in the environment.
set -euo pipefail

result="${1:?result required}"
junit_dir="${2:-.}"
title="main health: nightly full run failed"
label="dispatch:ready"
run_url="${GITHUB_SERVER_URL:-https://github.com}/${GH_REPO}/actions/runs/${GITHUB_RUN_ID:-0}"

# The one open issue with exactly this title, if any.
issue=$(gh issue list --state open --limit 100 --search "\"$title\" in:title" \
  --json number,title --jq "map(select(.title == \"$title\")) | .[0].number // empty")

if [[ "$result" == "success" ]]; then
  if [[ -n "$issue" ]]; then
    gh issue comment "$issue" --body "The nightly full run on main passed: $run_url. Closing."
    gh issue close "$issue"
  fi
  exit 0
fi
[[ "$result" == "failure" ]] || { echo "Result is '$result'; leaving the issue alone."; exit 0; }

# List failing tests from the JUnit files (first 50, so the issue stays readable).
failures=$(python3 - "$junit_dir" <<'PY'
import sys, pathlib, xml.etree.ElementTree as ET
names = []
for path in sorted(pathlib.Path(sys.argv[1]).rglob("*.xml")):
    try:
        root = ET.parse(path).getroot()
    except ET.ParseError:
        continue
    for case in root.iter("testcase"):
        if case.find("failure") is not None or case.find("error") is not None:
            names.append(f"{case.get('classname', '')}::{case.get('name', '')}")
for name in names[:50]:
    print(f"- `{name}`")
if len(names) > 50:
    print(f"- ... and {len(names) - 50} more (see the run)")
if not names:
    print("- No failing test cases were recorded; the run failed outside pytest (see the run log).")
PY
)

body=$(printf 'The nightly full test run on main failed on %s.\n\nRun: %s\n\nFailing tests:\n%s\n' \
  "$(date -u +%Y-%m-%d)" "$run_url" "$failures")

gh label create "$label" --color 0E8A16 --description "Ready for the work feed" 2>/dev/null || true
if [[ -n "$issue" ]]; then
  gh issue comment "$issue" --body "$body"
  gh issue edit "$issue" --add-label "$label"
else
  gh issue create --title "$title" --label "$label" --body "$body"
fi
