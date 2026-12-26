#!/usr/bin/env python3
"""Recover original (pre-overwrite) issue bodies from GitHub edit history.

Read-only. Uses the GraphQL `userContentEdits` API, which retains a full
snapshot of the issue body at every edit. For each affected issue we take the
most recent non-blank revision *before* the migration script stamped a
`## WRK-NNN` template over it (blank or null revisions are skipped), and save
that original body to a local file.

Nothing here writes to GitHub. Restoring the live bodies is a separate,
human-gated action (see the generated `RESTORE_COMMANDS.sh`).

Usage:
    python scripts/maintenance/recover_issue_bodies.py \
        --repo vamseeachanta/digitalmodel \
        --issues 13,14,19,20,22,23,24,25,28,29,33 \
        --out docs/issue-body-recovery

A transferred issue is recovered from its new repo, for example
``--repo vamseeachanta/example-target --issues 2`` for the old digitalmodel#1.
"""
from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from datetime import datetime
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))
from digitalmodel.common import validate  # noqa: E402

WRK_SIGNATURE = re.compile(r"^\s*##\s*WRK-?\d+", re.IGNORECASE)


def gh_graphql(owner: str, name: str, number: int) -> dict:
    query = """
    query($owner:String!, $name:String!, $number:Int!) {
      repository(owner:$owner, name:$name) {
        issue(number:$number) {
          title
          body
          userContentEdits(first: 50) {
            totalCount
            nodes { editedAt deletedAt diff editor { login } }
          }
        }
      }
    }
    """
    r = subprocess.run(
        [
            "gh", "api", "graphql",
            "-f", f"query={query}",
            "-F", f"owner={owner}",
            "-F", f"name={name}",
            "-F", f"number={number}",
        ],
        capture_output=True, text=True,
    )
    if r.returncode != 0:
        raise RuntimeError(f"gh graphql failed for #{number}: {r.stderr.strip()}")
    return json.loads(r.stdout)["data"]["repository"]["issue"]


def looks_like_wrk_template(text: str | None) -> bool:
    return bool(text) and bool(WRK_SIGNATURE.match(text.strip()))


def pick_original(issue: dict) -> tuple[str | None, str]:
    """Return (original_body, note).

    original_body is None when nothing can be recovered, and "" when the full
    history shows the issue was created with a blank body and nothing between
    the creation and the WRK stamp was redacted.

    The `diff` field of each userContentEdit is a full snapshot of the body at
    that edit. Newest first. We skip blank snapshots and any snapshot that is itself a WRK
    template (the clobber and any later re-stamps) and return the newest human snapshot.

    Accepted input (the GraphQL shape fetched by `gh_graphql`):
    - `userContentEdits`: a dict, or missing or null (no history).
    - `nodes`: a list, or missing or null (no history). A null element means
      a revision is missing from the response, so nothing is claimed.
    - `totalCount`: required when nodes exist; a whole number, finite and
      non-negative (`validate.non_negative`), at least `len(nodes)`.
    - each node: `diff` is a str or None; `editedAt` is an ISO 8601 str;
      `deletedAt` is None, an ISO 8601 str (redacted), or missing (older
      response shape, so redaction cannot be ruled out).
    Anything else (booleans, NaN, complex, timedelta, datetime objects, masked
    values, malformed timestamps) raises TypeError or ValueError.
    """
    edits = issue.get("userContentEdits") or {}
    nodes = edits.get("nodes") or []
    if not nodes:
        return None, "no edit history available"
    total = validate.non_negative("totalCount", edits.get("totalCount"))
    if total != int(total) or total < len(nodes):
        raise ValueError(f"totalCount must be a whole number >= {len(nodes)} "
                         f"(nodes returned), got {edits.get('totalCount')!r}")
    for i, node in enumerate(nodes):
        if node is None:
            return None, (f"revision {i + 1} of {len(nodes)} is missing from "
                          "the response; nothing can be claimed")
        snap = node.get("diff")
        if snap is not None and not isinstance(snap, str):
            raise TypeError(f"diff must be a str or None, got {snap!r}")
        for key in ("editedAt", "deletedAt"):
            stamp = node.get(key)
            if stamp is None and key == "deletedAt":
                continue
            if not isinstance(stamp, str):
                raise TypeError(f"{key} must be an ISO 8601 str, got {stamp!r}")
            datetime.fromisoformat(stamp)  # ValueError on malformed text
    redacted = [n.get("editedAt") for n in nodes if n.get("deletedAt") is not None]
    # nodes are newest-first; the current live body is implicit (latest stamp).
    for node in nodes:
        snap = node.get("diff")
        if snap is None or not snap.strip():
            # null diff = creation with empty body, or redacted; a blank
            # snapshot holds nothing to restore, so keep looking further back
            continue
        if looks_like_wrk_template(snap):
            continue  # this revision is a machine WRK stamp, keep looking back
        newer = [n.get("editedAt") for n in nodes[:nodes.index(node)]
                 if n.get("deletedAt") is not None]
        note = f"recovered from revision edited {node.get('editedAt')}"
        if newer:
            note += f"; newer revision(s) redacted: {', '.join(newer)}"
        return snap, note
    # No human snapshot. The issue was created blank (true original "") only
    # if the full history was fetched, the creation snapshot (oldest) is null
    # or blank, and no revision was redacted (GitHub sets deletedAt on a
    # redacted revision): a redacted revision may have held human text.
    if total > len(nodes):
        return None, (f"history truncated: {len(nodes)} of {int(total)} "
                      "revisions fetched; no pre-WRK human revision in them")
    if redacted:
        return None, ("no readable pre-WRK human revision; revision(s) "
                      f"redacted: {', '.join(redacted)}")
    creation = nodes[-1]
    if all("deletedAt" in n for n in nodes) \
            and not (creation.get("diff") or "").strip():
        return "", ("original body was blank "
                    f"(created {creation.get('editedAt')})")
    # All snapshots were WRK templates (or null) -> no human body to recover.
    return None, "no pre-WRK human revision found in history"


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--repo", required=True, help="owner/name")
    ap.add_argument("--issues", required=True, help="comma-separated issue numbers")
    ap.add_argument("--out", default="docs/issue-body-recovery")
    args = ap.parse_args(argv)

    owner, name = args.repo.split("/", 1)
    numbers = [int(x) for x in args.issues.split(",") if x.strip()]
    out = Path(args.out)
    out.mkdir(parents=True, exist_ok=True)

    summary = []
    restore_cmds = ["#!/usr/bin/env bash",
                    "# Human-gated restore of recovered issue bodies. Review each file first.",
                    "# Generated by recover_issue_bodies.py — NOT run automatically.",
                    "set -euo pipefail", ""]

    for n in numbers:
        try:
            issue = gh_graphql(owner, name, n)
        except RuntimeError as e:
            summary.append({"issue": n, "recovered": False, "note": str(e)})
            print(f"#{n}: ERROR {e}", file=sys.stderr)
            continue

        title = (issue.get("title") or "").strip()
        try:
            original, note = pick_original(issue)
        except (TypeError, ValueError) as e:
            summary.append({"issue": n, "title": title, "recovered": False,
                            "note": f"refused input: {e}"})
            print(f"#{n}: REFUSED ({e})", file=sys.stderr)
            continue
        live_clobbered = looks_like_wrk_template(issue.get("body"))

        if original is not None and original.strip():
            fpath = out / f"issue-{n}.md"
            fpath.write_text(original if original.endswith("\n") else original + "\n")
            summary.append({"issue": n, "title": title, "recovered": True,
                            "file": str(fpath), "note": note,
                            "live_clobbered": live_clobbered})
            restore_cmds.append(
                f'gh issue edit {n} --repo {args.repo} '
                f'--body-file {fpath}  # {title}')
            print(f"#{n}: recovered -> {fpath} ({note})")
        elif original == "":
            summary.append({"issue": n, "title": title, "recovered": False,
                            "original_blank": True, "note": note,
                            "live_clobbered": live_clobbered})
            # Clearing a body deletes the stamped text, so the command is
            # left commented out for the human to uncomment deliberately.
            action = ("uncomment to clear the WRK stamp" if live_clobbered
                      else "live body is not a WRK stamp; leave it")
            restore_cmds.append(
                f'# gh issue edit {n} --repo {args.repo} --body ""  '
                f'# {title}: {note}; {action}')
            print(f"#{n}: {note}; restore command left commented out")
        else:
            summary.append({"issue": n, "title": title, "recovered": False,
                            "note": note, "live_clobbered": live_clobbered})
            print(f"#{n}: NOT recovered ({note})", file=sys.stderr)

    (out / "RECOVERY_SUMMARY.json").write_text(json.dumps(summary, indent=2) + "\n")
    restore_path = out / "RESTORE_COMMANDS.sh"
    restore_path.write_text("\n".join(restore_cmds) + "\n")
    restore_path.chmod(0o755)
    n_ok = sum(1 for s in summary if s.get("recovered"))
    print(f"\nRecovered {n_ok}/{len(numbers)} bodies. "
          f"Summary: {out / 'RECOVERY_SUMMARY.json'}; "
          f"restore commands (human-gated): {restore_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
