"""Tests for the #690 audit and recovery helpers (no network)."""
import importlib.util
import re
import sys
from pathlib import Path

_DIR = Path(__file__).resolve().parents[2] / "scripts" / "maintenance"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, _DIR / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


audit = _load("audit_issue_body_drift")
recover = _load("recover_issue_bodies")

WRK_BODY = (
    "## WRK-999: Example migrated work item\n\n"
    "**Status:** done | **Priority:** medium\n"
)


def test_wrk_fixture_uses_a_made_up_work_item():
    # Test data must not copy a real work item from a private repo
    # (harness rule 5). WRK-9NN is the made-up range used here.
    header = WRK_BODY.splitlines()[0]
    assert re.fullmatch(r"## WRK-9\d\d: Example [a-z ]+", header), header
    assert recover.WRK_SIGNATURE.match(WRK_BODY)


def _issue(number, body, repo="vamseeachanta/digitalmodel",
           title="OrcaFlex | SeastateRAOs | Filtering for analysis"):
    return {"number": number, "title": title, "body": body,
            "repository_url": f"https://api.github.com/repos/{repo}"}


def test_audit_flags_issue_transferred_to_another_repo():
    # Asking for digitalmodel#18 returns assethold#81 (GitHub follows the move).
    rec = audit.classify(_issue(81, WRK_BODY, repo="vamseeachanta/assethold"),
                         repo="vamseeachanta/digitalmodel")
    assert rec["repo"] == "vamseeachanta/assethold"
    assert "transferred:vamseeachanta/assethold" in rec["flags"]


def test_audit_same_repo_has_no_transfer_flag():
    rec = audit.classify(_issue(13, WRK_BODY), repo="vamseeachanta/digitalmodel")
    assert rec["repo"] == "vamseeachanta/digitalmodel"
    assert not any(f.startswith("transferred") for f in rec["flags"])


def test_audit_human_body_and_null_body_are_not_drift():
    assert audit.classify(_issue(17, None)) is None
    assert audit.classify(_issue(17, "- [ ] human task\n")) is None


def _edits(*snaps):
    return {"userContentEdits": {"nodes": [
        {"editedAt": f"2024-01-0{i + 1}T00:00:00Z", "diff": s}
        for i, s in enumerate(snaps)]}}


def test_recover_skips_blank_revision_and_finds_older_human_body():
    # Newest first: WRK stamp, then a blanked body, then the human original.
    body, note = recover.pick_original(
        _edits(WRK_BODY, "", "  \n", None, "- [ ] human task\n"))
    assert body == "- [ ] human task\n"
    assert "2024-01-05" in note


def test_recover_reports_none_when_only_stamps_and_blanks():
    body, note = recover.pick_original(_edits(WRK_BODY, "", None))
    assert body is None
    assert "no pre-WRK human revision" in note


def _history(snaps, total=None, deleted_at=None):
    issue = _edits(*snaps)
    for node in issue["userContentEdits"]["nodes"]:
        node["deletedAt"] = None
    issue["userContentEdits"]["nodes"][-1]["deletedAt"] = deleted_at
    issue["userContentEdits"]["totalCount"] = len(snaps) if total is None else total
    return issue


def test_recover_reports_blank_original_when_issue_was_created_empty():
    # #14: created with an empty body, later WRK-stamped. GitHub returns
    # the creation snapshot as null (or "") with deletedAt null.
    for creation in (None, "", " \n"):
        body, note = recover.pick_original(_history([WRK_BODY, creation]))
        assert body == ""
        assert note.startswith("original body was blank")


def test_recover_blank_original_needs_full_history():
    # 50 of 60 revisions fetched: the oldest fetched one is not the creation.
    body, note = recover.pick_original(_history([WRK_BODY, ""], total=60))
    assert body is None
    assert "history truncated: 2 of 60" in note


def test_recover_redacted_creation_is_not_a_blank_original():
    # A redacted creation snapshot (deletedAt set) proves nothing.
    body, _ = recover.pick_original(
        _history([WRK_BODY, None], deleted_at="2025-01-01T00:00:00Z"))
    assert body is None


def test_recover_without_deleted_at_field_claims_no_blank_original():
    # An older response shape without deletedAt cannot rule out redaction.
    issue = _edits(WRK_BODY, None)
    issue["userContentEdits"]["totalCount"] = 2
    body, _ = recover.pick_original(issue)
    assert body is None


def test_recover_main_writes_commented_restore_for_blank_original(
        tmp_path, monkeypatch):
    issue = _history([WRK_BODY, None])
    issue.update(title="modal analysis | results", body=WRK_BODY)
    monkeypatch.setattr(recover, "gh_graphql", lambda o, n, num: issue)
    assert recover.main(["--repo", "o/r", "--issues", "14",
                         "--out", str(tmp_path)]) == 0
    import json
    summary = json.loads((tmp_path / "RECOVERY_SUMMARY.json").read_text())
    assert summary[0]["recovered"] is False
    assert summary[0]["original_blank"] is True
    cmds = (tmp_path / "RESTORE_COMMANDS.sh").read_text()
    assert '# gh issue edit 14 --repo o/r --body ""' in cmds
