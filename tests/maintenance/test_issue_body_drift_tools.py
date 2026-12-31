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
    "## WRK-000: Example work item\n\n"
    "**Status:** done | **Priority:** medium\n"
)


def test_wrk_fixture_uses_a_made_up_work_item():
    # Test data must not copy a real work item from a private repo
    # (harness rule 5). WRK-000 and WRK-9NN are the made-up numbers used here.
    header = WRK_BODY.splitlines()[0]
    assert re.fullmatch(r"## WRK-(000|9\d\d): Example [a-z ]+", header), header
    assert recover.WRK_SIGNATURE.match(WRK_BODY)


def _issue(number, body, repo="vamseeachanta/digitalmodel",
           title="Example issue title"):
    return {"number": number, "title": title, "body": body,
            "repository_url": f"https://api.github.com/repos/{repo}"}


def test_audit_flags_issue_transferred_to_another_repo():
    # Asking for digitalmodel#1 returns example-target#2 (GitHub follows the move).
    rec = audit.classify(_issue(2, WRK_BODY, repo="vamseeachanta/example-target"),
                         repo="vamseeachanta/digitalmodel")
    assert rec["repo"] == "vamseeachanta/example-target"
    assert "transferred:vamseeachanta/example-target" in rec["flags"]


def test_audit_same_repo_has_no_transfer_flag():
    rec = audit.classify(_issue(13, WRK_BODY), repo="vamseeachanta/digitalmodel")
    assert rec["repo"] == "vamseeachanta/digitalmodel"
    assert not any(f.startswith("transferred") for f in rec["flags"])


def test_audit_human_body_and_null_body_are_not_drift():
    assert audit.classify(_issue(17, None)) is None
    assert audit.classify(_issue(17, "- [ ] human task\n")) is None


def _edits(*snaps):
    return {"userContentEdits": {"totalCount": len(snaps), "nodes": [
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
    issue.update(title="Example issue title", body=WRK_BODY)
    monkeypatch.setattr(recover, "gh_graphql", lambda o, n, num: issue)
    assert recover.main(["--repo", "o/r", "--issues", "14",
                         "--out", str(tmp_path)]) == 0
    import json
    summary = json.loads((tmp_path / "RECOVERY_SUMMARY.json").read_text())
    assert summary[0]["recovered"] is False
    assert summary[0]["original_blank"] is True
    cmds = (tmp_path / "RESTORE_COMMANDS.sh").read_text()
    assert '# gh issue edit 14 --repo o/r --body ""' in cmds


# --- follow-up to #7089 (after-merge read) ---------------------------------
import datetime as _dt  # noqa: E402
import json as _json  # noqa: E402

import numpy as _np  # noqa: E402
import pytest  # noqa: E402

_T = "2024-01-0{}T00:00:00Z".format
_REDACTED = "2025-01-01T00:00:00Z"


def _nodes(*specs):
    """specs: (diff, deletedAt) pairs, newest first."""
    return [{"editedAt": _T(i + 1), "deletedAt": d, "diff": s}
            for i, (s, d) in enumerate(specs)]


def _full(nodes, total=None):
    return {"userContentEdits": {
        "totalCount": len(nodes) if total is None else total, "nodes": nodes}}


def test_recover_redacted_middle_revision_is_not_a_blank_original():
    # The second reader's repro: stamp, redacted revision, blank creation.
    # The body before the stamp was deleted text, not a blank body.
    body, note = recover.pick_original(_full(_nodes(
        (WRK_BODY, None), (None, _REDACTED), (None, None))))
    assert body is None
    assert "redacted" in note


def test_recover_redacted_newest_revision_is_not_a_blank_original():
    body, note = recover.pick_original(_full(_nodes(
        (None, _REDACTED), (WRK_BODY, None), ("", None))))
    assert body is None
    assert "redacted" in note


def test_recover_any_node_without_deleted_at_claims_no_blank_original():
    nodes = _nodes((WRK_BODY, None), (None, None), (None, None))
    del nodes[1]["deletedAt"]
    body, _ = recover.pick_original(_full(nodes))
    assert body is None


def test_recover_human_text_behind_a_redacted_revision_names_it():
    # The human text is still the newest readable one; the note says so.
    body, note = recover.pick_original(_full(_nodes(
        (WRK_BODY, None), (None, _REDACTED), ("- [ ] human task\n", None))))
    assert body == "- [ ] human task\n"
    assert "redacted" in note


def test_recover_null_node_or_null_connection_does_not_crash():
    nodes = _nodes((WRK_BODY, None), (None, None))
    body, note = recover.pick_original(_full([nodes[0], None, nodes[1]]))
    assert body is None
    assert "missing" in note
    assert recover.pick_original({"userContentEdits": None}) == (
        None, "no edit history available")


def test_recover_numpy_integer_total_count_is_accepted():
    body, _ = recover.pick_original(
        _full(_nodes((WRK_BODY, None), (None, None)), total=_np.int64(2)))
    assert body == ""


@pytest.mark.parametrize("total", [
    float("nan"), float("inf"), True, _np.bool_(True), None, "2", 2.5,
    2 + 0j, -1, 1, _np.timedelta64(2), _dt.timedelta(2),
    _dt.datetime(2024, 1, 1), _np.ma.masked])
def test_recover_refuses_bad_total_count(total):
    # 1 is fewer than the two nodes returned: an inconsistent count.
    issue = _full(_nodes((WRK_BODY, None), (None, None)))
    issue["userContentEdits"]["totalCount"] = total
    with pytest.raises((TypeError, ValueError)):
        recover.pick_original(issue)


def test_recover_refuses_missing_total_count():
    issue = _full(_nodes((WRK_BODY, None), (None, None)))
    del issue["userContentEdits"]["totalCount"]
    with pytest.raises(TypeError):
        recover.pick_original(issue)


@pytest.mark.parametrize("field,value", [
    ("diff", float("nan")), ("diff", 3), ("diff", True), ("diff", b"x"),
    ("deletedAt", True), ("deletedAt", "yesterday"), ("deletedAt", 0),
    ("deletedAt", _np.datetime64("2025-01-01")),
    ("editedAt", None), ("editedAt", "t2"), ("editedAt", _np.bool_(False)),
    ("editedAt", _dt.datetime(2024, 1, 1))])
def test_recover_refuses_bad_node_fields(field, value):
    nodes = _nodes((WRK_BODY, None), (None, None))
    nodes[1][field] = value
    with pytest.raises((TypeError, ValueError)):
        recover.pick_original(_full(nodes))


def test_recover_main_records_a_refused_issue_and_goes_on(tmp_path, monkeypatch):
    bad = _full(_nodes((WRK_BODY, None), (None, None)), total=float("nan"))
    good = _full(_nodes((WRK_BODY, None), ("- [ ] human task\n", None)))
    for issue in (bad, good):
        issue.update(title="Example issue title", body=WRK_BODY)
    monkeypatch.setattr(recover, "gh_graphql",
                        lambda o, n, num: bad if num == 1 else good)
    assert recover.main(["--repo", "o/r", "--issues", "1,2",
                         "--out", str(tmp_path)]) == 0
    summary = _json.loads((tmp_path / "RECOVERY_SUMMARY.json").read_text())
    assert summary[0]["recovered"] is False
    assert summary[0]["note"].startswith("refused input:")
    assert summary[1]["recovered"] is True


def test_recover_main_blank_original_with_unstamped_live_body(
        tmp_path, monkeypatch):
    issue = _full(_nodes(("", None), (None, None)))
    issue.update(title="Example issue title", body="human text")
    monkeypatch.setattr(recover, "gh_graphql", lambda o, n, num: issue)
    recover.main(["--repo", "o/r", "--issues", "14", "--out", str(tmp_path)])
    cmds = (tmp_path / "RESTORE_COMMANDS.sh").read_text()
    assert "live body is not a WRK stamp" in cmds
    assert "uncomment to clear the WRK stamp" not in cmds
