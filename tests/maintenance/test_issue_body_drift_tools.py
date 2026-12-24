"""Tests for the #690 audit and recovery helpers (no network)."""
import importlib.util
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
    "## WRK-023: Property GIS development timeline\n\n"
    "**Status:** done | **Priority:** medium\n"
)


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
