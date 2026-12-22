"""#1246: resolve_dff() DFF precedence for the riser-fatigue workflow.

Three behaviors, all fail-closed:
  * an explicit ``dff`` in settings wins (every existing config unchanged);
  * an absent ``dff`` resolves the cited DNV-OS-F201 default in-context (10.0);
  * an absent ``dff`` with no resolvable wiki RAISES — a pass/fail-driving
    input never silently defaults.
"""
from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.citations import CitationResolutionError
from digitalmodel.riser_fatigue.workflow import resolve_dff


def _fixture_repo_root() -> Path:
    """Vendored wiki fixture root (shared with the getter citation tests)."""
    return Path(__file__).resolve().parent.parent / "citations" / "fixtures"


def test_explicit_dff_wins_and_skips_the_wiki(tmp_path):
    # tmp_path has no wiki page; an explicit dff must never touch resolution.
    assert resolve_dff({"dff": 3.0}, repo_root=tmp_path) == 3.0


def test_explicit_dff_is_validated_positive():
    with pytest.raises(ValueError):
        resolve_dff({"dff": 0.0})
    with pytest.raises(ValueError):
        resolve_dff({"dff": -1.0})


def test_absent_dff_resolves_cited_default_in_context():
    assert resolve_dff({}, repo_root=_fixture_repo_root()) == 10.0


def test_absent_dff_standalone_raises(tmp_path):
    # No wiki page under repo_root => fail closed, not a silent default.
    with pytest.raises(CitationResolutionError) as exc:
        resolve_dff({}, repo_root=tmp_path)
    assert exc.value.code_id == "dnv-os-f201"


# -- #2742 item 3: DNV-OS-F201 DFF by safety class ---------------------------------


@pytest.mark.parametrize(
    ("safety_class", "expected"),
    [("low", 3.0), ("Normal", 6.0), ("HIGH", 10.0)],
)
def test_absent_dff_resolves_by_safety_class(safety_class, expected):
    # DNV-OS-F201 (2010) Sec.5: DFF 3 / 6 / 10 for Low / Normal / High safety class,
    # so the allowable damage is 0.333 / 0.167 / 0.100.
    settings = {"safety_class": safety_class}
    assert resolve_dff(settings, repo_root=_fixture_repo_root()) == expected


def test_unknown_safety_class_is_refused():
    with pytest.raises(ValueError, match="safety_class"):
        resolve_dff({"safety_class": "medium"}, repo_root=_fixture_repo_root())


def test_explicit_dff_wins_over_safety_class_and_is_listed_unused():
    from digitalmodel.riser_fatigue.input_keys import refuse_and_list

    settings = {"dff": 3.0, "safety_class": "high"}
    assert resolve_dff(settings, repo_root=_fixture_repo_root()) == 3.0
    not_used = refuse_and_list({"riser_fatigue": settings})
    assert [entry["input"] for entry in not_used] == ["riser_fatigue.safety_class"]
