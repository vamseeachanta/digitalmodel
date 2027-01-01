"""OSS pilot: cfdverify cross-check of the least-squares grid uncertainty.

cfdverify is optional; the tests that need it skip cleanly when it is absent.
Published values: ITTC 7.5-03-01-01 Rev 05 (2024), Tables 3 and 5, as pinned in
tests/verification/test_verification_uncertainty.py and
docs/domains/cfd/numerical-uncertainty.md, Table 3.
"""

from __future__ import annotations

import runpy
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/oss_pilots/openfoam_cfdverify_eh_crosscheck.py"


@pytest.fixture(scope="module")
def pilot():
    return runpy.run_path(str(SCRIPT), run_name="pilot")


@pytest.fixture(scope="module")
def with_cfdverify(pilot):
    pytest.importorskip("cfdverify")
    if not pilot["cfdverify_available"]():
        pytest.skip(f"cfdverify {pilot['VERSION']} is not the installed version")
    return {row["case"]: row for row in pilot["rows"]()}


def test_repository_values_match_the_published_rules_column(pilot):
    # numerical-uncertainty.md Table 3, "Rules of Table 2" column.
    expected = {"JBC CF": 0.0116, "JBC CT": 0.0271, "KCS CF": 0.2686, "KCS CT": 0.5006}
    cases = pilot["cases"]()
    for name, u in expected.items():
        assert pilot["repository"](*cases[name])["uncertainty"] == pytest.approx(u, abs=6e-5)


def test_manufactured_power_law_is_exact_in_the_repository(pilot):
    h, f = pilot["cases"]()["MMS f = 1 + 0.05 h^1.6"]
    ours = pilot["repository"](h, f)
    assert ours["order"] == pytest.approx(1.6, abs=1e-6)
    assert ours["phi0"] == pytest.approx(1.0, abs=1e-9)
    # Fs 1.25 times the exact error 0.05 at the finest grid.
    assert ours["uncertainty"] == pytest.approx(0.0625, rel=1e-6)


def test_without_cfdverify_the_script_runs_and_reports_absence(pilot, monkeypatch, capsys):
    monkeypatch.setitem(pilot["main"].__globals__, "cfdverify_available", lambda: False)
    assert pilot["main"]([]) == 0
    assert "available: False" in capsys.readouterr().out


@pytest.mark.parametrize(
    "case",
    [
        "MMS f = 1 + 0.05 h^1.6",
        "MMS f = 1 + 0.02 h + 0.01 h^2",
        "JBC CF",
        "Sloshing frequency, 5 grids",
    ],
)
def test_cfdverify_agrees_within_five_percent(with_cfdverify, case):
    assert with_cfdverify[case]["verdict"] == "AGREE"


def test_jbc_total_disagreement_is_reported_not_averaged(with_cfdverify):
    row = with_cfdverify["JBC CT"]
    assert row["verdict"] == "NOT_ESTABLISHED"
    assert row["rel_difference"] > 0.10
    assert "reason" in row


def test_cfdverify_uncertainty_depends_on_the_unit_of_h(pilot, with_cfdverify):
    u = pilot["unit_dependence"]("KCS CF")
    assert u["h_normalised"] / u["h_as_given"] > 2.5


def test_cfdverify_weighted_sigma_is_understated(pilot, with_cfdverify):
    h, f = pilot["cases"]()["JBC CF"]
    assert pilot["weighted_sigma"](h, f)["ratio"] > 4


def test_reusable_entry_point_runs_the_pilot(capsys):
    wrapper = runpy.run_path(str(ROOT / "scripts/reusable/cfdverify_eh_crosscheck.py"), run_name="w")
    assert wrapper["main"]([]) == 0
    assert "JBC CF" in capsys.readouterr().out
