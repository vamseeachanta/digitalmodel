"""OSS pilot: convergence guard around OpenFOAM triplets, cross-checked by pyGCS.

pyGCS is optional; the cross-check tests skip cleanly when it is absent.
"""

from __future__ import annotations

import dataclasses
import runpy
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/oss_pilots/openfoam_pygcs_crosscheck.py"


@pytest.fixture(scope="module")
def pilot():
    return runpy.run_path(str(SCRIPT), run_name="pilot")


def test_nasa_example_reproduces_published_values_without_pygcs(pilot):
    # NASA NPARC example: p = 1.786170, f_ext = 0.97130, GCI fine 0.103083 %.
    out = pilot["ours"](pilot["nasa_example"]())
    assert out["p"] == pytest.approx(1.786170, abs=5e-7, rel=0)
    assert out["f_ext"] == pytest.approx(0.97130, abs=5e-6, rel=0)
    assert out["gci_fine_pct"] == pytest.approx(0.103083, abs=5e-7, rel=0)


def test_vs01_triplet_matches_the_run_record(pilot):
    # docs/domains/cfd/runs/vs-01-cylinder-re100/README.md Table 5: St observed order 2.5,
    # extrapolated 0.1665 with the order capped at 2 (r = 1.5).
    st = next(t for t in pilot["vs01_triplets"]() if t.name.endswith("St"))
    out = pilot["ours"](st)
    assert out["p"] == pytest.approx(2.5, abs=0.05)
    f1, f2 = st.f[0], st.f[1]
    assert f1 + (f1 - f2) / (1.5**2 - 1) == pytest.approx(0.1665, abs=5e-5)


def test_guard_refuses_oscillatory_triplets(pilot):
    half_range = next(t for t in pilot["vs01_triplets"]() if "half range" in t.name)
    assert pilot["guard"](half_range)["verdict"] == "NOT_ESTABLISHED"


def test_guard_fails_time_step_not_refined_with_the_mesh(pilot):
    t = dataclasses.replace(pilot["vs01_triplets"]()[0], dt=(0.008, 0.008, 0.012))
    result = pilot["guard"](t)
    assert result["verdict"] == "FAIL"
    assert any("time-step ratio" in f for f in result["findings"])


def test_guard_fails_courant_above_limit(pilot):
    t = dataclasses.replace(pilot["vs01_triplets"]()[0], max_courant=(0.9, 1.2, 0.9))
    assert pilot["guard"](t)["verdict"] == "FAIL"


def test_guard_fails_above_target_gci(pilot):
    st = next(t for t in pilot["vs01_triplets"]() if t.name.endswith("St"))
    assert pilot["guard"](st, target_gci_pct=0.01)["verdict"] == "FAIL"


def test_script_runs_without_error(pilot, capsys):
    assert pilot["main"]([]) == 0
    assert "VS-01 mean Cd" in capsys.readouterr().out


def test_pygcs_agrees_on_equal_ratio_triplets(pilot):
    pytest.importorskip("pyGCS")
    for t in [pilot["nasa_example"](), *pilot["vs01_triplets"]()[:3]]:
        result = pilot["guard"](t)
        assert max(result["relative_difference"].values()) < 1e-9, t.name


def test_pygcs_order_capped_gci_is_three_times_the_study_value(pilot):
    # Order capped at 2 with safety factor 3 (pyGCS Oberkampf-Roy option) against the
    # run record's order-2, safety-factor-1.25 bound: St 0.39 % -> 0.94 %.
    pytest.importorskip("pyGCS")
    st = next(t for t in pilot["vs01_triplets"]() if t.name.endswith("St"))
    capped = pilot["pygcs"](st, oberkampf=True)
    assert capped["safety_factor"] == 3.0
    assert capped["gci_fine_pct"] == pytest.approx(0.39 * 3 / 1.25, abs=0.01)


def test_guard_flags_pygcs_disagreement_on_unequal_ratios(pilot):
    pytest.importorskip("pyGCS")
    result = pilot["guard"](pilot["unequal_ratio_example"]())
    assert result["ours"]["p"] == pytest.approx(1.7, rel=1e-9)
    assert result["verdict"] == "NOT_ESTABLISHED"
    assert any("disagree" in f for f in result["findings"])
