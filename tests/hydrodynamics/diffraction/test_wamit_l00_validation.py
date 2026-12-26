"""Tests for the L00 WAMIT validation runner (#1701), using synthetic results."""
from __future__ import annotations

import numpy as np

from digitalmodel.hydrodynamics.diffraction import wamit_l00_validation as v
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DOF, AddedMassSet, DampingSet, DiffractionResults, FrequencyData,
    HeadingData, HydrodynamicMatrix, RAOComponent, RAOSet,
)

FREQS = np.linspace(0.2, 2.0, 10)


def _freq():
    return FrequencyData(values=FREQS, periods=2 * np.pi / FREQS, count=FREQS.size,
                         min_freq=FREQS[0], max_freq=FREQS[-1])


def _results(am=1.0, dp=1.0, rao=1.0):
    fd, hd = _freq(), HeadingData(values=np.array([0.0]), count=1,
                                  min_heading=0.0, max_heading=0.0)
    comps = {d.name.lower(): RAOComponent(
        dof=d, magnitude=np.full((FREQS.size, 1), rao) * (1 + FREQS[:, None] / 10),
        phase=np.zeros((FREQS.size, 1)), frequencies=fd, headings=hd, unit="")
        for d in DOF}
    mats = lambda t, s: [HydrodynamicMatrix(np.eye(6) * s * (1 + f / 10), float(f), t, {})
                         for f in FREQS]
    return DiffractionResults(
        vessel_name="t", analysis_tool="x", water_depth=100.0,
        raos=RAOSet(vessel_name="t", analysis_tool="x", water_depth=100.0,
                    created_date="", **comps),
        added_mass=AddedMassSet("t", "x", 100.0, mats("added_mass", am), fd, ""),
        damping=DampingSet("t", "x", 100.0, mats("damping", dp), fd, ""))


def test_identical_results_pass():
    r = v.compare_results("2.1", _results(), _results())
    assert r.status == v.PASS
    assert len(r.rows) == 18
    assert all(d.deviation_pct == 0.0 for d in r.rows)


def test_tolerance_bands_per_quantity():
    # added mass +3 % fails (2 % band); damping +3 % passes (5 % band)
    r = v.compare_results("2.1", _results(am=1.03, dp=1.03), _results())
    by = {(d.quantity, d.dof): d for d in r.rows}
    assert by[("added_mass", "surge")].status == v.FAIL
    assert by[("damping", "surge")].status == v.PASS
    assert by[("added_mass", "surge")].deviation_pct == pytest_approx(3.0)
    assert r.status == v.FAIL


def test_override_band():
    bands = v.ToleranceBands(overrides={"added_mass:surge": 4.0})
    r = v.compare_results("2.1", _results(am=1.03), _results(), bands)
    d = next(x for x in r.rows if x.quantity == "added_mass" and x.dof == "surge")
    assert d.status == v.PASS and d.tolerance_pct == 4.0


def test_missing_data_not_established():
    assert v.compare_results("2.1", _results(), None).status == v.NOT_ESTABLISHED
    assert v.compare_results("2.1", None, _results()).status == v.NOT_RUN


def test_zero_reference_is_null():
    r = v.compare_results("3.1", _results(rao=0.0), _results(rao=0.0))
    rao = [d for d in r.rows if d.quantity == "rao"]
    assert all(d.status == v.NULL for d in rao)


def test_runner_batches_and_writes_reports(tmp_path):
    base = tmp_path / "cases"
    for c in ("2.1", "2.2"):
        (base / c).mkdir(parents=True)
        (base / c / "spec.yml").write_text("x: 1")
    calls = []

    def solve(specs, out):
        calls.append(list(specs))
        return {str(p): _results(am=1.03 if p.parent.name == "2.2" else 1.0)
                for p in specs}

    res = v.run_l00_validation(
        base, tmp_path / "out", case_ids=("2.1", "2.2", "2.3"), solve=solve,
        reference_loader=lambda d: _results() if d.name != "2.3" else None)
    assert len(calls) == 1 and len(calls[0]) == 2  # one batch submission
    st = {r.case_id: r.status for r in res}
    assert st == {"2.1": v.PASS, "2.2": v.FAIL, "2.3": v.NOT_RUN}
    md = (tmp_path / "out" / "validation_report.md").read_text()
    assert "| 2.2 | FAIL |" in md and "added_mass" in md
    assert "<html" in (tmp_path / "out" / "validation_report.html").read_text()


def test_dry_run_does_not_solve(tmp_path):
    (tmp_path / "2.1").mkdir()
    (tmp_path / "2.1" / "spec.yml").write_text("x: 1")
    res = v.run_l00_validation(tmp_path, tmp_path / "o", case_ids=("2.1",),
                               solve=lambda *a: 1 / 0, dry_run=True)
    assert res[0].status == v.NOT_RUN


def test_real_l00_case_dirs_present():
    from pathlib import Path
    base = Path(__file__).resolve().parents[3] / v.DEFAULT_BASE_DIR
    assert all((base / c / "spec.yml").exists() for c in v.L00_CASE_IDS)


def pytest_approx(x):
    import pytest
    return pytest.approx(x, rel=1e-6)


def test_zero_overlap_uses_full_reference_peak():
    row = v._compare_series("damping", "surge", FREQS[:-1], [1000]*9,
                            FREQS, [0]*9 + [1000], v.ToleranceBands())
    assert row.status == v.FAIL
    assert row.deviation_pct == 100


def test_nonfinite_heading_cannot_match():
    calc = _results()
    calc.raos.surge.headings.values = np.array([0, np.nan])
    surge = calc.raos.surge
    surge.magnitude = np.column_stack([8 * surge.magnitude, surge.magnitude])
    case = v.compare_results("2.1", calc, _results())
    row = next(r for r in case.rows if r.quantity == "rao" and r.dof == "surge")
    assert row.status == v.NOT_ESTABLISHED


def test_compare_radians_with_degrees():
    calc, ref = _results(rao=0.01), _results(rao=0.01)
    calc.raos.roll.unit, ref.raos.roll.unit = "rad/m", "deg/m"
    case = v.compare_results("2.1", calc, ref)
    row = next(r for r in case.rows if r.quantity == "rao" and r.dof == "roll")
    assert row.status == v.FAIL
    assert row.deviation_pct == pytest_approx(5629.57795)
