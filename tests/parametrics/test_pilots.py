"""Offline per-solver parametric pilots (parametrics P0, #968)."""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.parametrics.pilots import (
    ansys_padeye_sweep,
    orcaflex_fowt_watch_circle_sweep,
    orcawave_depth_sweep,
)

REPO_ROOT = Path(__file__).resolve().parents[2]


def test_ansys_padeye_sweep_prepares_inp_per_case(tmp_path: Path):
    summary = ansys_padeye_sweep(
        tmp_path, thicknesses_mm=(30.0, 40.0, 50.0), hole_diameters_mm=(70.0, 90.0)
    )
    assert len(summary.results) == 6  # 3 x 2
    assert all(r.status == "prepared" for r in summary.results)
    for r in summary.results:
        inp = Path(r.notes)
        assert inp.is_file()
        assert "PLANE182" in inp.read_text()


def test_orcawave_depth_sweep_prepares_validated_specs(tmp_path: Path):
    summary = orcawave_depth_sweep(
        tmp_path, water_depths_m=(100.0, 250.0, 500.0), repo_root=REPO_ROOT
    )
    assert len(summary.results) == 3
    assert all(r.status == "prepared" for r in summary.results), [
        (r.case_id, r.notes) for r in summary.results
    ]
    for r in summary.results:
        spec = Path(r.notes)
        assert spec.is_file() and spec.name == "spec.yml"


def test_orcaflex_fowt_sweep_returns_real_results(tmp_path: Path):
    summary = orcaflex_fowt_watch_circle_sweep(watch_circle_radii_m=(15.0, 25.0, 35.0))
    assert len(summary.results) == 3
    assert all(r.status == "completed" for r in summary.results)
    # A larger watch circle tightens the governing bend -> higher MBR utilisation.
    ucs = [r.max_utilisation for r in summary.results]
    assert all(u is not None for u in ucs)
    assert ucs[0] < ucs[-1]
    # Critical case is the largest watch-circle radius.
    # At 35 m the span 225 m is below L - h = 230 m: the cable folds, the bend
    # radius is zero and the case stays the critical one (#4278 item 56).
    assert ucs[-1] == math.inf
    critical = summary.get_critical_case("max_utilisation")
    assert critical.parameters["watch_circle_radius"] == 35.0


def test_unswept_cable_limit():
    cable = dict(suspended_length=320, hang_off_elevation=90, nominal_horizontal_span=260, mbr_limit_m=10)
    row, = orcaflex_fowt_watch_circle_sweep(watch_circle_radii_m=[15], cable=cable).results
    assert row.max_utilisation == pytest.approx(10 / 6.014996)
    assert "passes=False" in row.notes


@pytest.mark.parametrize("inputs", [{"watch_circle_radii_m": "35"}, {"mbr_limits_m": [True]},
                                    {"cable": False}, {"cable": {}}])
def test_invalid_pilot_inputs(inputs):
    with pytest.raises((TypeError, ValueError)):
        orcaflex_fowt_watch_circle_sweep(**inputs)


def test_invalid_geometry_before_writing(tmp_path):
    with pytest.raises(ValueError):
        ansys_padeye_sweep(tmp_path, thicknesses_mm=[math.nan], hole_diameters_mm=[70])
    assert not list(tmp_path.iterdir())


def test_bend_margin_is_not_clearance():
    rows = orcaflex_fowt_watch_circle_sweep(watch_circle_radii_m=[15], mbr_limits_m=[4.5, 10]).results
    for row in rows:
        assert row.min_clearance_m is None
        margin = float(row.notes.split("mbr_margin_m=")[1])
        limit = row.parameters["mbr_limit_m"]
        assert margin == pytest.approx(limit / row.max_utilisation - limit, abs=1e-12)


def test_near_fold_radius():
    row, = orcaflex_fowt_watch_circle_sweep(watch_circle_radii_m=[29.9]).results
    # Grounded catenary at 230.1 m span, rise 90 m and length 320 m.
    radius = 4.5 / row.max_utilisation
    span = 320 - math.sqrt(90**2 + 180 * radius) + radius * math.acosh(1 + 90 / radius)
    assert span == pytest.approx(230.1, abs=1e-8)


def test_explicit_null_cable_is_refused():
    # #8944 review round 2, point 4: only omission selects the example cable.
    with pytest.raises(ValueError, match="cable is None"):
        orcaflex_fowt_watch_circle_sweep(watch_circle_radii_m=[15], cable=None)
    row, = orcaflex_fowt_watch_circle_sweep(watch_circle_radii_m=[15]).results
    assert row.max_utilisation == pytest.approx(4.5 / 6.014996)
