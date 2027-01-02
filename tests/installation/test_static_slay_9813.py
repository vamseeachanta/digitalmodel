"""Static S-lay of a plain pipe on the beam solver (#9813).

Comparators, by class:
* closed-form: natural-catenary touchdown curvature w/H in deep water; D/(2R) on
  the stinger; empty-pipe submerged weight by hand.
* conservation: lay tension = horizontal stinger reactions + seabed anchor force.
* self-convergence: mesh size and stinger contact stiffness.
* archived-run: the committed lookup table (regression record only).
A published S-lay example with full inputs is not established (see the module).
"""

from __future__ import annotations

import csv
import math
import time
from pathlib import Path

import pytest

from digitalmodel.installation.pipelay.static_slay import (
    TABLE_SIZES_IN,
    TABLE_SMYS_PA,
    convergence_table,
    required_tension,
    static_slay,
    strain_spread,
    strain_table,
    submerged_weight,
)

ROOT = Path(__file__).resolve().parents[2]
TABLE = ROOT / "data" / "static_slay" / "strain_table.csv"

# 12.75 in x 0.625 in, X65-like SMYS, linear elastic unless stated.
PIPE = dict(outer_diameter_m=0.3239, wall_thickness_m=0.0159, smys_pa=450e6,
            stinger_radius_m=150.0, submerged_weight_n_per_m=1000.0)


def test_submerged_weight_by_hand():
    # 0.5 m OD, 0.02 m wall, no coating: steel pi/4 (0.25 - 0.2116) = 0.030159 m2,
    # displaced pi/4 0.25 = 0.196350 m2; (236.750 - 201.259) kg/m = 35.491 kg/m, x g.
    steel = math.pi / 4 * (0.25 - 0.46**2)
    outside = math.pi / 4 * 0.25
    expected = (steel * 7850 - outside * 1025) * 9.80665
    assert submerged_weight(outer_diameter_m=0.5, wall_thickness_m=0.02) == pytest.approx(
        expected, rel=1e-12)
    assert expected == pytest.approx(348.059, abs=0.001)


@pytest.mark.parametrize("depth, tension", [(300.0, 600e3), (1000.0, 1500e3), (2000.0, 2600e3)])
def test_sagbend_tends_to_catenary_touchdown_curvature(depth, tension):
    """|1 - kappa_max / (w/H)| <= lambda/a: the seabed boundary layer is lambda long."""
    r = static_slay(water_depth_m=depth, tension_n=tension, hardening_exponent=None,
                    seabed_stiffness_n_per_m2=2e7, **PIPE)
    closed = 1000.0 / (r.catenary_parameter_m * 1000.0) * PIPE["outer_diameter_m"] / 2
    ratio = r.bending_length_m / r.catenary_parameter_m
    assert ratio < 0.04
    assert abs(1 - r.sagbend_strain / closed) <= ratio
    assert r.sagbend_strain < closed  # approached from below


def test_overbend_tends_to_stinger_curvature():
    r = static_slay(water_depth_m=1000.0, tension_n=1500e3, hardening_exponent=None, **PIPE)
    on_arc = PIPE["outer_diameter_m"] / 2 / PIPE["stinger_radius_m"]
    # Unsupported string between contacts has curvature 1/R + w/T: the extra w/T
    # part is at most 1000/1.5e6 * R = 10 % of 1/R here; the pipe sits within it.
    assert on_arc <= r.overbend_strain <= on_arc * (1 + 1000.0 / 1500e3 * 150.0)


@pytest.mark.parametrize("depth, tension", [(100.0, 300e3), (1000.0, 1500e3)])
def test_horizontal_equilibrium_closes(depth, tension):
    r = static_slay(water_depth_m=depth, tension_n=tension, **PIPE)
    assert abs(r.equilibrium_residual_n) <= 1e-4 * tension
    # Tension at touchdown equals the catenary horizontal tension T - w h.
    assert r.bottom_tension_n == pytest.approx(tension - 1000.0 * (depth + 10.0), rel=2e-3)


def test_mesh_and_contact_convergence():
    rows = convergence_table(water_depth_m=100.0, tension_n=300e3, **PIPE)
    ref = next(r for r in rows if r["fine_m"] == 0.5 and r["contact_scale"] == 1.0)
    fine = next(r for r in rows if r["fine_m"] == 0.25)
    for key in ("overbend_strain", "sagbend_strain"):
        assert fine[key] == pytest.approx(ref[key], rel=0.01)  # 1 % on halving the mesh
    for r in rows:
        if r["contact_scale"] != 1.0:
            assert r["overbend_strain"] == pytest.approx(ref["overbend_strain"], rel=0.01)
            assert r["sagbend_strain"] == pytest.approx(ref["sagbend_strain"], rel=1e-4)


def test_sagbend_strain_falls_with_tension_and_required_tension_meets_limit():
    low = static_slay(water_depth_m=100.0, tension_n=250e3, **PIPE)
    high = static_slay(water_depth_m=100.0, tension_n=500e3, **PIPE)
    assert high.sagbend_strain < low.sagbend_strain
    out = required_tension(sagbend_strain_limit=7e-4, overbend_strain_limit=2e-3,
                           water_depth_m=100.0, **PIPE)
    assert out["sagbend_strain"] <= 7e-4
    below = static_slay(water_depth_m=100.0, tension_n=out["tension_n"] * 0.99, **PIPE)
    assert below.sagbend_strain > 7e-4
    assert out["overbend_ok"] is True


def test_required_tension_reports_overbend_that_tension_cannot_fix():
    out = required_tension(sagbend_strain_limit=7e-4, overbend_strain_limit=5e-4,
                           water_depth_m=100.0, **PIPE)
    assert out["overbend_ok"] is False and "stinger radius" in out["warning"]


def test_short_stinger_reports_tip_contact():
    r = static_slay(water_depth_m=100.0, tension_n=300e3, stinger_exit_angle_deg=30.0, **PIPE)
    assert r.pipe_lifts_off_before_tip is False
    assert r.tip_strain > PIPE["outer_diameter_m"] / 2 / PIPE["stinger_radius_m"]
    assert any("stinger tip" in w for w in r.warnings)
    long = static_slay(water_depth_m=100.0, tension_n=300e3, stinger_exit_angle_deg=60.0, **PIPE)
    assert long.pipe_lifts_off_before_tip is True


def test_geometry_is_consistent():
    r = static_slay(water_depth_m=100.0, tension_n=300e3, **PIPE)
    # Lift-off arc = R x departure angle on a continuous arc.
    assert r.lift_off_arc_m == pytest.approx(
        PIPE["stinger_radius_m"] * math.radians(r.departure_angle_deg), abs=1.0)
    assert r.suspended_length_m > 110.0  # at least the height below the lift-off point
    assert r.touchdown_distance_m > 0 and r.warnings == ()
    assert set(r.as_dict()) >= {"overbend_strain", "sagbend_strain", "limits"}


def test_one_case_runs_under_one_second():
    static_slay(water_depth_m=100.0, tension_n=300e3, **PIPE)  # warm the moment table
    best = math.inf
    for _ in range(3):
        start = time.perf_counter()
        static_slay(water_depth_m=1000.0, tension_n=1500e3, **PIPE)
        best = min(best, time.perf_counter() - start)
    assert best < 1.0


def test_spread_around_the_users_point():
    rows = strain_spread(tension_n=300e3, water_depth_m=100.0, **PIPE)
    assert len(rows) == 9
    centre = rows[4]
    assert centre["tension_n"] == 300e3 and centre["water_depth_m"] == 100.0
    more = [r for r in rows if r["water_depth_m"] == 100.0 and r["tension_n"] > 300e3][0]
    assert more["sagbend_strain"] < centre["sagbend_strain"]


@pytest.mark.parametrize("bad", [
    dict(tension_n=-1.0), dict(water_depth_m=0.0), dict(stinger_radius_m=float("nan")),
])
def test_bad_inputs_refused(bad):
    args = dict(water_depth_m=100.0, tension_n=300e3, **PIPE)
    args.update(bad)
    with pytest.raises((ValueError, TypeError)):
        static_slay(**args)


def test_tension_below_column_weight_refused():
    with pytest.raises(ValueError, match="does not exceed the weight"):
        static_slay(water_depth_m=100.0, tension_n=100e3, **PIPE)


def test_committed_table_matches_a_fresh_solve():
    """archived-run: regression record of the solver, not a validation."""
    with TABLE.open() as fh:
        rows = list(csv.DictReader(fh))
    assert len(rows) == len(TABLE_SIZES_IN) * 5 * 4
    fresh = strain_table(sizes_in=((12.75, 0.625),), depths_m=(200.0,), tension_factors=(2.0,))
    row = next(r for r in rows if float(r["od_in"]) == 12.75
               and float(r["water_depth_m"]) == 200.0 and float(r["tension_factor"]) == 2.0)
    for key in ("overbend_strain_pct", "sagbend_strain_pct", "tension_kn"):
        assert float(row[key]) == pytest.approx(fresh[0][key], rel=1e-3)
    assert TABLE_SMYS_PA == pytest.approx(448.159e6, rel=1e-5)
