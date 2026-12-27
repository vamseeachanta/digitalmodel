"""Rigid-pile resistance components: hand values and refused inputs (#7103).

All inputs are synthetic. C1/C2/C3, K, delta, friction knots, bearing pressures
and weights are caller values chosen for clean arithmetic, not code values.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.geotechnical.pile_resistance import (
    AxialInputs,
    FrictionCurve,
    PileSection,
    ResistanceNode,
    SandPoint,
    axial_components,
    capped_sand_friction,
    cohesive_friction_from_curve,
    rigid_pile_response,
    sand_lateral_resistance,
)

NODES = ((0.0, 5.0), (2.0, 10.0), (4.0, 10.0), (6.0, 10.0))


def test_sand_lateral_hand_value():
    """(3 x 5 + 2 x 2) x 50 = 950 kN/m; 40 x 2 x 50 = 4000 kN/m; min 950."""
    r = sand_lateral_resistance(SandPoint(5.0, 2.0, 50.0, 3.0, 2.0, 40.0))
    assert (r.shallow_kn_m, r.deep_kn_m, r.ultimate_kn_m) == (950.0, 4000.0, 950.0)


def test_capped_friction_and_curve_hand_values():
    """0.8 tan 30 deg x 100 = 46.188 kPa < 50; x 200 = 92.376 capped to 50."""
    assert capped_sand_friction(100.0, 30.0, 0.8, 50.0) == pytest.approx(
        0.8 * math.tan(math.radians(30.0)) * 100.0, rel=1e-12)
    assert round(capped_sand_friction(100.0, 30.0, 0.8, 50.0), 3) == 46.188
    assert capped_sand_friction(200.0, 30.0, 0.8, 50.0) == 50.0
    curve = FrictionCurve(((0.0, 0.0), (50.0, 25.0), (100.0, 40.0)))
    assert cohesive_friction_from_curve(75.0, curve) == pytest.approx(32.5, rel=1e-12)


def test_rigid_pile_hand_value():
    """H = (5 x 4 + 10 x 2 + 10 x 0 + 10 x 2) / (4 - 1) = 20 kN."""
    nodes = tuple(ResistanceNode(z, f) for z, f in NODES)
    r = rigid_pile_response(nodes, top_depth_m=0.0, load_depth_m=1.0, pivot_depth_m=4.0)
    assert r.capacity_kn == 20.0
    assert r.forward_moment_kn_m == (-5.0, 5.0, 35.0, 85.0)
    assert r.reversal_flags == (0, 0, 0, 1)
    assert r.force_residual_kn == -5.0
    assert r.moment_residual_kn_m == -15.0  # 5(-1) + 10(1) + 10(3) - 10(5)


def test_axial_components_hand_values():
    """D 2 m, wall 0.05 m: Di 1.9 m, inner disk pi 0.95^2, steel pi (1 - 0.95^2)."""
    r = axial_components(PileSection(2.0, 0.05, 0.0, 0.0),
                         AxialInputs(5000.0, 2000.0, 3000.0, 500.0, 1000.0))
    inner = math.pi * 0.95**2
    steel = math.pi * (1.0 - 0.95**2)
    internal = 5000.0 * 0.95
    full = 2000.0 * math.pi
    annulus = 3000.0 * steel
    for got, want in (
        (r.internal_friction_kn, internal), (r.full_base_bearing_kn, full),
        (r.annulus_bearing_kn, annulus), (r.open_end_bearing_kn, internal + annulus),
        (r.closed_compression_kn, 5000.0 + full - 500.0),
        (r.open_compression_kn, 5000.0 + internal + annulus - 500.0),
        (r.uplift_kn, 5000.0 + 500.0 + 1000.0),
        (r.installation_resistance_kn, 5000.0 + internal + annulus),
        (r.suction_differential_kpa, (5000.0 + internal + annulus - 500.0) / inner),
    ):
        assert got == pytest.approx(want, rel=1e-12)


@pytest.mark.parametrize("call", [
    lambda: SandPoint(10**400, 1.0, 1.0, 1.0, 1.0, 1.0),
    lambda: capped_sand_friction(10**400, 30.0, 1.0, 1.0),
    lambda: FrictionCurve(((0.0, 0.0), (10**400, 1.0))),
    lambda: ResistanceNode(1.0, 10**400),
    lambda: PileSection(2.0, 0.05, 10**400, 0.0),
    lambda: AxialInputs(1.0, 1.0, 1.0, 1.0, 10**400),
    lambda: rigid_pile_response((ResistanceNode(0.0, 1.0), ResistanceNode(1.0, 1.0)),
                                top_depth_m=10**400, load_depth_m=-1.0, pivot_depth_m=1.0),
], ids=["sand_point", "capped", "curve", "node", "section", "axial", "top_depth"])
def test_f11_integer_too_large_for_float_is_refused_with_value_error(call):
    with pytest.raises(ValueError, match="finite"):
        call()


def test_f12_plain_tuples_are_refused_with_value_error():
    with pytest.raises(ValueError, match="ResistanceNode"):
        rigid_pile_response(((0.0, 1.0), (1.0, 1.0)), top_depth_m=0.0,
                            load_depth_m=-1.0, pivot_depth_m=1.0)


def test_f13_overflowing_results_are_refused():
    with pytest.raises(ValueError, match="overflow"):
        sand_lateral_resistance(SandPoint(1e308, 1.0, 1e308, 1.0, 1.0, 1.0))
    with pytest.raises(ValueError, match="overflow"):  # int inputs (#7327 after-merge read)
        sand_lateral_resistance(SandPoint(10**200, 1, 10**200, 1, 1, 1))
    with pytest.raises(ValueError, match="overflow"):
        rigid_pile_response((ResistanceNode(0.0, 1e308), ResistanceNode(1.0, 1e308)),
                            top_depth_m=0.0, load_depth_m=-1.0, pivot_depth_m=1.0)
    with pytest.raises(ValueError, match="overflow"):
        axial_components(PileSection(2.0, 0.05, 0.0, 0.0),
                         AxialInputs(1e308, 1e308, 1.0, 1.0, 1.0))
