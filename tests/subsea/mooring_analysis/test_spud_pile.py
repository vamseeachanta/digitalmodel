"""Spud pile stiffness against hand-worked beam arithmetic."""

import math

import pytest

from digitalmodel.subsea.mooring_analysis.spud_pile import (
    RoundTube,
    Sourced,
    free_length_m,
    sensitivity,
    spud_response,
)

E = Sourced(2.0e8, "user-supplied steel modulus, kPa")
TUBE = RoundTube(0.5, 0.05)  # OD 0.5 m, wall 0.05 m: ID 0.4 m


def test_round_tube_section():
    # I = pi / 64 (0.5^4 - 0.4^4) = pi / 64 x 0.0369 = 1.811325e-3 m^4; Z = I / 0.25 = 7.245298e-3 m^3.
    assert TUBE.second_moment_m4 == pytest.approx(1.811325e-3, rel=1e-6)
    assert TUBE.section_modulus_m3 == pytest.approx(7.245298e-3, rel=1e-6)


def test_cantilever_stiffness_by_hand():
    # L = 10 m: k = 3 x 2e8 x 1.811325e-3 / 1000 = 1086.795 kN/m.
    r = spud_response(TUBE, 10.0, youngs_modulus=E, clearance=Sourced(0.05, "guide drawing"))
    assert r.stiffness_kn_per_m == pytest.approx(1086.795, rel=1e-6)
    # Nothing inside the 0.05 m clearance, either way.
    assert r.load_kn(0.05) == 0.0 and r.load_kn(-0.03) == 0.0
    # 0.15 m: 0.10 m of bend -> 108.6795 kN, signed with the movement.
    assert r.load_kn(0.15) == pytest.approx(108.6795, rel=1e-6)
    assert r.load_kn(-0.15) == pytest.approx(-108.6795, rel=1e-6)
    assert r.deflection_m(108.6795) == pytest.approx(0.15, rel=1e-6)
    # Moment at fixity F L = 1086.795 kN m, stress M / Z = 1086.795 / 7.245298e-3 = 150,000 kPa (150 MPa).
    assert r.moment_knm(108.6795) == pytest.approx(1086.795, rel=1e-6)
    assert r.stress_kpa(108.6795) == pytest.approx(1.5e5, rel=1e-5)
    # The load at an allowable stress of 150 MPa is the same 108.68 kN.
    assert r.load_at_stress_kn(1.5e5) == pytest.approx(108.6795, rel=1e-5)


def test_spring_table_is_piecewise_exact():
    r = spud_response(TUBE, 10.0, youngs_modulus=E, clearance=Sourced(0.05, "guide drawing"))
    table = r.spring_table(0.15)
    flat = [v for point in table for v in point]
    assert flat == pytest.approx([-0.15, -108.6795, -0.05, 0.0, 0.05, 0.0, 0.15, 108.6795], rel=1e-6)
    # No clearance: a straight line through the origin.
    tight = spud_response(TUBE, 10.0, youngs_modulus=E, clearance=Sourced(0.0, "guide drawing"))
    assert len(tight.spring_table(0.1)) == 3


def test_length_changes_with_tide_and_draft():
    fix = Sourced(3.0, "assumed, to be sourced")
    # Guide 4 m above the keel. Keel at level - draft. Mudline at -8 m. Level 0, draft 2: keel -2, guide +2,
    # 10 m above mud, L = 13 m. Level +1 (high tide) lifts the guide 1 m: L = 14 m. Draft 3 lowers it 1 m: 12 m.
    kw = dict(guide_height_above_keel_m=4.0, mudline_m=-8.0, fixity_depth=fix)
    assert free_length_m(draft_m=2.0, water_level_m=0.0, **kw) == pytest.approx(13.0)
    assert free_length_m(draft_m=2.0, water_level_m=1.0, **kw) == pytest.approx(14.0)
    assert free_length_m(draft_m=3.0, water_level_m=0.0, **kw) == pytest.approx(12.0)
    # k falls with the cube of the length: 13 m against 10 m is (10 / 13)^3 = 0.4552 of 1086.795 kN/m.
    k13 = spud_response(TUBE, 13.0, youngs_modulus=E, clearance=Sourced(0, "x")).stiffness_kn_per_m
    assert k13 == pytest.approx(1086.795 * (10 / 13) ** 3, rel=1e-6)
    with pytest.raises(ValueError, match="mudline"):
        free_length_m(guide_height_above_keel_m=1.0, draft_m=2.0, water_level_m=0.0, mudline_m=5.0, fixity_depth=fix)


def test_sensitivity_to_fixity_and_clearance():
    # Guide 7 m above the mud; fixity 3 or 4 m gives L = 10 or 11 m; clearance 0.05 or 0.10 m; guide moves 0.15 m.
    rows = sensitivity(
        TUBE, 7.0, youngs_modulus=E, fixity_depths_m=[3.0, 4.0], clearances_m=[0.05, 0.10], deflection_m=0.15
    )
    assert len(rows) == 4
    first = rows[0]  # fixity 3, clearance 0.05
    assert first.free_length_m == 10.0
    assert first.load_kn == pytest.approx(108.6795, rel=1e-6)
    last = rows[3]  # fixity 4, clearance 0.10: k = 3 x 2e8 x 1.811325e-3 / 1331 = 816.5 kN/m, 0.05 m bend
    assert last.stiffness_kn_per_m == pytest.approx(3 * 2e8 * 1.811325e-3 / 11**3, rel=1e-6)
    assert last.load_kn == pytest.approx(last.stiffness_kn_per_m * 0.05, rel=1e-9)
    # A deeper fixity or a wider gap always lowers the load.
    assert rows[0].load_kn > rows[1].load_kn and rows[0].load_kn > rows[2].load_kn


def test_inputs_need_a_source_and_sensible_values():
    with pytest.raises(ValueError, match="source"):
        Sourced(3.0, "")
    with pytest.raises(ValueError, match="positive"):
        spud_response(TUBE, 0.0, youngs_modulus=E, clearance=Sourced(0, "x"))
    with pytest.raises(ValueError, match="negative"):
        spud_response(TUBE, 10.0, youngs_modulus=E, clearance=Sourced(-0.1, "x"))
    with pytest.raises(ValueError, match="radius"):
        RoundTube(0.5, 0.25)
