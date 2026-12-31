"""Semisubmersible stability from geometry (#5464, PRO-135).

Inputs are the invented example of the module, not a real unit. Upright numbers are checked
by hand; the flooded case is checked against a wall-sided box with a closed solution.
"""

import copy
import math

import pytest

from digitalmodel.naval_architecture.compartment_flooding import box_body
from digitalmodel.naval_architecture.semisub_stability import (
    EXAMPLE_INPUT, FloodedSpace, SemiInput, flooded_equilibrium, semisub_stability)

RHO = 1.025


def _example(**changes):
    data = copy.deepcopy(EXAMPLE_INPUT)
    data.update(changes)
    return SemiInput.from_dict(data)


def test_upright_ring_pontoon_by_hand():
    r = semisub_stability(_example())
    # Ring pontoon: two 72 x 12 x 8 m side pontoons, two 12 x 48 x 8 m cross pontoons;
    # four 12 x 12 m columns from 8 m to the 20 m draft.
    v_pontoon = 2 * 72 * 12 * 8 + 2 * 12 * 48 * 8  # 23,040 m3
    v_columns = 4 * 12 * 12 * (20 - 8)  # 6,912 m3
    v = v_pontoon + v_columns
    assert r.volume_m3 == pytest.approx(29_952.0, rel=1e-12) == pytest.approx(v)
    assert r.displacement_t == pytest.approx(RHO * v, rel=1e-12)  # 30,700.8 t
    assert r.waterplane_area_m2 == pytest.approx(4 * 144.0, rel=1e-12)
    kb = (v_pontoon * 4.0 + v_columns * 14.0) / v
    assert r.kb_m == pytest.approx(kb, rel=1e-12)  # 6.3077 m
    i = 4 * (12 * 12**3 / 12 + 144 * 30**2)  # 525,312 m4, both axes
    assert r.bm_trans_m == pytest.approx(i / v, rel=1e-12)  # 17.538 m
    assert r.bm_long_m == pytest.approx(i / v, rel=1e-12)

    # Ballast: 30,700.8 - 23,000 = 7,700.8 t in eight 16 x 11 x 7 m tanks, 98 % usable.
    b = r.ballast
    tank_t = 16 * 11 * 7 * 0.98 * RHO
    assert b.required_t == pytest.approx(RHO * v - 23_000.0, rel=1e-12)
    assert b.usable_t == pytest.approx(8 * tank_t, rel=1e-12)
    assert b.usable_with_one_unavailable_t == pytest.approx(7 * tank_t, rel=1e-12)  # 8,662.8 t
    assert b.sufficient_with_one_unavailable
    fill = b.required_t / (8 * tank_t)
    assert b.fill_fraction == pytest.approx(fill, rel=1e-12)  # 0.7778
    assert b.ballast_kg_m == pytest.approx(0.5 + 0.5 * 7 * 0.98 * fill, rel=1e-12)
    kg = (23_000 * 24.0 + b.required_t * b.ballast_kg_m) / (RHO * v)
    assert r.kg_m == pytest.approx(kg, rel=1e-12)
    fsc = 8 * RHO * 16 * 11**3 / 12 / (RHO * v)  # slack tanks, b = 11 m across
    assert r.free_surface_correction_m == pytest.approx(fsc, rel=1e-12)  # 0.474 m
    fsc_long = 8 * RHO * 11 * 16**3 / 12 / (RHO * v)  # 16 m along x
    assert r.free_surface_correction_long_m == pytest.approx(fsc_long, rel=1e-12)  # 1.003 m
    assert r.gm_trans_m == pytest.approx(kb + i / v - kg - fsc, rel=1e-12)  # 4.598 m
    assert r.gm_long_m == pytest.approx(kb + i / v - kg - fsc_long, rel=1e-12)  # 4.069 m
    assert r.notes == ()
    assert "no class rule" in r.limits[0]


def test_upright_twin_pontoon_by_hand():
    r = semisub_stability(_example(pontoon="twin", tanks=[], weight_t=26_000.0, kg_m=12.0,
                                   compartments=[]))
    v_pontoon = 2 * 72 * 12 * 8
    v = v_pontoon + 4 * 144 * 12
    assert r.volume_m3 == pytest.approx(v, rel=1e-12)
    kb = (v_pontoon * 4.0 + 6912 * 14.0) / v
    assert r.kb_m == pytest.approx(kb, rel=1e-12)
    assert r.gm_trans_m == pytest.approx(kb + 525_312 / v - 12.0, rel=1e-12)
    # 26,000 t is more than the 24,252 t displacement: stated, not hidden.
    assert r.ballast.required_t < 0 and "exceeds the displacement" in r.notes[0]


def test_one_pontoon_void_flooded_heel_and_sinkage():
    r = semisub_stability(_example())
    (f,) = r.flooded
    # A 2 x 12 x 8 m void, 95 % permeable, wholly below the waterline: parallel sinkage
    # 0.95 x 192 / 576 = 0.3167 m with the column waterplane unchanged.
    assert f.flooded_volume_m3 == pytest.approx(0.95 * 192.0, rel=1e-9)
    assert f.draft_m == pytest.approx(20.0 + 0.95 * 192.0 / 576.0, abs=1e-6)
    assert f.equilibrium_heel_deg < 0  # toward port, where the void is
    assert abs(f.equilibrium_heel_deg) == pytest.approx(2.2217, abs=1e-3)
    assert f.small_angle_heel_deg == pytest.approx(abs(f.equilibrium_heel_deg), rel=0.05)
    assert f.small_angle_differs_more_than_5pct is False


def _wall_sided_heel(gm, bm, e):
    """Root of tan(phi) (GM + BM tan^2(phi) / 2) = e (wall-sided formula)."""
    lo, hi = 0.0, 1.5
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid * (gm + 0.5 * bm * mid**2) < e:
            lo = mid
        else:
            hi = mid
    return math.degrees(math.atan(0.5 * (lo + hi)))


def test_flooded_box_matches_the_closed_wall_sided_solution():
    """Box 100 x 20 x 12 m at 6 m draft, KG 6 m; the port 1 m strip floods over its full
    length and depth (permeability 1). What floats is a 19 m wide box centred 0.5 m to
    starboard, with G 0.5 m to port of it:
        T' = 12,000 / (100 x 19) = 6.3158 m, KB' = T'/2, BM' = 19^2 / (12 T') = 4.7632 m,
        GM' = KB' + BM' - KG = 1.9211 m, and tan(phi) (GM' + BM' tan^2(phi) / 2) = 0.5.
    Wall-sided while the deck edge stays dry and the bilge immersed (checked below)."""
    hull = box_body((0.0, 100.0), (-10.0, 10.0), (0.0, 12.0))
    disp = RHO * 100 * 20 * 6
    space = FloodedSpace("port strip", (0.0, 100.0), (9.0, 10.0), (0.0, 12.0), permeability=1.0)
    f = flooded_equilibrium(hull, space, disp, lcg_from_ap_m=50.0, kg_fluid_m=6.0, x_ap=0.0,
                            lpp=100.0, rho_t_m3=RHO)
    t2 = 12_000 / (100 * 19)
    bm2 = 19**2 / (12 * t2)
    gm2 = t2 / 2 + bm2 - 6.0
    phi = _wall_sided_heel(gm2, bm2, 0.5)
    assert phi == pytest.approx(13.635, abs=1e-3)
    tan = math.tan(math.radians(phi))
    assert t2 + 9.5 * tan < 12.0 and t2 - 9.5 * tan > 0.0  # wall-sided range holds
    assert f.equilibrium_heel_deg == pytest.approx(-phi, abs=1e-6)  # to port
    # At 13.6 deg the small-angle (added-weight) heel is more than 5 % away, and says so.
    assert f.small_angle_differs_more_than_5pct is True
    assert "more than 5 %" in f.note


def _cross_pontoon_trim_by_hand(kg, fsc_long):
    """Forward cross-pontoon void x 24..36, y -5..5, z 0..8 m, 95 % permeable, in the example
    ring (#6198). Lost buoyancy v = 912 m3 at x_f = 30 m sinks the hull v / 576 m; the column
    waterplane is unchanged, so BM_L = 525,312 / 29,952 m, and with the waterline in the
    wall-sided columns tan(theta) (GM_L' + BM_L tan^2(theta) / 2) = v x_f / V, with
    GM_L' = KB' + BM_L - KG - FSC_L. Trim over the 72 m length, negative by the head."""
    v_lost, x_f, vol, area = 0.95 * 12 * 10 * 8, 30.0, 29_952.0, 576.0
    draft = 20.0 + v_lost / area
    v_cols = area * (draft - 8.0)
    kb = ((23_040 - v_lost) * 4.0 + v_cols * 0.5 * (8.0 + draft)) / vol
    bm = 4 * (12 * 12**3 / 12 + 144 * 30**2) / vol
    gm = kb + bm - kg - fsc_long
    lo, hi = 0.0, 1.0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid * (gm + 0.5 * bm * mid**2) < v_lost * x_f / vol:
            lo = mid
        else:
            hi = mid
    tan = 0.5 * (lo + hi)
    assert 8.0 < draft - 36.0 * tan and draft + 36.0 * tan < 36.0  # wall-sided range holds
    return -72.0 * tan


_CROSS_VOID = {"name": "fwd cross pontoon void", "x_m": (24.0, 36.0), "y_m": (-5.0, 5.0),
               "z_m": (0.0, 8.0), "permeability": 0.95}


def test_flooded_trim_uses_the_longitudinal_free_surface_correction():
    """#6198: the damaged trim takes FSC_L, not the transverse FSC_T (8.9 % low before)."""
    r = semisub_stability(_example(compartments=[_CROSS_VOID]))
    (f,) = r.flooded
    v = 29_952.0
    fill = (RHO * v - 23_000.0) / (8 * 16 * 11 * 7 * 0.98 * RHO)
    kg = (23_000 * 24.0 + (RHO * v - 23_000.0) * (0.5 + 0.5 * 7 * 0.98 * fill)) / (RHO * v)
    fsc_t = 8 * 16 * 11**3 / 12 / v
    fsc_l = 8 * 11 * 16**3 / 12 / v
    assert (fsc_t, fsc_l) == (pytest.approx(0.4740, abs=1e-4), pytest.approx(1.0028, abs=1e-4))
    hand = _cross_pontoon_trim_by_hand(kg, fsc_l)
    assert hand == pytest.approx(-13.4596, abs=1e-4)
    assert _cross_pontoon_trim_by_hand(kg, fsc_t) == pytest.approx(-12.2631, abs=1e-4)  # old
    assert f.trim_by_stern_m == pytest.approx(hand, rel=1e-6)
    assert f.equilibrium_heel_deg == pytest.approx(0.0, abs=1e-6)  # on the centreline
    assert f.flooded_volume_m3 == pytest.approx(912.0, rel=1e-9)


def test_flooded_trim_without_tanks_has_no_free_surface_to_choose():
    """No tanks at all: both corrections are zero and the trim is the plain KG one."""
    r = semisub_stability(_example(tanks=[], compartments=[_CROSS_VOID], weight_t=RHO * 29_952.0,
                                   kg_m=18.0))
    assert r.free_surface_correction_m == r.free_surface_correction_long_m == 0.0
    (f,) = r.flooded
    assert f.trim_by_stern_m == pytest.approx(_cross_pontoon_trim_by_hand(18.0, 0.0), rel=1e-6)


def test_flooded_trim_with_numpy_int32_inputs():
    np = pytest.importorskip("numpy")
    data = copy.deepcopy(EXAMPLE_INPUT)
    for key in ("column_length_m", "column_width_m", "column_spacing_long_m",
                "column_spacing_trans_m", "column_top_m", "pontoon_width_m",
                "pontoon_height_m", "draft_m", "weight_t", "kg_m"):
        data[key] = np.int32(data[key])
    data["compartments"] = [dict(_CROSS_VOID, x_m=(np.int32(24), np.int32(36)),
                                 y_m=(np.int32(-5), np.int32(5)), z_m=(np.int32(0), np.int32(8)))]
    (f,) = semisub_stability(SemiInput.from_dict(data)).flooded
    (ref,) = semisub_stability(_example(compartments=[_CROSS_VOID])).flooded
    assert f.trim_by_stern_m == pytest.approx(ref.trim_by_stern_m, rel=1e-12)


def test_damaged_trim_vcg_defaults_to_the_heel_kg_and_refuses_nan():
    from digitalmodel.naval_architecture.compartment_flooding import (
        MeshContractError, damaged_stability)

    semi = _example(tanks=[], compartments=[_CROSS_VOID], kg_m=18.0)
    comp = semi.compartments[0].compartment()
    kw = dict(lcg_m=-semi.x_ap, kg_fluid_m=18.0, heel_deg=(0.0, 0.5, 1.0), x_ap=semi.x_ap,
              lpp=semi.length_m, rho_t_m3=RHO)
    disp = RHO * 29_952.0
    hull = semi.hull_body()
    same = damaged_stability(hull, [comp], disp, **kw)
    explicit = damaged_stability(hull, [comp], disp, kg_fluid_long_m=18.0, **kw)
    assert same.positions[0].trim_by_stern_m == explicit.positions[0].trim_by_stern_m
    with pytest.raises(MeshContractError, match="finite"):
        damaged_stability(hull, [comp], disp, kg_fluid_long_m=math.nan, **kw)


def test_unsolved_flooding_is_reported_not_raised():
    data = copy.deepcopy(EXAMPLE_INPUT)
    data["compartments"] = [{"name": "column void", "x_m": (24.0, 36.0), "y_m": (24.0, 36.0),
                             "z_m": (8.0, 24.0)}]
    (f,) = semisub_stability(SemiInput.from_dict(data)).flooded
    assert f.equilibrium_heel_deg is None and f.note.startswith("not solved")
    assert f.gm_damaged_m < 0


@pytest.mark.parametrize("name", ["draft_m", "weight_t", "kg_m", "pontoon", "column_top_m"])
def test_missing_input_is_refused_by_name(name):
    data = copy.deepcopy(EXAMPLE_INPUT)
    del data[name]
    with pytest.raises(ValueError, match=f"missing input: {name}"):
        SemiInput.from_dict(data)


def test_draft_outside_the_columns_is_refused():
    with pytest.raises(ValueError, match="between pontoon_height_m and column_top_m"):
        _example(draft_m=6.0)


def test_tank_full_to_its_usable_height_keeps_its_free_surface():
    """At fill 1 the water stands at 98 % of the tank height: still slack (Codex review)."""
    from digitalmodel.naval_architecture.semisub_stability import free_surface_correction

    semi = _example()
    trans, long = free_surface_correction(semi, 1.0, 30_700.8)
    assert trans == pytest.approx(8 * RHO * 16 * 11**3 / 12 / 30_700.8, rel=1e-12)
    assert long == pytest.approx(8 * RHO * 11 * 16**3 / 12 / 30_700.8, rel=1e-12)
    full = _example(tanks=[dict(t, usable_fraction=1.0) for t in EXAMPLE_INPUT["tanks"]])
    assert free_surface_correction(full, 1.0, 30_700.8) == (0.0, 0.0)  # pressed full


def test_overlapping_ring_cross_pontoons_are_refused():
    with pytest.raises(ValueError, match="cross pontoons would overlap"):
        _example(column_spacing_long_m=20.0, pontoon_width_m=30.0, column_width_m=12.0,
                 column_length_m=12.0)


def _trimmed_by_hand(lcg, kg):
    """Ring semi of the example, no tanks, weight equal to the level displacement, G moved
    ``lcg`` forward. Pontoons stay submerged; each 12 x 12 m column is a vertical prism cut
    by the plane z = d + t x, so its volume and moments are closed-form:
    V = A h, int x dV = A x h + t I, int z dV = [A (d + t x)^2 + t^2 I - A hp^2] / 2,
    with h = d + t x - hp and I = 12 * 12**3 / 12. Equilibrium: V equals the level volume
    and B - G is parallel to the plane normal (-t, 0, 1)."""
    a, i_own, hp, xs = 144.0, 12 * 12**3 / 12, 8.0, (-30.0, 30.0)
    v_pontoon, z_pontoon = 2 * 72 * 12 * 8 + 2 * 12 * 48 * 8, 4.0
    target = v_pontoon + 4 * a * (20.0 - hp)

    def state(d, t):
        v, mx, mz = v_pontoon, 0.0, v_pontoon * z_pontoon
        for x in xs:  # two columns at each x
            h = d + t * x - hp
            v += 2 * a * h
            mx += 2 * (a * x * h + t * i_own)
            mz += 2 * 0.5 * (a * (d + t * x) ** 2 + t * t * i_own - a * hp * hp)
        bx, bz = mx / v, mz / v
        return v, bx, bz, (v - target, (bx - lcg) + t * (bz - kg))

    d, t = 20.0, 0.0
    for _ in range(50):  # Newton on (d, t) with central differences
        f = state(d, t)[3]
        e = 1e-7
        j = [[(state(d + e, t)[3][r] - state(d - e, t)[3][r]) / (2 * e),
              (state(d, t + e)[3][r] - state(d, t - e)[3][r]) / (2 * e)] for r in (0, 1)]
        det = j[0][0] * j[1][1] - j[0][1] * j[1][0]
        d -= (f[0] * j[1][1] - f[1] * j[0][1]) / det
        t -= (j[0][0] * f[1] - j[1][0] * f[0]) / det
    v, bx, bz, _ = state(d, t)
    root = math.sqrt(1 + t * t)
    s = (-t * (bx - lcg) + (bz - kg)) / root  # n . (B - G)
    # Waterplane: each column section is stretched by sqrt(1 + t^2) along x.
    i_t = root * 4 * (12 * 12**3 / 12 + a * 30.0**2)
    i_l = root**3 * 4 * (12 * 12**3 / 12 + a * 30.0**2)
    return {"v": v, "t": t, "s": s, "bz_minus_kg": bz - kg,
            "gm_t": i_t / v + s, "gm_l": i_l / v + s, "i_t": i_t, "i_l": i_l}


def test_trimmed_intact_gm_uses_the_solved_waterplane():
    """Review note on website #455 (PRO-166): with G off the column centre the intact float
    trims, and GM is I / V + n . (B - G) at that trim, not the level-trim KB - KG."""
    lcg, kg = 1.5, 18.0
    semi = _example(tanks=[], compartments=[], weight_t=RHO * 29_952.0, kg_m=kg, lcg_m=lcg)
    r = semisub_stability(semi)
    hand = _trimmed_by_hand(lcg, kg)
    assert math.degrees(math.atan(hand["t"])) == pytest.approx(13.316, abs=1e-3)  # by the head
    assert r.volume_m3 == pytest.approx(hand["v"], rel=1e-9)
    assert r.free_surface_correction_m == 0.0
    assert r.gm_trans_m == pytest.approx(hand["gm_t"], rel=1e-7)
    assert r.gm_long_m == pytest.approx(hand["gm_l"], rel=1e-7)
    # The old figure used the hull-frame KB - KG = s cos(trim): with B below G (s < 0)
    # it lay above the solved value, on the unsafe side, by |s| (1 - cos trim).
    old_gm_t = hand["i_t"] / hand["v"] + hand["bz_minus_kg"]
    assert hand["s"] < 0.0
    assert old_gm_t - r.gm_trans_m == pytest.approx(
        -hand["s"] * (1 - 1 / math.sqrt(1 + hand["t"] ** 2)), rel=1e-6)
    assert old_gm_t > r.gm_trans_m
    assert any("trimmed 17.042 m by the head (13.32 deg)" in n for n in r.notes)


def test_level_trim_gm_is_unchanged():
    r = semisub_stability(_example(tanks=[], compartments=[], weight_t=RHO * 29_952.0,
                                   kg_m=18.0, lcg_m=0.0))
    v = 29_952.0
    kb = (23_040 * 4.0 + 6_912 * 14.0) / v
    i = 4 * (12 * 12**3 / 12 + 144 * 30**2)
    assert r.gm_trans_m == pytest.approx(kb + i / v - 18.0, rel=1e-12)
    assert r.gm_long_m == pytest.approx(kb + i / v - 18.0, rel=1e-12)


def test_no_flooding_of_ballast_water():
    tanks = [dict(name=str(y), x_m=(-8, 8), y_m=(y-5, y+5), z_m=(1, 7)) for y in (30, -30)]
    # Each tank already contains 16 * 10 * 6 * 1.025 = 984 t.
    with pytest.raises(ValueError, match="overlap"):
        _example(weight_t=28732.8, tanks=tanks, compartments=[dict(tanks[0], permeability=1)])


def test_intact_slack_tank_trim():
    r = semisub_stability(_example(lcg_m=.3, compartments=[]))
    # Wall-sided balance: 0.224750 = t * (4.068686 + 17.538462 * t**2 / 2).
    assert any("3.952 m by the head" in note for note in r.notes)


def test_narrow_integer_weight_moment():
    import numpy as np

    r = semisub_stability(_example(weight_t=np.int16(23000), kg_m=np.int16(24), compartments=[]))
    assert r.kg_m == pytest.approx((23000 * 24 + 7700.8 * 3.16796) / 30700.8, abs=1e-5)
    assert r.gm_trans_m == pytest.approx(4.598, abs=.001)
    with pytest.raises(ValueError, match="kg_m"):
        _example(kg_m=True)


def test_infinite_ballast_demand():
    from digitalmodel.naval_architecture.semisub_stability import ballast_balance

    with pytest.raises(ValueError, match="displacement_t"):
        ballast_balance(_example(), math.inf)
