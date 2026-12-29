"""Off-node engineering decisions and storage regressions on small grids."""

import math

import numpy as np
import pytest

from digitalmodel.lookup import (
    check,
    current_drag,
    f101,
    f101_collapse,
    f109,
    jtube,
    kick_tolerance as kick,
    lookup,
    mudmat_bearing as mudmat,
    pile_clay as pile,
    read_csv,
    save,
    sling,
    sloshing,
    sn_c203 as sn,
    submerged_weight as weight,
    sweep,
    wall_thickness as wall,
)
from digitalmodel.lookup.invariants import NoNaN, NotAbove


def grid(point, **axes):
    return {**{k: [v] for k, v in point.items()}, **axes}


@pytest.mark.parametrize("anchor", [math.nan, -1, 0, math.inf])
def test_kc_anchor(anchor):
    args = (500, 1, 1, 8, 0.25, 0.4)
    with pytest.raises(ValueError, match="KC_anchor"):
        f109.f109_cell(*args, KC_anchor=anchor)
    assert f109.f109_cell(*args)["required_clay"] == pytest.approx(1417.93, abs=0.01)


def test_f101_pressure_uses_requested_slenderness():
    table = f101.build_table([0.3], [2], [15, 30], refine=False)
    r = lookup(table, dict(d_t=0.3, L_ratio=2, D_t=22.5), ["p_allow_psi"])
    x = 1.27904 * (0.3 + 1.00312 * 0.08)
    assert r.trusted
    assert r.values["p_allow_psi"] == pytest.approx(
        0.74 * 155200 / 21.5 * (1 - x) / (1 - x / math.sqrt(2.24))
    )


@pytest.mark.parametrize("factor", [1.2, 0, math.nan])
def test_fabrication_factor(factor):
    with pytest.raises(ValueError, match="alpha_fab"):
        f101_collapse.collapse_cell(20, 0.005, 450, factor, p_e_mpa=7)
    with pytest.raises(ValueError, match="alpha_fab"):
        f101_collapse.combined_cell(20, 7, 0, alpha_fab=factor)
    assert f101_collapse.collapse_cell(20, 0.005, 450, 1)[
        "p_pr_design_mpa"
    ] == pytest.approx(6.4472, abs=0.0001)


def test_drag_rejects_viscosity_override():
    p = dict(k_over_D=0.001, V=2, D=1, rho=1025)
    table = current_drag.build_table("drag", grid(p), refine=False)
    with pytest.raises(ValueError, match="nu"):
        current_drag.lookup_drag(table, nu=3e-6, **p)


@pytest.mark.parametrize("ovality", [-0.02, math.inf, math.nan])
def test_ovality_before_floor(ovality):
    with pytest.raises(ValueError, match="ovality"):
        f101_collapse.combined_cell(30, 10, 0, ovality=ovality)


def test_stability_numeric_failure_verified():
    p = dict(W_s=4400, D=1, Hs=1, Tp=5.5, V_ref=0.25, mu=0.4)
    t = f109.build_table(grid(p, Tp=[5, 6]), refine=False)
    r = f109.lookup_stability(t, ["required_clay", "ratio_clay", "F_H_clay"], **p)
    assert r.verified
    assert r.values["required_clay"] == pytest.approx(1648.989 / 0.4 + 42.511, abs=0.01)
    assert r.values["ratio_clay"] > 1


KICK = dict(mw_ppg=9, rho_ppg=7.15, fg_ppg=10, ki_ppg=0, shoe_ft=1000, open_ft=2500)
BEND = dict(
    bend_angle_deg=90,
    bend_radius_m=100,
    mu=0,
    w_kn_m=1,
    tube_length_m=50,
    back_tension_kn=1000,
)


def test_kick_volume_density_difference():
    t = kick.build_table("kick", grid(KICK, rho_ppg=[6, 8]), refine=False)
    r = kick.lookup_kick(t, **KICK)
    assert r.values["volume_bbl"] == pytest.approx(1000 / 1.85 * (8.5**2 - 25) / 1029.4)


def test_kick_intensity_at_actual_td():
    p = dict(
        mw_ppg=12,
        rho_ppg=2,
        fg_ppg=15,
        ki_ppg=0,
        shoe_ft=5000,
        td_ft=18500,
        hole_in=8.5,
        pipe_in=5,
    )
    t = kick.build_table("geometry", grid(p, td_ft=[12000, 25000]), refine=False)
    assert kick.lookup_kick(t, **p).values["ki0_ppg"] == pytest.approx(15000 / 18500)


@pytest.mark.parametrize("limit", ["", "missing", math.nan, math.inf])
def test_missing_limit_fails_both_checks(limit):
    t = sweep(lambda x: dict(load=120, limit=limit), {"x": [1]})
    assert not check(t, [NoNaN(["load", "limit"])]).ok
    assert not check(t, [NotAbove("load", "limit")]).ok


def test_invalid_tolerance():
    with pytest.raises(ValueError, match="rel_tol"):
        NotAbove("load", "limit", rel_tol=math.nan)


def test_contact_at_actual_radius():
    t = jtube.build_table("jtube", grid(BEND, bend_radius_m=[30, 300]), refine=False)
    r = jtube.lookup_tension(t, **BEND)
    assert r.values["max_contact_kn_m"] == pytest.approx((1000 + 100) / 100)


def test_buoyant_tension_at_actual_angle():
    p = dict(
        BEND,
        bend_angle_deg=52.5,
        bend_radius_m=10,
        back_tension_kn=10,
        tube_length_m=1,
        w_kn_m=-1,
    )
    t = jtube.build_table(
        "jtube_buoyant", grid(p, bend_angle_deg=[45, 60]), refine=False
    )
    r = jtube.lookup_tension(t, **p)
    assert r.values["top_tension_kn"] == pytest.approx(
        9 - 10 * math.sin(math.radians(52.5))
    )


def test_kick_beside_invalid_density():
    p = dict(KICK, mw_ppg=10, rho_ppg=8, fg_ppg=11)
    t = kick.build_table("kick", grid(p, rho_ppg=[6, 10]), refine=False)
    p.pop("open_ft")
    r = kick.kick_volume(t, td_ft=3500, hole_in=8.5, pipe_in=5, **p)
    assert r["volume_bbl"] == pytest.approx(500 * (8.5**2 - 25) / 1029.4)


KICK_POINT = dict(mw_ppg=10, rho_ppg=8, fg_ppg=11, ki_ppg=0.25, shoe_ft=1000, td_ft=3500,
                  hole_in=8.5, pipe_in=5)


@pytest.fixture(scope="module")
def kick_ki_table():
    return kick.build_table("kick", {
        "mw_ppg": [10], "rho_ppg": [8], "fg_ppg": [11],
        "ki_ppg": [-1, 0], "shoe_ft": [1000], "open_ft": [2500],
    }, refine=False)


@pytest.mark.parametrize("change", [
    {"ki_ppg": -0.5}, {"ki_ppg": -1e-12}, {"fg_ppg": 0}, {"fg_ppg": -1},
    {"shoe_ft": -1}, {"shoe_ft": 3500}, {"td_ft": 0}, {"rho_ppg": 10 - 1e-12},
])
def test_kick_volume_refuses_point_outside_module_domain(kick_ki_table, change):
    # Review round 2 point 1: the neighbouring-density fallback must not
    # supply a volume for a point the module itself rejects.
    with pytest.raises(ValueError):
        kick.kick_volume(kick_ki_table, **dict(KICK_POINT, **change))


@pytest.mark.parametrize("bad", [
    math.nan, math.inf, None, True, np.bool_(False), np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "0.25", "", np.ma.masked,
])
def test_kick_volume_refuses_unusual_intensity(kick_ki_table, bad):
    with pytest.raises((TypeError, ValueError)):
        kick.kick_volume(kick_ki_table, **dict(KICK_POINT, ki_ppg=bad))


def test_kick_volume_zero_intensity_and_numpy_integers(kick_ki_table):
    # KI = 0 at the node: height = 1000 (11 - 10) / (10 - 8) = 500 ft,
    # volume = 500 (8.5^2 - 5^2) / 1029.4 = 500 x 47.25 / 1029.4 = 22.950262 bbl.
    point = dict(KICK_POINT, ki_ppg=np.int32(0), mw_ppg=np.int32(10), shoe_ft=np.int64(1000))
    r = kick.kick_volume(kick_ki_table, **point)
    assert r["influx_height_ft"] == pytest.approx(500.0)
    assert r["volume_bbl"] == pytest.approx(22.950262, rel=1e-7)


@pytest.mark.parametrize(
    "module, name, point",
    [
        (jtube, "jtube", dict(BEND, mu=False)),
        (kick, "kick", dict(KICK, ki_ppg=False)),
        (mudmat, "clay_footprint", dict(B=True, L_B=2, D=0, su=20)),
        (pile, "uniform_plugged", dict(D=True, L=20, Su=40, sigma_v=100)),
        (sling, "two_leg", dict(load_kn=True, angle_from_vertical_deg=0)),
    ],
)
def test_grid_refuses_boolean(module, name, point):
    with pytest.raises((TypeError, ValueError)):
        module.build_table(name, grid(point), refine=False)


@pytest.mark.parametrize(
    "bad",
    [
        dict(steps=-1),
        dict(steps=0),
        dict(steps=True),
        dict(steps=1.5),
        dict(bend_radius_m=0),
        dict(mu=-0.1),
    ],
)
def test_ode_inputs(bad):
    p = dict(BEND, bend_radius_m=10, back_tension_kn=100, steps=100)
    with pytest.raises(ValueError):
        jtube.ode_top_tension(**{**p, **bad})
    assert jtube.ode_top_tension(**p)["top_tension_kn"] == pytest.approx(160)


def test_depth_factor_switch_after_equality():
    p = dict(B=1, L_B=1.25, D=1.01, su=100)
    t = mudmat.build_table("clay_footprint", grid(p, D=[1, 1.1]), refine=False)
    r = mudmat.lookup_capacity(t, **p)
    assert "deep_embedment" in r.flag_boundary and not r.trusted
    assert not r.flags.get("bearing_ok")
    assert r.values["vcap_kn"] == pytest.approx(
        1.25 * (100 * (math.pi + 2) * 1.16 * (1 + 0.4 * math.atan(1.01)) + 6.06)
    )


def test_inclined_load_capacity():
    p = dict(B=5, c=20, phi=30, V=5000, h=0.5)
    t = mudmat.build_table("cphi_loads", grid(p, V=[1000, 10000]), refine=False)
    r = mudmat.lookup_capacity(t, **p)
    assert r.values["vcap_kn"] == pytest.approx(17444.70, abs=0.01)
    assert r.values["sliding_utilisation"] == pytest.approx(2500 / 3886.75, rel=1e-5)


def test_sand_capacity_uses_actual_area():
    p = dict(B=4, L_B=2, D=0, phi=30)
    t = mudmat.build_table("sand_footprint", grid(p, B=[2, 5]), refine=False)
    r = mudmat.lookup_capacity(t, **p)
    assert r.values["vcap_kn"] == pytest.approx(4 * 8 * 241.11702)
    assert r.values["utilisation"] == pytest.approx(1000 / r.values["vcap_kn"])


@pytest.mark.parametrize(
    "D,L,axes", [(1.5, 10, {"D": [1, 2]}), (1, 70, {"L": [60, 80]})]
)
def test_plugged_profile_capacity(D, L, axes):
    p = dict(D=D, L=L, su0=0, k=1, gamma=8)
    t = pile.build_table("profile_plugged", grid(p, **axes), refine=False)
    v = pile.lookup_capacity(t, **p).values
    shaft = math.pi * D * L**2 / 2  # alpha capped at one, Su(z) = z
    tip = 9 * (L - 0.5) * math.pi * D**2 / 4
    assert v["Q_shaft_kn"] == pytest.approx(shaft)
    assert v["Q_tip_kn"] == pytest.approx(tip)
    assert v["Q_total_kn"] == pytest.approx(shaft + tip)


def test_zero_strength_profile():
    r = pile.profile_cell(1, 10, 0, 0, 8)
    assert r["Q_total_kn"] == r["Q_shaft_kn"] == r["Q_tip_kn"] == 0


def test_boolean_pile_diameter():
    with pytest.raises((TypeError, ValueError)):
        pile.uniform_cell(True, 20, 40, 100)


@pytest.mark.parametrize("su0,k", [(-0.4, 1), (9.6, -1)])
def test_strength_endpoints(su0, k):
    with pytest.raises(ValueError, match="Su"):
        pile.profile_cell(1, 10, su0, k, 8)


def test_dynamic_factor_cannot_reduce_hook_load():
    with pytest.raises(ValueError, match="daf"):
        sling.sling_cell(1000, 0.5, 60, 1.33)
    r = sling.sling_cell(1000, 1, 60, 1.33)
    assert r["tension_n2_kn"] == pytest.approx(1000 * 1.33 * 1.05 / math.sqrt(3))
    assert not r["passes_n2"]


@pytest.fixture(scope="module")
def d_table():
    return sn.build_table(
        "D", [1, 19.952623, 25.118864, 80], [25], [1], refine=False, probes=False
    )


def test_weld_class_mismatch(d_table):
    with pytest.raises(ValueError, match="weld_class"):
        sn.sn_lookup({"F": d_table}, "F", "air", 80, 25)


def test_clamped_stress_has_no_pass(d_table):
    r = sn.sn_lookup({"D": d_table}, "D", "air", 100, 25)
    assert not r["trusted"] and r["passes"] is None


def test_log_stress_interpolation(d_table):
    r = sn.sn_lookup({"D": d_table}, "D", "air", 22.5, 25)
    assert r["trusted"] and r["allowable_cycles"] == pytest.approx(10**15.606 / 22.5**5)


def test_boolean_stress(d_table):
    with pytest.raises(ValueError, match="stress_range"):
        sn.sn_lookup({"D": d_table}, "D", "air", True, 25)
    with pytest.raises(ValueError, match="stress_range"):
        sn.sn_cell(True, 25, 1, weld_class="D")


@pytest.mark.parametrize(
    "func,args",
    [(sling.sling_cell, (True, 1, 60, 1.33)), (sling.two_leg_cell, (True, 0))],
)
def test_boolean_sling_load(func, args):
    with pytest.raises(ValueError):
        func(*args)


def test_sling_tension_at_shallow_angle():
    p = dict(weight_kn=10, daf=1, sling_angle_deg=11.25, skew_load_factor=1.4)
    t = sling.build_table("sling", grid(p, sling_angle_deg=[10, 12.5]), refine=False)
    r = sling.lookup_sling(t, **p)
    assert r.values["tension_n2_kn"] == pytest.approx(
        10 * 1.4 * 1.05 / (2 * math.sin(math.pi / 16))
    )


def test_coarse_sloshing_grid():
    t = sloshing.build_table("rectangular", refine=False)
    r = sloshing.lookup_period(t, L=10, h=0.4)
    k = math.pi / 10
    assert r.values["T1_s"] == pytest.approx(
        2 * math.pi / math.sqrt(9.80665 * k * math.tanh(0.4 * k))
    )


PIPE = dict(
    concrete_m=0.01,
    steel_od_m=0.508,
    wall_m=0.018,
    corrosion_coating_m=0,
    corrosion_coating_density_kg_m3=900,
    concrete_density_kg_m3=2250,
    contents_density_kg_m3=0,
    water_density_kg_m3=1025,
)
GAS = dict(
    p_mpa=10,
    d_mm=508,
    smys_mpa=448,
    design_factor=0.72,
    joint_factor=1,
    temperature_factor=1,
    ca_mm=0,
)


def test_held_corrosion_allowance():
    with pytest.raises(ValueError, match="corrosion_allowance_m"):
        weight.build_table(grid(PIPE, corrosion_allowance_m=[0.003]))


@pytest.mark.parametrize("operation", ["sort", "reverse", "move", "slice"])
def test_sorted_wall_index(operation):
    t = wall.build_table("b31_8", grid(GAS, p_mpa=[1, 10]), refine=False)
    lookup(t, GAS)
    if operation == "sort":
        t.sort(key=lambda r: r["t_mm"], reverse=True)
    elif operation == "move":
        t.append(t.pop(0))
    elif operation == "slice":
        t[:] = t[::-1]
    else:
        t.reverse()
    assert lookup(t, GAS).values["t_mm"] == pytest.approx(10 * 508 / (2 * 448 * 0.72))


def test_dnv_pressure_wall():
    p = dict(
        p_mpa=40,
        d_mm=273.1,
        smys_mpa=245,
        uts_ratio=1.25,
        derating_mpa=0,
        ca_mm=0,
        fab_pct=0,
    )
    t = wall.build_table("dnv", grid(p, p_mpa=[20, 50]), refine=False)
    v = lookup(t, p).values
    assert v["t_mm"] == pytest.approx(273.1 * 57.5828 / (543.171133 + 57.5828))
    assert v["maop_ratio"] == pytest.approx(1)


def test_b31_reciprocal_strength():
    t = wall.build_table("b31_8", grid(GAS, smys_mpa=[552, 1000]))
    v = lookup(t, dict(GAS, smys_mpa=690)).values
    assert v["t_mm"] == pytest.approx(10 * 508 / (2 * 690 * 0.72))


def test_concrete_annular_area():
    t = weight.build_table(grid(PIPE, concrete_m=[0, 0.025]))
    r = weight.lookup_weight(t, **PIPE)
    assert r.values["submerged_weight_n_m"] == pytest.approx(291.350725)


@pytest.mark.parametrize("bad", [True, "1"])
def test_wall_grid_and_query_types(bad):
    with pytest.raises(ValueError, match="p_mpa"):
        wall.build_table("b31_8", grid(GAS, p_mpa=[bad]))
    with pytest.raises(ValueError, match="p_mpa"):
        lookup(wall.build_table("b31_8", grid(GAS)), dict(GAS, p_mpa=bad))


def test_csv_keeps_numeric_looking_regimes(tmp_path):
    t = sweep(lambda x: dict(load=10 * x, zone="01" if x == 1 else "1"), {"x": [1, 2]})
    loaded = read_csv(save(t, tmp_path / "zones")["csv"])
    assert lookup(loaded, {"x": 1.5}).flag_boundary == ["zone"]


def test_decimal_stems_are_distinct(tmp_path):
    files = []
    for size in (6.0, 6.5):
        t = sweep(lambda x: x, {"x": [size]})
        files.append(save(t, tmp_path / f"pipe-{size}"))
    for fmt in files[0]:
        assert files[0][fmt] != files[1][fmt]
    assert [read_csv(paths["csv"])[0]["x"] for paths in files] == [6, 6.5]
