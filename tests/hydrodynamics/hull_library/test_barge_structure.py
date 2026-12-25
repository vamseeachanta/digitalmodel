"""Barge structure estimator, hydrostatics and sweep (#5908).

Hand values use ABS Rules for Building and Classing Steel Barges, 2021, at the
clauses named in each test.
"""

import csv
import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library import barge_structure as bs
from digitalmodel.hydrodynamics.hull_library import barge_sweep as sw

REFS = Path(__file__).resolve().parents[3] / "examples/hydrodynamics/barge_sweep/weight_references.json"


def base(**kw):
    values = dict(length_m=60.0, beam_m=15.0, depth_m=4.0, draft_m=2.5,
                  frame_spacing_m=2.4, longitudinal_spacing_mm=600.0, grade="A")
    values.update(kw)
    return bs.BargeInput(**values)


def test_plate_thickness_matches_hand_values():
    # Rule length 3-1-1/3: L = 0.96 x 60 = 57.6 m. 3-2-2/5.1 floor 0.055L + 0.007s + 1 = 8.368;
    # 3-2-2/3.1 side 0.07L + 0.007s = 8.232 -> floor 8.368 -> 8.5; 3-2-2/3.5.1 bottom
    # 0.045L + 0.007s + 1.8 = 8.592 -> 9.0; 3-2-3/1.1.2(a) deck 0.009s + 2.4 = 7.8 > (b) 6.270 -> 8.0;
    # 3-2-6/5.1 bulkhead 600 x 2 / 290 + 1.5 = 5.638 -> 6.0 minimum; collision c = 254:
    # 600 x 2 / 254 + 1.5 = 6.224 -> 6.5.
    plates, _ = bs.plate_thicknesses(base())
    assert plates == {"side": 8.5, "bottom": 9.0, "deck": 8.0, "bulkhead": 6.0, "collision_bulkhead": 6.5}


def test_higher_strength_bottom_uses_q_factor():
    # 3-2-2/13.3 with Q = 0.72 (3-2-1/11.3): (8.592 - 2.578) x 0.72 + 2.578 = 6.908 -> 7.0 mm
    plates, _ = bs.plate_thicknesses(base(grade="AH36"))
    assert plates["bottom"] == 7.0


def test_hull_girder_required_modulus_uses_rule_length():
    # 3-1-1/3: L = 0.96 x 60 = 57.6 m. 3-2-1/3.1: C1 = 16.33(0.576)^2 - 15.47(0.576) + 7.77
    # = 4.27718208; 3-1-1/31 box Cb = 60/57.6; SMR = C1 x 0.01 x 57.6^2 x 15 x (60/57.6 + 0.7) = 3707.31.
    est = bs.estimate(base())
    g = est.hull_girder
    assert g["rule_length_m"] == pytest.approx(57.6)
    assert g["cb"] == pytest.approx(60 / 57.6, abs=1e-5)
    assert g["c1"] == pytest.approx(4.2772, abs=1e-4)
    assert g["smr_cm2_m"] == pytest.approx(3707.31, abs=0.1)
    assert g["utilisation"] <= 1.0
    # Physical length stays for volume and steel: bottom plate area is 60 x 15.
    assert est.plate_list[0]["area_m2"] == pytest.approx(900.0)


def test_members_meet_required_modulus():
    est = bs.estimate(base())
    assert len(est.members) == 10  # nine plus the longitudinal-bulkhead web
    for member in est.members:
        assert member["provided_sm_cm3"] >= member["required_sm_cm3"] > 0


def test_weight_breakdown_and_band():
    est = bs.estimate(base())
    w = est.weights_t
    parts = [k for k in w if k not in ("structural", "minor_steel", "steel", "outfit", "lightship")]
    assert sum(w[k] for k in parts) == pytest.approx(w["structural"], abs=0.05)
    assert w["steel"] == pytest.approx(w["structural"] * 1.08, abs=0.05)
    assert w["lightship"] == pytest.approx(w["steel"] * 1.05, abs=0.05)
    low, high = est.weight_band_t
    assert low == pytest.approx(0.9 * w["lightship"], abs=0.1)
    assert high == pytest.approx(1.4 * w["lightship"], abs=0.1)


def test_weight_and_parts_grow_with_length():
    shorter, longer = bs.estimate(base(length_m=40.0)), bs.estimate(base(length_m=70.0))
    assert longer.weights_t["lightship"] > shorter.weights_t["lightship"]
    assert longer.part_count["total"] > shorter.part_count["total"]
    assert sum(r["plates"] for r in longer.plate_list) == longer.part_count["plates"]


@pytest.mark.parametrize("bad", [dict(draft_m=4.0), dict(length_m=-1.0), dict(grade="X70"),
                                 dict(longitudinal_spacing_mm=float("nan")), dict(length_m=200.0),
                                 dict(frame_spacing_m=0.5)])
def test_broken_inputs_are_rejected(bad):
    with pytest.raises(ValueError):
        bs.estimate(base(**bad))


@pytest.mark.parametrize("length", [40.0, 55.0, 70.0])
def test_mesh_hydrostatics_match_closed_form_box(length):
    row, worst = sw.hydrostatic_check(base(length_m=length))
    assert worst < 1e-9
    assert row["bmt_m mesh"] == pytest.approx(15.0 ** 2 / (12 * 2.5), rel=1e-9)


def test_gm_at_stated_loading_is_closed_form():
    inp = base()
    est = bs.estimate(inp)
    lc = bs.loading_condition(inp, est, cargo_vcg_above_deck_m=2.0)
    disp = 60 * 15 * 2.5 * 1.025
    light = est.weights_t["lightship"]
    kg = (light * est.steel_kg_above_base_m + (disp - light) * 6.0) / disp
    assert lc["gm_m"] == pytest.approx(1.25 + 15 ** 2 / 30 - kg, abs=1e-3)


def test_pilot_basis_places_cog_at_loading_kg():
    inp = base()
    lc = bs.loading_condition(inp, bs.estimate(inp))
    basis = sw.pilot_basis(inp, lc)
    assert basis["cog_draft_fraction"] * inp.draft_m == pytest.approx(lc["kg_m"] - inp.draft_m)
    assert basis["box_gyradii_m"][0] == pytest.approx(0.35 * 15.0)
    assert basis["reference_dimensions_m"] == [60.0, 15.0, 2.5]


def test_weight_check_scatter_against_public_barges():
    refs = json.loads(REFS.read_text())["references"]
    rows, summary = sw.weight_check(refs)
    assert summary["n"] == 4
    # Observed: the indicative estimate is below each published lightship.
    assert 1.0 < summary["min_ratio"] and summary["max_ratio"] < 1.4
    assert summary["all_within_band"]


def test_sweep_without_rao_writes_csv(tmp_path):
    rows = sw.run_sweep([40.0, 70.0], 15.0, 3.5, 2.5, tmp_path, rao=False)
    sw.write_csv(rows, tmp_path / "s.csv")
    table = list(csv.DictReader((tmp_path / "s.csv").open()))
    assert [float(r["length_m"]) for r in table] == [40.0, 70.0]
    assert all(float(r["gm_m"]) > 0 and float(r["lightship_t"]) > 0 for r in table)
    assert math.isclose(float(table[0]["displacement_t"]), 40 * 15 * 2.5 * 1.025, rel_tol=1e-3)


X40 = dict(length_m=40.0, beam_m=15.0, depth_m=3.5, draft_m=2.5)  # sweep example, s = 610 mm


def member(est, name):
    return next(m for m in est.members if m["name"] == name)


def test_bulkhead_stiffeners_lowest_row_and_collision():
    est = bs.estimate(bs.BargeInput(**X40))
    # 3-2-6/5.3, five rows at j x 3.5 / 6, lowest 0.5833 m above base (round 4; was one spacing,
    # 0.61 m): h = 0.8 x (3.5 - 0.58333) + 1.22 = 3.55333 m;
    # SM = 7.8 x 0.70 x 3.55333 x 0.61 x 2.4^2 = 68.168 cm3.
    lbhd = member(est, "bulkhead_stiffener")
    assert bs.lowest_row_m(bs.BargeInput(**X40)) == pytest.approx(3.5 / 6)
    assert lbhd["required_sm_cm3"] == pytest.approx(68.17, abs=0.05)
    assert lbhd["provided_sm_cm3"] >= lbhd["required_sm_cm3"]
    # Collision bulkhead +25 %: 1.25 x 7.8 x 0.56 x (0.8 x 1.75 + 1.22) x 0.61 x 3.5^2 = 106.90 cm3.
    col = member(est, "collision_bulkhead_stiffener")
    assert col["required_sm_cm3"] == pytest.approx(106.90, abs=0.05)
    assert col["provided_sm_cm3"] >= col["required_sm_cm3"]
    assert est.weights_t["collision_bulkhead"] > 0
    assert [r["panel"] for r in est.plate_list].count("collision_bulkhead") == 1


def test_shell_floor_applies_amidships_and_to_end_plates():
    # L = 0.96 x 45 = 43.2 m; 3-2-2/5.1 floor 0.055 x 43.2 + 0.007 x 610 + 1 = 7.646 -> 8.0 mm,
    # above 3-2-2/3.1 side 0.07 x 43.2 + 4.27 = 7.294 mm.
    est = bs.estimate(bs.BargeInput(45.0, 15.0, 3.5, 2.5))
    assert est.plates_mm["side"] == 8.0
    rows = {r["panel"]: r["thickness_mm"] for r in est.plate_list}
    assert rows["side"] == rows["end_plate"] == 8.0


def test_deck_longitudinal_checks_each_clause_with_its_own_coefficients():
    d = bs.deck_beam_demands(bs.BargeInput(**X40))
    # 5-1-1/3.1: L = 38.4, h = 0.02 x 38.4 + 0.76 = 1.528, c = 1/1.058:
    # 7.8 x 0.61 x 2.4^2 x 1.528 / 1.058 = 39.58 cm3.
    assert d["sm_31_cm3"] == pytest.approx(39.58, abs=0.01)
    # 5-1-1/3.3: p = 10.05 x 2.5 x (40/38.4) = 26.172 kPa, h = p / 7.07, c = 0.585:
    # 7.8 x 0.61 x 2.4^2 x 0.585 x 26.172 / 7.07 = 59.35 cm3.
    assert d["sm_33_cm3"] == pytest.approx(59.35, abs=0.01)
    est = bs.estimate(bs.BargeInput(**X40))
    deck = member(est, "deck_longitudinal")
    assert deck["required_sm_cm3"] == pytest.approx(59.3, abs=0.05)  # not the 92 of mixed c and h


def test_hull_girder_compares_unrounded_ratio_and_refreshes_moduli():
    # At 71.56 m the deck/bottom loop must compare unrounded ratios: at 10.5 / 9.0 mm the inertia
    # ratio is 1.00539 (round 5 section), which a 3-decimal comparison would also catch, but a 0.05 %
    # shortfall would not.
    inp = bs.BargeInput(71.56, 15.0, 3.5, 2.5)
    est = bs.estimate(inp)
    g = est.hull_girder
    assert g["utilisation_exact"] <= 1.0
    assert min(g["sm_deck_cm2_m"], g["sm_bottom_cm2_m"]) >= g["smr_cm2_m"]
    for name, plate in (("deck_longitudinal", "deck"), ("bottom_longitudinal", "bottom")):
        m = member(est, name)
        web, flange, thick = (int(v) for v in m["section"][1:].split("x"))
        _, sm = bs.angle_with_plate(web, flange, thick, 610.0, est.plates_mm[plate])
        assert m["provided_sm_cm3"] == round(sm, 1)


def test_angle_modulus_with_final_plate():
    _, sm = bs.angle_with_plate(125, 75, 8, 610, 8.5)
    assert sm == pytest.approx(105.49, abs=0.01)


def test_longitudinals_are_counted_per_bay():
    est = bs.estimate(bs.BargeInput(**X40))
    # Three 5 m bays: ceil(5 / 0.61) - 1 = 8 each, 24 per face; 5 transverse bulkheads x 24.
    n_bottom, n_deck, *_ , n_tbhd, _ = bs._counts(bs.BargeInput(**X40))
    assert (n_bottom, n_deck, n_tbhd) == (24, 24, 5)
    assert est.part_count["bulkhead_stiffeners"] == 120
    assert est.part_count["longitudinals"] == (24 + 24 + 2 * 5 + 2 * 5) * 4
    # 13 rings x (260 / 13 = 20 parts + a web and a face on each of 2 longitudinal bulkheads).
    assert est.part_count["web_frame_parts"] == 13 * (20 + 4) == 312
    assert est.part_count["total"] == 100 + 272 + 312 + 120


@pytest.mark.parametrize("grade, expected", [("AH40", 6.5), ("AH36", 6.5), ("A", 7.5)])
def test_bulkhead_plate_yield_capped_by_tensile_strength(grade, expected):
    # 3-2-6/5.1: Y = min(390, 0.72 x 510 = 367.2) for AH40; t = 610 sqrt(235/367.2 x 7.2)/290 + 1.5
    # = 6.0152 -> 6.5 mm (5.8813 -> 6.0 with Y = 390). AH36: Y = 352.8 -> 6.106 -> 6.5; A: 7.144 -> 7.5.
    plates, _ = bs.plate_thicknesses(bs.BargeInput(60.0, 15.0, 7.2, 4.0, grade=grade))
    assert plates["bulkhead"] == expected
    assert bs.yield_for_bulkheads(bs.GRADES["AH40"]) == pytest.approx(367.2)
    assert bs.yield_for_bulkheads(bs.GRADES["AH36"]) == pytest.approx(352.8)


def test_hdb_reference_uses_loaded_draft_proxy():
    refs = {r["name"]: r for r in json.loads(REFS.read_text())["references"]}
    hdb = next(r for n, r in refs.items() if n.startswith("Crowley HDB"))
    assert hdb["draft_m"] == 5.8 and "proxy" in hdb["draft_basis"]


def test_wide_shallow_form_is_flagged_and_estimate_is_indicative():
    est = bs.estimate(bs.BargeInput(**X40))
    assert any("B/D = 4.29" in w for w in est.warnings)
    assert "estimate_status" in est.assumptions
    assert bs.estimate(base(beam_m=12.0)).warnings == []  # B/D = 3.0


def test_numpy_scalar_inputs_match_python_floats():
    plain = bs.estimate(bs.BargeInput(**X40))
    numpy = bs.estimate(bs.BargeInput(np.int32(40), np.int32(15), np.float32(3.5), np.float64(2.5),
                                      n_long_bulkheads=np.int64(2)))
    assert numpy.weights_t == plain.weights_t
    assert json.dumps(numpy.to_dict())  # inputs converted to plain Python numbers


@pytest.mark.parametrize("bad", [dict(depth_m=float("nan")), dict(draft_m=float("inf")), dict(beam_m=True),
                                 dict(n_long_bulkheads=1.5), dict(deck_load_kpa=float("nan")),
                                 dict(length_m=31.0), dict(grade=None)])
def test_unusual_inputs_are_rejected(bad):
    with pytest.raises(ValueError):
        bs.estimate(base(**bad))


def _independent_inertia(inp, plates, est):
    """Midship I (cm2-m2) assembled here, not by hull_girder.

    Plates and side / bulkhead rows as in round 4 (rows at j D / (n + 1)). Bottom and deck angles
    are split into a t x (H - t) web and an F x t flange, measured inward from the plate lines at
    0 and D, with their own inertia (round 5, point 1; no fixed 80 mm offset).
    """
    B, D = inp.beam_m, inp.depth_m
    t = {k: v / 1000 for k, v in plates.items()}
    area = {m["name"]: m["area_cm2"] / 1e4 for m in est.members}
    n_bottom, n_deck, n_side, n_lbhd, *_ = bs._counts(inp)
    nlb = inp.n_long_bulkheads
    elems = [(B * t["bottom"], 0.0, B * t["bottom"] ** 3 / 12), (B * t["deck"], D, B * t["deck"] ** 3 / 12),
             (2 * D * t["side"], D / 2, 2 * t["side"] * D ** 3 / 12),
             (nlb * D * t["bulkhead"], D / 2, nlb * t["bulkhead"] * D ** 3 / 12)]
    for name, n, foot, sign in (("bottom_longitudinal", n_bottom, 0.0, 1), ("deck_longitudinal", n_deck, D, -1)):
        H, F, th = (int(v) / 1000 for v in member(est, name)["section"][1:].split("x"))
        elems.append((n * th * (H - th), foot + sign * (H - th) / 2, n * th * (H - th) ** 3 / 12))
        elems.append((n * F * th, foot + sign * (H - th / 2), n * F * th ** 3 / 12))
    for j in range(1, n_side + 1):
        elems.append((2 * area["side_longitudinal"], j * D / (n_side + 1), 0.0))
    for j in range(1, n_lbhd + 1):
        elems.append((nlb * area["bulkhead_stiffener"], j * D / (n_lbhd + 1), 0.0))
    a = sum(e[0] for e in elems)
    na = sum(e[0] * e[1] for e in elems) / a
    return sum(e[2] + e[0] * (e[1] - na) ** 2 for e in elems) * 1e4


def test_hull_girder_inertia_uses_discrete_rows():
    # Round 4, point 1. L = 0.96 x 71.56 = 68.6976 m; 3-2-1/5: I >= 0.03 x SMR x L
    # = 0.03 x 5978.7338 x 68.6976 = 12321.74 cm2-m2. Side and bulkhead stiffeners lie in five rows
    # at j D / 6 (mean squared offset D^2/18, not the D^2/12 of a strip). Round 5: bottom L150x90x9
    # and deck L100x65x7 at their own centroids, so 10.5 / 9.0 mm gives 12255.7 (short, ratio 1.00539)
    # and the loop steps to 11.0 / 9.5 mm, 12718.5.
    inp = bs.BargeInput(71.56, 15.0, 3.5, 2.5).cleaned()
    est = bs.estimate(inp)
    plates, _ = bs.plate_thicknesses(inp)
    _, _, geometry = bs.framing(inp, plates)
    counts = bs._counts(inp)
    short_plates = {**plates, "bottom": 10.5, "deck": 9.0}
    short = bs.hull_girder(inp, short_plates, geometry, counts)
    assert short["inertia_required_cm2_m2"] == pytest.approx(12321.7, abs=0.1)
    assert _independent_inertia(inp, short_plates, est) == pytest.approx(short["inertia_cm2_m2"], abs=0.05)
    assert short["inertia_utilisation_exact"] > 1.005
    assert (est.plates_mm["bottom"], est.plates_mm["deck"]) == (11.0, 9.5)
    g = est.hull_girder
    assert _independent_inertia(inp, est.plates_mm, est) == pytest.approx(g["inertia_cm2_m2"], abs=0.05)
    assert g["inertia_utilisation_exact"] <= 1.0
    # 408.40 t at 11 / 9.5 mm plus the bulkhead webs of point 3: 24 rings x 2 x 3.5 m x 30.0 cm2
    # x 7.85 = 3.956 t structural, x 1.08 x 1.05 = 4.486 t -> 412.89 t.
    assert est.weights_t["lightship"] == pytest.approx(412.89, abs=0.005)


def test_deck_longitudinal_k_from_final_section_for_higher_strength_steel():
    # Round 4, point 2. 90 m AH32: with k = 1 the deck longitudinal is L75x50x7 (35.79 cm3). At the
    # r3 section, k = 12860.1454 x (6 - 2.780701) / 35071.0297 = 1.18048, c = 1/(1.709 - 0.651k)
    # = 1.063256, h = 0.02 x 86.4 + 0.76 = 2.488 m: 7.8 x 1.063256 x 2.488 x 0.625 x 2^2 x 0.78
    # = 40.236 cm3, so L75x50x7 is short.
    inp = bs.BargeInput(90, 15, 6, 2.5, frame_spacing_m=2, longitudinal_spacing_mm=625, grade="AH32")
    assert bs.deck_beam_demands(inp, 1.180480114)["sm_31_cm3"] == pytest.approx(40.236, abs=0.001)
    assert bs.angle_with_plate(75, 50, 7, 625, 8.0)[1] == pytest.approx(35.788, abs=0.001)
    est = bs.estimate(inp)
    g = est.hull_girder
    smr_31 = g["smr_cm2_m"] / 0.78
    k = smr_31 * (6 - g["neutral_axis_m"]) / g["inertia_cm2_m2"]
    assert k == pytest.approx(g["deck_k"], abs=2e-4) and k > 1
    deck = member(est, "deck_longitudinal")
    assert deck["section"] == "L100x65x7"
    demand = 7.8 / (1.709 - 0.651 * g["deck_k_exact"]) * 2.488 * 0.625 * 4 * 0.78
    assert deck["required_sm_cm3"] == pytest.approx(demand, abs=0.05)
    assert bs.angle_with_plate(100, 65, 7, 625, est.plates_mm["deck"])[1] >= demand
    # Ordinary steel: k < 1 is raised to 1, so the grade A sweep demand stays 59.35 cm3 (3.3 governs).
    ex = bs.estimate(bs.BargeInput(**X40))
    assert ex.hull_girder["deck_k_exact"] < 1
    assert member(ex, "deck_longitudinal")["required_sm_cm3"] == pytest.approx(59.3, abs=0.05)


@pytest.mark.parametrize("n_lb", [2, np.int32(2), np.int64(2)])
def test_longitudinal_bulkhead_webs_support_the_stiffener_span(n_lb):
    # Round 4, point 3. The 2.4 m span of the bulkhead stiffeners needs a vertical web on each
    # longitudinal bulkhead at every ring. 3-2-6/5.5.1: h = 0.8 x 1.75 + 1.22 = 2.62 m,
    # SM = 4.74 x 1.0 x 2.62 x 2.4 x 3.5^2 = 365.11 cm3; 5.5.2 depth 83.5 x 3.5 = 292.25 -> 300 mm.
    # T300x7+100x7 on 0.33 x 3500 = 1155 mm of 6 mm plate: 28 cm2, 396.90 cm3.
    est = bs.estimate(bs.BargeInput(**{**X40, "n_long_bulkheads": n_lb}))
    web = member(est, "long_bulkhead_web")
    assert web["required_sm_cm3"] == pytest.approx(365.11, abs=0.05)
    assert web["section"] == "T300x7+100x7" and web["area_cm2"] == 28.0
    assert web["provided_sm_cm3"] == pytest.approx(396.90, abs=0.05)
    # 13 rings x 2 webs x 3.5 m x 28 cm2 x 7.85 = 2.000 t on top of r3's 21.26 t.
    assert est.weights_t["web_frames"] == pytest.approx(21.26 + 2.0, abs=0.01)
    assert est.part_count["web_frame_parts"] == 260 + 52


def test_no_bulkhead_webs_without_longitudinal_bulkheads():
    est = bs.estimate(bs.BargeInput(**{**X40, "n_long_bulkheads": 0}))
    assert "long_bulkhead_web" not in {m["name"] for m in est.members}
    n_rings = bs._counts(bs.BargeInput(**X40))[5]
    assert est.part_count["web_frame_parts"] == n_rings * (4 + 4 + 4)


@pytest.mark.parametrize("length", [40.0, 45.0, 50.0, 55.0, 60.0, 65.0, 70.0])
def test_sweep_cases_clear_both_girder_limits(length):
    g = bs.estimate(bs.BargeInput(length, 15.0, 3.5, 2.5)).hull_girder
    assert g["utilisation_exact"] <= 1.0 and g["inertia_utilisation_exact"] <= 1.0


@pytest.mark.parametrize("load", [80.0, np.int32(80), np.float32(80.0)])
def test_deck_plating_meets_cargo_load_minimum(load):
    # Round 3, point 2. 3-2-3/1.5 -> 1.1.4: t = 0.00395 x 610 x sqrt(80 / 7.07) + 1.5 = 9.605 -> 10.0 mm,
    # above 1.1.2(a) 0.009 x 610 + 2.4 = 7.89 and (b) 5.493 mm.
    plates, clauses = bs.plate_thicknesses(bs.BargeInput(40, 15, 3.5, 2.5, deck_load_kpa=load))
    assert plates["deck"] == 10.0
    assert "1.1.4" in clauses["deck"]
    # Default p = 10.05 x 2.5 x 40/38.4 = 26.17 kPa: 0.00395 x 610 x sqrt(26.17/7.07) + 1.5 = 6.136, not governing.
    assert bs.plate_thicknesses(bs.BargeInput(**X40))[0]["deck"] == 8.0


def test_shell_final_check_after_grade_correction():
    # Round 3, point 3. AH40, D 7.2: bottom (8.662 - 2.599) x 0.68 + 2.599 = 6.722 -> 7.0 before.
    # 3-2-2/1 -> 3-2-7/3.1, a = 2.4/0.61 > 2, k = 1, Y = 367.2, h = D:
    # 610 x sqrt(235 x 7.2 / 367.2) / 254 + 2.5 = 7.655 -> 8.0 mm (bottom and side).
    inp = bs.BargeInput(60, 15, 7.2, 4, grade="AH40")
    assert bs.shell_tank_minimum_mm(inp.cleaned()) == pytest.approx(7.6552, abs=1e-4)
    plates, _ = bs.plate_thicknesses(inp)
    assert plates["bottom"] == 8.0 and plates["side"] == 8.0
    assert plates["bulkhead"] == 6.5  # the corrected watertight bulkhead result stays


def test_tank_k_for_short_panels():
    # 3-2-7/3.1 k = (3.075 sqrt(a) - 2.077)/(a + 0.272): a = 1.5 gives 0.953211; a = 2 gives 0.99987 (continuous).
    assert bs.tank_bulkhead_k(1.5) == pytest.approx(0.953211, abs=1e-6)
    assert bs.tank_bulkhead_k(2.0) == pytest.approx(0.99987, abs=1e-5)
    assert bs.tank_bulkhead_k(2.01) == 1.0
    # Frame spacing 915 mm, s = 610: a = 1.5; 610 x 0.953211 x sqrt(3.5) / 254 + 2.5 = 6.783 mm.
    inp = bs.BargeInput(40, 15, 3.5, 2.5, frame_spacing_m=0.915).cleaned()
    assert bs.shell_tank_minimum_mm(inp) == pytest.approx(6.7827, abs=1e-3)


def test_web_frame_plating_capped_at_33_percent_of_span():
    # Round 3, point 4. 5-1-1/7 deck transverse at 26.89 kPa: 4.74 x 2.4 x 5^2 x 26.89 / 7.07 = 1081.685 cm3.
    # 3-1-2/13.1 width = min(2400, 0.33 x 5000) = 1650 mm; T300x7+425x7 then gives 1081.403, short.
    assert bs.tee_with_plate(300, 7, 425, 7, 1650, 8)[1] == pytest.approx(1081.403, abs=1e-3)
    est = bs.estimate(bs.BargeInput(40, 15, 3.5, 2.5, deck_load_kpa=26.89))
    deck = member(est, "deck_transverse")
    assert deck["required_sm_cm3"] == pytest.approx(1081.7, abs=0.05)
    web, flange = deck["section"][1:].split("+")
    depth, tw = (float(v) for v in web.split("x"))
    fw, tf = (float(v) for v in flange.split("x"))
    _, sm = bs.tee_with_plate(depth, tw, fw, tf, 1650, est.plates_mm["deck"])
    assert sm >= 1081.685
    assert deck["provided_sm_cm3"] == round(sm, 1)
    # Example (40 m, default load): bottom and deck webs on 1650 mm, side web on 0.33 x 3500 = 1155 mm.
    ex = bs.estimate(bs.BargeInput(**X40))
    provided = [member(ex, n)["provided_sm_cm3"] for n in ("bottom_transverse", "deck_transverse", "side_transverse")]
    assert provided == [1676.2, 1081.4, 788.2]  # side web on 8.0 mm since round 5 (sheer strake)
    assert bs.tee_with_plate(450, 7.5, 100, 7.5, 1155, 8.0)[1] == pytest.approx(788.2, abs=0.05)


@pytest.mark.parametrize("light, inside", [(363.47, False), (np.float32(363.47), False), (363.45, True),
                                           (np.int32(300), True), (233.64, False), (363.4585, False)])
def test_weight_check_compares_unrounded_band(light, inside):
    # Round 3, point 5. At 50 m (round 5, unrounded tee areas) the lightship is 259.612840 t;
    # +40 % = 363.457975 t, shown as 363.5; -10 % = 233.651556 t. 363.4585 lay inside round 4's
    # 363.459471 limit, which came from the displayed 68.88 cm2 bottom-transverse area.
    ref = dict(name="test", type="box", source="synthetic", length_m=50, beam_m=15, depth_m=3.5, draft_m=2.5,
               lightship_t=light)
    rows, summary = sw.weight_check([ref])
    assert rows[0]["band_high_t"] == 363.5  # display value
    assert rows[0]["within_band"] is inside and summary["all_within_band"] is inside
    est = bs.estimate(bs.BargeInput(50, 15, 3.5, 2.5))
    assert est.weight_band_exact_t[1] == pytest.approx(363.457975, abs=1e-6)


@pytest.mark.parametrize("field, value", [("draft_m", None), ("lightship_t", float("nan")),
                                          ("lightship_t", None)])
def test_weight_check_rejects_missing_or_nan_fields(field, value):
    refs = json.loads(REFS.read_text())["references"]
    broken = [dict(r) for r in refs]
    for r in broken:  # the whole column missing or NaN
        if value is None:
            r.pop(field)
        else:
            r[field] = value
    with pytest.raises(ValueError, match=field):
        sw.weight_check(broken)


def test_girder_places_bottom_and_deck_angles_at_their_own_centroids():
    # Round 5, point 1. 79 m, frame 4 m: L = 75.84 m, I_req = 0.03 x 8159.428765 x 75.84 = 18564.33.
    # L250x90x12: web 12 x 238 at 119 mm, flange 90 x 12 at 244 mm -> centroid 603384 / 3936
    # = 153.299 mm; L150x90x9: 207319.5 / 2079 = 99.721 mm. With the fixed 80 mm offset 10 / 8.5 mm
    # gave 18582.47 (accepted); at the own centroids it is 18315.65, NA 1.800952 m, ratio 1.01358,
    # so the loop steps to 10.5 / 9.0 mm, I = 18921.46, lightship 520.42 -> 530.96 t.
    assert bs.angle_centroid_m((250, 90, 12)) == pytest.approx(0.153299, abs=1e-6)
    assert bs.angle_centroid_m((150, 90, 9)) == pytest.approx(0.099721, abs=1e-6)
    inp = bs.BargeInput(79, 15, 4, 2.5, frame_spacing_m=4).cleaned()
    plates, _ = bs.plate_thicknesses(inp)
    _, _, geometry = bs.framing(inp, plates)
    assert geometry["bottom_longitudinal"][1] == (250, 90, 12) and geometry["deck_longitudinal"][1] == (150, 90, 9)
    g = bs.hull_girder(inp, {**plates, "bottom": 10.0, "deck": 8.5}, geometry, bs._counts(inp))
    assert g["inertia_required_cm2_m2"] == pytest.approx(18564.33, abs=0.05)  # shown to 0.1
    assert 0.03 * 8159.428765 * 75.84 / g["inertia_utilisation_exact"] == pytest.approx(18315.65, abs=0.01)
    assert g["neutral_axis_m"] == pytest.approx(1.800952, abs=1e-3)
    assert g["inertia_utilisation_exact"] == pytest.approx(1.01358, abs=1e-5)
    est = bs.estimate(inp)
    assert _independent_inertia(inp, {**plates, "bottom": 10.0, "deck": 8.5}, est) == pytest.approx(18315.65, abs=0.01)
    assert (est.plates_mm["bottom"], est.plates_mm["deck"]) == (10.5, 9.0)
    assert est.hull_girder["inertia_cm2_m2"] == pytest.approx(18921.46, abs=0.05)
    assert est.weights_t["lightship"] == pytest.approx(530.96, abs=0.005)
    # 70 m sweep case: offsets 99.721 / 67.070 mm, NA 1.586996 m, 9.5 / 8.0 mm gives 11292.94 < 11293.91.
    inp70 = bs.BargeInput(70, 15, 3.5, 2.5).cleaned()
    p70, _ = bs.plate_thicknesses(inp70)
    _, _, geo70 = bs.framing(inp70, p70)
    g70 = bs.hull_girder(inp70, {**p70, "bottom": 9.5, "deck": 8.0}, geo70, bs._counts(inp70))
    assert bs.angle_centroid_m(geo70["deck_longitudinal"][1]) == pytest.approx(0.067070, abs=1e-6)
    assert g70["inertia_cm2_m2"] == pytest.approx(11292.94, abs=0.06)
    assert g70["inertia_utilisation_exact"] == pytest.approx(1.000086, abs=1e-6)
    assert bs.estimate(inp70).plates_mm["bottom"] == 10.0


def test_longitudinal_weight_moments_use_angle_centroids():
    # Round 5, point 1: the weight VCG of bottom and deck longitudinals uses the same centroids.
    est = bs.estimate(bs.BargeInput(**X40))
    w = est.weights_t
    inp = bs.BargeInput(**X40).cleaned()
    plates, _ = bs.plate_thicknesses(inp)
    _, _, geometry = bs.framing(inp, plates)
    zb = bs.angle_centroid_m(geometry["bottom_longitudinal"][1])
    zd = 3.5 - bs.angle_centroid_m(geometry["deck_longitudinal"][1])
    assert zb == pytest.approx(0.099721, abs=1e-6)  # L150x90x9
    assert zd == pytest.approx(3.5 - 0.067070, abs=1e-6)  # L100x65x7
    assert w["bottom_longitudinals"] > 0 and w["deck_longitudinals"] > 0
    # Independent steel KG 1.658252 m (second reader); both moments at 80 mm would give 1.656 m.
    assert est.steel_kg_above_base_m == 1.658


@pytest.mark.parametrize("load, side", [(None, 8.0), (80.0, 10.0), (np.int32(80), 10.0)])
def test_side_carries_the_sheer_strake_minimum(load, side):
    # Round 5, point 2. 3-2-2/3.3: sheer strake not less than the required deck stringer. 40 m:
    # 3-2-3/1.1.2(a) 0.009 x 610 + 2.4 = 7.89 -> 8.0 mm (3-2-2/3.1 gave 7.5); at 80 kPa 1.1.4 gives
    # 9.605 -> 10.0 mm. Both full sides plus end plates: 2 x 40 x 3.5 x 0.0005 x 7.85 = 1.099 t
    # and 2 x 15 x 3.5 x 0.0005 x 7.85 = 0.412 t.
    plates, clauses = bs.plate_thicknesses(bs.BargeInput(**X40, deck_load_kpa=load))
    assert plates["side"] == side
    assert "3.3" in clauses["side"]
    if load is None:
        est = bs.estimate(bs.BargeInput(**X40))
        assert est.weights_t["side_plating"] == pytest.approx(2 * 40 * 3.5 * 0.008 * 7.85, abs=0.005)


def test_deck_includes_forward_end_minimum():
    # Round 5, point 3. 70 m, s = 400 mm: midship 1.1.2(a) 0.009 x 400 + 2.4 = 6.0, (b) 4.448, cargo 5.0.
    # 3-2-3/1.7 forward of 0.05L: 0.03 x 67.2 + 0.0036 x 400 + 2.8 = 6.256 -> 6.5 mm; 0.01 x 400 = 4.0.
    plates, clauses = bs.plate_thicknesses(bs.BargeInput(70, 15, 4, 2.5, longitudinal_spacing_mm=400))
    assert plates["deck"] == 6.5
    assert "1.7" in clauses["deck"]
    assert bs.estimate(bs.BargeInput(70, 15, 4, 2.5, longitudinal_spacing_mm=400)).plates_mm["deck"] >= 6.5


@pytest.mark.parametrize("light, inside", [(335.46, False), (np.float32(335.45), True), (335.4585, True)])
def test_band_uses_unrounded_tee_areas(light, inside):
    # Round 5, point 4. 46 m: T625x9.5+100x9.5 is (625 + 100) x 9.5 / 100 = 68.875 cm2, not the displayed
    # 68.88. Lightship 239.613261 t; +40 % = 335.458566 t, so 335.46 is outside.
    est = bs.estimate(bs.BargeInput(46, 15, 3.5, 2.5))
    assert member(est, "bottom_transverse")["section"] == "T625x9.5+100x9.5"
    assert est.weight_band_exact_t[1] == pytest.approx(335.458566, abs=1e-6)
    ref = dict(name="test", type="box", source="synthetic", length_m=46, beam_m=15, depth_m=3.5, draft_m=2.5,
               lightship_t=light)
    rows, summary = sw.weight_check([ref])
    assert rows[0]["within_band"] is inside and summary["all_within_band"] is inside


def test_hull_girder_handles_missing_bulkheads_and_numpy_counts():
    # Unusual inputs: no longitudinal bulkheads and an int32 count give the same girder.
    plain = bs.estimate(bs.BargeInput(**X40, n_long_bulkheads=0))
    numpy = bs.estimate(bs.BargeInput(**X40, n_long_bulkheads=np.int32(0)))
    assert plain.hull_girder == numpy.hull_girder and plain.weights_t == numpy.weights_t


@pytest.mark.parametrize("dims, plates, lightship", [
    ((121.92, 30.48, 7.62, 5.97), (22.5, 20.0, 20.0), 3298.18),  # Crowley 400-L
    ((121.92, 36.5, 7.62, 5.8), (23.0, 20.5, 20.5), 3960.00),  # Crowley HDB, loaded draft proxy
])
def test_side_follows_deck_thickened_for_the_hull_girder(dims, plates, lightship):
    # Round 6. 3-2-2/3.3 compares the sheer strake with the required deck at the same section; the girder
    # steps of 3-2-1/3.1 thicken the one deck thickness, so the one side thickness follows. Round 5 left the
    # side at 12.5 mm (400-L 23/20.5 mm, 3176.19 t; HDB 23.5/21 mm, 3827.68 t). With the side stepping
    # too, the girder holds one step earlier. Unrounded additions (round 7): 400-L +7.5 mm on 2 x 121.92 x
    # 7.62 sides and 2 x 30.48 x 7.62 ends, -0.5 mm on 2 x 121.92 x 30.48 bottom and deck:
    # (13.935456 + 3.483864 - 3.7161216) m^3 x 7.85 = 107.57010744 t structural, x 1.134 = 121.98450184 t.
    # HDB +8 mm sides and ends, -0.5 mm bottom and deck: 116.68621824 t structural, x 1.134 = 132.32217148 t.
    # Differences of the displayed totals (3298.18 - 3176.19 = 121.99 t; 3960.00 - 3827.68 = 132.32 t) are
    # subtractions of rounded endpoints only.
    est = bs.estimate(bs.BargeInput(*dims))
    p = est.plates_mm
    assert (p["bottom"], p["deck"], p["side"]) == plates
    assert est.weights_t["lightship"] == pytest.approx(lightship, abs=0.005)
    assert max(est.hull_girder["utilisation_exact"], est.hull_girder["inertia_utilisation_exact"]) <= 1.0


@pytest.mark.parametrize("cast", [float, np.int32])
def test_side_follows_deck_end_minimum(cast):
    # Round 6. 40 x 12.6 x 3.5 m, s = 1400 mm: 3-2-3/1.7 gives the deck 0.01 x 1400 = 14 mm, while the side
    # in round 5 took max(12.912 end floor, 12.619 tank check, 13.100 midship deck 0.006 x 1400 + 4.7)
    # -> 13.5 mm. Sides and ends +0.5 mm:
    # 2 x (40 + 12.6) x 3.5 x 0.0005 x 7.85 x 1.08 x 1.05 = 1.63884 t, so 247.94 -> 249.58 t.
    est = bs.estimate(bs.BargeInput(cast(40), 12.6, 3.5, 2.5, longitudinal_spacing_mm=cast(1400)))
    assert est.plates_mm["deck"] == 14.0 and est.plates_mm["side"] == 14.0
    assert est.weights_t["lightship"] == pytest.approx(249.58, abs=0.005)


@pytest.mark.parametrize("length", [40.0, 45.0, 50.0, 55.0, 60.0, 65.0, 70.0, 79.0, 121.92])
def test_side_is_never_thinner_than_deck(length):
    est = bs.estimate(bs.BargeInput(length, 15.0, 3.5, 2.5))
    assert est.plates_mm["side"] >= est.plates_mm["deck"]


@pytest.mark.parametrize("beam, side, bottom_deck, structural", [
    (30.48, 0.0075, 0.0005, 107.57010744),  # 400-L
    (36.5, 0.008, 0.0005, 116.68621824),  # HDB
])
def test_side_follows_deck_worked_change(beam, side, bottom_deck, structural):
    # Round 7 point 3: the worked change in the comment above, from unrounded operands.
    volume = 2 * (121.92 + beam) * 7.62 * side - 2 * 121.92 * beam * bottom_deck
    assert volume * 7.85 == pytest.approx(structural, abs=1e-8)


@pytest.mark.parametrize("cast", [float, np.int32])
def test_loading_rejects_lightship_above_displacement_before_rounding(cast):
    # Round 7 point 1. 64 x 15.4 x 0.337 m: displacement 64 x 15.4 x 0.337 x 1.025 = 340.450880 t; unrounded
    # lightship 300.224290125 x 1.08 x 1.05 = 340.454345 t, so cargo is -0.003465 t. Round 6 subtracted the
    # displayed 340.45 t, kept +0.00088 t and returned 0.0 t cargo with GM 57.224 m.
    x = bs.BargeInput(cast(64), 15.4, 3.5, 0.337)
    est = bs.estimate(x)
    assert est.lightship_exact_t == pytest.approx(340.454345, abs=1e-6)
    assert est.weights_t["lightship"] == 340.45
    with pytest.raises(ValueError, match="exceeds displacement"):
        bs.loading_condition(x, est)
    # 0.338 m draft: 341.461120 t displacement admits 1.006775 t of cargo.
    lc = bs.loading_condition(bs.BargeInput(cast(64), 15.4, 3.5, 0.338), est)
    assert lc["deck_cargo_t"] == 1.0 and lc["lightship_t"] == 340.45


def test_loading_uses_unrounded_lightship_and_kg():
    # 45 m sweep row: 1729.6875 - 233.536847 = 1496.150653 t of cargo (1496.2); the displayed 233.54 t gave 1496.1.
    x = bs.BargeInput(45.0, 15.0, 3.5, 2.5)
    est = bs.estimate(x)
    lc = bs.loading_condition(x, est)
    assert lc["deck_cargo_t"] == 1496.2
    kg = (est.lightship_exact_t * est.steel_kg_exact_m + (1729.6875 - est.lightship_exact_t) * 5.5) / 1729.6875
    assert lc["kg_m"] == round(kg, 3)


@pytest.mark.parametrize("field", ["lightship_exact_t", "steel_kg_exact_m"])
def test_loading_rejects_missing_unrounded_values(field):
    import dataclasses

    x = bs.BargeInput(**X40)
    est = dataclasses.replace(bs.estimate(x), **{field: float("nan")})
    with pytest.raises(ValueError, match="unrounded"):
        bs.loading_condition(x, est)


def test_weight_check_mean_uses_unrounded_ratios():
    # Round 7 point 2: mean of full-precision ratios 1.201406179 (1.201); the displayed ratios 1.075, 1.063,
    # 1.309 and 1.359 average 1.2015, which round 6 published as 1.202. Errors -15.72275 % and RMS 18.29293 %.
    path = Path(__file__).resolve().parents[3] / "examples/hydrodynamics/barge_sweep/weight_references.json"
    rows, summary = sw.weight_check(json.loads(path.read_text())["references"])
    assert [r["ratio_published_to_estimate"] for r in rows] == [1.075, 1.063, 1.309, 1.359]
    assert summary["mean_ratio"] == 1.201
    assert (summary["mean_error_pct"], summary["rms_error_pct"]) == (-15.7, 18.3)
    assert all(not k.startswith("_") for r in rows for k in r)


@pytest.mark.parametrize("dtype, dims, margin", [
    # Round 8 point 1. 55 x 16 x 3.5 m at T 0.3271484375 m (all exact in float16): exact volume
    # 880 x 0.3271484375 = 287.890625 m3, 295.087890625 t, against lightship 295.1674732314 t, so cargo is
    # -0.0795826064 t. float16 arithmetic rounds the volume to 288 m3 (295.2 t, +0.0325267686 t).
    (np.float16, (55, 16, 3.5, 0.3271484375), -0.0795826064),
    # 50 x 16 x 3.5 m, float32 draft 0.3265450894832611 m: 261.236071586609 m3 exact, cargo -0.000006560 t;
    # float32 volume 261.236083984375 m3 gave +0.000006148 t.
    (np.float32, (50, 16, 3.5, 0.3265451), -6.560e-6),
])
def test_loading_rejects_numpy_scalars_like_their_float_form(dtype, dims, margin):
    x = bs.BargeInput(*map(dtype, dims))
    est = bs.estimate(x)
    c = x.cleaned()
    exact = c.length_m * c.beam_m * c.draft_m * 1.025 - est.lightship_exact_t
    assert exact == pytest.approx(margin, rel=1e-3)
    for form in (x, c):
        with pytest.raises(ValueError, match="exceeds displacement"):
            bs.loading_condition(form, est)
    # The returned draft is a plain float (JSON-safe) for the admitted load one step deeper.
    deeper = bs.BargeInput(*map(dtype, dims[:3]), dtype(dims[3] + 0.01))
    lc = bs.loading_condition(deeper, est)
    assert type(lc["draft_m"]) is float and lc["deck_cargo_t"] > 0


@pytest.mark.parametrize("draft", [float("nan"), np.float32("nan"), float("inf")])
def test_loading_rejects_nonfinite_draft(draft):
    est = bs.estimate(bs.BargeInput(**X40))
    with pytest.raises(ValueError):
        bs.loading_condition(bs.BargeInput(40.0, 12.6, 3.5, draft), est)
