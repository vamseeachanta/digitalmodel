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
    assert len(est.members) == 9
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
    # 3-2-6/5.3, lowest row 0.61 m above base: h = 0.8 x (3.5 - 0.61) + 1.22 = 3.532 m;
    # SM = 7.8 x 0.70 x 3.532 x 0.61 x 2.4^2 = 67.76 cm3.
    lbhd = member(est, "bulkhead_stiffener")
    assert lbhd["required_sm_cm3"] == pytest.approx(67.76, abs=0.05)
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
    # At 71.56 m the deck/bottom loop meets SMR / SM = 1.00036, which rounds to 1.000.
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
    assert est.part_count["total"] == 100 + 272 + 260 + 120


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
