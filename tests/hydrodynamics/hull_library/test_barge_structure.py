"""Barge structure estimator, hydrostatics and sweep (#5908).

Hand values use ABS Rules for Building and Classing Steel Barges, 2021, at the
clauses named in each test.
"""

import csv
import json
import math
from pathlib import Path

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
    # 3-2-2/3.1 side 0.07L + 0.007s = 8.4; 3-2-2/3.5.1 bottom 0.045L + 0.007s + 1.8 = 8.7;
    # 3-2-3/1.1.2(a) deck 0.009s + 2.4 = 7.8 > (b) 6.37; 3-2-6/5.1 bulkhead 6.0 minimum.
    plates, _ = bs.plate_thicknesses(base())
    assert plates == {"side": 8.5, "bottom": 9.0, "deck": 8.0, "bulkhead": 6.0}


def test_higher_strength_bottom_uses_q_factor():
    # 3-2-2/13.3 with Q = 0.72 (3-2-1/11.3): (8.7 - 2.61) x 0.72 + 2.61 = 6.995 -> 7.0 mm
    plates, _ = bs.plate_thicknesses(base(grade="AH36"))
    assert plates["bottom"] == 7.0


def test_hull_girder_required_modulus():
    # 3-2-1/3.1: C1 = 16.33(0.6)^2 - 15.47(0.6) + 7.77 = 4.3668; SMR = C1 x 0.01 x 60^2 x 15 x 1.7
    est = bs.estimate(base())
    assert est.hull_girder["smr_cm2_m"] == pytest.approx(4.3668 * 0.01 * 3600 * 15 * 1.7, abs=0.1)
    assert est.hull_girder["utilisation"] <= 1.0


def test_members_meet_required_modulus():
    est = bs.estimate(base())
    assert len(est.members) == 8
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
    # Observed: the rule-minimum estimate is 9-27 % below each published lightship.
    assert 1.0 < summary["min_ratio"] and summary["max_ratio"] < 1.4
    assert summary["all_within_band"]


def test_sweep_without_rao_writes_csv(tmp_path):
    rows = sw.run_sweep([40.0, 70.0], 15.0, 3.5, 2.5, tmp_path, rao=False)
    sw.write_csv(rows, tmp_path / "s.csv")
    table = list(csv.DictReader((tmp_path / "s.csv").open()))
    assert [float(r["length_m"]) for r in table] == [40.0, 70.0]
    assert all(float(r["gm_m"]) > 0 and float(r["lightship_t"]) > 0 for r in table)
    assert math.isclose(float(table[0]["displacement_t"]), 40 * 15 * 2.5 * 1.025, rel_tol=1e-3)
