# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 follow-up to #7440 (after-merge read): TTR case specs varied by the
``case_spec`` expanders, and the domain of every riser and criteria value.

Comparators use ``math`` only: Archimedes' principle for the submerged weight
``w`` and ``T_base = (TF - 1) [w (d + h) + buoyancy per metre times h]`` for the base effective tension, with
``d`` the water depth and ``h`` the tensioner elevation above mean water
level. All riser inputs are the synthetic screening values (assumed) of
tests/subsea/riser/test_ttr_cases_7292.py; they are not catalogue rows.
"""
from __future__ import annotations

import copy
import datetime
import json
import math
import re

import numpy as np
import pytest

from digitalmodel.parametrics.case_spec import CaseSpecError, full_factorial, latin_hypercube
from digitalmodel.subsea.riser import ttr_cases

G = 9.80665
ERR = (TypeError, ValueError)  # validate refuses a wrong type with TypeError, a bad value with ValueError
OD, WT = 0.27305, 0.020244
TUBING = ((0.1143, 0.00688),)
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": TUBING,
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": 207.0e9,
    "contents_density_kg_m3": 800.0,
}
CRITERIA = {"minimum_tension_factor": 1.3, "stroke_capacity_m": 7.5}
BASIS = "synthetic generic 10.75 in casing with 4.5 in tubing; assumed values, not a design"
TENSIONER = {"arrangement": "push_up", "nominal_gas_pressure_pa": 10.0e6,
             "gas_volume_m3": 2.0, "polytropic_exponent": 1.3}
BRIDGE = {
    "drag_coefficient": 1.0, "added_mass_coefficient": 1.0, "poisson_ratio": 0.3,
    "segment_length_m": 10.0, "tensioner_count": 4, "tensioner_stiffness_kn_per_m": 500.0,
    "tensioner_radius_m": 2.0, "tensioner_height_m": 5.0,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 10.0,
}
JOINT = {"length_m": 20.0, "base_wall_thickness_m": 0.050, "section_count": 4,
         "wellhead_bending_stiffness_kn_m_per_rad": 1.0e5}


def _w() -> float:
    def ann(d, t):
        return math.pi / 4 * (d**2 - (d - 2 * t) ** 2)
    steel = ann(OD, WT) + ann(*TUBING[0])
    contents = math.pi / 4 * (OD - 2 * WT) ** 2 - ann(*TUBING[0])
    return G * (7850 * steel + 800 * contents - 1025 * math.pi / 4 * OD**2)


ARGS = dict(host_type="spar", water_depth_m=1000.0, top_elevation_m=20.0,
            seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=40.0,
            current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)


def _case(**kw):
    args = dict(ARGS)
    args.update(kw)
    return ttr_cases.ttr_case(**args)


def _base_t(depth, elevation=20.0, tf=1.5):
    return (tf - 1.0) * (_w() * (depth + elevation) + 1025 * G * math.pi * OD**2 / 4 * max(0, elevation))


# --- CHANGES 1: the riser length follows the varied depth and elevation ---------

def test_full_factorial_depth_gives_each_depth_its_own_tension():
    cases = full_factorial(_case(), {"environment.water_depth_m": [500.0, 1000.0, 2000.0]})
    got = [ttr_cases.run_ttr_case(c)["base_tension_n"] for c in cases]
    # The dry 20 m adds 5885.98 N at the base for TF = 1.5.
    assert got == pytest.approx([_base_t(500.0), _base_t(1000.0), _base_t(2000.0)], rel=1e-12)
    assert got[0] == pytest.approx(303041.0, abs=0.1)
    assert got[2] == pytest.approx(1160218.9, abs=0.1)


def test_full_factorial_elevation_and_latin_hypercube_depth():
    cases = full_factorial(_case(), {"structure.top_elevation_m": [0.0, 40.0]})
    got = [ttr_cases.run_ttr_case(c)["base_tension_n"] for c in cases]
    assert got == pytest.approx([571451.9, 606082.0], abs=0.1)
    lhs = latin_hypercube(_case(), {"environment.water_depth_m": (500.0, 2000.0)},
                          n_samples=3, seed=1)
    for c in lhs:
        d = c["environment"]["water_depth_m"]
        assert ttr_cases.run_ttr_case(c)["base_tension_n"] == pytest.approx(_base_t(d), rel=1e-12)


def test_modular_spec_line_follows_the_varied_depth():
    (case,) = full_factorial(_case(top_offset_m=0.0), {"environment.water_depth_m": [500.0]})
    spec = ttr_cases.to_modular_spec(case, bridge=BRIDGE)
    assert spec["environment"]["water"]["depth"] == 500.0
    assert sum(s["length"] for s in spec["riser"]["lines"][0]["sections"]) == pytest.approx(520.0)
    # TF times the wet and dry weights gives 909.123 kN.
    assert spec["riser"]["tensioners"][0]["total_tension"] == pytest.approx(
        1.5 * (_w() * 520.0 + 1025 * G * math.pi * OD**2 / 4 * 20) / 1000.0, rel=1e-12)
    diff = ttr_cases.stress_joint_step_difference(case, stress_joint=JOINT)
    full = ttr_cases.stress_joint_step_difference(_case(top_offset_m=0.0), stress_joint=JOINT)
    assert diff["written_weight_n"] < 0.6 * full["written_weight_n"]


def test_a_stale_stored_length_is_refused():
    case = _case()
    case["structure"]["length_m"] = 1020.0          # an older spec that carries the length
    assert ttr_cases.run_ttr_case(case)["base_tension_n"] == pytest.approx(_base_t(1000.0), rel=1e-12)
    case["environment"]["water_depth_m"] = 3000.0   # hand-edited depth, stale length
    with pytest.raises(ERR, match="length_m"):
        ttr_cases.run_ttr_case(case)
    with pytest.raises(ERR, match="length_m"):
        ttr_cases.to_modular_spec(case, bridge=BRIDGE)
    with pytest.raises(ERR, match="length_m"):
        ttr_cases.stress_joint_step_difference(case, stress_joint=JOINT)


def test_spec_holds_no_second_copy_of_the_length():
    case = _case()
    assert "length_m" not in case["structure"]
    assert json.loads(json.dumps(case)) == case


# --- CHANGES 2: every riser and criteria value is checked -----------------------

BAD = [True, False, np.bool_(True), None, math.nan, math.inf, -math.inf, "1000",
       1 + 0j, np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
       datetime.timedelta(seconds=1), datetime.date(2026, 1, 1), np.ma.masked,
       np.float64("nan"), 10**400]
POSITIVE_KEYS = [("riser", "outer_diameter_m"), ("riser", "wall_thickness_m"),
                 ("riser", "steel_density_kg_m3"), ("riser", "youngs_modulus_pa"),
                 ("criteria", "minimum_tension_factor"), ("criteria", "stroke_capacity_m")]


@pytest.mark.parametrize("group,key", POSITIVE_KEYS + [("riser", "contents_density_kg_m3")])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_bad_riser_and_criteria_values_are_refused(group, key, bad):
    values = dict(RISER if group == "riser" else CRITERIA)
    values[key] = bad
    with pytest.raises(ERR, match=key):
        _case(**{group: values})


@pytest.mark.parametrize("group,key", POSITIVE_KEYS)
@pytest.mark.parametrize("bad", [0, 0.0, -1.0])
def test_non_positive_riser_and_criteria_values_are_refused(group, key, bad):
    values = dict(RISER if group == "riser" else CRITERIA)
    values[key] = bad
    with pytest.raises(ERR, match=key):
        _case(**{group: values})


def test_negative_contents_density_is_refused_and_zero_runs():
    with pytest.raises(ERR, match="contents_density_kg_m3"):
        _case(riser={**RISER, "contents_density_kg_m3": -1.0})
    assert ttr_cases.run_ttr_case(_case(riser={**RISER, "contents_density_kg_m3": 0.0}))


@pytest.mark.parametrize("bad", [None, "0.1143,0.00688", [(0.1143,)], [(0.1143, 0.00688, 1.0)],
                                 [(0.1143, math.nan)], [(True, 0.00688)], [(0.1143, 0.0)],
                                 [(-0.1143, 0.00688)], [(0.1143, None)], [[0.1143j, 0.00688]],
                                 [[]], np.ma.masked_array([[0.1143, 0.00688]], mask=[[0, 1]])],
                         ids=repr)
def test_bad_inner_strings_are_refused(bad):
    with pytest.raises(ERR, match="inner_strings"):
        _case(riser={**RISER, "inner_strings": bad})


def test_empty_tubing_row_is_not_an_empty_string_list():
    with pytest.raises(ValueError, match="inner_strings"):
        _case(riser=dict(RISER, inner_strings=[[]]))


def test_expansion_cannot_drop_tubing_from_screen_or_bridge():
    (case,) = full_factorial(_case(), {"structure.riser.inner_strings.0": [[]]})
    with pytest.raises(ValueError, match="inner_strings"):
        ttr_cases.run_ttr_case(case)
    with pytest.raises(ValueError, match="inner_strings"):
        ttr_cases.to_modular_spec(case, bridge=BRIDGE)


def test_inner_strings_accept_tuples_lists_arrays_and_empty():
    ref = ttr_cases.run_ttr_case(_case())["base_tension_n"]
    for strings in ([[0.1143, 0.00688]], np.array([[0.1143, 0.00688]]),
                    [(np.float32(0.1143), np.float64(0.00688))]):
        got = ttr_cases.run_ttr_case(_case(riser={**RISER, "inner_strings": strings}))
        assert got["base_tension_n"] == pytest.approx(ref, rel=1e-6)
    for empty in ([], np.empty((0, 2))):
        assert ttr_cases.run_ttr_case(_case(riser=dict(RISER, inner_strings=empty)))


@pytest.mark.parametrize("path", ["analysis.criteria.minimum_tension_factor",
                                  "structure.riser.outer_diameter_m",
                                  "environment.water_depth_m", "load_case.tension_factor"])
@pytest.mark.parametrize("bad", [True, None, "1000", math.nan, math.inf], ids=repr)
def test_values_varied_into_a_spec_are_checked_at_run_time(path, bad):
    # full_factorial refuses these at expansion, naming the axis (#7347 after-merge read).
    with pytest.raises(CaseSpecError, match=re.escape(path)):
        full_factorial(_case(), {path: [bad]})
    # The run-time check still refuses the same value set into a case by hand.
    (case,) = full_factorial(_case(), {path: [1.0]})
    *parents, key = path.split(".")
    node = case
    for part in parents:
        node = node[part]
    node[key] = bad
    with pytest.raises(ERR, match=key):
        ttr_cases.run_ttr_case(case)


@pytest.mark.parametrize("key,bad", [("nominal_gas_pressure_pa", True), ("gas_volume_m3", None),
                                     ("polytropic_exponent", math.nan),
                                     ("gas_volume_m3", 0.0), ("arrangement", "sideways")])
def test_bad_tensioner_values_are_refused(key, bad):
    with pytest.raises(ERR, match=key):
        _case(tensioner={**TENSIONER, key: bad}, host_set_down_m=0.5)


@pytest.mark.parametrize("key,bad", [("poisson_ratio", True), ("drag_coefficient", -1.0),
                                     ("segment_length_m", 0.0), ("tensioner_count", 4.0),
                                     ("tensioner_count", np.timedelta64(4)),
                                     ("tensioner_count", True), ("tensioner_count", 0)])
def test_bad_bridge_values_are_refused(key, bad):
    with pytest.raises(ERR, match=key):
        ttr_cases.to_modular_spec(_case(top_offset_m=0.0), bridge={**BRIDGE, key: bad})


def test_numpy_integer_counts_and_depths_are_accepted():
    spec = ttr_cases.to_modular_spec(
        _case(top_offset_m=0.0, water_depth_m=np.int64(1000)),
        bridge={**BRIDGE, "tensioner_count": np.int64(4)},
        stress_joint={**JOINT, "section_count": np.int32(4)})
    assert spec["riser"]["tensioners"][0]["count"] == 4
    assert type(spec["riser"]["tensioners"][0]["count"]) is int


# --- NOTE 2: exact case ids and array axes ----------------------------------------

def test_matrix_ids_keep_close_values_apart_and_take_numpy_axes():
    fixed = dict(host_type="tlp", top_elevation_m=20.0, seawater_density_kg_m3=1025.0,
                 current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)
    cases = ttr_cases.expand_ttr_matrix(water_depths_m=np.arange(500, 1501, 500),
                                        tension_factors=[1.25, 1.2500001],
                                        top_offsets_m=np.array([0.0, 1.0e6]), **fixed)
    assert len(cases) == 12 and len({c["case_id"] for c in cases}) == 12
    assert [c["environment"]["water_depth_m"] for c in cases[::4]] == [500.0, 1000.0, 1500.0]
    with pytest.raises(ERR, match="duplicate"):
        ttr_cases.expand_ttr_matrix(water_depths_m=[1000.0], tension_factors=[1.5],
                                    top_offsets_m=[0.0, -0.0], **fixed)
    with pytest.raises(ERR, match="case_id"):
        ttr_cases.expand_ttr_matrix(water_depths_m=[1000.0], tension_factors=[1.5],
                                    top_offsets_m=[0.0], case_id="fixed", **fixed)
    for bad in ([], None, [math.nan], [True], "500"):
        with pytest.raises(ERR, match="water_depths_m"):
            ttr_cases.expand_ttr_matrix(water_depths_m=bad, tension_factors=[1.5],
                                        top_offsets_m=[0.0], **fixed)


def test_case_is_isolated_from_the_callers_dicts():
    riser = copy.deepcopy(RISER)
    case = _case(riser=riser)
    riser["outer_diameter_m"] = 1.0
    assert case["structure"]["riser"]["outer_diameter_m"] == OD
