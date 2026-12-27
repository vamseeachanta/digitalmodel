# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: solver-neutral TTR case specs and a worked parametric matrix.

Comparators use ``math`` only: Archimedes' principle for the submerged weight,
``T_base = (TF - 1) (w L + dry displacement correction)`` for the base effective tension and
``sqrt(L^2 + X^2) - L`` for the geometric stroke. All riser inputs are
synthetic screening values (assumed), the same generic 10.75 in casing class
as tests/subsea/riser/test_ttr_screening.py; they are not catalogue rows.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.subsea.riser import ttr_cases

G = 9.80665
OD, WT = 0.27305, 0.020244
TUBING = ((0.1143, 0.00688),)
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": TUBING,
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": 207.0e9,
    "contents_density_kg_m3": 800.0,
}
CRITERIA = {"minimum_tension_factor": 1.3, "stroke_capacity_m": 7.5}
BASIS = "synthetic generic 10.75 in casing with 4.5 in tubing; assumed values, not a design"


def _w() -> float:
    def ann(d, t):
        return math.pi / 4 * (d**2 - (d - 2 * t) ** 2)
    steel = ann(OD, WT) + ann(*TUBING[0])
    contents = math.pi / 4 * (OD - 2 * WT) ** 2 - ann(*TUBING[0])
    return G * (7850 * steel + 800 * contents - 1025 * math.pi / 4 * OD**2)


def _case(**kw):
    args = dict(host_type="spar", water_depth_m=1000.0, top_elevation_m=20.0,
                seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=40.0,
                current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)
    args.update(kw)
    return ttr_cases.ttr_case(**args)


def test_case_spec_is_valid_and_keeps_every_input():
    case = _case()
    validate_case_spec(case)
    assert case["structure"]["type"] == "top_tensioned_riser"
    assert case["structure"]["host_type"] == "spar"
    assert case["structure"]["top_elevation_m"] == 20.0
    assert case["environment"]["water_depth_m"] == 1000.0
    assert case["load_case"]["tension_factor"] == 1.5
    assert case["basis"]["status"] == "synthetic"


def test_run_matches_hand_weight_tension_and_stroke():
    out = ttr_cases.run_ttr_case(_case())
    w, length, x = _w(), 1020.0, 40.0
    assert out["submerged_weight_n_per_m"] == pytest.approx(w, rel=1e-12)
    assert out["tension_factor"] == pytest.approx(1.5)
    assert out["base_tension_n"] == pytest.approx(0.5 * (w * length + 1025 * G * math.pi * OD**2 / 4 * 20), rel=1e-12)
    assert out["geometric_stroke_m"] == pytest.approx(math.hypot(length, x) - length, rel=1e-9)
    assert out["tension_factor_within_criterion"] is True
    assert out["geometric_stroke_ratio"] == pytest.approx(out["geometric_stroke_m"] / 7.5)
    assert any("not established" in s for s in out["not_established"])


def test_inputs_are_refused_rather_than_defaulted():
    with pytest.raises(ValueError, match="host_type"):
        _case(host_type="semi")
    with pytest.raises(ValueError, match="basis"):
        _case(basis=" ")
    with pytest.raises(ValueError, match="riser"):
        _case(riser={k: v for k, v in RISER.items() if k != "youngs_modulus_pa"})
    with pytest.raises(ValueError, match="criteria"):
        _case(criteria={"minimum_tension_factor": 1.3})


def test_worked_matrix_has_twelve_cases_and_each_runs():
    cases = ttr_cases.expand_ttr_matrix(
        water_depths_m=[500.0, 1000.0, 1500.0], tension_factors=[1.3, 1.6],
        top_offsets_m=[0.0, 50.0], host_type="tlp", top_elevation_m=20.0,
        seawater_density_kg_m3=1025.0, current_load_n_per_m=0.0,
        riser=RISER, criteria=CRITERIA, basis=BASIS)
    assert len(cases) == 3 * 2 * 2
    assert len({c["case_id"] for c in cases}) == 12
    results = [ttr_cases.run_ttr_case(c) for c in cases]
    assert sorted({round(r["tension_factor"], 9) for r in results}) == [1.3, 1.6]
    zero = [r for c, r in zip(cases, results) if c["load_case"]["top_offset_m"] == 0.0]
    assert all(r["geometric_stroke_m"] == 0.0 for r in zero)
    assert all(r["tension_factor_within_criterion"] for r in results)
