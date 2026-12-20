"""The coating sensitivity inputs in config/input/ run and state what the solver gives (#4276).

Before, the three files gave coating.resistance_ohm_m2 without a thickness, which the solver
refuses (#5393), and their coating breakdown keys were not read by the solver, so the
stated effects (60 to 70 %, 50 % and 150 %) were not results of this code.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.infrastructure.base_solvers.hydrodynamics.cathodic_protection import (
    CathodicProtection,
)

ROOT = Path(__file__).resolve().parents[2]
FILES = sorted((ROOT / "config" / "input").glob("cp_*_coating.yaml"))


def _run(inputs):
    cfg = {"inputs": dict(copy.deepcopy(inputs), calculation_type="DNV_RP_F103_2010")}
    return CathodicProtection().router(cfg)["results"]


def test_the_three_coating_files_are_present():
    assert [f.name for f in FILES] == [
        "cp_average_coating.yaml", "cp_excellent_coating.yaml", "cp_poor_coating.yaml"]


@pytest.mark.parametrize("path", FILES, ids=[f.stem for f in FILES])
def test_coating_file_runs_and_states_the_solver_results(path):
    doc = yaml.safe_load(path.read_text(encoding="utf-8"))
    assert "resistance_ohm_m2" not in doc["inputs"].get("coating", {})
    results = _run(doc["inputs"])
    stated = doc["results_on_main"]
    pipeline = doc["inputs"]["pipeline"]
    breakdown = results["coating_breakdown_factors"]
    # The solver reads the breakdown constants the file gives.
    assert (breakdown["a"], breakdown["b"]) == (
        pipeline["coating_breakdown_a"], pipeline["coating_breakdown_b"])
    assert breakdown["mean_factor"] == pytest.approx(stated["coating_breakdown_factors"]["mean"])
    demand = results["current_demand_A"]
    for key in ("initial", "mean", "final"):
        assert demand[f"{key}_current_demand_A"] == pytest.approx(stated["current_demand_A"][key])
    assert results["anode_requirements"]["anode_count"] == stated["anode_count"]
    assert results["anode_requirements"]["total_anode_mass_kg"] == pytest.approx(
        stated["total_anode_mass_kg"])
    assert results["attenuation_analysis"]["attenuation_length_m"] == pytest.approx(
        stated["attenuation_length_m"])


@pytest.mark.parametrize("path", FILES, ids=[f.stem for f in FILES])
def test_stated_change_against_good_coating(path):
    doc = yaml.safe_load(path.read_text(encoding="utf-8"))
    good_inputs = copy.deepcopy(doc["inputs"])
    good_inputs["pipeline"].update(coating_breakdown_a=0.005, coating_breakdown_b=0.002)
    good, case = _run(good_inputs), _run(doc["inputs"])
    stated = doc["change_against_good_percent"]
    mean = lambda r: r["current_demand_A"]["mean_current_demand_A"]  # noqa: E731
    assert 100 * (mean(case) / mean(good) - 1) == pytest.approx(stated["mean_current_demand"], abs=0.05)
    mass = lambda r: r["anode_requirements"]["total_anode_mass_kg"]  # noqa: E731
    assert 100 * (mass(case) / mass(good) - 1) == pytest.approx(stated["total_anode_mass"], abs=0.05)
    # Coating breakdown does not enter the attenuation length.
    assert stated["attenuation_length"] == 0.0
