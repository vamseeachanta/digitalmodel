# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""The jacket, pipeline and hull examples run alone and match hand arithmetic."""

import importlib.util
import math
import os
from pathlib import Path
import subprocess
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
NAMES = ("offshore_jacket", "pipeline_cp", "ship_hull")


def path_of(name):
    return ROOT / f"examples/cathodic_protection/example_{name}.py"


def load(name):
    spec = importlib.util.spec_from_file_location(f"cp_example_{name}", path_of(name))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.mark.parametrize("name", NAMES)
def test_script_runs_alone_and_writes_nothing(name, tmp_path):
    env = {**os.environ, "PYTHONPATH": str(ROOT / "src")}
    run = subprocess.run([sys.executable, str(path_of(name))], cwd=tmp_path, env=env,
                         capture_output=True, text=True, timeout=60)
    assert run.returncode == 0, run.stderr
    assert run.stdout.startswith("Synthetic ")
    assert list(tmp_path.iterdir()) == []


def test_jacket_mass_count_follows_from_the_printed_demand():
    result, per_zone = load("offshore_jacket").design()
    # Zone demand = area * coating factor * density; the printed density is reused
    # here, so the test checks the arithmetic and not the tabulated values.
    areas = {"upper bracing, coated": 1500 * 0.2, "lower bracing, bare": 3000.0,
             "piles below mudline, bare": 2500.0}
    mean = 0.0
    for zone in result.zone_details:
        demand = areas[zone["zone_name"]] * zone["mean_current_density_A_m2"]
        assert zone["mean_current_A"] == pytest.approx(demand)
        mean += demand
    # M = I * 25 y * 8760 h/y / (2000 Ah/kg * 0.9); N = ceil(M / 200 kg).
    mass = mean * 25 * 8760 / (2000 * 0.9)
    assert result.total_anode_mass_kg == pytest.approx(mass, abs=0.01)
    assert result.number_of_anodes_mass == math.ceil(mass / 200)
    assert result.current_output_checked
    assert result.number_of_anodes == max(
        result.number_of_anodes_mass, result.number_of_anodes_initial, result.number_of_anodes_final)
    assert sum(per_zone.values()) == result.number_of_anodes


def test_pipeline_demand_at_each_resistivity():
    module = load("pipeline_cp")
    # pi * 0.508 * 50,000 = 79,796.5 m2; * 0.02 * 10 mA/m2 = 15.959 A at 50 ohm-m.
    base = math.pi * 0.508 * 50_000 * 0.02 * 0.010
    for resistivity in module.RESISTIVITIES_OHM_M:
        result = module.design(resistivity)
        demand = base * (50 / resistivity) ** 0.3
        assert result.current_demand_A == pytest.approx(demand, abs=1e-4)
        assert result.number_of_anodes == math.ceil(demand / 0.1)
        assert result.anode_spacing_m == pytest.approx(50_000 / result.number_of_anodes, abs=0.01)
        assert result.design_life_charge_check == "NOT_EVALUATED"


def test_hull_passes_once_the_required_count_is_fitted():
    stated, revised = load("ship_hull").design()
    # Final demand: 1344 m2 * (0.9 * 0.06 + 0.1) * 300 mA/m2 = 62.0928 A.
    for result in (stated, revised):
        assert result["current_demand_A"]["totals"]["final"] == pytest.approx(62.0928)
    each = stated["anode_performance"]["current_output_A"]["final_total"] / 48
    required = math.ceil(62.0928 / each)
    assert stated["anode_requirements"]["recommended_anode_count"] == required == 53
    assert stated["status"]["result"] == "FAIL"
    # Two per location require 27 pairs for the final current check.
    assert revised["anode_requirements"]["selected_anode_count"] == 54
    assert revised["status"]["result"] == "PASS"
