"""Synthetic load, component and elastic catenary checks."""
from dataclasses import asdict
import doctest

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_engineering.mooring_analysis import component_database as db
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_output import write_outputs
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import FPSOMooringFullWorkflow
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen


def test_cardinal_stiffness():
    lines = [dict(name=str(i), fairlead=[x, y, 0], pretension=60000,
                  segments=[dict(name="chain", length=50, weight_per_length=200, ea=1e8, mbl=1e6)])
             for i, (x, y) in enumerate([(5, 0), (0, 5), (-5, 0), (0, -5)])]
    out = screen(dict(water_depth=10, lines=lines, load=dict(magnitude=0, heading_deg=0)))
    # Elastic catenary endpoint compliance, 2/(A - B²/C) + 2H/X at H = 57602 N.
    assert np.diag(out["intact"]["stiffness_N_per_m"]) == pytest.approx([784171] * 2, rel=1e-4)


def test_chain_example():
    # Execute the public 76 mm example against the empty default library.
    examples = doctest.DocTestFinder().find(db.ComponentDatabase.get_chain)
    runner = doctest.DocTestRunner()
    for example in examples:
        runner.run(example)
    assert runner.tries and not runner.failures


@pytest.mark.parametrize("demand,factor", [(5000, 0), (5000, False), (5000, .9), (0, 1)])
def test_sizing(demand, factor):
    library = db.ComponentDatabase()
    library.chain_db = pd.DataFrame([asdict(db.ChainProperties.from_excel_formula(
        d, db.ChainGrade.R4, db.LinkType.STUD_LINK)) for d in (50, 76, 100)])
    assert library.find_chain_by_mbl(5000).mbl == pytest.approx(6001.310208)
    with pytest.raises((TypeError, ValueError)):
        library.find_chain_by_mbl(demand, safety_factor=factor)


@pytest.mark.parametrize("depth,h,x", [(100, 1e6, 978.34434), (50, 1e5, 977.67864)])
def test_grounded_reach(depth, h, x):
    # X = L - V/w + H/w asinh(V/H) + HL/EA with V from vertical closure.
    chain = db.ChainProperties.from_excel_formula(120, db.ChainGrade.R4, db.LinkType.STUDLESS)
    assert FPSOMooringFullWorkflow()._baseline_span(chain, depth, 1000, h) == pytest.approx(x, abs=.0001)


def case():
    return dict(vessel=dict(loa=300, beam=50, draft=15, displacement=250000),
                environment=dict(Hs=4, Tp=10, wind_speed=10, wind_heading=0,
                                 current_speed=1, current_heading=90),
                mooring=dict(n_lines=8, chain_diameter=120, chain_source="empirical_screening",
                             water_depth=1500, line_length=2000, pretension=1500000))


def test_calm(tmp_path):
    cfg = case()
    cfg["environment"]["Hs"] = 0
    cfg["Analysis"] = dict(result_folder=str(tmp_path))
    out = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    assert out["wave_spectrum"]["Tz"] is None
    assert out["environmental_forces"]["wave_drift_force_N"] == 0


@pytest.mark.parametrize("key,value", [("Hs", True), ("current_speed", False), ("n_lines", 8.9)])
def test_raw_input(tmp_path, key, value):
    cfg = case()
    cfg["mooring" if key == "n_lines" else "environment"][key] = value
    cfg["Analysis"] = dict(result_folder=str(tmp_path))
    with pytest.raises((ValueError, TypeError), match=key):
        FPSOMooringFullWorkflow().router(cfg)


def test_current_lookup():
    wf = FPSOMooringFullWorkflow()
    cfg = case()
    env = cfg["environment"]
    out = wf._environmental_forces(cfg, cfg["vessel"], env, wf._wave_spectrum(env))
    for axis in "XY":
        force = out[f"current_f{axis.lower()}_N"]
        assert out["current_coefficients"][f"C{axis}c"] == pytest.approx(force / (512.5 * 300 * 15))


def test_collision(tmp_path):
    dest = tmp_path / "both.csv"
    dest.write_text("previous")
    cfg = dict(output=dict(summary_json=dest, line_tensions_csv=dest))
    with pytest.raises(ValueError):
        write_outputs(cfg, dict(line_tensions=[]), tmp_path)
    assert dest.read_text() == "previous"
