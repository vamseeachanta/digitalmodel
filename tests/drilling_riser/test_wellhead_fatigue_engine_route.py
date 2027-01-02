"""#813: ``python -m digitalmodel`` runs the wellhead fatigue screen.

Hand check for one bin (100 kN shear range, 1000 cycles per year, class D in
air, SCF 1.2, DFF 1): the datum moment range is dH * h = 100e3 * 10 = 1.0e6 N m,
the stress range 1.2 * 1.0e6 * (OD / 2) / I / 1e6 * (25.4 / 25) ** 0.20 MPa with
I = pi / 64 * (OD^4 - (OD - 2 WT)^4). DNV-RP-C203 (2011) Table 2-1, class D:
log a1 = 12.164 (m = 3) above the knee stress; the library lowers the knee
cycles so that N = ND (dS / SD)^-3 (#5433), SD = 10^((12.164 - 7) / 3) and
ND = 10^15.606 / SD^5.
"""
from __future__ import annotations

import datetime
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.drilling_riser import wellhead_fatigue_workflow as route
from digitalmodel.drilling_riser.wellhead_fatigue import wellhead_conductor_fatigue
from digitalmodel.engine import engine

REPO_ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = REPO_ROOT / "examples/subsea/wellhead_fatigue/wellhead_fatigue.yml"
BLOCK = {
    "shear_ranges_n": [100.0e3], "cycles_per_year": [1.0e3], "stand_off_m": 10.0,
    "soil_modulus_n_per_m2": 5.0e6, "outer_diameter_m": 0.762,
    "wall_thickness_m": 0.0254, "youngs_modulus_pa": 2.07e11, "scf": 1.2,
    "scf_source": "test value", "sn_class": "D", "environment": "air",
}


def _run(tmp_path, monkeypatch, block):
    data = {"basename": "wellhead_fatigue", "wellhead_fatigue": block,
            "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}}}
    case = tmp_path / "input.yml"
    case.write_text(yaml.safe_dump(data), encoding="utf-8")
    monkeypatch.chdir(tmp_path)
    return engine(inputfile=str(case))["wellhead_fatigue"]["result"]


def test_example_runs_through_engine_and_matches_the_function(tmp_path, monkeypatch):
    case = tmp_path / "wellhead_fatigue.yml"
    shutil.copy(EXAMPLE, case)
    monkeypatch.chdir(tmp_path)
    result = engine(inputfile=str(case))["wellhead_fatigue"]["result"]

    inputs = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))["wellhead_fatigue"]
    inputs.pop("scf_source")
    direct = wellhead_conductor_fatigue(**inputs)
    assert result["standard"] == "DNV-RP-C203 (2011)"
    assert result["sn_class"] == "D"
    assert result["environment"] == "seawater_cp"
    assert result["scf_source"].startswith("Illustrative value")
    assert result["design_fatigue_factor"] == 3.0
    for key, section in (("datum", direct.datum), ("critical_section", direct.critical)):
        assert math.isclose(result[key]["life_years"], section.life_years, rel_tol=1e-12)
        assert math.isclose(result[key]["depth_m"], section.depth_m, rel_tol=1e-12)
    assert result["critical_section"]["life_years"] < result["datum"]["life_years"]


def test_datum_life_matches_hand_value(tmp_path, monkeypatch):
    result = _run(tmp_path, monkeypatch, dict(BLOCK))
    od, wt = 0.762, 0.0254
    i = math.pi / 64.0 * (od**4 - (od - 2 * wt) ** 4)
    stress = 1.2 * 1.0e6 * (od / 2.0) / i / 1.0e6 * (25.4 / 25.0) ** 0.20
    sd = 10.0 ** ((12.164 - 7.0) / 3.0)
    nd = 10.0**15.606 / sd**5
    assert stress > sd
    assert result["datum"]["depth_m"] == 0.0
    assert math.isclose(result["datum"]["max_stress_range_mpa"], stress, rel_tol=1e-12)
    assert math.isclose(result["datum"]["life_years"], nd * (stress / sd) ** -3 / 1.0e3, rel_tol=1e-9)
    assert math.isclose(result["thickness_factor"], (25.4 / 25.0) ** 0.20, rel_tol=1e-12)


def test_no_damage_reports_null_life(tmp_path, monkeypatch):
    result = _run(tmp_path, monkeypatch, {**BLOCK, "cycles_per_year": [0.0]})
    assert result["datum"]["life_years"] is None
    assert result["critical_section"]["annual_damage"] == 0.0


def test_solid_wall_on_the_half_diameter_edge_runs(tmp_path, monkeypatch):
    od = 0.762
    result = _run(tmp_path, monkeypatch, {**BLOCK, "wall_thickness_m": od / 2.0})
    assert result["datum"]["life_years"] > 0.0


@pytest.mark.parametrize("key", [*route._REQUIRED, "scf_source"])
def test_omitted_input_is_refused_not_defaulted(tmp_path, monkeypatch, key):
    block = dict(BLOCK)
    block.pop(key)
    with pytest.raises(ValueError, match=key):
        _run(tmp_path, monkeypatch, block)


def test_misspelled_key_is_refused(tmp_path, monkeypatch):
    with pytest.raises(ValueError, match="scf_sorce"):
        _run(tmp_path, monkeypatch, {**BLOCK, "scf_sorce": "x"})


@pytest.mark.parametrize("source", ["", "  ", 1.2, True])
def test_scf_source_must_be_text(source):
    with pytest.raises(ValueError, match="scf_source"):
        route.router({"wellhead_fatigue": {**BLOCK, "scf_source": source}})


@pytest.mark.parametrize("key, value", [
    ("scf", math.nan), ("scf", True), ("scf", np.bool_(True)), ("scf", 1.2 + 0j),
    ("stand_off_m", datetime.timedelta(1)), ("stand_off_m", datetime.datetime(2020, 1, 1)),
    ("scf", "1.2"), ("shear_ranges_n", [math.nan]), ("cycles_per_year", [True]),
    ("shear_ranges_n", np.ma.masked_array([1.0], mask=[True])), ("sn_class", 4),
    ("environment", "brine"), ("design_fatigue_factor", 0.0), ("thickness_exponent", 1.5),
])
def test_bad_values_are_refused(key, value):
    with pytest.raises((TypeError, ValueError)):
        route.router({"wellhead_fatigue": {**BLOCK, key: value}})


def test_numpy_integer_inputs_are_accepted():
    block = {**BLOCK, "shear_ranges_n": np.array([100000], dtype=np.int32),
             "cycles_per_year": np.array([1000], dtype=np.int32), "stand_off_m": np.int32(10)}
    result = route.router({"wellhead_fatigue": block})["wellhead_fatigue"]["result"]
    reference = route.router({"wellhead_fatigue": dict(BLOCK)})["wellhead_fatigue"]["result"]
    assert math.isclose(result["datum"]["life_years"], reference["datum"]["life_years"], rel_tol=1e-12)


def test_block_must_be_a_mapping():
    with pytest.raises(ValueError, match="mapping"):
        route.router({"wellhead_fatigue": [1, 2]})
