"""Workflow code checks withhold a pass on missing or unevaluated input (#3280).

Covers C01 (demonstration defaults), C03 (pressure not in utilisation),
C05 (zero mooring tension), C06 (verdict from rounded utilisation) and
C11 (API smts not used).
"""

import csv
import math

import numpy as np
import pytest
import yaml

from digitalmodel.code_checks.workflow import router
from digitalmodel.orcaflex.code_check_engine import APIRP2RDInput

LOADS = {"arc_lengths": [0.0, 10.0], "effective_tension_kN": 100.0, "bending_moment_kNm": 10.0}
API = {"outer_diameter": 0.2731, "wall_thickness": 0.0254, "smys": 448e6, "design_factor": 0.67}
DNV = {
    "outer_diameter": 0.2731, "wall_thickness": 0.0254, "smys": 448e6, "smts": 531e6,
    "safety_class": "normal", "fab_factor": 0.93,
}
MOORING = {"mbl_kN": 6978.0, "max_tension_kN": 3800.0}
ROUTES = {"api-rp-2rd": {**API, **LOADS}, "dnv-os-f201": {**DNV, **LOADS}, "api-rp-2sk": MOORING}


def _run(tmp_path, code, inputs):
    return router({"code_check": {
        "code": code, "inputs": inputs, "output_dir": str(tmp_path / "results"),
    }})["code_check"]


@pytest.mark.parametrize("code", ROUTES)
def test_complete_inputs_pass(tmp_path, code):
    summary = _run(tmp_path, code, ROUTES[code])
    assert summary["pass"] is True
    assert summary["status"] == "pass"
    assert summary["not_evaluated"] == []


REQUIRED = [
    *(("api-rp-2rd", name) for name in API),
    *(("dnv-os-f201", name) for name in DNV),
    ("api-rp-2sk", "mbl_kN"),
]


@pytest.mark.parametrize("code, name", REQUIRED)
def test_missing_decision_field_is_not_defaulted(tmp_path, code, name):
    """C01: the engine model's demonstration value must not fill the gap."""
    inputs = {k: v for k, v in ROUTES[code].items() if k != name}
    with pytest.raises(ValueError, match=f"required by .*{name}"):
        _run(tmp_path, code, inputs)
    assert not (tmp_path / "results").exists()


@pytest.mark.parametrize("code, typo", [
    ("api-rp-2rd", "outer_diamter"),
    ("dnv-os-f201", "safety_clas"),
    ("api-rp-2sk", "conditon"),
])
def test_misspelt_field_is_rejected(tmp_path, code, typo):
    """C01: an unread key would leave the intended value at its default."""
    with pytest.raises(ValueError, match=f"not used by .*{typo}"):
        _run(tmp_path, code, {**ROUTES[code], typo: 1.0})
    assert not (tmp_path / "results").exists()


@pytest.mark.parametrize("code, name", [
    ("api-rp-2rd", "pressure_diff_MPa"),
    ("dnv-os-f201", "external_pressure_MPa"),
    ("dnv-os-f201", "internal_pressure_MPa"),
])
def test_nonzero_pressure_withholds_clearance(tmp_path, code, name):
    """C03: pressure does not enter the utilisation, so it is not evaluated."""
    zero = _run(tmp_path, code, {**ROUTES[code], name: 0.0})
    loaded = _run(tmp_path, code, {**ROUTES[code], name: 1e9})
    assert zero["pass"] is True
    assert loaded["governing_utilisation"] == zero["governing_utilisation"]
    assert loaded["pass"] is False
    assert loaded["status"] == "not_evaluated"
    assert any(name in reason for reason in loaded["not_evaluated"])


def test_omitted_api_pressure_is_not_reported_as_zero(tmp_path):
    """C03: an omitted pressure is not a supplied zero."""
    summary = _run(tmp_path, "api-rp-2rd", ROUTES["api-rp-2rd"])
    assert all(row["pressure_diff_MPa"] is None for row in summary["results"])


def test_failure_outranks_unevaluated_pressure(tmp_path):
    inputs = {**ROUTES["api-rp-2rd"], "effective_tension_kN": 1e6, "pressure_diff_MPa": 5.0}
    summary = _run(tmp_path, "api-rp-2rd", inputs)
    assert summary["status"] == "fail"
    assert summary["pass"] is False


def test_zero_mooring_tension_requires_confirmed_unloaded_case(tmp_path):
    """C05: zero demand gives an infinite safety factor."""
    inputs = {**MOORING, "max_tension_kN": 0.0}
    with pytest.raises(ValueError, match="unloaded_case_confirmed"):
        _run(tmp_path, "api-rp-2sk", inputs)
    with pytest.raises(ValueError, match="unloaded_case_confirmed"):
        _run(tmp_path, "api-rp-2sk", {**inputs, "unloaded_case_confirmed": "yes"})
    assert not (tmp_path / "results").exists()
    summary = _run(tmp_path, "api-rp-2sk", {**inputs, "unloaded_case_confirmed": True})
    assert summary["pass"] is True


@pytest.mark.parametrize("tension", [math.nan, math.inf, -1.0])
def test_unusable_mooring_tension_is_rejected(tmp_path, tension):
    with pytest.raises(ValueError, match="max_tension_kN must be finite"):
        _run(tmp_path, "api-rp-2sk", {**MOORING, "max_tension_kN": tension})
    assert not (tmp_path / "results").exists()


def test_utilisation_rounded_to_limit_is_not_passed(tmp_path):
    """C06: true utilisation 1.00004 is reported 1.0 and fails."""
    pipe = APIRP2RDInput(**API)
    tension = pipe.yield_tension / 1000.0 * pipe.design_factor * (1.0 + 4e-5)
    inputs = {**API, "arc_lengths": [0.0], "effective_tension_kN": tension,
              "bending_moment_kNm": 0.0}
    summary = _run(tmp_path, "api-rp-2rd", inputs)
    assert summary["governing_utilisation"] == 1.0
    assert summary["governing_result"]["pass"] is False
    assert summary["pass"] is False
    assert summary["status"] == "fail"


def test_utilisation_below_rounding_limit_still_passes(tmp_path):
    pipe = APIRP2RDInput(**API)
    tension = pipe.yield_tension / 1000.0 * pipe.design_factor * 0.9998
    inputs = {**API, "arc_lengths": [0.0], "effective_tension_kN": tension,
              "bending_moment_kNm": 0.0}
    summary = _run(tmp_path, "api-rp-2rd", inputs)
    assert summary["governing_utilisation"] == pytest.approx(0.9998)
    assert summary["pass"] is True


def test_api_smts_is_labelled_unused(tmp_path):
    """C11: smts does not change the yield-based API result."""
    base = _run(tmp_path, "api-rp-2rd", {**ROUTES["api-rp-2rd"], "smts": 531e6})
    other = _run(tmp_path, "api-rp-2rd", {**ROUTES["api-rp-2rd"], "smts": 900e6})
    assert base["governing_utilisation"] == other["governing_utilisation"]
    assert "smts" in base["unused_inputs"]
    assert _run(tmp_path, "api-rp-2rd", ROUTES["api-rp-2rd"])["unused_inputs"] == {}


def test_base_config_does_not_fill_missing_case_fields(tmp_path):
    """C01: the module base config is merged into every case file."""
    from digitalmodel.engine import engine

    inputs = {k: v for k, v in ROUTES["api-rp-2rd"].items() if k != "outer_diameter"}
    case = {
        "basename": "code_check",
        "code_check": {"code": "API_RP_2RD", "inputs": inputs, "output_dir": "results"},
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }
    path = tmp_path / "case.yml"
    path.write_text(yaml.safe_dump(case, sort_keys=False))
    with pytest.raises(ValueError, match="required by .*outer_diameter"):
        engine(inputfile=str(path))
    assert not list(tmp_path.rglob("*_code_check.csv"))


def test_conflicting_tensions_are_rejected(tmp_path):
    with pytest.raises(ValueError, match="tension"):
        _run(tmp_path, "api-rp-2sk", dict(mbl_kN=10000, max_tension_kN=3000, tension_kN=8000))


@pytest.mark.parametrize("loads", [
    "effective_tension_kN: [1.0e3, 1.2e3]\nbending_moment_kNm: 50",
    "effective_tension_kN: [1000, 1200]\nbending_moment_kNm: 5e1",
])
def test_yaml_exponent_riser_loads(tmp_path, loads):
    inputs = dict(outer_diameter=0.30, wall_thickness=0.02, smys=400e6, design_factor=0.67,
                  arc_lengths=[0, 10], **yaml.safe_load(loads))
    result = _run(tmp_path, "api-rp-2rd", inputs)
    # Ty = 7037.17 kN, Mp = 628.27 kN m. hypot(1200/Ty, 50/Mp) / 0.67
    assert result["governing_utilisation"] == 0.2809


def test_yaml_exponent_mooring_load(tmp_path):
    inputs = yaml.safe_load("mbl_kN: 10000\nmax_tension_kN: 5.0e3\ntension_kN: 5000")
    result = _run(tmp_path, "api-rp-2sk", inputs)
    assert result["governing_utilisation"] == 0.835  # 5000 * 1.67 / 10000


@pytest.mark.parametrize("field,value", [
    ("design_factor", True), ("effective_tension_kN", False),
    ("effective_tension_kN", ["1e3", False]),
    ("effective_tension_kN", "1000"), ("effective_tension_kN", "1e3 kN"),
    ("effective_tension_kN", "1e999"),
    ("effective_tension_kN", [1000, np.bool_(False)]),
    ("effective_tension_kN", np.ma.array([1000, 0], mask=[False, True])),
    ("effective_tension_kN", np.array([6000j])),
])
def test_unusable_numeric_input_before_conversion(tmp_path, field, value):
    with pytest.raises(ValueError, match=field):
        _run(tmp_path, "api-rp-2rd", {**API, **LOADS, field: value})


@pytest.mark.parametrize("code,field", [
    ("api-rp-2rd", "pressure_diff_MPa"), ("dnv-os-f201", "external_pressure_MPa"),
    ("dnv-os-f201", "internal_pressure_MPa"),
])
def test_csv_withholds_pressure_clearance(tmp_path, code, field):
    result = _run(tmp_path, code, {**ROUTES[code], field: [12, 15]})
    with open(result["results_csv"], encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    assert [float(row[field]) for row in rows] == [12, 15]
    assert all(row["status"] == "not_evaluated" and row["pass"] == "False" for row in rows)


@pytest.mark.parametrize("tensions", [[4714.8, 4715.0], [4714.8, 4714.85]])
def test_governing_station_uses_full_precision(tmp_path, tensions):
    inputs = dict(outer_diameter=0.30, wall_thickness=0.02, smys=400e6, design_factor=0.67,
                  arc_lengths=[0, 10], effective_tension_kN=tensions, bending_moment_kNm=0)
    summary = _run(tmp_path, "api-rp-2rd", inputs)
    assert summary["governing_result"]["arc_length"] == 10
    assert summary["governing_result"]["pass"] == (tensions[1] < 4714.902)
