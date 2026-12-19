"""Unusable inputs raise instead of giving a passing code check (#3280)."""

import math

import pytest

from digitalmodel.code_checks.dnv_os_f101 import (
    collapse_pressure,
    propagation_check,
    propagation_pressure,
)
from digitalmodel.code_checks.workflow import router

NONFINITE = (math.nan, math.inf, -math.inf)
PIPE = {
    "outer_diameter": 0.3, "wall_thickness": 0.02, "smys": 448e6, "smts": 531e6,
    "arc_lengths": [0.0, 10.0], "effective_tension_kN": 100.0, "bending_moment_kNm": 10.0,
}
CODES = ("api-rp-2rd", "dnv-os-f201")
ROUTE_FIELDS = {
    "api-rp-2rd": {"design_factor": 0.67},
    "dnv-os-f201": {"safety_class": "normal", "fab_factor": 0.93},
}


def _run(tmp_path, code, **changes):
    inputs = {**PIPE, **ROUTE_FIELDS[code], **changes}
    return router({"code_check": {
        "code": code, "inputs": inputs, "output_dir": str(tmp_path / "results"),
    }})


@pytest.mark.parametrize("code", CODES)
def test_valid_case_still_runs(tmp_path, code):
    result = _run(tmp_path, code)["code_check"]
    assert result["points"] == 2
    assert 0.0 < result["governing_utilisation"] < 1.0


@pytest.mark.parametrize("code", CODES)
@pytest.mark.parametrize("changes, message", [
    ({"wall_thickness": 0.4}, "twice wall_thickness"),
    ({"wall_thickness": 0.15}, "twice wall_thickness"),
    ({"smys": math.inf, "smts": math.inf}, "smys must be finite"),
    ({"outer_diameter": math.inf}, "outer_diameter must be finite"),
])
def test_unusable_capacity_gives_no_result(tmp_path, code, changes, message):
    with pytest.raises(ValueError, match=message):
        _run(tmp_path, code, **changes)
    assert not (tmp_path / "results").exists()


@pytest.mark.parametrize("code", CODES)
@pytest.mark.parametrize("name", ["arc_lengths", "effective_tension_kN", "bending_moment_kNm"])
@pytest.mark.parametrize("invalid", NONFINITE)
def test_nonfinite_station_or_load_gives_no_result(tmp_path, code, name, invalid):
    with pytest.raises(ValueError, match=f"{name} must be finite"):
        _run(tmp_path, code, **{name: [0.0, invalid]})
    assert not (tmp_path / "results").exists()


def test_two_dimensional_stations_are_rejected(tmp_path):
    with pytest.raises(ValueError, match="one-dimensional"):
        _run(tmp_path, "api-rp-2rd", arc_lengths=[[0.0, 10.0]])


def test_unapplied_condition_factor_is_rejected(tmp_path):
    assert _run(tmp_path, "dnv-os-f201", condition_factor=1.0)["code_check"]["pass"]
    with pytest.raises(ValueError, match="condition_factor is not applied"):
        _run(tmp_path, "dnv-os-f201", condition_factor=1.2)


@pytest.mark.parametrize("changes, message", [
    *(({name: value}, f"{name} must be finite and positive")
      for name in ("diameter", "t", "f_y", "youngs_modulus", "alpha_fab")
      for value in (0.0, -1.0, math.nan, math.inf)),
    ({"t": 150.0}, "twice the wall thickness"),
    ({"ovality": math.nan}, "ovality must be finite"),
    *(({"poisson_ratio": value}, "poisson_ratio") for value in (1.0, -1.0, math.nan)),
])
def test_collapse_pressure_rejects_unusable_inputs(changes, message):
    valid = {"diameter": 300.0, "t": 10.0, "f_y": 450.0, "youngs_modulus": 200000.0}
    assert collapse_pressure(**valid) > 0.0
    with pytest.raises(ValueError, match=message):
        collapse_pressure(**{**valid, **changes})


@pytest.mark.parametrize("changes, message", [
    *(({"net_external_pressure": value}, "net_external_pressure must be finite")
      for value in NONFINITE),
    *(({name: value}, f"{name} must be finite and positive")
      for name in ("diameter", "t", "f_y", "alpha_fab", "gamma_m", "gamma_sc")
      for value in (0.0, -1.0, math.nan, math.inf)),
    ({"t": 150.0}, "twice the wall thickness"),
])
def test_propagation_check_rejects_unusable_inputs(changes, message):
    valid = {"net_external_pressure": 1.0, "diameter": 300.0, "t": 10.0, "f_y": 450.0}
    assert propagation_check(**valid).propagates is False
    with pytest.raises(ValueError, match=message):
        propagation_check(**{**valid, **changes})


@pytest.mark.parametrize("changes, message", [
    *(({name: value}, f"^{name} must be finite and positive")
      for name in ("diameter", "t", "f_y", "alpha_fab")
      for value in (0.0, -1.0, math.nan, math.inf, -math.inf)),
    ({"t": 0.2}, "^diameter must exceed twice the wall thickness"),
    ({"t": 0.16195}, "^diameter must exceed twice the wall thickness"),
])
def test_propagation_pressure_rejects_unusable_inputs(changes, message):
    # Worked case of issue #5057 in metres and MPa.
    valid = {"diameter": 0.3239, "t": 0.0159, "f_y": 450.0, "alpha_fab": 1.0}
    assert propagation_pressure(**valid) > 0.0
    with pytest.raises(ValueError, match=message):
        propagation_pressure(**{**valid, **changes})
