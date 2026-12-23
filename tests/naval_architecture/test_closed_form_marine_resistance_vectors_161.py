"""Run the ship-resistance engines against closed-form marine vectors (#161).

The vectors in ``tests/fixtures/test_vectors/marine/closed_form_resistance.yaml`` are the
ITTC-1957 correlation line, Reynolds and Froude numbers, Froude scaling, the 1978 ITTC
simplified resistance transfer, the Holtrop-Mennen friction term and the Prohaska form-factor
regression, evaluated at chosen inputs with Python ``math`` outside digitalmodel. Each
assertion compares an engine with an outside formula (comparator class: closed-form).

The ITTC-1957 line has four implementations in the package; every one is checked against the
same vectors, so a change to any of them shows here.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture import friction_scaling as fs
from digitalmodel.naval_architecture import resistance
from digitalmodel.naval_architecture.holtrop_mennen import frictional_resistance
from digitalmodel.naval_architecture.holtrop_coefficients import NU_SW, RHO_SW
from digitalmodel.solvers.openfoam import jbc_reference
from digitalmodel.solvers.openfoam.validation import ship_resistance

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/marine/closed_form_resistance.yaml")
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
VECTORS = {v["id"]: v for v in DATA["worked_examples"]}

ITTC57_IMPLEMENTATIONS = {
    "resistance.ittc_1957_cf": resistance.ittc_1957_cf,
    "friction_scaling.ittc57_cf": fs.ittc57_cf,
    "ship_resistance.ittc57_friction_coefficient": ship_resistance.ittc57_friction_coefficient,
    "jbc_reference.ittc57_cf": jbc_reference.ittc57_cf,
}


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    ok = math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0)
    assert ok, f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}"


def test_fixture_holds_ten_traceable_records():
    assert DATA["source_type"] == "literature"
    assert DATA["category"] == "marine"
    assert len(DATA["worked_examples"]) == 10
    assert len(VECTORS) == 10
    for v in VECTORS.values():
        assert v["use_as_test"] is True
        for field in ("source", "source_version", "source_section", "formula", "inputs",
                      "input_units", "outputs", "output_units", "tolerance", "tolerance_basis"):
            assert v.get(field), f"{v['id']} lacks {field}"
        assert set(v["outputs"]) == set(v["output_units"]), v["id"]
        assert set(v["inputs"]) == set(v["input_units"]), v["id"]


@pytest.mark.parametrize("name", sorted(ITTC57_IMPLEMENTATIONS))
@pytest.mark.parametrize("vector_id", ["ittc57_cf_decade_1", "ittc57_cf_model_1", "ittc57_cf_ship_1"])
def test_ittc57_line_every_implementation(vector_id, name):
    v = VECTORS[vector_id]
    _close(ITTC57_IMPLEMENTATIONS[name](v["inputs"]["Re"]), v, "Cf")


def test_ittc57_decade_value_is_exact():
    # log10(1e6) - 2 = 4, so C_F = 0.075/16 exactly in binary floating point.
    assert VECTORS["ittc57_cf_decade_1"]["outputs"]["Cf"] == 0.075 / 16
    assert resistance.ittc_1957_cf(1.0e6) == 0.075 / 16


def test_reynolds_and_froude_si():
    v = VECTORS["reynolds_froude_si_1"]
    i = v["inputs"]
    fluid = fs.Fluid("test fluid", 1000.0, i["nu"])
    _close(fs.reynolds_number_si(i["U"], i["L"], fluid), v, "Re")
    _close(fs.froude_number(i["U"], i["L"], g=i["g"]), v, "Fn")
    _close(ship_resistance.froude_number(i["U"], i["L"], gravity=i["g"]), v, "Fn")


def test_reynolds_customary_units():
    v = VECTORS["reynolds_imperial_1"]
    i = v["inputs"]
    _close(resistance.reynolds_number(i["L"], i["V"], i["nu"]), v, "Re")


def test_froude_scaling_both_directions():
    v = VECTORS["froude_scaling_1"]
    i = v["inputs"]
    _close(resistance.froude_speed_scaling(i["model_speed"], i["ship_length"], i["model_length"]),
           v, "ship_speed_kn")
    _close(resistance.model_tow_speed_fps(i["ship_speed"], i["ship_length"], i["model_length"]),
           v, "model_speed_fps")


def test_viscosity_for_reynolds_and_resistance_coefficient():
    v = VECTORS["viscosity_and_coefficient_1"]
    i = v["inputs"]
    _close(ship_resistance.kinematic_viscosity_for_reynolds(i["U"], i["L"], i["Re"]), v, "nu")
    _close(ship_resistance.resistance_coefficient(i["R"], i["rho"], i["S"], i["U"]), v, "C")


def _transfer():
    i = VECTORS["ittc78_transfer_1"]["inputs"]
    return fs.transfer_model_to_ship(
        ct_model=i["ct_model"], re_model=i["re_model"], re_ship=i["re_ship"],
        form_factor_k=i["k"], fn_model=i["fn"], fn_ship=i["fn"], ca_model=i["ca_model"],
        ca_ship=i["ca_ship"], delta_cf=i["delta_cf"], cite=False)


def test_ittc78_simplified_transfer():
    v = VECTORS["ittc78_transfer_1"]
    result = _transfer()
    _close(result.cf_model, v, "Cf_model")
    _close(result.cf_ship, v, "Cf_ship")
    _close(result.cr, v, "C_R")
    _close(result.ct_ship, v, "C_T_ship")


def test_ittc78_transfer_round_trip_returns_model_coefficient():
    # Round-trip identity: ship-to-model with the same k, Re and allowances conserves C_R.
    v = VECTORS["ittc78_transfer_1"]
    i = v["inputs"]
    back = fs.transfer_ship_to_model(
        ct_ship=v["outputs"]["C_T_ship"], re_model=i["re_model"], re_ship=i["re_ship"],
        form_factor_k=i["k"], fn_model=i["fn"], fn_ship=i["fn"], ca_model=i["ca_model"],
        ca_ship=i["ca_ship"], delta_cf=i["delta_cf"], cite=False)
    assert math.isclose(back.ct_model, i["ct_model"], rel_tol=v["tolerance"], abs_tol=0.0)
    assert math.isclose(back.cr, v["outputs"]["C_R"], rel_tol=v["tolerance"], abs_tol=0.0)


def test_holtrop_frictional_resistance():
    v = VECTORS["holtrop_friction_1"]
    i = v["inputs"]
    # The vector records the engine's sea-water constants as inputs; a change to them shows here.
    assert (RHO_SW, NU_SW) == (i["rho"], i["nu"])
    _close(frictional_resistance(i["lwl"], i["U"], i["S"]), v, "R_F")
    _close(resistance.ittc_1957_cf(i["U"] * i["lwl"] / i["nu"]), v, "Cf")


def test_prohaska_fit_recovers_the_building_coefficients():
    v = VECTORS["prohaska_exact_1"]
    i = v["inputs"]
    for re, cf in zip(i["Re"], i["Cf"]):
        assert math.isclose(fs.ittc57_cf(re), cf, rel_tol=1e-12, abs_tol=0.0)
    fit = fs.prohaska_form_factor(i["Fn"], i["C_T"], i["Cf"])
    _close(fit.k, v, "k")
    _close(fit.c, v, "c")
    assert fit.n_points == 6
    assert fit.residual_rms < 1e-12
