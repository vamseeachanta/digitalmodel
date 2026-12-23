"""Run the geotechnical engines against closed-form CPTU and gravity-anchor vectors (#161).

The vectors in ``tests/fixtures/test_vectors/geotechnical/closed_form_geotechnical.yaml`` are the
CPTU area correction and normalisation (Robertson and Cabal 2022; Robertson 2009), the cone-factor
undrained strength and the gravity-anchor sliding and bearing terms (API RP 2GEO Sec. 7.5, Rankine
earth pressure), evaluated at chosen inputs with Python ``math`` outside digitalmodel. Each
assertion compares the engine with an outside formula (comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.geotechnical import gravity_anchor_sliding as gas
from digitalmodel.geotechnical.cpt import (
    EVALUATED,
    CPTData,
    correct_cpt,
    normalise_cpt,
    undrained_strength,
)

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/geotechnical/closed_form_geotechnical.yaml")
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
VECTORS = {v["id"]: v for v in DATA["worked_examples"]}


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    ok = math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0)
    assert ok, f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}"


def _corrected(vector_id: str):
    i = VECTORS[vector_id]["inputs"]
    data = CPTData([5.0], [i["qc"]], [i["fs"]], u2=[i["u2"]], area_ratio=i["area_ratio"],
                   pressure_unit="Pa")
    (row,) = correct_cpt(data, total_stress_pa=[i["total_stress"]],
                         equilibrium_pore_pressure_pa=[i["pore_pressure"]])
    return row


def test_fixture_holds_ten_traceable_records():
    assert DATA["source_type"] == "literature"
    assert len(DATA["worked_examples"]) == 10
    assert len(VECTORS) == 10
    for v in VECTORS.values():
        assert v["use_as_test"] is True
        for field in ("source", "source_version", "source_section", "formula", "inputs",
                      "input_units", "outputs", "output_units", "tolerance", "tolerance_basis"):
            assert v.get(field), f"{v['id']} lacks {field}"
        assert set(v["outputs"]) == set(v["output_units"]), v["id"]
        assert set(v["inputs"]) == set(v["input_units"]), v["id"]


@pytest.mark.parametrize("vector_id", ["cpt_area_correction_1", "cpt_negative_pore_pressure_1"])
def test_cptu_area_correction(vector_id):
    v = VECTORS[vector_id]
    row = _corrected(vector_id)
    assert row.status == EVALUATED, row.reason
    _close(row.qt_pa, v, "qt")
    _close(row.qn_pa, v, "qn")
    _close(row.effective_stress_pa, v, "sigma_v_eff")
    _close(row.rf_percent, v, "Rf")
    _close(row.bq, v, "Bq")


def test_negative_pore_pressure_lowers_qt_below_qc():
    v = VECTORS["cpt_negative_pore_pressure_1"]
    assert v["inputs"]["u2"] < 0
    assert _corrected("cpt_negative_pore_pressure_1").qt_pa < v["inputs"]["qc"]


@pytest.mark.parametrize("vector_id,method", [("cpt_normalise_1990_1", "1990"),
                                              ("cpt_normalise_2009_1", "2009")])
def test_cpt_normalisation(vector_id, method):
    v = VECTORS[vector_id]
    i = v["inputs"]
    (point,) = normalise_cpt([_corrected(i["row"])], method=method,
                             atmospheric_pressure_pa=i["atmospheric_pressure"])
    assert point.status == EVALUATED, point.reason
    _close(point.qtn, v, "Qtn")
    _close(point.fr_percent, v, "Fr")
    _close(point.ic, v, "Ic")
    _close(point.stress_exponent, v, "n")
    assert point.zone == i["zone"]


def test_2009_exponent_differs_from_1990():
    # The sand row sits at sigma'_v0 = 2 pa, so a fixed n = 1 would give a different Qtn.
    v = VECTORS["cpt_normalise_2009_1"]
    assert v["outputs"]["n"] < 1.0
    (fixed,) = normalise_cpt([_corrected(v["inputs"]["row"])], method="1990")
    assert not math.isclose(fixed.qtn, v["outputs"]["Qtn"], rel_tol=1e-3)


def test_cone_factor_undrained_strength():
    v = VECTORS["cpt_undrained_strength_1"]
    i = v["inputs"]
    estimate = undrained_strength(_corrected(i["row"]), nkt=i["nkt"], undrained=True)
    assert estimate.status == EVALUATED
    assert estimate.unit == "Pa"
    _close(estimate.value, v, "su")


def test_line_load_components():
    v = VECTORS["line_load_components_1"]
    i = v["inputs"]
    h, vert = gas.line_load_components(i["tension"], i["angle_deg"])
    _close(h, v, "H")
    _close(vert, v, "V")


def test_base_friction_and_uplift_clamp():
    v = VECTORS["base_friction_1"]
    i = v["inputs"]
    _close(gas.base_friction_resistance(i["submerged_weight"], i["uplift"], i["phi_deg"]), v, "H_f")
    clamped = gas.base_friction_resistance(i["submerged_weight"], i["uplift_exceeding"], i["phi_deg"])
    assert clamped == v["outputs"]["H_f_uplift_exceeds"] == 0.0


def test_passive_coefficient_and_reaction_factor():
    v = VECTORS["passive_coefficient_1"]
    for phi in (v["inputs"]["phi_a_deg"], v["inputs"]["phi_b_deg"]):
        tag = f"{phi:.0f}"
        _close(gas.passive_earth_coefficient(phi), v, f"Kp_{tag}")
        _close(gas.drained_reaction_factor(phi), v, f"Krd_{tag}")


def test_drained_front_resistance():
    v = VECTORS["drained_front_resistance_1"]
    i = v["inputs"]
    krd = gas.drained_reaction_factor(i["phi_deg"])
    _close(gas.drained_front_resistance(krd, i["submerged_unit_weight"], i["depth"], i["width"]),
           v, "H_s")


def test_undrained_sliding_bearing_and_factor_of_safety():
    v = VECTORS["undrained_sliding_bearing_1"]
    i = v["inputs"]
    w_sub = gas.submerged_weight(i["mass"], i["volume"], i["water_density"], i["gravity"])
    h_u = gas.undrained_sliding_resistance(i["su"], i["effective_area"])
    q_u = gas.undrained_bearing_capacity(i["su"], i["bearing_factor"], i["correction_factor"],
                                         i["effective_area"])
    _close(w_sub, v, "W_sub")
    _close(h_u, v, "H_u")
    _close(q_u, v, "Q_u")
    _close(gas.factor_of_safety(h_u, i["horizontal_load"]), v, "FoS_sliding")
    _close(gas.factor_of_safety(q_u, w_sub), v, "FoS_bearing")
