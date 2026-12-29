"""Flat B401 end-of-life resistance and stand-off proximity, audit 4276."""

import math

import numpy as np
import pytest

from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeSizingInput,
    depleted_equivalent_radius,
    design_cp_system,
)
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.report_verification import _model_outputs


def config(kind="stand_off", edition="2021", rho=0.30, **anode):
    return {"inputs": {
        "calculation_type": "DNV_RP_B401_offshore",
        "design_data": {"edition": edition, "design_life": 1},
        "environment": {"seawater_resistivity_ohm_m": rho},
        "structure": {"zones": [{"zone": "submerged", "area_m2": 10, "coating_category": "bare"}]},
        "anode": {"type": kind, "length_m": 1, "radius_m": 0.10, "utilization_factor": 0.80,
                  "individual_anode_mass_kg": 119, "count": 1, **anode},
    }}


def verification(cfg):
    return run_cathodic_protection(cfg)["results"]["current_output_verification"]


def test_resolved_bracelet_area_cannot_exceed_fresh_area():
    cfg = config("bracelet", edition="2010", length_m=0.30, radius_m=0.25,
                 inner_radius_m=0.20, final_length_m=0.29, exposed_area_m2=0.30,
                 individual_anode_mass_kg=50, count=np.int32(10))
    inputs = cfg["inputs"]
    inputs["design_data"]["design_life"] = 5
    inputs["environment"]["seawater_temperature_C"] = 12
    inputs["structure"]["zones"] = [
        {"zone": "submerged", "area_m2": 1727, "coating_category": "III"}]
    # The final inner face alone exceeds the fresh exposed area.
    area = 2 * math.pi * 0.20 * 0.29
    assert area == pytest.approx(0.364425, abs=5e-7)
    with pytest.raises(ValueError, match="final_exposed_area_m2"):
        verification(cfg)

    # An explicit area equal to the fresh area is valid. Ten fall short.
    anode = inputs["anode"]
    del anode["final_length_m"]
    anode["final_exposed_area_m2"] = 0.30
    result = verification(cfg)
    resistance = 0.315 * 0.30 / math.sqrt(0.30)
    demand = 1727 * 0.11 * 0.08
    assert result["total_anode_current_output_final_A"] == round(10 * 0.25 / resistance, 3)
    assert result["recommended_anode_count"] == math.ceil(demand * resistance / 0.25) == 11
    assert cfg["results"]["status"]["result"] == "FAIL"


def test_bracelet_area_limits_include_cylindrical_defaults():
    # When either area is omitted, compare the same 2 pi r L used for resistance.
    for fields in (dict(exposed_area_m2=0.30, final_radius_m=0.20),
                   dict(final_exposed_area_m2=0.48)):
        with pytest.raises(ValueError, match="final_exposed_area_m2"):
            verification(config("bracelet", length_m=0.30, radius_m=0.25, **fields))


def test_bracelet_geometry_requires_real_measurements():
    cfg = config("bracelet", inner_radius_m=0.08, exposed_area_m2=0.60)
    anode = cfg["inputs"]["anode"]
    for key in ("radius_m", "inner_radius_m", "exposed_area_m2", "final_exposed_area_m2",
                "final_length_m", "length_final", "final_radius_m", "insert_volume_m3"):
        for bad in (None, True, np.bool_(True), np.ma.masked, math.nan, math.inf, 1j,
                    np.datetime64("2026-01-01"), np.timedelta64(1, "s"), "bad",
                    np.full((3, 1), np.nan)):
            cfg["inputs"]["anode"] = {**anode, key: bad}
            with pytest.raises((TypeError, ValueError), match=key):
                verification(cfg)
    cfg["inputs"]["anode"] = {**anode, "insert_volume_m3": np.int32(0)}
    assert verification(cfg)["anode_resistance_final_ohm"] == round(
        0.315 * 0.30 / math.sqrt(2 * math.pi * 0.08), 6)


def test_explicit_final_bracelet_area_fails_installed_count():
    cfg = config("bracelet", exposed_area_m2=0.60)
    # No inner radius or final area: flagged estimate outside 7.9.6, the
    # remaining 0.2 x 119 kg as a 1 m cylinder (recomputed by hand):
    # r = sqrt(0.0086545 / pi) = 0.052486 m, A = 0.329782 m2,
    # R = 0.0945 / sqrt(0.329782) = 0.164558 ohm, I = 1.519 A.
    estimated = verification(cfg)
    assert estimated["anode_resistance_final_ohm"] == 0.164558
    assert estimated["total_anode_current_output_final_A"] == 1.519
    assert estimated["final_geometry_warning"] is not None
    assert cfg["results"]["status"]["result"] == "PASS"

    cfg["inputs"]["anode"]["final_exposed_area_m2"] = 0.20
    final = verification(cfg)
    assert final["anode_resistance_initial_ohm"] == estimated["anode_resistance_initial_ohm"]
    assert final["anode_resistance_final_ohm"] == 0.211308  # 0.315 * 0.30 / sqrt(0.20)
    assert final["total_anode_current_output_final_A"] == 1.183
    assert final["final_current_demand_A"] == 1.30
    assert final["final_meets_demand"] is False
    assert final["count_by_final_current"] == 2
    assert cfg["results"]["status"]["result"] == "FAIL"
    assert _model_outputs(cfg["inputs"], cfg["results"])[1] == pytest.approx(
        0.25 / (0.315 * 0.30 / math.sqrt(0.20))
    )


@pytest.mark.parametrize(("dimensions", "expected"), [
    ({"final_length_m": 0.8, "final_width_m": 0.2, "final_thickness_m": 0.2}, 0.30 / (0.8 + 0.2)),
    ({"final_length_m": 0.8, "final_width_m": 0.2, "final_thickness_m": 0.21,
      "final_exposed_area_m2": 0.20}, 0.315 * 0.30 / math.sqrt(0.20)),
])
def test_final_flush_dimensions_select_row_in_engine_and_report(dimensions, expected):
    cfg = config("flush_mounted", width_m=0.2, thickness_m=0.22, **dimensions)
    assert verification(cfg)["anode_resistance_final_ohm"] == round(expected, 6)
    assert _model_outputs(cfg["inputs"], cfg["results"])[1] == pytest.approx(0.25 / expected)


def test_explicit_final_radius_and_length_enter_standoff_resistance():
    cfg = config(final_length_m=0.8, final_radius_m=0.05)
    expected = 0.30 / (2 * math.pi * 0.8) * (math.log(4 * 0.8 / 0.05) - 1)
    assert verification(cfg)["anode_resistance_final_ohm"] == round(expected, 6)


@pytest.mark.parametrize("radius", [None, 0.10])
def test_shortened_length_preserves_remaining_cylindrical_volume(radius):
    mass = math.pi * 0.10**2 * 2750
    cfg = config(radius_m=radius, density_kg_m3=2750, individual_anode_mass_kg=mass, length_final=0.8)
    assert verification(cfg)["equivalent_radius_final_m"] == pytest.approx(0.05, abs=0.0000005)


@pytest.mark.parametrize(("kind", "fields", "key"), [
    ("stand_off", {"final_exposed_area_m2": 0.20}, "final_exposed_area_m2"),
    ("bracelet", {"final_width_m": 0.20}, "final_width_m"),
    ("bracelet", {"final_exposed_area_m2": 0.20, "final_radius_m": 0.05}, "final_radius_m"),
    ("flush_mount", {"final_width_m": 0.1, "final_radius_m": 0.05}, "final_radius_m"),
    ("flush_mount", {"final_exposed_area_m2": 0.20}, "final_exposed_area_m2"),
    ("stand_off", {"final_diameter_m": 0.1}, "final_diameter_m"),
    ("stand_off", {"length_final": 0.8, "final_length_m": 0.9}, "length_final"),
    ("stand_off", {"final_length_m": 0}, "final_length_m"),
    ("stand_off", {"final_length_m": 1.1}, "final_length_m"),
    ("stand_off", {"final_radius_m": 0.11}, "final_radius_m"),
    ("flush_mount", {"width_m": 0.20, "final_width_m": 0.21}, "final_width_m"),
    ("flush_mount", {"thickness_m": 0.20, "final_thickness_m": 0.21}, "final_thickness_m"),
    ("bracelet", {"exposed_area_m2": 0.20, "final_exposed_area_m2": 0.60}, "final_exposed_area_m2"),
    ("bracelet", {"final_exposed_area_m2": float("nan")}, "final_exposed_area_m2"),
    ("stand_off", {"final_radius_m": True}, "final_radius_m"),
])
def test_unused_conflicting_or_invalid_final_geometry_is_rejected(kind, fields, key):
    with pytest.raises(ValueError, match=key):
        verification(config(kind, **fields))


@pytest.mark.parametrize("fields", [{}, {"radius_m": None}, {"final_radius_m": 0.05}])
def test_flat_rejects_fully_consumed_anode(fields):
    # HEAD used the fresh radius at u=1: 0.25 / R(1 m, 0.10 m, 0.30 ohm m) = 1.9473 A.
    mass = math.pi * 0.10**2 * 2750
    cfg = config(individual_anode_mass_kg=mass, density_kg_m3=2750, **fields)
    assert verification(cfg)["anode_current_output_initial_A"] == 1.9473
    cfg["inputs"]["anode"]["utilization_factor"] = 1
    with pytest.raises(ValueError, match="utilization_factor"):
        verification(cfg)


def test_sizing_rejects_full_consumption():
    params = AnodeSizingInput(
        surface_area_m2=10, current_density_mA_m2=100, coating_breakdown_factor=1,
        design_life_years=1, utilization_factor=1, anode_net_mass_kg=math.pi * 0.10**2 * 2750,
        anode_density_kg_m3=2750, anode_length_m=1, anode_radius_m=0.10, resistivity_ohm_m=0.30,
    )
    with pytest.raises(ValueError, match="utilization_factor"):
        design_cp_system(params, edition="2021")


def test_report_rejects_legacy_results_at_full_consumption():
    cfg = config()
    verification(cfg)
    cfg["results"]["anode_requirements"]["utilization_factor"] = 1
    with pytest.raises(ValueError, match="utilization_factor"):
        _model_outputs(cfg["inputs"], cfg["results"])


def test_depletion_limit_from_below_and_at_one():
    u = math.nextafter(1, 0)
    assert depleted_equivalent_radius(119, 1, u, 2750) == pytest.approx(
        math.sqrt((1 - u) * 119 / (math.pi * 2750)), rel=1e-12, abs=0
    )
    with pytest.raises(ValueError, match="utilization_factor"):
        depleted_equivalent_radius(119, 1, 1, 2750)


def test_worked_standoff_factor_changes_both_outputs_once():
    cfg = config(edition="2005", rho=0.22, length_m=1.530, radius_m=0.095,
                 length_final=1.377, utilization_factor=0.90)
    uncorrected = verification(cfg)
    # Audit values use the printed four-decimal fresh resistance.
    printed = round(uncorrected["anode_resistance_initial_ohm"], 4)
    assert printed == 0.0724
    assert round(0.25 / printed, 3) == 3.453
    cfg["inputs"]["anode"]["stand_off_resistance_factor"] = 1.3
    corrected = verification(cfg)
    source = "DNV-RP-B401 (2005, with 2008 amendments), Table 10-7 note 1"
    assert source in corrected["citations"]
    assert source in cfg["results"]["citations"]
    factor = corrected["stand_off_resistance_factor"]
    assert factor == 1.3
    assert printed * factor == pytest.approx(0.09412)
    assert round(0.25 / (printed * factor), 3) == 2.656
    report = _model_outputs(cfg["inputs"], cfg["results"])
    for phase, output in zip(("initial", "final"), report):
        ri = uncorrected[f"anode_resistance_{phase}_ohm"]
        assert corrected[f"anode_resistance_{phase}_ohm"] == pytest.approx(ri * factor, abs=1.2e-6)
        assert corrected[f"anode_current_output_{phase}_A"] == round(output, 4)
        assert output == pytest.approx(0.25 / (ri * factor), rel=1e-5)


@pytest.mark.parametrize(("clearance", "factor"), [
    (0.15, 1.3), (math.nextafter(0.30, 0), 1.3), (0.30, 1.0),
])
def test_clearance_uses_note_one_boundaries(clearance, factor):
    base = verification(config(edition="2005"))
    result = verification(config(edition="2005", stand_off_clearance_m=clearance))
    assert result["stand_off_clearance_m"] == clearance
    assert result["stand_off_resistance_factor"] == factor
    assert result["anode_resistance_initial_ohm"] == pytest.approx(
        base["anode_resistance_initial_ohm"] * factor, abs=1.2e-6
    )


@pytest.mark.parametrize(("kind", "edition", "fields"), [
    ("stand_off", "2005", {"stand_off_clearance_m": math.nextafter(0.15, 0)}),
    ("stand_off", "2005", {"stand_off_clearance_m": 0.30, "stand_off_resistance_factor": 1.3}),
    ("stand_off", "2005", {"stand_off_resistance_factor": 0.9}),
    ("stand_off", "2005", {"stand_off_resistance_factor": float("inf")}),
    ("bracelet", "2005", {"stand_off_clearance_m": 0.20}),
    ("flush_mount", "2005", {"stand_off_resistance_factor": 1.3}),
    ("stand_off", "2021", {"stand_off_clearance_m": 0.20}),
])
def test_inapplicable_or_conflicting_proximity_inputs_cannot_be_ignored(kind, edition, fields):
    with pytest.raises(ValueError, match="stand.off|distance_m"):
        verification(config(kind, edition, **fields))
