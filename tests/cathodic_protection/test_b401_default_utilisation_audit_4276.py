"""Audit 4276 item 6. All mass checks use 1 A, 1 year and 2,000 Ah/kg."""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.cathodic_protection.anode_sizing import AnodeSizingInput, design_cp_system
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.report_adapters import anode_design_report
from digitalmodel.cathodic_protection.report_verification import aggregate_table, published_status


def sizing(kind, edition="2021", **dimensions):
    params = AnodeSizingInput(
        surface_area_m2=10, current_density_mA_m2=100, coating_breakdown_factor=1,
        design_life_years=1, anode_capacity_Ah_kg=2000, anode_type=kind,
        **{"anode_net_mass_kg": 5, "anode_radius_m": 0.10, "anode_length_m": 0.30,
           **dimensions},
    )
    return design_cp_system(params, edition=edition)


def flat_config(kind, edition="2021", **dimensions):
    return {"inputs": {
        "calculation_type": "DNV_RP_B401_offshore",
        "design_data": {"edition": edition, "design_life": 1},
        "structure": {"zones": [{"zone": "submerged", "area_m2": 10,
                                 "coating_category": "bare"}]},
        "anode": {"type": kind, "length_m": 0.30, "radius_m": 0.10,
                  "individual_anode_mass_kg": 5, **dimensions},
    }}


def flat(kind, edition="2021", **dimensions):
    cfg = flat_config(kind, edition, **dimensions)
    result = run_cathodic_protection(cfg)["results"]
    assert result["current_demand_A"]["total_mean_A"] == pytest.approx(1)
    return result


def test_bracelet_sizing_uses_fresh_shape_for_mass_and_depletion():
    result = sizing("bracelet")
    assert result.total_anode_mass_kg == pytest.approx(5.475)
    assert result.number_of_anodes_mass == 2
    assert result.utilization_factor == 0.80
    assert result.utilization_factor_source == "Table 8-8 (short_flush_bracelet_other)"
    explicit = sizing("bracelet", utilization_factor=0.80)
    assert result.final_anode_resistance_ohm == explicit.final_anode_resistance_ohm


@pytest.mark.parametrize(("edition", "section"), [
    ("2005", "Table 10-8"), ("2010", "Table 10-8"),
    ("2017", "Table A-8"), ("2021", "Table 8-8"),
])
def test_short_standoff_uses_selected_edition_in_both_routes(edition, section):
    direct = sizing("stand_off", edition)
    result = flat("stand_off", edition)
    req = result["anode_requirements"]
    for mass in (direct.total_anode_mass_kg, req["total_mass_kg"]):
        assert mass == pytest.approx(5.153, abs=0.0005)
    assert req["anode_count"] == 2
    assert direct.utilization_factor == req["utilization_factor"] == 0.85
    source = f"{section} (short_slender_standoff)"
    assert direct.utilization_factor_source == req["utilization_factor_source"] == source
    assert direct.utilization_factor_citation.section == section
    assert any(label.endswith(section) for label in req["citations"])
    assert result["current_output_verification"]["equivalent_radius_final_m"] == pytest.approx(
        0.10 * math.sqrt(1 - 0.85), abs=1e-6
    )


@pytest.mark.parametrize(("kind", "dimensions", "u", "row"), [
    ("stand_off", {"length_m": 0.4}, 0.90, "long_slender_standoff"),
    ("flush_mounted", {"length_m": 0.8}, 0.85, "long_flush_mounted"),
    ("flush_mount", {"length_m": 0.4, "width_m": 0.1, "thickness_m": 0.1},
     0.85, "long_flush_mounted"),
    ("flush_mount", {"length_m": 0.4, "width_m": 0.11, "thickness_m": 0.1},
     0.80, "short_flush_bracelet_other"),
    ("flush_mount", {"length_m": 0.4, "width_m": 0.1, "thickness_m": 0.11},
     0.80, "short_flush_bracelet_other"),
    ("bracelet", {"length_m": 1.0}, 0.80, "short_flush_bracelet_other"),
])
def test_shape_boundaries_in_both_routes(kind, dimensions, u, row):
    req = flat(kind, **dimensions)["anode_requirements"]
    direct_kind = "flush_mount" if kind == "flush_mounted" else kind
    direct = sizing(direct_kind, **{f"anode_{k}": v for k, v in dimensions.items()})
    assert req["utilization_factor"] == direct.utilization_factor == u
    source = f"Table 8-8 ({row})"
    if kind == "flush_mounted":
        source += " (width = 2r assumed; thickness = width assumed)"
    assert req["utilization_factor_source"] == direct.utilization_factor_source == source


def test_mass_based_fresh_radius_selects_short_standoff():
    # For this solid cylinder the measured fresh radius and mass basis agree.
    mass = math.pi * 0.10**2 * 0.30 * 2750
    direct = sizing("stand_off", anode_net_mass_kg=mass, anode_density_kg_m3=2750)
    result = flat("stand_off", radius_m=None, individual_anode_mass_kg=mass, density_kg_m3=2750)
    verification = result["current_output_verification"]
    assert verification["radius_source"] == "mass"
    assert result["anode_requirements"]["utilization_factor_source"] == (
        direct.utilization_factor_source + " (radius from mass)"
    )
    assert result["anode_requirements"]["total_mass_kg"] == pytest.approx(5.153, abs=0.0005)
    assert result["anode_requirements"]["utilization_factor"] == direct.utilization_factor == 0.85
    final_radius = 0.10 * math.sqrt(1 - 0.85)
    assert verification["equivalent_radius_final_m"] == pytest.approx(final_radius, abs=1e-6)
    assert verification["anode_resistance_final_ohm"] == direct.final_anode_resistance_ohm


@pytest.mark.parametrize("override", [0.80, 0.90, 1.0])
def test_explicit_override_including_table_value_remains_identified(override):
    direct = sizing("bracelet", utilization_factor=override)
    req = flat("bracelet", utilization_factor=override)["anode_requirements"]
    assert req["utilization_factor"] == direct.utilization_factor == override
    assert req["utilization_factor_source"] == direct.utilization_factor_source == "input"
    assert direct.utilization_factor_citation is None
    assert all("Table 8-8" not in label for label in req["citations"])
    assert direct.total_anode_mass_kg == pytest.approx(8760 / (2000 * override), abs=0.0005)


@pytest.mark.parametrize("bad", [0, -0.01, 1.01, float("nan")])
def test_invalid_override_cannot_fall_back_to_table(bad):
    for route in (sizing, flat):
        with pytest.raises(ValueError, match="utilization_factor"):
            route("bracelet", utilization_factor=bad)


@pytest.mark.parametrize(("count", "unit_mass", "verdict", "margin"), [
    (1, 5.153, "PASS", "less than 0.1%"),
    (1, 8760 / (2000 * 0.85), "PASS", "+0.0%"),
    (2, 2.57646, "FAIL", "-less than 0.1%"),
    (1, 5.15552, "PASS", "+0.1%"),
])
def test_published_aggregate_compares_unrounded_masses(count, unit_mass, verdict, margin):
    cfg = flat_config("stand_off", count=count, individual_anode_mass_kg=unit_mass,
                      utilization_factor=0.85)
    inputs = cfg["inputs"]
    inputs["environment"] = {"seawater_resistivity_ohm_m": 0.10}
    inputs["structure"]["verification_evidence"] = {"targets": [
        {"quantity": quantity, "printed": 3.0, "locator": "synthetic test case"}
        for quantity in ("initial_output", "final_output", "initial_demand", "final_demand")
    ]}
    results = run_cathodic_protection(cfg)["results"]
    verification = results["current_output_verification"]
    assert verification["initial_meets_demand"] and verification["final_meets_demand"]
    assert results["status"]["result"] == verdict
    assert published_status(inputs, results).status == verdict
    mass = next(row for row in aggregate_table(inputs, results).rows if row[0] == "Mass")
    assert mass[4] == mass[7] == margin
    assert mass[5] == mass[9] == verdict


@pytest.mark.parametrize(("dimensions", "basis"), [
    ({}, "width = 2r assumed; thickness = width assumed"),
    ({"thickness_m": 0.08}, "width = 2r assumed"),
    ({"width_m": 0.12}, "thickness = width assumed"),
])
def test_flush_default_dimensions_are_disclosed_in_both_routes(dimensions, basis):
    direct = sizing("flush_mount", **{f"anode_{k}": v for k, v in dimensions.items()})
    req = flat("flush_mount", **dimensions)["anode_requirements"]
    expected = f"Table 8-8 (short_flush_bracelet_other) ({basis})"
    assert req["utilization_factor_source"] == direct.utilization_factor_source == expected


@pytest.mark.parametrize(("kind", "dimensions", "row"), [
    ("stand_off", {"radius_m": math.nextafter(0.061, math.inf)}, "long_slender_standoff"),
    ("flush_mount", {"width_m": math.nextafter(0.061, math.inf), "thickness_m": 0.05},
     "long_flush_mounted"),
    ("flush_mount", {"width_m": 0.05, "thickness_m": math.nextafter(0.061, math.inf)},
     "long_flush_mounted"),
    ("stand_off", {"radius_m": 0.061 * (1 + 1e-10)}, "short_slender_standoff"),
    ("flush_mount", {"width_m": 0.061 * (1 + 1e-10), "thickness_m": 0.05},
     "short_flush_bracelet_other"),
    ("flush_mount", {"width_m": 0.05, "thickness_m": 0.061 * (1 + 1e-10)},
     "short_flush_bracelet_other"),
])
def test_inclusive_shape_boundaries_tolerate_only_roundoff(kind, dimensions, row):
    dimensions = {"length_m": 0.244, **dimensions}
    direct = sizing(kind, **{f"anode_{k}": v for k, v in dimensions.items()})
    req = flat(kind, **dimensions)["anode_requirements"]
    expected = f"Table 8-8 ({row})"
    assert req["utilization_factor_source"] == direct.utilization_factor_source == expected


def test_mass_radius_roundoff_preserves_the_boundary_verdict():
    cfg = flat_config("stand_off", radius_m=None, length_m=0.244,
                      individual_anode_mass_kg=7.843900263149113, density_kg_m3=2750,
                      count=1)
    cfg["inputs"]["structure"]["zones"][0]["area_m2"] = 16
    cfg["inputs"]["environment"] = {"seawater_resistivity_ohm_m": 0.05}
    result = run_cathodic_protection(cfg)["results"]
    cfg["inputs"]["anode"]["radius_m"] = 0.061
    explicit = run_cathodic_protection(cfg)["results"]
    assert result["anode_requirements"]["utilization_factor_source"] == (
        "Table 8-8 (long_slender_standoff) (radius from mass)"
    )
    for key in ("total_mass_kg", "anode_count", "utilization_factor"):
        assert result["anode_requirements"][key] == explicit["anode_requirements"][key]
    assert result["status"]["result"] == explicit["status"]["result"] == "PASS"


@pytest.mark.parametrize("bad", [True, False, "0.8", ""])
def test_flat_override_rejects_boolean_and_text(bad):
    with pytest.raises(ValueError, match=r"inputs\.anode\.utilization_factor"):
        flat("stand_off", utilization_factor=bad)


@pytest.mark.parametrize("bad", [True, False, "0.8", ""])
def test_pipeline_override_rejects_boolean_and_text(bad):
    fixture = Path(__file__).parents[1] / "fixtures/cathodic_protection/workflow_inputs/pipeline.yml"
    cfg = yaml.safe_load(fixture.read_text())
    cfg["inputs"]["anode"]["utilization_factor"] = bad
    with pytest.raises(ValueError, match=r"inputs\.anode\.utilization_factor"):
        run_cathodic_protection(cfg)


@pytest.mark.parametrize("edition", ["2005", "2010", "2017", "2021"])
def test_jacket_report_preserves_the_resolved_table_source(edition):
    fixture = Path(__file__).parents[1] / "fixtures/cathodic_protection/workflow_inputs/jacket_report_example.yml"
    cfg = yaml.safe_load(fixture.read_text())
    cfg["inputs"]["design_data"]["edition"] = edition
    cfg["inputs"]["anode"].update(length_m=0.30, radius_m=0.10)
    cfg["inputs"]["anode"].pop("utilization_factor", None)
    cfg = run_cathodic_protection(cfg)
    expected = cfg["results"]["anode_requirements"]["utilization_factor_source"]
    spec = anode_design_report(cfg)
    table = next(block for section in spec.sections for block in section.blocks
                 if getattr(block, "title", None) == "Design data")
    source = next(row for row in table.rows if row[0] == "Utilisation factor source")
    assert source[1] == expected
    assert source[-1] == ""


def test_mass_geometry_does_not_relabel_an_explicit_override():
    req = flat("flush_mount", radius_m=None, utilization_factor=0.75)["anode_requirements"]
    assert req["utilization_factor_source"] == "input"
