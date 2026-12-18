"""Conservation of B401 zone and connected demand across anode representations."""

import copy
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection


JACKET = (
    Path(__file__).resolve().parents[1]
    / "fixtures"
    / "cathodic_protection"
    / "workflow_inputs"
    / "published_jacket_84m.yml"
)
PHASES = ("initial", "mean", "final")


def _audit_case(*families):
    inputs = yaml.safe_load(JACKET.read_text(encoding="utf-8"))["inputs"]
    structure = inputs["structure"]
    # Retain fixture geometry, but identify replacement areas and densities as
    # synthetic audit assumptions rather than values from the published case.
    source = {
        "url": "https://example.org/audit-inputs",
        "title": "Synthetic audit assumptions",
        "locator": "Audit assumptions for zone area and effective phase densities",
        "read_on": "2026-10-15",
    }
    structure.pop("verification_evidence")
    structure.pop("report_geometry")
    template = structure["zones"][0]
    structure["zones"] = [
        {
            **template,
            "zone": name,
            "area_m2": 10.0,
            "effective_current_density_A_m2": dict.fromkeys(PHASES, 0.020),
            "density_source": dict(source),
            "area_source": dict(source),
        }
        for name in families or ("steel",)
    ]
    allowance = structure["connected_current_allowances"][0]
    structure["connected_current_allowances"] = [
        {
            **allowance,
            "count": 9,
            "current_A_each": 2,
            "source": {**source, "locator": "Audit assumptions for connected loads"},
        }
    ]
    if families:
        anode = inputs.pop("anode")
        rho = inputs["environment"]["seawater_resistivity_ohm_m"]
        inputs["anode_families"] = [
            {**anode, "name": name, "electrolyte_resistivity_ohm_m": rho}
            for name in families
        ]
        for zone in structure["zones"]:
            zone["anode_family"] = zone["zone"]
    return {"basename": "cathodic_protection", "inputs": inputs}


def test_audit_same_physical_anode_balances_all_three_phases():
    single = run_cathodic_protection(_audit_case())["results"]
    family = run_cathodic_protection(_audit_case("steel"))["results"]
    for phase in ("mean", "initial", "final"):
        for result in (single, family):
            assert result["current_demand_A"][f"total_{phase}_A"] == pytest.approx(18.2)
            assert result["current_demand_A"]["steel"][f"I_{phase}_A"] == pytest.approx(
                0.2
            )
            assert result["current_densities_A_m2"]["steel"][f"i_{phase}_A_m2"] == 0.020
        assert family["anode_families"]["steel"]["current_demand_A"][
            phase
        ] == pytest.approx(18.2)
    assert (
        family["connected_current_allowance_A"]
        == single["connected_current_allowance_A"]
        == 18
    )
    assert family["input_sources"][0] == {
        **single["input_sources"][0],
        "anode_family": "steel",
    }
    assert family["input_sources"][1:] == single["input_sources"][1:]
    assert family["current_densities_A_m2"] == single["current_densities_A_m2"]
    assert family["coating_breakdown"] == single["coating_breakdown"]
    sized = family["anode_families"]["steel"]
    assert set(family["citations"]) == set(sized["citations"])
    assert (
        pytest.approx(sized["required_mass_kg"], abs=0.005)
        == single["anode_requirements"]["total_mass_kg"]
    )
    for key in (
        "count_by_initial_current",
        "count_by_final_current",
        "recommended_anode_count",
    ):
        assert sized[key] == single["current_output_verification"][key]


def test_mass_and_minimum_counts_match_independent_fixture_arithmetic():
    cfg = _audit_case()
    anode = cfg["inputs"]["anode"]
    assert anode["individual_anode_mass_kg"] == 323.4
    assert anode["length_m"] == 2.02
    assert cfg["inputs"]["design_data"]["design_life"] == 25.0
    assert cfg["inputs"]["environment"]["seawater_resistivity_ohm_m"] == 0.22
    # Capacity, utilization, alloy density and driving voltage below are
    # explicit synthetic audit assumptions, absent from the fixture inputs.
    # They are not published values or assertions about the fixture.
    # No production sizing kernel supplies these expected results.
    mass = 18.2 * 25.0 * 8760 / (2000 * 0.90)
    assert round(mass, 2) == 2214.33
    radius_initial = math.sqrt(323.4 / (math.pi * 2.02 * 2750))
    radius_final = radius_initial * math.sqrt(1 - 0.90)
    resistance_initial = 0.22 / (2 * math.pi * 2.02) * (
        math.log(4 * 2.02 / radius_initial) - 1
    )
    resistance_final = 0.22 / (2 * math.pi * 2.02) * (
        math.log(4 * 2.02 / radius_final) - 1
    )
    # N = ceil(demand / (driving voltage / resistance)); mass uses ceil(M/m).
    assert math.ceil(18.2 / (0.25 / resistance_initial)) == 4
    assert math.ceil(18.2 / (0.25 / resistance_final)) == 6
    assert math.ceil(mass / 323.4) == 7
    single = run_cathodic_protection(cfg)["results"]
    family = run_cathodic_protection(_audit_case("steel"))["results"]
    sized = family["anode_families"]["steel"]
    assert single["anode_requirements"]["total_mass_kg"] == pytest.approx(mass, abs=0.005)
    assert sized["required_mass_kg"] == pytest.approx(mass)
    for result in (single["current_output_verification"], sized):
        assert result["count_by_initial_current"] == 4
        assert result["count_by_final_current"] == 6
        assert result["recommended_anode_count"] == 7
        assert result["governing_case"] == "mass"
    assert sized["count_by_mass"] == 7
    assert single["anode_requirements"]["anode_count"] == 7


def test_allowances_go_only_to_the_named_family_in_every_phase():
    cfg = _audit_case("first", "second")
    structure = cfg["inputs"]["structure"]
    # The second family serves only connected items.
    structure["zones"] = structure["zones"][:1]
    allowance = structure["connected_current_allowances"][0]
    structure["connected_current_allowances"] = [
        {**allowance, "count": 2, "anode_family": "first"},
        {**allowance, "count": 7, "anode_family": "second"},
    ]
    result = run_cathodic_protection(cfg)["results"]
    for phase in PHASES:
        rows = result["anode_families"]
        assert rows["first"]["current_demand_A"][phase] == pytest.approx(4.2)
        assert rows["second"]["current_demand_A"][phase] == pytest.approx(14)
        assert result["current_demand_A"][f"total_{phase}_A"] == pytest.approx(18.2)


def test_multiple_families_require_an_explicit_connected_load_assignment():
    with pytest.raises(
        ValueError, match=r"connected.*(explicit|requires).*anode_family"
    ):
        run_cathodic_protection(_audit_case("first", "second"))


@pytest.mark.parametrize("name", ["absent", "", None, ["steel"]])
def test_explicit_invalid_family_is_rejected_even_for_a_sole_family(name):
    cfg = _audit_case("steel")
    cfg["inputs"]["structure"]["connected_current_allowances"][0]["anode_family"] = name
    with pytest.raises(ValueError, match="anode_family"):
        run_cathodic_protection(cfg)


def test_single_anode_cannot_resolve_an_explicit_connected_load_family():
    cfg = _audit_case()
    cfg["inputs"]["structure"]["connected_current_allowances"][0]["anode_family"] = (
        "absent"
    )
    with pytest.raises(ValueError, match="anode_families"):
        run_cathodic_protection(cfg)


def test_no_allowances_keeps_distinct_published_phase_densities():
    cfg = _audit_case("steel")
    structure = cfg["inputs"]["structure"]
    structure["connected_current_allowances"] = []
    structure["zones"][0]["effective_current_density_A_m2"] = dict(
        zip(PHASES, (0.01, 0.02, 0.04))
    )
    result = run_cathodic_protection(cfg)["results"]
    assert result["anode_families"]["steel"]["current_demand_A"] == pytest.approx(
        {"initial": 0.1, "mean": 0.2, "final": 0.4}
    )
    assert "connected_current_allowance_A" not in result


@pytest.mark.parametrize(
    ("target", "key", "message"),
    [
        ("zone", "density_source", "published input source"),
        ("allowance", "phase_basis", "phase basis"),
        ("allowance", "count", "connected allowance count"),
    ],
)
def test_family_route_validates_the_same_published_inputs(target, key, message):
    cfg = _audit_case("steel")
    structure = cfg["inputs"]["structure"]
    rows = structure["zones" if target == "zone" else "connected_current_allowances"]
    del rows[0][key]
    with pytest.raises(ValueError, match=message):
        run_cathodic_protection(cfg)


def test_audit_fixture_is_the_same_with_a_non_utf8_default(monkeypatch):
    expected = _audit_case()
    original_open = Path.open

    def legacy_default_open(path, mode="r", buffering=-1, encoding=None,
                            errors=None, newline=None):
        if path == JACKET and encoding in (None, "locale") and "b" not in mode:
            encoding = "cp1252"
        return original_open(path, mode, buffering, encoding, errors, newline)

    monkeypatch.setattr(Path, "open", legacy_default_open)
    assert _audit_case() == expected


def test_standalone_family_results_preserve_loads_without_mutating_inputs():
    from digitalmodel.cathodic_protection.b401_family_route import (
        b401_family_results,
        finish_b401_assessment,
    )

    cfg = _audit_case("steel")
    original = copy.deepcopy(cfg)
    results = b401_family_results(cfg["inputs"])
    assert cfg == original
    assert results["connected_current_allowance_A"] == 18.0
    for phase in PHASES:
        assert results["current_demand_A"][f"total_{phase}_A"] == pytest.approx(18.2)
        assert results["anode_families"]["steel"]["current_demand_A"][
            phase
        ] == pytest.approx(18.2)
    assessed = finish_b401_assessment(cfg, results)
    assert assessed is cfg
    assert assessed == run_cathodic_protection(original)
