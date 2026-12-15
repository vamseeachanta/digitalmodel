"""Conservation of B401 zone and connected demand across anode representations."""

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
    template = structure["zones"][0]
    structure["zones"] = [
        {
            **template,
            "zone": name,
            "area_m2": 10.0,
            "effective_current_density_A_m2": dict.fromkeys(PHASES, 0.020),
        }
        for name in families or ("steel",)
    ]
    allowance = structure["connected_current_allowances"][0]
    structure["connected_current_allowances"] = [
        {**allowance, "count": 9, "current_A_each": 2}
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
        round(sized["required_mass_kg"], 2)
        == single["anode_requirements"]["total_mass_kg"]
    )
    for key in (
        "count_by_initial_current",
        "count_by_final_current",
        "recommended_anode_count",
    ):
        assert sized[key] == single["current_output_verification"][key]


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


def test_audit_fixture_preserves_citations_with_a_non_utf8_default(monkeypatch):
    expected = yaml.safe_load(JACKET.read_text(encoding="utf-8"))["inputs"]
    original_open = Path.open

    def legacy_default_open(path, mode="r", buffering=-1, encoding=None,
                            errors=None, newline=None):
        if path == JACKET and encoding in (None, "locale") and "b" not in mode:
            encoding = "cp1252"
        return original_open(path, mode, buffering, encoding, errors, newline)

    monkeypatch.setattr(Path, "open", legacy_default_open)
    zone = _audit_case()["inputs"]["structure"]["zones"][0]
    original_zone = expected["structure"]["zones"][0]
    assert zone["area_source"] == original_zone["area_source"]
    assert zone["density_source"] == original_zone["density_source"]
