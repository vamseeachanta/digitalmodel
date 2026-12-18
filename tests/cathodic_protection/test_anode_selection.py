# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Tests for the anode catalogue loader and optimize_anode_selection()."""

from __future__ import annotations

import copy
import math
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.cathodic_protection.anode_sizing import AnodeType
from digitalmodel.cathodic_protection.anode_selection import (
    AnodeCatalog,
    FreshwaterMagnesiumDemand,
    OptimalDesign,
    SelectionConstraints,
    SelectionDemand,
    load_catalog,
    optimize_anode_selection,
)
from digitalmodel.cathodic_protection.b401_anode_families import (
    AnodeFamily,
    FamilyDemand,
    design_anode_family,
)
from digitalmodel.cathodic_protection.b401_tables import (
    AnodeEnvironment,
    AnodeMaterial,
    AnodeShape,
    anode_capacity,
    utilisation_factor,
)

FIXTURE = (
    Path(__file__).resolve().parents[1]
    / "fixtures"
    / "cathodic_protection"
    / "anode_catalog_illustrative.yml"
)
ENV = AnodeEnvironment.SEAWATER
RHO = 0.3  # ohm.m, synthetic test value
LIFE = 20.0  # years
# Mass-governed demand: small initial/final current, large mean current.
DEMAND = FamilyDemand(initial=1.0, mean=2.0, final=1.0)


@pytest.fixture(scope="module")
def catalog() -> AnodeCatalog:
    return load_catalog(FIXTURE)


def _select(catalog, constraints=None, demand=DEMAND):
    return optimize_anode_selection(
        demand,
        catalog,
        design_life_years=LIFE,
        electrolyte_resistivity_ohm_m=RHO,
        environment=ENV,
        edition="2021",
        constraints=constraints,
    )


def _raw() -> dict:
    with open(FIXTURE, encoding="utf-8") as stream:
        return yaml.safe_load(stream)


def test_illustrative_catalog_loads_ten_entries(catalog):
    ids = [entry.id for entry in catalog.entries]
    assert len(ids) >= 10
    assert len(set(ids)) == len(ids)
    assert catalog.cost_basis.value == "illustrative"
    assert "not vendor or market data" in catalog.provenance
    assert {m.material for m in catalog.entries} == {
        AnodeMaterial.ALUMINIUM,
        AnodeMaterial.ZINC,
    }
    assert all(entry.anode_type is AnodeType.STAND_OFF for entry in catalog.entries)


def _mut(fn):
    def apply(data):
        fn(data)
        return data

    return apply


INVALID = {
    "missing_provenance": _mut(lambda d: d.pop("provenance")),
    "missing_cost_basis": _mut(lambda d: d.pop("cost_basis")),
    "unknown_cost_basis": _mut(lambda d: d.update(cost_basis="market")),
    "unknown_field": _mut(lambda d: d["entries"][0].update(colour="red")),
    "zero_mass": _mut(lambda d: d["entries"][0].update(net_mass_kg=0)),
    "negative_length": _mut(lambda d: d["entries"][0].update(length_m=-1.0)),
    "zero_density": _mut(lambda d: d["entries"][0].update(density_kg_m3=0)),
    "missing_density": _mut(lambda d: d["entries"][0].pop("density_kg_m3")),
    "negative_cost": _mut(lambda d: d["entries"][0].update(unit_cost=-1)),
    "nan_cost": _mut(lambda d: d["entries"][0].update(unit_cost=float("nan"))),
    "duplicate_id": _mut(lambda d: d["entries"][1].update(id=d["entries"][0]["id"])),
    "bracelet_type": _mut(lambda d: d["entries"][0].update(anode_type="bracelet")),
    "empty_entries": _mut(lambda d: d.update(entries=[])),
    "per_entry_currency": _mut(lambda d: d["entries"][0].update(currency="EUR")),
}


@pytest.mark.parametrize("name", sorted(INVALID))
def test_catalog_rejects_invalid_entries(name):
    data = INVALID[name](copy.deepcopy(_raw()))
    with pytest.raises(ValidationError):
        AnodeCatalog.model_validate(data)


def test_loader_rejects_duplicate_yaml_keys(tmp_path):
    path = tmp_path / "dup.yml"
    path.write_text(
        FIXTURE.read_text(encoding="utf-8") + "currency: EUR\n", encoding="utf-8"
    )
    with pytest.raises(yaml.YAMLError, match="duplicate YAML key"):
        load_catalog(path)


def test_candidate_count_matches_family_design(catalog):
    result = _select(catalog)
    assert len(result.candidates) == len(catalog.entries)
    by_id = {entry.id: entry for entry in catalog.entries}
    for row in result.candidates:
        entry = by_id[row.id]
        family = AnodeFamily(
            name=entry.id,
            material=entry.material,
            environment=ENV,
            individual_mass_kg=entry.net_mass_kg,
            length_m=entry.length_m,
            electrolyte_resistivity_ohm_m=RHO,
            density_kg_m3=entry.density_kg_m3,
        )
        expected = design_anode_family(family, DEMAND, LIFE, "2021")
        assert row.anode_count == expected["recommended_anode_count"]


def test_mass_governed_hand_check(catalog):
    """AL-01 (50 kg, 1.0 m, 2750 kg/m3) is a long slender stand-off anode.

    Radius r = sqrt(m / (rho * pi * L)) = sqrt(50 / (2750 * pi)) = 0.076 m,
    so L >= 4 r. Required mass = I_mean * T * 8760 / (u * eps)
    = 2.0 * 20 * 8760 / (u * eps); N = ceil(required mass / 50).
    u and eps are read from the tables here, not restated.
    """
    u = utilisation_factor(AnodeShape.LONG_SLENDER_STANDOFF, "2021").value
    eps = anode_capacity(AnodeMaterial.ALUMINIUM, ENV, "2021").value
    expected = math.ceil(2.0 * LIFE * 8760.0 / (u * eps) / 50.0)
    row = next(r for r in _select(catalog).candidates if r.id == "AL-01")
    assert row.anode_count == expected
    assert row.governing_case == "mass"
    assert row.total_mass_kg == expected * 50.0
    assert row.total_cost == expected * 100.0


def test_cost_objective_selects_lowest_total_cost(catalog):
    result = _select(catalog)
    assert result.status == "OK"
    cost = {e.id: e.unit_cost for e in catalog.entries}
    totals = {r.id: r.anode_count * cost[r.id] for r in result.candidates}
    assert all(r.total_cost == totals[r.id] for r in result.candidates)
    assert result.selected_id == min(totals, key=lambda k: (totals[k], k))
    assert result.candidates[0].id == result.selected_id


def test_mass_objective_selects_lowest_total_mass(catalog):
    result = _select(catalog, SelectionConstraints(objective="mass"))
    mass = {e.id: e.net_mass_kg for e in catalog.entries}
    cost = {e.id: e.unit_cost for e in catalog.entries}
    totals = {r.id: r.anode_count * mass[r.id] for r in result.candidates}
    # Equal total mass is broken by total cost, then id.
    best = min(
        totals, key=lambda k: (totals[k], next(r.total_cost for r in result.candidates if r.id == k), k)
    )
    assert cost and result.selected_id == best
    assert result.objective == "mass"


def test_deterministic_tie_break():
    data = _raw()
    first = data["entries"][0]
    data["entries"] = [
        {**first, "id": "B-2", "unit_cost": 10},
        {**first, "id": "A-1", "unit_cost": 10},
        {**first, "id": "C-3", "unit_cost": 5},
    ]
    tied = AnodeCatalog.model_validate(data)
    # Equal count, equal mass: cost decides first, then id.
    ids = [r.id for r in _select(tied).candidates]
    assert ids == ["C-3", "A-1", "B-2"]
    ids = [r.id for r in _select(tied, SelectionConstraints(objective="mass")).candidates]
    assert ids == ["C-3", "A-1", "B-2"]


def test_constraints_exclude_with_reasons(catalog):
    base = {r.id: r for r in _select(catalog).candidates}
    heavy = {i for i, r in base.items() if r.individual_mass_kg > 100}
    many = {i for i, r in base.items() if r.anode_count > 3}
    total_limit = 240.0
    over = {i for i, r in base.items() if r.total_mass_kg > total_limit}
    assert heavy and many and over
    result = _select(
        catalog,
        SelectionConstraints(
            max_individual_mass_kg=100, max_count=3, max_total_mass_kg=total_limit
        ),
    )
    reasons = {r.id: r.exclusion_reasons for r in result.candidates}
    for ident in heavy:
        assert "max_individual_mass_kg" in reasons[ident]
    for ident in many:
        assert "max_count" in reasons[ident]
    for ident in over:
        assert "max_total_mass_kg" in reasons[ident]
    feasible = {i for i, rs in reasons.items() if not rs}
    assert feasible == set(base) - heavy - many - over
    assert result.selected_id in feasible


def test_no_feasible_candidate_is_reported_not_raised(catalog):
    result = _select(catalog, SelectionConstraints(max_total_mass_kg=100))
    assert result.status == "NO_FEASIBLE_CANDIDATE"
    assert result.selected_id is None
    assert all(not r.feasible and r.exclusion_reasons == ("max_total_mass_kg",) for r in result.candidates)


def test_cost_basis_and_citations_propagate(catalog):
    result = _select(catalog)
    assert result.cost_basis.value == "illustrative"
    assert result.provenance == catalog.provenance
    assert result.currency == catalog.currency
    union = {c for r in result.candidates for c in r.citations}
    assert union and set(result.citations) == union


@pytest.mark.parametrize("bad", [0, -1.0, float("nan"), float("inf"), True])
def test_bad_scalar_inputs_raise(catalog, bad):
    with pytest.raises(ValueError):
        optimize_anode_selection(
            DEMAND,
            catalog,
            design_life_years=bad,
            electrolyte_resistivity_ohm_m=RHO,
            environment=ENV,
            edition="2021",
        )


def test_minimum_spacing_checks_available_span_between_end_centres(catalog):
    # Four AL-01 anodes have three gaps. A single anode needs no gap.
    limits = SelectionConstraints(min_spacing_m=3, available_span_m=9)
    result = _select(catalog, limits)
    for row in result.candidates:
        assert row.feasible == (row.anode_count <= 4)
    assert next(r for r in result.candidates if r.id == "AL-01").anode_count == 4
    tighter = _select(
        catalog, SelectionConstraints(min_spacing_m=3, available_span_m=8.9)
    )
    first = next(r for r in tighter.candidates if r.id == "AL-01")
    assert first.exclusion_reasons == ("min_spacing_m",)
    with pytest.raises(ValidationError, match="available_span_m"):
        SelectionConstraints(min_spacing_m=3)


def test_density_sizes_the_bank_before_cost_mass_and_spacing_checks(catalog):
    # AL-01 has 50 kg over 1 m. Use depleted cylindrical lateral area and
    # peak demand (2 A). Set the allowable output to 0.36 A per anode.
    u = utilisation_factor(AnodeShape.LONG_SLENDER_STANDOFF, "2021").value
    radius = math.sqrt(50 * (1 - u) / (2750 * math.pi))
    area = 2 * math.pi * radius
    limits = SelectionConstraints(
        max_current_density_A_m2=0.36 / area,
        min_spacing_m=2,
        available_span_m=9,
    )
    result = _select(catalog, limits)
    row = next(r for r in result.candidates if r.id == "AL-01")
    assert row.anode_count == 6
    assert row.total_cost == 600
    assert row.total_mass_kg == 300
    assert row.governing_case == "current_density"
    assert row.governing_ratio == pytest.approx(2 / (6 * 0.36))
    assert row.current_density_A_m2 == pytest.approx(2 / (6 * area))
    assert row.exclusion_reasons == ("min_spacing_m",)
    assert all(
        r.current_density_A_m2 <= limits.max_current_density_A_m2
        for r in result.candidates
    )


def test_packaged_catalog_has_priced_commercial_sizes_and_reference_resistance():
    standard = load_catalog()
    assert standard.cost_basis.value == "illustrative"
    assert standard.currency == "USD"
    assert len(standard.entries) >= 10
    assert {entry.material for entry in standard.entries} == {
        "Al-based",
        "Zn-based",
        "Mg-based",
    }
    for entry in standard.entries:
        assert entry.width_m > 0 and entry.height_m > 0
        assert entry.gross_mass_kg >= entry.net_mass_kg
        assert entry.cost_per_kg > 0
        assert entry.unit_cost == pytest.approx(entry.cost_per_kg * entry.net_mass_kg)
        # Fresh slender stand-off at unit electrolyte resistivity.
        length = entry.length_m
        radius = math.sqrt(entry.net_mass_kg / (entry.density_kg_m3 * math.pi * length))
        expected = (math.log(4 * length / radius) - 1) / (2 * math.pi * length)
        assert entry.resistance_ohm == pytest.approx(expected)
    assert AnodeCatalog.model_validate_json(standard.model_dump_json()) == standard


def test_three_argument_selection_uses_gross_weight_and_excludes_magnesium_at_sea():
    demand = SelectionDemand(
        initial=1,
        mean=2,
        final=1,
        design_life_years=LIFE,
        electrolyte_resistivity_ohm_m=RHO,
        environment=ENV,
        edition="2021",
    )
    catalog = load_catalog()
    limits = SelectionConstraints(objective="weight", max_weight_per_anode_kg=45)
    result = optimize_anode_selection(demand, catalog, limits)
    assert isinstance(result, OptimalDesign)
    assert result == _select(catalog, limits)
    assert set(result.incompatible_ids) == {
        entry.id for entry in catalog.entries if entry.material == "Mg-based"
    }
    by_id = {entry.id: entry for entry in catalog.entries}
    for row in result.candidates:
        entry = by_id[row.id]
        assert row.material != "Mg-based"
        assert row.gross_total_mass_kg == pytest.approx(
            row.anode_count * entry.gross_mass_kg
        )
        assert row.feasible == (entry.gross_mass_kg <= 45)
        assert row.resistance_ohm == pytest.approx(entry.resistance_ohm * RHO)
    assert result.selected.gross_total_mass_kg == min(
        row.gross_total_mass_kg for row in result.candidates if row.feasible
    )
    # 42 kg of alloy but 45.1 kg with the core.
    heavy = next(row for row in result.candidates if row.id == "AW12C-1500x100x100")
    assert heavy.exclusion_reasons == ("max_weight_per_anode_kg",)


@pytest.mark.parametrize("final", [0.01, 1.0])
def test_freshwater_magnesium_uses_supplied_properties_and_depleted_output(final):
    demand = FreshwaterMagnesiumDemand(
        initial=0.01,
        mean=0.1,
        final=final,
        design_life_years=10,
        electrolyte_resistivity_ohm_m=10,
        capacity_Ah_kg=1000,
        driving_voltage_V=0.5,
        utilization_factor=0.75,
        provenance="Synthetic Mg data",
    )
    result = optimize_anode_selection(demand, load_catalog(), SelectionConstraints())
    assert result.status == "OK"
    assert {row.material for row in result.candidates} == {"Mg-based"}
    assert demand.provenance in result.citations
    row = next(r for r in result.candidates if r.id == "MA12C-1000x50x50")
    # Net 4.5 kg over 1 m. At 75% usage, radius is halved.
    final_radius = 0.5 * math.sqrt(4.5 / (1800 * math.pi))
    resistance = 10 * (math.log(4 / final_radius) - 1) / (2 * math.pi)
    mass_count = math.ceil(0.1 * 10 * 8760 / (1000 * 0.75 * 4.5))
    assert row.anode_count == max(mass_count, math.ceil(final * resistance / 0.5))
    assert row.governing_case == ("mass" if final == 0.01 else "final")


def test_exact_decimal_spacing_is_feasible(catalog):
    # Three 0.1 m gaps fit a 0.3 m span even though 3 * 0.1 rounds upward.
    limits = SelectionConstraints(min_spacing_m=0.1, available_span_m=0.3)
    row = next(r for r in _select(catalog, limits).candidates if r.id == "AL-01")
    assert row.feasible


def test_gross_weight_objective_requires_insert_weights(catalog):
    result = _select(catalog, SelectionConstraints(objective="weight"))
    assert result.status == "NO_FEASIBLE_CANDIDATE"
    assert result.selected is None
    assert all(
        r.exclusion_reasons == ("missing_gross_mass_kg",) for r in result.candidates
    )


@pytest.mark.parametrize(
    "change",
    [
        {"gross_mass_kg": 1},
        {"resistance_ohm": 100},
        {"cost_per_kg": 1},
        {"width_m": -1},
    ],
)
def test_inconsistent_catalog_data_is_rejected(change):
    data = _raw()
    data["entries"][0].update(change)
    with pytest.raises(ValidationError):
        AnodeCatalog.model_validate(data)


def test_selection_rejects_boolean_currents_and_duplicate_design_basis(catalog):
    basis = dict(
        initial=1,
        mean=2,
        final=1,
        design_life_years=LIFE,
        electrolyte_resistivity_ohm_m=RHO,
        environment=ENV,
        edition="2021",
    )
    with pytest.raises(ValidationError):
        SelectionDemand(**{**basis, "mean": True})
    with pytest.raises(ValueError, match="only once"):
        optimize_anode_selection(
            SelectionDemand(**basis), catalog, design_life_years=10
        )
