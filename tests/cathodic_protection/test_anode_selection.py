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
    SelectionConstraints,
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
