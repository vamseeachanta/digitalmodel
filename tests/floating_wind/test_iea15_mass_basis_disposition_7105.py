"""F45: the iea15_mass_basis disposition states what the computed flags say (#7105).

The disposition sentence printed "outside the 0.05 m draft tolerance" and
"inside it" whatever the heaves were, "above" for any sign of the mass
deviation, and "sinks" for any sign of the heave. These cases move only the
model mass (holding the Table 1 mass fixed) so that the flags change, and check that the words follow.
"""
from __future__ import annotations

import copy

import pytest

from digitalmodel.floating_wind.iea15_mass_basis import mass_basis
from digitalmodel.floating_wind.iea15_orcaflex_spec import build_spec, load_sources


@pytest.fixture(scope="module")
def spec_and_basis():
    sources = load_sources()
    return build_spec(*sources), sources[0]


def _with_mass(spec: dict, mass_kg: float) -> dict:
    moved = copy.deepcopy(spec)
    moved["fowt"]["hull"]["mass"] = mass_kg / 1000
    return moved


def test_packaged_basis_disposition_unchanged(spec_and_basis):
    spec, basis = spec_and_basis
    result = mass_basis(spec, basis)
    assert result["deviation"] > 0.0
    assert not result["draft_at_model_mass_within_tolerance"]
    assert result["draft_at_published_mass_within_tolerance"]
    text = result["disposition"]
    assert "above" in text and "the model sinks" in text
    assert "outside the 0.05 m draft tolerance" in text
    assert "inside it" in text


def test_published_mass_equal_to_model_mass_is_inside(spec_and_basis):
    spec, basis = spec_and_basis
    published = basis["published"]["system_mass"]["value"]
    result = mass_basis(_with_mass(spec, published), basis)
    assert result["deviation"] == pytest.approx(0.0, abs=1e-12)
    assert result["draft_at_published_mass_within_tolerance"]
    assert "also inside it" in result["disposition"]


def test_published_mass_above_model_mass_is_reported_below(spec_and_basis):
    spec, basis = spec_and_basis
    published = basis["published"]["system_mass"]["value"]
    result = mass_basis(_with_mass(spec, published / 1.01), basis)
    assert result["deviation"] < 0.0
    assert f"{100.0 * -result['deviation']:.2f} % below" in result["disposition"]
    assert "above" not in result["disposition"].split(":")[0]


def test_outside_both_disposition(spec_and_basis):
    spec, basis = spec_and_basis
    # Additional displacement moves both mass cases outside the draft tolerance.
    moved = copy.deepcopy(spec)
    moved["fowt"]["hull"]["displaced_volume"] += 200
    result = mass_basis(moved, basis)
    assert not result["draft_at_published_mass_within_tolerance"]
    assert not result["draft_at_model_mass_within_tolerance"]
    assert "also outside it" in result["disposition"]
