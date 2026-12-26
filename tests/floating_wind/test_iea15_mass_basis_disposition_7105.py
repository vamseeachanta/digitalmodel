"""F45: the iea15_mass_basis disposition states what the computed flags say (#7105).

The disposition sentence printed "outside the 0.05 m draft tolerance" and
"inside it" whatever the heaves were, "above" for any sign of the mass
deviation, and "sinks" for any sign of the heave. These cases move only the
published system mass so that the flags change, and check that the words follow.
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


def _with_published_mass(basis: dict, value: float) -> dict:
    moved = copy.deepcopy(basis)
    moved["published"]["system_mass"]["value"] = value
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


def test_published_mass_equal_to_model_mass_is_not_reported_outside(spec_and_basis):
    spec, basis = spec_and_basis
    model_mass = mass_basis(spec, basis)["system_mass"]
    result = mass_basis(spec, _with_published_mass(basis, model_mass))
    assert result["deviation"] == pytest.approx(0.0, abs=1e-12)
    # The published-mass heave sits outside the tolerance like the model's own.
    assert not result["draft_at_published_mass_within_tolerance"]
    assert "inside it" not in result["disposition"]
    assert "also outside it" in result["disposition"]


def test_published_mass_above_model_mass_is_reported_below(spec_and_basis):
    spec, basis = spec_and_basis
    model_mass = mass_basis(spec, basis)["system_mass"]
    result = mass_basis(spec, _with_published_mass(basis, 1.01 * model_mass))
    assert result["deviation"] < 0.0
    assert f"{100.0 * -result['deviation']:.2f} % below" in result["disposition"]
    assert "above" not in result["disposition"].split(":")[0]
