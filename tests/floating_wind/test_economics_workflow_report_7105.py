"""Report revision K, floating_wind.economics_workflow, worked by hand (#7105).

The synthetic 100 MW project of the module report (CAPEX 4,000 $/kW, OPEX
100 $/kW/yr escalated at 2 %, DECOMEX 200 $/kW, 5 %, 20 years, capacity factor
0.4) runs through the workflow router. The summary is checked against closed
forms that the engine does not use, and two silent skips are refused:

- F25: a key under ``floating_wind_economics`` that is neither a
  ``ProjectEconomics`` field nor a workflow block (for example a misspelt
  ``reliablity``) was ignored, so the case ran without the scenario.
- F26: a ``reliability`` block given as an empty mapping, or an empty
  ``sensitivities`` mapping, was skipped without a note; a non-empty
  ``sensitivities`` mapping failed with a TypeError on its keys.
"""

import copy

import pytest

from digitalmodel.floating_wind.economics_workflow import FloatingWindEconomicsWorkflow

SYNTHETIC = {
    "name": "synthetic_100MW", "turbine_rating_mw": 10.0, "turbine_count": 10, "capacity_factor": 0.4,
    "financial": {"discount_rate": 0.05, "inflation_rate": 0.02, "design_life_years": 20},
    "capex": {"turbine": 1500.0, "substructure": 1000.0, "mooring": 300.0, "array_cable": 200.0,
              "export_cable": 300.0, "installation": 500.0, "development": 200.0},
    "opex_per_kw_year": 100.0, "decomex_per_kw": 200.0,
}


def hand_values():
    """Closed-form TOTEX split of the synthetic project ($, MWh)."""
    energy = 350_400.0 * (1.0 - 1.05 ** -20) / 0.05
    capex = 4000.0 * 100_000.0
    q = 1.02 / 1.05
    opex = 10.0e6 / 1.05 * (1.0 - q ** 20) / (1.0 - q)
    decomex = 20.0e6 / 1.05 ** 20
    return energy, capex, opex, decomex


def run(spec):
    return FloatingWindEconomicsWorkflow().router({"floating_wind_economics": copy.deepcopy(spec)})


def test_summary_matches_closed_forms():
    energy, capex, opex, decomex = hand_values()
    lcoe = run({"project": SYNTHETIC})["floating_wind_economics"]["result"]["lcoe"]
    assert lcoe["lcoe_usd_per_mwh"] == pytest.approx((capex + opex + decomex) / energy, abs=5e-4)
    assert lcoe["capex_per_mwh"] == pytest.approx(capex / energy, abs=5e-4)
    assert lcoe["opex_per_mwh"] == pytest.approx(opex / energy, abs=5e-4)
    assert lcoe["decomex_per_mwh"] == pytest.approx(decomex / energy, abs=5e-4)
    assert lcoe["totex_discounted_usd"] == pytest.approx(capex + opex + decomex, abs=0.05)


def test_flat_shape_with_base_fields_beside_project_still_runs():
    # The engine merges the packaged base case (flat fields) beside a user's
    # ``project`` block; those fields are ProjectEconomics fields, not typos.
    spec = {**SYNTHETIC, "project": SYNTHETIC, "reliability": {"failure_rate_reduction": 0.5}}
    result = run(spec)["floating_wind_economics"]["result"]
    assert result["reliability"]["failure_rate_reduction"] == 0.5


@pytest.mark.parametrize("key", ["reliablity", "sensitivity", "projects"])
def test_unknown_key_is_refused(key):
    with pytest.raises(ValueError, match=key):
        run({"project": SYNTHETIC, key: {"failure_rate_reduction": 0.5}})


@pytest.mark.parametrize("key", ["reliability", "sensitivities"])
def test_explicit_null_is_refused(key):
    with pytest.raises(ValueError, match=key):
        run({"project": SYNTHETIC, key: None})


def test_empty_reliability_block_is_refused():
    with pytest.raises(ValueError, match="failure_rate_reduction"):
        run({"project": SYNTHETIC, "reliability": {}})


@pytest.mark.parametrize("block", [{}, {"name": "x", "changes": []}])
def test_sensitivities_not_a_list_is_refused(block):
    with pytest.raises(ValueError, match="sensitivities must be a list"):
        run({"project": SYNTHETIC, "sensitivities": block})
