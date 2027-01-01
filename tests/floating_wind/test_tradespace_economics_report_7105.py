"""Report revision I, floating_wind.tradespace_economics, worked by hand (#7105).

The synthetic 100 MW project (substructure 1,000 $/kW, 5 %, 20 years, capacity
factor 0.4) and the revision H spar sweep (steel mass 2,500, 3,000 and 3,500 t,
draft 110 and 130 m) are the inputs of the module report.
"""

import math

import pytest

from digitalmodel.floating_wind import economics as ec
from digitalmodel.floating_wind import tradespace_economics as te
from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
from digitalmodel.floating_wind.screening import LoadCase, ScreeningCriteria, screen_concept
from digitalmodel.orcaflex.batch_parametric import ParameterSweep

SYNTHETIC = {
    "name": "synthetic_100MW", "turbine_rating_mw": 10.0, "turbine_count": 10, "capacity_factor": 0.4,
    "financial": {"discount_rate": 0.05, "inflation_rate": 0.02, "design_life_years": 20},
    "capex": {"turbine": 1500.0, "substructure": 1000.0, "mooring": 300.0, "array_cable": 200.0,
              "export_cable": 300.0, "installation": 500.0, "development": 200.0},
    "opex_per_kw_year": 100.0, "decomex_per_kw": 200.0,
}


@pytest.fixture(scope="module")
def econ():
    return ec.ProjectEconomics.from_mapping(SYNTHETIC)


@pytest.fixture(scope="module")
def results():
    return screen_concept(
        "spar", {"diameter": 15.0, "draft": 120.0, "steel_mass_t": 3000.0},
        [ParameterSweep(name="steel_mass_t", values=[2500.0, 3000.0, 3500.0]),
         ParameterSweep(name="draft", values=[110.0, 130.0])],
        IEA_15MW_RNA,
        [LoadCase(name="operational", hs_m=3.0, tp_s=10.0, steady_load_kN=1500.0)],
        ScreeningCriteria(mooring_stiffness_kN_per_m=100.0, max_offset_m=30.0))


def test_lcoe_shift_by_hand(results, econ):
    # AEP = 100 MW x 8,760 h x 0.4 = 350,400 MWh; annuity (5 %, 20 y) = (1 - 1.05^-20) / 0.05
    energy = 350_400.0 * (1.0 - 1.05 ** -20) / 0.05
    assert energy == pytest.approx(4_366_758.5, rel=1e-7)
    base = ec.compute_lcoe(econ).lcoe_usd_per_mwh
    # Mean steel mass 3,000 t; substructure CAPEX 1,000 $/kW x 100,000 kW = 100 M$ at scale 1.
    shift = 1000.0 * 100_000.0 * (2500.0 / 3000.0 - 1.0) / energy
    assert shift == pytest.approx(-3.816712, rel=1e-6)
    by_mass = {r["steel_mass_t"]: r["lcoe_usd_per_mwh"] for r in te.lcoe_records(results, econ)}
    assert by_mass[3000.0] == pytest.approx(base, rel=1e-12)
    assert by_mass[2500.0] == pytest.approx(base + shift, rel=1e-12)
    assert by_mass[3500.0] == pytest.approx(base - shift, rel=1e-12)


def test_front_over_lcoe_and_margin(results, econ):
    # LCOE follows steel mass, and at each mass the 130 m draft has the larger margin.
    front = te.pareto_front_with_lcoe(results, econ, [("lcoe_usd_per_mwh", "min"), ("governing_margin", "max")])
    assert [r["case_id"] for r in front] == ["case_0001", "case_0003", "case_0005"]


@pytest.mark.parametrize("ref", [math.nan, math.inf])
def test_f22_non_finite_reference_is_refused(results, econ, ref):
    # Before the fix NaN gave a NaN LCOE and inf dropped the substructure (104.011 $/MWh).
    with pytest.raises(ValueError, match="reference_steel_mass_t"):
        te.variant_lcoe(results.variants[0], econ, reference_steel_mass_t=ref)
    with pytest.raises(ValueError, match="reference_steel_mass_t"):
        te.lcoe_records(results, econ, reference_steel_mass_t=ref)


def test_f23_unknown_objective_is_refused(results, econ):
    # Before the fix a misspelt key returned all six variants as the front.
    with pytest.raises(ValueError, match="steel_mas"):
        te.pareto_front_with_lcoe(results, econ, [("lcoe_usd_per_mwh", "min"), ("steel_mas", "min")])
