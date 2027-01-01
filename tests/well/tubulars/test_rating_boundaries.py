"""Synthetic rating checks using the cited 5C3 branches and force balance."""

import math

import numpy as np
import pytest

from digitalmodel.well.tubulars import api_5c3_collapse as api
from digitalmodel.well.tubulars.burst_collapse_limits import (
    burst_limits, tamano_collapse, timoshenko_collapse,
)
from digitalmodel.well.tubulars.casing import casing
from digitalmodel.well.tubulars.casing_design import (
    DesignFactors, ProductionCasingWell, check_burst, check_production_casing,
    fluid_column_profile,
)
from digitalmodel.well.tubulars.design_envelope import compute_vme_stress
from digitalmodel.well.tubulars.sucker_rod import sucker_rod


def factors(strength):
    a, b, c = api.formula_factors(strength)
    return [a, b, c, *api.transition_factors(strength, a, b)]


@pytest.mark.parametrize("missing", range(5))
def test_missing_factor(missing):
    values = factors(80000)
    assert api.collapse_pressure_from_factors(10, 80000, *values) == (14400, "yield")
    values[missing] = math.nan
    with pytest.raises(ValueError):
        api.collapse_pressure_from_factors(10, 80000, *values)


def test_plastic_branch_integer_yield():
    y = np.int32(110000)
    pressure, regime = api.collapse_pressure_from_factors(20, y, *factors(y))
    assert regime == "plastic"
    assert pressure == pytest.approx(110000 * (3.180692408 / 20 - .0819029) - 2851.828059)


@pytest.mark.parametrize("strength", [api.axial_stress_equivalent_yield(55000, 51000), 15000])
def test_undefined_derated_limits(strength):
    with pytest.raises(ValueError):
        api.collapse_pressure_from_factors(20, strength, *factors(strength))


def test_plastic_burst_zero_load():
    row = burst_limits(7, .35, np.int32(80000))["plastic_failure_axial"]
    assert row["pressure_psi"] == pytest.approx(
        80000 * math.log(3.5 / 3.15) / math.sqrt(.75 + .449168514**2)
    )


@pytest.mark.parametrize("model,extra", [(timoshenko_collapse, ()), (tamano_collapse, (3, -5000))])
def test_negative_ovality(model, extra):
    with pytest.raises(ValueError):
        model(30, 80000, -.5, *extra)


def test_negative_eccentricity():
    with pytest.raises(ValueError):
        tamano_collapse(30, 80000, .5, -3, -5000)


@pytest.mark.parametrize("wall", [3.5, 3.62])
def test_no_bore(wall):
    with pytest.raises(ValueError):
        api.burst_pressure(7, wall, 110000)
    with pytest.raises(ValueError):
        api.collapse_pressure_from_factors(7 / wall, 110000, *factors(110000))


@pytest.mark.parametrize("nu", [-1, .5, .6, 1, math.nan])
@pytest.mark.parametrize("model,extra", [(timoshenko_collapse, ()), (tamano_collapse, (3, -5000))])
def test_isotropic_moduli(model, extra, nu):
    with pytest.raises(ValueError):
        model(30, 80000, .5, *extra, nu=nu)


def test_body_yield_integer_diameter():
    pipe = casing("K55", od_in=np.uint8(20), weight_ppf=94)
    area = math.pi * .438 * (20 - .438)
    assert pipe.metal_area_in2 == pytest.approx(area)
    assert pipe.body_yield_lbf == pytest.approx(area * 55000)


def test_frac_burst_governs_by_required_factor():
    pipe = casing("J55", od_in=5.5, weight_ppf=17)
    well = ProductionCasingWell(6000, 10, 0, 3000, 5200, 8.4, 4400, 8.4)
    result = check_production_casing(pipe, 17, well)["burst"]
    assert result.min_design_factor == pytest.approx(5320 / 4400)
    assert result.required_design_factor == 1.25
    assert not result.passes


def test_frac_triaxial_at_td():
    pipe = casing("P110", od_in=5.5, weight_ppf=23)
    well = ProductionCasingWell(10000, 10, 0, 3000, 6000, 8.4, 11500, 8.4)
    result = check_production_casing(pipe, 23, well, DesignFactors(triaxial=1.6))["triaxial"]
    assert result.min_design_factor == pytest.approx(110000 / (11500 * 5.085 / .830))
    assert not result.passes


def test_uniaxial_vme():
    assert compute_vme_stress(np.int32(90000), np.int32(0)) == 90000


@pytest.mark.parametrize("peak,low", [(5000, 18000), (math.nan, 0), (5000, math.inf)])
def test_invalid_cycle(peak, low):
    rod = sucker_rod("D", .75)
    with pytest.raises(ValueError):
        rod.goodman_check(peak, low)
    assert not rod.goodman_check(18000, 5000)["passes"]


def test_grade_k_goodman():
    # LUFKIN Grade K rod data sheet (2022), p. 2, minimum tensile 90 ksi.
    result = sucker_rod("K", .75).goodman_check(9700, 0)
    assert result["allowable_stress_psi"] == 90000 / 4
    assert result["passes"]


@pytest.mark.parametrize("short_internal", [True, False])
def test_short_profile(short_internal):
    pipe = casing("P110", od_in=5.5, weight_ppf=23)
    internal = fluid_column_profile(12, 2500 if short_internal else 10000, 11000)
    external = fluid_column_profile(8.4, 10000 if short_internal else 2500)
    with pytest.raises(ValueError):
        check_burst(pipe, internal, external, 10000)


@pytest.mark.parametrize("pressure", [math.nan, -1])
def test_unknown_frac(pressure):
    pipe = casing("P110", od_in=5.5, weight_ppf=23)
    well = ProductionCasingWell(10000, 10, 0, 3000, 6000, 8.4, pressure, 8.4)
    with pytest.raises(ValueError):
        check_production_casing(pipe, 23, well)


@pytest.mark.parametrize("override", [
    {"burst": float("nan")}, {"burst_low_sicp": -1.1}, {"burst_low_sicp": 0},
    {"burst": True}, {"triaxial": None}, {"collapse": float("inf")},
    {"tension": "1.4"}, {"compression": complex(1.2, 0)},
    {"sicp_threshold_psi": float("nan")}, {"sicp_threshold_psi": -1},
    {"burst": np.timedelta64(1, "s")}, {"burst": np.bool_(True)},
])
def test_design_factors_refuse_invalid_minimums(override):
    # A NaN, zero or negative minimum used to rank the leak case as governing
    # and report a false burst PASS, or to divide by zero.
    with pytest.raises((TypeError, ValueError)):
        DesignFactors(**override)


def test_design_factors_accept_numpy_integers():
    factors = DesignFactors(burst=np.int32(2), sicp_threshold_psi=np.int64(0))
    assert factors.burst == 2.0 and type(factors.burst) is float
    assert factors.sicp_threshold_psi == 0.0


def test_nan_burst_minimum_cannot_pass_frac_case():
    pipe = casing("P110", od_in=5.5, weight_ppf=23)
    well = ProductionCasingWell(10000, 10, 0, 3000, 5500, 8.4, 12000, 8.4)
    with pytest.raises(ValueError, match="burst"):
        check_production_casing(pipe, 23, well, DesignFactors(burst=float("nan")))
    # The frac DF 14,520 / 12,000 = 1.210 fails the 1.25 minimum.
    burst = check_production_casing(pipe, 23, well)["burst"]
    assert burst.min_design_factor == pytest.approx(14520 / 12000)
    assert burst.required_design_factor == 1.25
    assert not burst.passes
