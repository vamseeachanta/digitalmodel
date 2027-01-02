"""Issue #8564: both outer fibres govern combined stress; design case factor domain.

Hand check for the example pipe (OD 0.24765 m, WT 0.034925 m):
A = pi/4 (D^2 - d^2) = 0.0233402 m^2, I = pi/64 (D^4 - d^4) = 1.355824e-4 m^4.
T = 7000 kN gives T/A = 299.912 MPa; M = 100 kN*m gives M*ro/I = 91.328 MPa.
Allowable 0.666 x 552 MPa = 367.632 MPa (the module's default factor; its
standard basis is not established).
"""

import datetime
import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.structural.stress.vm_stress import (
    LoadingCondition,
    MaterialProperties,
    PipeGeometry,
    PipeStressAnalyzer,
)

D, T_WALL = 0.24765, 0.034925
ALLOW = 0.666 * 552e6


@pytest.fixture
def pipe():
    return PipeStressAnalyzer(
        PipeGeometry(D, T_WALL), MaterialProperties(552e6, 620e6, 210e9, 0.3)
    )


def _hand(pressure, force, moment, sign):
    ro, ri = D / 2, D / 2 - T_WALL
    area = math.pi * (ro**2 - ri**2)
    inertia = math.pi / 4 * (ro**4 - ri**4)
    hoop = 2 * pressure * ri**2 / (ro**2 - ri**2)
    radial = 0  # outer Lamé boundary
    axial = pressure * ri**2 / (ro**2 - ri**2) + force / area + sign * moment * ro / inertia
    vm = math.sqrt(0.5 * ((axial - hoop) ** 2 + (hoop - radial) ** 2 + (radial - axial) ** 2))
    return axial, vm


@pytest.mark.parametrize("moment", [-100_000, 100_000])
def test_governing_fibre_for_both_moment_signs(pipe, moment):
    result = pipe.calculate_combined_stress(
        LoadingCondition(axial_force=7_000_000, bending_moment=moment))
    # The fibre where bending adds to tension governs: 299.912 + 91.328 MPa.
    assert result["von_mises"] / 1e6 == pytest.approx(391.240, abs=1e-3)
    assert result["axial"] / 1e6 == pytest.approx(391.240, abs=1e-3)
    assert result["safety_factor"] == pytest.approx(0.93966, abs=1e-5)
    assert result["von_mises"] - ALLOW == pytest.approx(23.608e6, abs=1e3)
    assert result["fibre"] == (1.0 if moment > 0 else -1.0)
    assert result["bending"] / 1e6 == pytest.approx(91.328, abs=1e-3)
    assert result["safety_factor"] == pytest.approx(result["allowable"] / result["von_mises"])


@pytest.mark.parametrize("moment", [-100_000, 100_000])
def test_single_fibre_result(pipe, moment):
    load = LoadingCondition(axial_force=7_000_000, bending_moment=moment)
    plus = pipe.calculate_combined_stress(load, fibre=1)
    minus = pipe.calculate_combined_stress(load, fibre=-1)
    low, high = sorted((plus["von_mises"], minus["von_mises"]))
    assert low / 1e6 == pytest.approx(208.583, abs=1e-3)
    assert high / 1e6 == pytest.approx(391.240, abs=1e-3)
    assert plus["fibre"] == 1.0 and minus["fibre"] == -1.0
    assert plus["bending"] == pytest.approx(-minus["bending"])
    assert ALLOW / low == pytest.approx(1.76252, abs=1e-5)


def test_pressure_case(pipe):
    load = LoadingCondition(internal_pressure=10e6, axial_force=7e6, bending_moment=-1e5)
    result = pipe.calculate_combined_stress(load)
    axial, vm = _hand(10e6, 7e6, -1e5, -1)
    assert result["fibre"] == -1.0
    assert result["axial"] == pytest.approx(axial, rel=1e-12)
    assert result["von_mises"] == pytest.approx(vm, rel=1e-12)
    assert result["von_mises"] / 1e6 == pytest.approx(391.673, abs=1e-3)
    assert result["circumferential"] / 1e6 == pytest.approx(21.275, abs=1e-3)
    assert result["radial"] == 0
    assert result["safety_factor"] == pytest.approx(0.93862, abs=1e-5)


def test_zero_bending_both_fibres_equal(pipe):
    result = pipe.calculate_combined_stress(LoadingCondition(axial_force=7e6))
    assert result["fibre"] == 1.0
    assert result["bending"] == 0.0
    assert result["von_mises"] / 1e6 == pytest.approx(299.912, abs=1e-3)
    assert result["safety_factor"] == pytest.approx(1.22580, abs=1e-5)


def test_on_the_allowable(pipe):
    area = pipe.geometry.cross_sectional_area
    result = pipe.calculate_combined_stress(LoadingCondition(axial_force=ALLOW * area))
    assert math.isclose(result["safety_factor"], 1.0, rel_tol=1e-9)


def test_numpy_integer_loads(pipe):
    load = LoadingCondition(axial_force=np.int32(7_000_000), bending_moment=np.int32(-100_000))
    result = pipe.calculate_combined_stress(load)
    assert result["von_mises"] / 1e6 == pytest.approx(391.240, abs=1e-3)


BAD_SCALARS = [True, np.bool_(False), None, "1", complex(1, 0), np.ma.masked,
               datetime.timedelta(1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("field", ["internal_pressure", "external_pressure", "axial_force",
                                   "bending_moment", "torque", "temperature_change"])
@pytest.mark.parametrize("bad", BAD_SCALARS + [math.nan, math.inf, -math.inf])
def test_loading_refuses_nonreal(pipe, field, bad):
    with pytest.raises((TypeError, ValueError)):
        pipe.calculate_combined_stress(LoadingCondition(**{field: bad}))


@pytest.mark.parametrize("fibre", [0, 2, 0.5, True, "1", None, math.nan, np.bool_(True)])
def test_fibre_refuses_other_values(pipe, fibre):
    if fibre is None:
        pipe.calculate_combined_stress(LoadingCondition(), fibre=None)
        return
    with pytest.raises((TypeError, ValueError)):
        pipe.calculate_combined_stress(LoadingCondition(), fibre=fibre)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -1.0] + BAD_SCALARS)
def test_design_case_factor_refused_before_storing(pipe, bad):
    with pytest.raises((TypeError, ValueError)):
        pipe.set_design_factors(allowable_stress_factor=0.5, design_case_factor=bad)
    assert pipe.allowable_stress_factor == 0.666
    assert pipe.design_case_factor == 1.0
    assert pipe.calculate_allowable_stress() == pytest.approx(ALLOW)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -0.1, 1.1] + BAD_SCALARS)
def test_allowable_factor_refused_before_storing(pipe, bad):
    with pytest.raises((TypeError, ValueError)):
        pipe.set_design_factors(allowable_stress_factor=bad, design_case_factor=2.0)
    assert pipe.allowable_stress_factor == 0.666
    assert pipe.design_case_factor == 1.0


@pytest.mark.parametrize("value", [1.0, 0.1 * 10, sum([0.1] * 10), 1 + 1e-12,
                                   np.float32(1.0), Decimal("0.5"), np.int32(1)])
def test_allowable_factor_upper_edge_accepted(pipe, value):
    pipe.set_design_factors(allowable_stress_factor=value, design_case_factor=np.int32(2))
    assert pipe.allowable_stress_factor <= 1.0
    assert pipe.calculate_allowable_stress() == pytest.approx(min(float(value), 1.0) * 2 * 552e6)
