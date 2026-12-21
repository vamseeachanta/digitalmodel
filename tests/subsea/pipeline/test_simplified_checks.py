# ABOUTME: Hand-worked values for the simplified pipeline screening expressions.
# ABOUTME: Pins today's arithmetic and input checks; it does not qualify the method.
"""Arithmetic of pipeline_dnv on synthetic inputs (assetutilities #192).

The inputs are round numbers chosen so that each result can be worked by hand.
They are not material data, and the results are not acceptance limits. When the
expressions are replaced by a qualified method, these values are expected to
change.
"""

import math

import pytest

from digitalmodel.subsea.pipeline.simplified_checks import (
    buckle_arrest_capacity,
    burst_pressure_capacity,
    local_buckling_combined_loading,
    pressure_containment_check,
)

PIPE = {"D": 0.5, "t": 0.02}
FACTORS = {"alpha_U": 0.96, "alpha_fab": 0.85}


@pytest.mark.parametrize(
    ("f_y", "f_u", "expected"),
    [
        # Yield governs: min(450*0.96, 535*0.96/1.15) = min(432, 446.6) = 432 MPa.
        # 2*0.02/0.5 = 0.08; 0.08 * 432 * 0.85 = 29.376 MPa.
        (450e6, 535e6, 29.376e6),
        # Ultimate governs: min(432, 460*0.96/1.15) = 384 MPa.
        # 0.08 * 384 * 0.85 = 26.112 MPa.
        (450e6, 460e6, 26.112e6),
    ],
)
def test_burst_capacity(f_y, f_u, expected):
    result = burst_pressure_capacity(**PIPE, f_y=f_y, f_u=f_u, **FACTORS)
    assert result == pytest.approx(expected, rel=1e-12)


def test_containment_factors_raise_the_utilization():
    # 14.688 MPa * 1.25 * 1.2 / 29.376 MPa = 0.5 * 1.5 = 0.75.
    result = pressure_containment_check(
        P_li=14.688e6,
        **PIPE,
        f_y=450e6,
        f_u=535e6,
        gamma_m=1.25,
        gamma_SCPC=1.2,
        **FACTORS,
    )
    assert result == pytest.approx(0.75, rel=1e-12)


@pytest.mark.parametrize(
    ("gamma_m", "gamma_SC", "expected"),
    [
        # Unfactored resistances for f_y = 400 MPa:
        #   bending  pi/4 * 0.5^2 * 0.02 * 400e6 = pi/4 * 2e6 N.m
        #   pressure 2 * 400e6 * 0.02 / 0.5      = 32e6 Pa
        #   axial    pi * 0.5 * 0.02 * 400e6     = pi * 4e6 N
        # The loads use 0.2, 0.1 and 0.1 of them: 0.2^2 + 0.1 + 0.1 = 0.24.
        (1.0, 1.0, 0.24),
        # The factors divide the resistances by 1.25 * 1.2 = 1.5:
        # (0.2*1.5)^2 + 0.1*1.5 + 0.1*1.5 = 0.09 + 0.15 + 0.15 = 0.39.
        # Multiplying them, as the old docstring said, would give 0.151.
        (1.25, 1.2, 0.39),
    ],
)
@pytest.mark.parametrize("axial_sign", [1, -1])
def test_combined_loading(gamma_m, gamma_SC, expected, axial_sign):
    result = local_buckling_combined_loading(
        **PIPE,
        f_y=400e6,
        M=0.2 * math.pi / 4 * 2e6,
        S=axial_sign * 0.1 * math.pi * 4e6,
        delta_p=0.1 * 32e6,
        gamma_m=gamma_m,
        gamma_SC=gamma_SC,
    )
    assert result == pytest.approx(expected, rel=1e-12)


def test_buckle_arrest_expression_has_the_dimension_of_a_force():
    # t/D = 1/32, and (1/32)^0.4 = 2^-2 = 0.25.
    # 10.7 * 400e6 * 0.02^2 * 0.25 / 1.25 = 10.7 * 32000 = 342400.
    result = buckle_arrest_capacity(D=0.64, t=0.02, f_y=400e6, gamma_m=1.25)
    assert result == pytest.approx(342400, rel=1e-12)
    # Doubling both lengths at a fixed ratio multiplies it by 4; a pressure
    # would not change.
    doubled = buckle_arrest_capacity(D=1.28, t=0.04, f_y=400e6, gamma_m=1.25)
    assert doubled == pytest.approx(4 * result, rel=1e-12)


CALLS = {
    burst_pressure_capacity: {**PIPE, "f_y": 450e6, "f_u": 535e6, **FACTORS},
    pressure_containment_check: {
        "P_li": 1e7,
        **PIPE,
        "f_y": 450e6,
        "f_u": 535e6,
        "gamma_m": 1.15,
        "gamma_SCPC": 1.05,
    },
    local_buckling_combined_loading: {
        **PIPE,
        "f_y": 450e6,
        "M": 1e5,
        "S": 1e6,
        "delta_p": 1e6,
        "gamma_m": 1.15,
        "gamma_SC": 1.138,
    },
    buckle_arrest_capacity: {**PIPE, "f_y": 450e6, "gamma_m": 1.15},
}
LOADS = {"P_li", "M", "S", "delta_p"}
CASES = [
    (call, name)
    for call, values in CALLS.items()
    for name in values
    if name not in LOADS
]


@pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf])
@pytest.mark.parametrize(
    ("call", "name"), CASES, ids=[f"{call.__name__}-{name}" for call, name in CASES]
)
def test_inputs_outside_the_physical_domain_are_rejected(call, name, value):
    """A zero wall used to give a combined utilization of 0.0, a false pass."""
    with pytest.raises(ValueError, match=f"^{name} must be positive"):
        call(**{**CALLS[call], name: value})


def test_equal_biaxial_stress():
    from digitalmodel.subsea.pipeline.simplified_checks import (
        von_mises_equivalent_stress,
    )

    assert von_mises_equivalent_stress(-3, -3, 0) == 3
