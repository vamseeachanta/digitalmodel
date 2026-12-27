"""Tests for DNV-OS-F101 local-buckling and external-pressure checks.

Expected values are computed by hand from the closed-form formulas with generic
round-number inputs (no client data used as an oracle). The collapse-cubic root
is verified against the implicit DNV equation it must satisfy, not against any
project result.

A consistent unit set is used throughout: length in mm, stress/pressure in MPa,
force in N (= MPa * mm^2), moment in N.mm (= MPa * mm^3).
"""

import math
import sys

import numpy as np
import pytest

from digitalmodel.code_checks.dnv_os_f101 import (
    LocalBucklingResult,
    PropagationCheck,
    collapse_pressure,
    elastic_collapse_pressure,
    local_buckling_lcc,
    plastic_axial_capacity,
    plastic_collapse_pressure,
    plastic_moment_capacity,
    pressure_containment_resistance,
    propagation_check,
    propagation_pressure,
)

# --- plastic capacities -----------------------------------------------------


def test_plastic_axial_capacity():
    # Sp = fy * pi * (D - t) * t = 450 * pi * (500-20) * 20 = 450*pi*9600
    assert plastic_axial_capacity(500.0, 20.0, 450.0) == pytest.approx(
        450.0 * math.pi * 480.0 * 20.0
    )


def test_plastic_moment_capacity():
    # Mp = fy * (D - t)^2 * t = 450 * 480^2 * 20 = 450 * 230400 * 20
    assert plastic_moment_capacity(500.0, 20.0, 450.0) == pytest.approx(
        450.0 * 480.0**2 * 20.0
    )


def test_pressure_containment_resistance():
    # fcb = min(450, 535/1.15) = min(450, 465.2..) = 450
    # Pb = (2*20/480) * 450 * 2/sqrt(3)
    fcb = min(450.0, 535.0 / 1.15)
    expected = (2.0 * 20.0 / 480.0) * fcb * (2.0 / math.sqrt(3.0))
    assert pressure_containment_resistance(500.0, 20.0, 450.0, 535.0) == pytest.approx(
        expected
    )
    assert fcb == 450.0  # yield governs here


# --- local buckling (LCC) ---------------------------------------------------


def test_local_buckling_zero_load_passes():
    res = local_buckling_lcc(
        design_moment=0.0,
        design_effective_tension=0.0,
        pressure_internal=10.0,
        pressure_external=10.0,
        moment_capacity=1.0e9,
        axial_capacity=1.0e7,
        pressure_capacity=30.0,
    )
    assert isinstance(res, LocalBucklingResult)
    assert res.utilisation == pytest.approx(0.0)
    assert res.passes is True


def test_local_buckling_pure_pressure_term():
    # No moment/tension; net = pe - pi = 20 - 5 = 15 external.
    # g = 1.0 * 1.0 = 1.0 ; pressure_term = (1 * 15 / 30)^2 = 0.25
    res = local_buckling_lcc(
        design_moment=0.0,
        design_effective_tension=0.0,
        pressure_internal=5.0,
        pressure_external=20.0,
        moment_capacity=1.0e9,
        axial_capacity=1.0e7,
        pressure_capacity=30.0,
        gamma_m=1.0,
        gamma_sc=1.0,
    )
    assert res.utilisation == pytest.approx(0.25)
    assert res.passes is True


def test_local_buckling_combined_handcalc():
    # Choose round capacities so terms are exact.
    # g = 1.0 ; Md/Mp = 100/200 = 0.5 ; (Sd/Sp)^2 = (30/100)^2 = 0.09
    # group = (0.5 + 0.09)^2 = 0.59^2 = 0.3481
    # net = pi - pe = 25 - 5 = 20 ; (20/40)^2 = 0.25
    # UF = 0.3481 + 0.25 = 0.5981
    res = local_buckling_lcc(
        design_moment=100.0,
        design_effective_tension=30.0,
        pressure_internal=25.0,
        pressure_external=5.0,
        moment_capacity=200.0,
        axial_capacity=100.0,
        pressure_capacity=40.0,
        gamma_m=1.0,
        gamma_sc=1.0,
    )
    assert res.utilisation == pytest.approx(0.5981)
    assert res.passes is True


def test_local_buckling_fails():
    # g = 1.0 ; Md/Mp = 1.0 ; tension 0 ; group = 1.0 ; pressure (20/40)^2=0.25
    # UF = 1.25 > 1 -> fail
    res = local_buckling_lcc(
        design_moment=200.0,
        design_effective_tension=0.0,
        pressure_internal=25.0,
        pressure_external=5.0,
        moment_capacity=200.0,
        axial_capacity=100.0,
        pressure_capacity=40.0,
        gamma_m=1.0,
        gamma_sc=1.0,
    )
    assert res.utilisation == pytest.approx(1.25)
    assert res.passes is False


def test_local_buckling_safety_factors_applied():
    # g = 1.15 * 1.14 = 1.311
    # moment_term = 1.311 * 100/200 = 0.6555
    # tension_term = (1.311 * 30/100)^2 = (0.3933)^2 = 0.15468489
    # group = (0.6555 + 0.15468489)^2
    # internal overpressure, Eq. 5.20 (#5793): pressure_term = (20/40)^2 = 0.25,
    # with no gamma_m gamma_sc.
    g = 1.15 * 1.14
    group = (g * 0.5 + (g * 0.3) ** 2) ** 2
    pterm = 0.5 ** 2
    res = local_buckling_lcc(
        design_moment=100.0,
        design_effective_tension=30.0,
        pressure_internal=25.0,
        pressure_external=5.0,
        moment_capacity=200.0,
        axial_capacity=100.0,
        pressure_capacity=40.0,
    )
    assert res.utilisation == pytest.approx(group + pterm)


# DNV-OS-F101 (October 2013) Sec. 5 D602 / D605 worked case (#5793).
# D 0.4064 m, t 0.01016 m, f_y 432 MPa, f_u 513.6 MPa; alpha_c 1.04198,
# alpha_p 0.77778. Hand values (plain arithmetic, MN and MPa):
# M_p = 432 x 0.39624^2 x 0.01016 = 0.689119 MN m; alpha_c M_p = 0.718048
# S_p = 432 x pi x 0.39624 x 0.01016 = 5.463685 MN; alpha_c S_p = 5.693050
# f_cb = min(432, 513.6/1.15) = 432; p_b = 2t/(D-t) f_cb 2/sqrt(3) = 25.581058
# alpha_c p_b / alpha_p = 34.270553 MPa
# group = (1.311 x 0.30/0.718048 + (1.311 x 0.50/5.693050)^2)^2 = 0.314712
_LCC_CASE = dict(
    design_moment=0.30, design_effective_tension=0.50,
    moment_capacity=0.7180479850, axial_capacity=5.6930503598,
)


def test_local_buckling_internal_eq_5_20_pressure_term_unfactored():
    """p_i 15, p_e 3: ((15 - 3)/34.270553)^2 = 0.122608; UF = 0.43732.
    With gamma_m gamma_sc on the pressure term it was 0.52544 (+20 %)."""
    res = local_buckling_lcc(
        pressure_internal=15.0, pressure_external=3.0,
        pressure_capacity=34.2705532403, **_LCC_CASE,
    )
    assert res.utilisation == pytest.approx(0.437321, rel=1e-5)


def test_local_buckling_external_eq_5_28_pressure_term_factored():
    """p_i 0, p_e 3, p_c 6.627: (1.311 x 3/6.627)^2 = 0.352220; UF = 0.66693."""
    res = local_buckling_lcc(
        pressure_internal=0.0, pressure_external=3.0,
        pressure_capacity=6.627, **_LCC_CASE,
    )
    assert res.utilisation == pytest.approx(0.666932, rel=1e-5)


def test_local_buckling_invalid_capacity():
    with pytest.raises(ValueError):
        local_buckling_lcc(0.0, 0.0, 0.0, 0.0, -1.0, 1.0, 1.0)


@pytest.fixture
def lcc_synthetic_inputs():
    """Independent dimensionless probe: M/Mp=1/4, S=0, net/P=1/2, factors=1."""
    return {
        "design_moment": 1.0,
        "design_effective_tension": 0.0,
        "pressure_internal": 1.0,
        "pressure_external": 0.0,
        "moment_capacity": 4.0,
        "axial_capacity": 1.0,
        "pressure_capacity": 2.0,
        "gamma_m": 1.0,
        "gamma_sc": 1.0,
    }


@pytest.mark.parametrize("factor", ["gamma_m", "gamma_sc"])
@pytest.mark.parametrize("invalid", [0.0, -1.0, math.nan, math.inf, -math.inf])
def test_lcc_rejects_invalid_factors(lcc_synthetic_inputs, factor, invalid):
    # Synthetic overload: M/Mp=1 and net/P=1 give UF=1^2+1^2=2 with unit factors.
    # A zero factor instead erases both demands and produces a false pass.
    lcc_synthetic_inputs.update(design_moment=4.0, pressure_internal=2.0)
    lcc_synthetic_inputs[factor] = invalid
    with pytest.raises(ValueError):
        local_buckling_lcc(**lcc_synthetic_inputs)


@pytest.mark.parametrize(
    "capacity", ["moment_capacity", "axial_capacity", "pressure_capacity", "all"]
)
@pytest.mark.parametrize("invalid", [0.0, -1.0, math.nan, math.inf, -math.inf])
def test_lcc_rejects_invalid_capacities(lcc_synthetic_inputs, capacity, invalid):
    # Synthetic overload: M/Mp=1 and net/P=1 give UF=1^2+1^2=2, not a pass.
    # All-infinite capacities erase these demand ratios and produce a false pass.
    lcc_synthetic_inputs.update(design_moment=4.0, pressure_internal=2.0)
    for name in ("moment_capacity", "axial_capacity", "pressure_capacity"):
        if capacity in (name, "all"):
            lcc_synthetic_inputs[name] = invalid
    with pytest.raises(ValueError):
        local_buckling_lcc(**lcc_synthetic_inputs)


@pytest.mark.parametrize(
    "name",
    [
        "design_moment",
        "design_effective_tension",
        "pressure_internal",
        "pressure_external",
    ],
)
@pytest.mark.parametrize("invalid", [math.nan, math.inf, -math.inf])
def test_lcc_rejects_nonfinite_inputs(lcc_synthetic_inputs, name, invalid):
    lcc_synthetic_inputs[name] = invalid
    with pytest.raises(ValueError):
        local_buckling_lcc(**lcc_synthetic_inputs)


@pytest.mark.parametrize(
    "changes",
    [
        {"gamma_m": sys.float_info.max, "gamma_sc": 2.0},
        {"gamma_m": sys.float_info.max, "design_moment": 2.0},
        {"design_effective_tension": sys.float_info.max},
        {"design_moment": sys.float_info.max},
        {"pressure_internal": sys.float_info.max},
        {
            "pressure_internal": sys.float_info.max,
            "pressure_external": -sys.float_info.max,
        },
        {"design_moment": sys.float_info.max, "moment_capacity": sys.float_info.min},
        {
            "design_moment": math.sqrt(sys.float_info.max) * 4.0,
            "pressure_internal": math.sqrt(sys.float_info.max) * 2.0,
        },
    ],
    ids=[
        "factors",
        "product",
        "tension-square",
        "group-square",
        "pressure-square",
        "net-pressure",
        "division",
        "sum",
    ],
)
def test_lcc_rejects_nonfinite_derived_utilisation(lcc_synthetic_inputs, changes):
    # Python runtime float limits provide finite stress probes, not design data.
    # The last case squares sqrt(max) twice: each term is finite, their sum is not.
    lcc_synthetic_inputs.update(changes)
    with pytest.raises(ValueError):
        local_buckling_lcc(**lcc_synthetic_inputs)


def test_lcc_synthetic_arithmetic_control(lcc_synthetic_inputs):
    # Independent hand calculation for explicitly synthetic, dimensionless data:
    # gamma_m=gamma_sc=1; UF=(1/4 + 0^2)^2 + (1/2)^2 = 1/16 + 1/4 = 5/16.
    # These stress-probe factors are not engineering recommendations.
    result = local_buckling_lcc(**lcc_synthetic_inputs)
    assert result.utilisation == 5 / 16
    assert result.passes is True


@pytest.mark.parametrize("moment", [-1.0, 1.0])
@pytest.mark.parametrize("tension", [-1.0, 1.0])
@pytest.mark.parametrize("pressure", [-1.0, 1.0])
def test_lcc_preserves_signed_loads(lcc_synthetic_inputs, moment, tension, pressure):
    # Synthetic hand calculation: (|+/-1|/4 + (+/-1/2)^2)^2 + (+/-1/2)^2 = 1/2.
    lcc_synthetic_inputs.update(
        design_moment=moment,
        design_effective_tension=tension,
        pressure_internal=pressure,
        axial_capacity=2.0,
    )
    result = local_buckling_lcc(**lcc_synthetic_inputs)
    assert result.utilisation == 1 / 2
    assert result.passes is True


# --- external-pressure collapse --------------------------------------------

# Reference geometry: D=500, t=20, fy=450, E=210000, nu=0.3.
_D, _T, _FY, _E = 500.0, 20.0, 450.0, 210000.0


def test_elastic_collapse_pressure():
    # Pel = 2E(t/D)^3/(1-nu^2) = 2*210000*0.04^3/0.91
    expected = 2.0 * _E * (0.04**3) / (1.0 - 0.3**2)
    assert elastic_collapse_pressure(_D, _T, _E) == pytest.approx(expected)
    assert expected == pytest.approx(29.538461538, rel=1e-9)


def test_plastic_collapse_pressure():
    # Pp = fy * 1.0 * 2 * (t/D) = 450 * 2 * 0.04 = 36.0
    assert plastic_collapse_pressure(_D, _T, _FY) == pytest.approx(36.0)


def test_collapse_pressure_satisfies_cubic():
    # Verify Pc satisfies the implicit DNV collapse equation, not a fixed number.
    f0 = 0.005
    pc = collapse_pressure(_D, _T, _FY, _E, ovality=f0)
    pel = elastic_collapse_pressure(_D, _T, _E)
    pp = plastic_collapse_pressure(_D, _T, _FY)
    lhs = (pc - pel) * (pc**2 - pp**2)
    rhs = pc * pel * pp * f0 * (_D / _T)
    assert lhs == pytest.approx(rhs, abs=1e-6)
    # And it is below both bounding pressures (real collapse < min(Pel, Pp)).
    assert pc < min(pel, pp)
    assert pc == pytest.approx(24.733652743, rel=1e-9)


def test_collapse_pressure_decreases_with_ovality():
    pc_low = collapse_pressure(_D, _T, _FY, _E, ovality=0.005)
    pc_high = collapse_pressure(_D, _T, _FY, _E, ovality=0.02)
    assert pc_high < pc_low


def test_collapse_pressure_clamps_minimum_ovality():
    # Ovality below 0.005 is clamped to 0.005 (code minimum).
    pc_zero = collapse_pressure(_D, _T, _FY, _E, ovality=0.0)
    pc_min = collapse_pressure(_D, _T, _FY, _E, ovality=0.005)
    assert pc_zero == pytest.approx(pc_min)


# --- propagation buckling ---------------------------------------------------


def test_propagation_pressure():
    # Ppr = 35 * fy * 1.0 * (t/D)^2.5 = 35 * 450 * 0.04^2.5
    expected = 35.0 * 450.0 * (0.04**2.5)
    assert propagation_pressure(_D, _T, _FY) == pytest.approx(expected)
    assert expected == pytest.approx(5.04, rel=1e-9)


def test_propagation_check_no_propagation():
    # resistance = Ppr / (gm*gsc) = 5.04 / (1.15*1.14) = 5.04 / 1.311
    res = propagation_check(net_external_pressure=2.0, diameter=_D, t=_T, f_y=_FY)
    expected_resistance = 5.04 / (1.15 * 1.14)
    assert isinstance(res, PropagationCheck)
    assert res.propagation_resistance == pytest.approx(expected_resistance)
    assert res.utilisation == pytest.approx(2.0 / expected_resistance)
    assert res.propagates is False  # 2.0 < ~3.845


def test_propagation_check_propagates():
    # Large net external pressure exceeds the resistance.
    res = propagation_check(net_external_pressure=10.0, diameter=_D, t=_T, f_y=_FY)
    assert res.utilisation > 1.0
    assert res.propagates is True


# Worked case of issue #5057 (the aceengineer.com MCP candidate). Comparator
# class: closed-form hand check, 35 x 450 x (0.0159 / 0.3239)^2.5 = 8.409 MPa.
_MCP_D_M = 0.3239
_MCP_T_M = 0.0159
_MCP_FY_MPA = 450.0


def test_propagation_pressure_mcp_worked_case():
    ppr = propagation_pressure(_MCP_D_M, _MCP_T_M, _MCP_FY_MPA, alpha_fab=1.0)
    assert round(ppr, 3) == 8.409
    assert ppr == pytest.approx(8.409032, abs=5e-7)


def test_propagation_pressure_mcp_case_is_unit_consistent():
    # Only t/D enters, so millimetres give the same MPa result as metres.
    in_m = propagation_pressure(_MCP_D_M, _MCP_T_M, _MCP_FY_MPA)
    in_mm = propagation_pressure(323.9, 15.9, _MCP_FY_MPA)
    assert in_mm == pytest.approx(in_m, rel=1e-12)


def test_propagation_pressure_scales_linearly_with_alpha_fab():
    seamless = propagation_pressure(_MCP_D_M, _MCP_T_M, _MCP_FY_MPA, alpha_fab=1.0)
    welded = propagation_pressure(_MCP_D_M, _MCP_T_M, _MCP_FY_MPA, alpha_fab=0.93)
    assert welded == pytest.approx(0.93 * seamless, rel=1e-12)


# --- LCC pressure term by regime, DNV-OS-F101 (2013) Sec. 5 D602 (#5793) ------
# Eq. 5.20 (internal net overpressure): the pressure term is
# (alpha_p (p_i - p_e) / (alpha_c p_b))^2, without gamma_m gamma_SC. Eq. 5.28
# (external net overpressure) keeps gamma_m gamma_SC on the pressure term.
# Inputs and hand values are those of issue #5793 (benchmark cases
# dnv-cc-lcc-internal and dnv-cc-lcc-external): D 0.4064 m, t 0.01016 m (D/t
# 40), f_y 432 MPa, f_u 513.6 MPa, M_Sd 0.30 MN m, S_Sd 0.50 MN, alpha_c
# 1.04198, alpha_p 0.77778, gamma_m 1.15, gamma_SC 1.14. Capacities are passed
# as alpha_c M_p, alpha_c S_p and alpha_c p_b / alpha_p. Units: MN, m, MPa.

_LCC_D, _LCC_T, _LCC_FY, _LCC_FU = 0.4064, 0.01016, 432.0, 513.6
_LCC_ALPHA_C, _LCC_ALPHA_P = 1.04198, 0.77778
_LCC_M_SD, _LCC_S_SD = 0.30, 0.50


def _lcc(p_i, p_e, pressure_capacity):
    return local_buckling_lcc(
        _LCC_M_SD,
        _LCC_S_SD,
        p_i,
        p_e,
        _LCC_ALPHA_C * plastic_moment_capacity(_LCC_D, _LCC_T, _LCC_FY),
        _LCC_ALPHA_C * plastic_axial_capacity(_LCC_D, _LCC_T, _LCC_FY),
        pressure_capacity,
        gamma_m=1.15,
        gamma_sc=1.14,
    )


def test_internal_overpressure_term_has_no_resistance_factors():
    # 0.314715 (moment + tension group) + 0.122609 (pressure) = 0.43732;
    # 0.52545 before #5793, with gamma_m gamma_SC on the pressure term.
    p_b = pressure_containment_resistance(_LCC_D, _LCC_T, _LCC_FY, _LCC_FU)
    p_b_eff = _LCC_ALPHA_C * p_b / _LCC_ALPHA_P
    result = _lcc(15.0, 3.0, p_b_eff)
    assert result.utilisation == pytest.approx(0.43732, abs=5e-6)
    assert result.passes is True


def test_external_overpressure_term_keeps_resistance_factors():
    # Unchanged by #5793: p_i 0, p_e 3 MPa, p_c 6.627 MPa gives 0.66693.
    result = _lcc(0.0, 3.0, 6.627)
    assert result.utilisation == pytest.approx(0.66693, abs=5e-6)


def test_float32_collapse_in_pa():
    pc = collapse_pressure(*map(np.float32, [0.3, 0.025, 450e6, 207e9]))
    # First positive root in MPa with Pel = 263.2784, Pp = 75, f0 D/t = .06.
    assert pc / 1e6 == pytest.approx(71.9675, abs=0.0001)
    assert not local_buckling_lcc(0, 0, 0, 60e6, 100, 100, pc).passes


def test_unsigned_pressures_keep_external_regime():
    result = local_buckling_lcc(0, 0, np.uint8(0), np.uint8(220), 100, 100, 250)
    assert result.utilisation == pytest.approx((1.311 * 220 / 250)**2)
    assert not result.passes


@pytest.mark.parametrize("factor", [True, np.bool_(True)])
def test_propagation_rejects_boolean_factor(factor):
    with pytest.raises(ValueError, match="gamma_m"):
        propagation_check(7, 400, 20, 450, gamma_m=factor)


def test_int32_pipe_moment_in_n_mm():
    assert plastic_moment_capacity(*map(np.int32, [610, 25, 450])) == 450 * 585**2 * 25


# Second reader round 2, point 1: D 500 mm, t 20 mm, fy 450 MPa, E 207000 MPa.
# alpha_fab 85 lifted Pc from 22.9130 MPa (0.85) to 29.0819 MPa, so a 20 MPa
# demand at gamma 1.311 read 0.901592 and passed. DNV-OS-F101 (Oct 2013)
# Table 5-5: the largest fabrication factor is 1.
@pytest.mark.parametrize("alpha_fab", [85, 1.0000001, np.float32(1.5), np.int32(2)])
def test_fabrication_factor_above_one_is_rejected(alpha_fab):
    with pytest.raises(ValueError, match="alpha_fab"):
        collapse_pressure(500, 20, 450, 207000, alpha_fab=alpha_fab)
    with pytest.raises(ValueError, match="alpha_fab"):
        plastic_collapse_pressure(500, 20, 450, alpha_fab)
    with pytest.raises(ValueError, match="alpha_fab"):
        propagation_pressure(500, 20, 450, alpha_fab)
    with pytest.raises(ValueError, match="alpha_fab"):
        propagation_check(7, 500, 20, 450, alpha_fab=alpha_fab)


@pytest.mark.parametrize(
    "alpha_fab",
    [True, np.bool_(True), float("nan"), None, "0.85", 0.85j, 0, -0.5,
     np.timedelta64(1, "ns"), np.ma.masked_array(0.85, mask=True)],
)
def test_unusable_fabrication_factor_is_rejected(alpha_fab):
    with pytest.raises(ValueError, match="alpha_fab"):
        collapse_pressure(500, 20, 450, 207000, alpha_fab=alpha_fab)


@pytest.mark.parametrize("alpha_fab", [0.85, 1, np.int32(1), np.float32(0.85)])
def test_fabrication_factor_up_to_one_is_accepted(alpha_fab):
    pc = collapse_pressure(500, 20, 450, 207000, alpha_fab=alpha_fab)
    expected = 22.9130 if float(alpha_fab) < 1 else 24.5017
    assert pc == pytest.approx(expected, abs=1e-4)
    assert propagation_pressure(500, 20, 450, alpha_fab) == pytest.approx(
        35 * 450 * float(alpha_fab) * (20 / 500) ** 2.5
    )
