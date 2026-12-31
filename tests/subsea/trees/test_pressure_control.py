# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Hand-checkable liquid Cv calculations; inputs are arithmetic fixtures."""

import importlib
import math
from decimal import Decimal
from itertools import permutations

import numpy as np
import pytest


def core():
    return importlib.import_module("digitalmodel.subsea.trees.pressure_control")


def test_linear_and_equal_percentage_trim_and_closed_seat():
    assert core().trim_cv(100, 0.5, "linear") == 50
    assert core().trim_cv(100, 0.5, "equal-percentage", 100) == pytest.approx(10)
    assert core().trim_cv(100, 0, "equal-percentage", 100) == 0
    assert core().trim_cv(100, 1, "equal-percentage", 100) == 100


def test_liquid_valve_losses_add_in_series():
    # SG*(Q/Cv)^2: 1*(20/10)^2 = 4 psi per valve.
    assert core().valve_pressure_drop(20, 10, 1) == 4
    assert core().series_pressure_drop(20, (10, 20), 1) == 5
    assert core().valve_pressure_drop(0, 0, 1) == 0
    with pytest.raises(ValueError, match="closed"):
        core().valve_pressure_drop(1, 0, 1)


# Synthetic hydraulic similarity fixtures for issue #2003; no equipment data.
# Independent hand calculation using SG*(Q/Cv)^2, in US gpm and psi:
# SG=0.75, Q=24, Cv=(6, 12, 24) gives losses (12, 3, 0.75) psi,
# hence 12+3+0.75=15.75 psi in any series order. At Q=0 all losses
# are zero, including the closed Cv=0 valve (the existing shutoff convention).
@pytest.mark.parametrize("flow_gpm, valve_cvs, expected_losses", [
    (24, (6, 12, 24), (12, 3, 0.75)),
    (0, (0, 6, 12), (0, 0, 0)),
])
def test_series_valve_loss_is_permutation_invariant(
    flow_gpm, valve_cvs, expected_losses,
):
    """Unequal valve coefficients retain the hand-calculated series loss."""
    specific_gravity = 0.75  # Synthetic specific gravity worked above.
    for cv, expected in zip(valve_cvs, expected_losses):
        assert core().valve_pressure_drop(flow_gpm, cv, specific_gravity) == expected
    expected_total = sum(expected_losses)  # Sum independent hand calculations.
    for ordered_cvs in permutations(valve_cvs):
        assert core().series_pressure_drop(
            flow_gpm, ordered_cvs, specific_gravity,
        ) == expected_total


# Positive synthetic scale factors probe reduction and enlargement:
# k=0.25, 2, 8; SG*((k*Q)/(k*Cv))^2 = SG*(Q/Cv)^2 for Cv>0.
# The zero-flow, closed-valve case retains zero loss under every scale.
@pytest.mark.parametrize("scale", [0.25, 2, 8])
@pytest.mark.parametrize("flow_gpm, valve_cvs, expected_losses", [
    (24, (6, 12, 24), (12, 3, 0.75)),
    (0, (0, 6, 12), (0, 0, 0)),
])
def test_parallel_scaling_of_flow_and_cv_preserves_drop(
    flow_gpm, valve_cvs, expected_losses, scale,
):
    """Scaling the flow and every Cv together preserves each loss and its sum."""
    specific_gravity = 0.75  # Synthetic specific gravity worked above.
    scaled_flow = scale * flow_gpm
    scaled_cvs = tuple(scale * cv for cv in valve_cvs)
    for cv, expected in zip(scaled_cvs, expected_losses):
        assert core().valve_pressure_drop(scaled_flow, cv, specific_gravity) == expected
    expected_total = sum(expected_losses)  # Sum independent hand calculations.
    assert core().series_pressure_drop(
        flow_gpm, valve_cvs, specific_gravity,
    ) == expected_total
    assert core().series_pressure_drop(
        scaled_flow, scaled_cvs, specific_gravity,
    ) == expected_total


def test_liquid_choke_distinguishes_subcritical_and_choked_flow():
    result = core().liquid_choke_flow(100, 96, 10, 1, 25)
    assert result.flow_gpm == 20
    assert result.regime == "subcritical"
    result = core().liquid_choke_flow(100, 50, 10, 1, 25)
    assert result.flow_gpm == 50
    assert result.regime == "critical"
    assert result.effective_drop_psi == 25
    assert core().liquid_choke_flow(100, 75, 10, 1, 25).regime == "critical"


@pytest.mark.parametrize("args", [
    (-1, 0, 1, 1, 1), (1, 2, 1, 1, 1), (1, 0, 1, 0, 1),
    (1, 0, 1, 1, 0), (1, 0, math.nan, 1, 1),
])
def test_invalid_choke_inputs(args):
    with pytest.raises(ValueError):
        core().liquid_choke_flow(*args)


@pytest.mark.parametrize("args", [
    (10, -0.1, "linear"), (10, 1.1, "linear"), (10, 0.5, "unknown"),
    (10, 0.5, "equal-percentage"), (10, 0.5, "equal-percentage", 1),
])
def test_invalid_trim_inputs(args):
    with pytest.raises(ValueError):
        core().trim_cv(*args)


# New slice-1 fixtures below are synthetic hand calculations, not equipment data.
# Source: Fisher, Control Valve Sourcebook — Oil & Gas (2013), ch. 3,
# p. 3-5 (critical differential), p. 3-3 and Table 3-2 (US gpm/psi Cv).


def test_critical_drop_from_supplied_fluid_and_recovery_factors():
    """Hand calculation: FL²(P1-FF*Pv)=0.8²*(100-0.9*10)=58.24 psi.

    All four inputs are chosen arithmetic fixtures, not standard coefficients.
    """
    assert core().liquid_critical_drop(100, 10, 0.8, 0.9) == pytest.approx(58.24)


@pytest.mark.parametrize("downstream_psi", [20, 30])
def test_derived_critical_drop_caps_flow_at_both_outlet_pressures(downstream_psi):
    """Hand calculation: dpcrit=58.24; drops 80/70 exceed it.

    Fisher (2013), ch. 3 pp. 3-3, 3-5: with supplied Cv=10 and SG=0.91,
    Q=10*sqrt(58.24/0.91)=10*sqrt(64)=80 US gpm at either outlet.
    """
    critical = core().liquid_critical_drop(100, 10, 0.8, 0.9)
    result = core().liquid_choke_flow(100, downstream_psi, 10, 0.91, critical)
    assert result.flow_gpm == pytest.approx(80)
    assert result.effective_drop_psi == pytest.approx(58.24)
    assert result.regime == "critical"


def test_derived_limit_preserves_subcritical_flow():
    """Hand calculation: 100-85.44=14.56 < 58.24 psi.

    Fisher (2013), ch. 3 pp. 3-3, 3-5: Q=10*sqrt(14.56/0.91)=40 US gpm.
    Inputs are synthetic; no fluid-property or valve data are inferred.
    """
    critical = core().liquid_critical_drop(100, 10, 0.8, 0.9)
    result = core().liquid_choke_flow(100, 85.44, 10, 0.91, critical)
    assert result.flow_gpm == pytest.approx(40)
    assert result.effective_drop_psi == pytest.approx(14.56)
    assert result.regime == "subcritical"


def test_zero_vapor_pressure_and_critical_onset():
    """Hand calculation: 0.5²*(100-0.9*0)=25 psi; 100-75=25 psi.

    Fisher (2013), ch. 3 pp. 3-3, 3-5: Q=10*sqrt(25/1)=50 US gpm.
    Equality is critical onset under the existing regime convention.
    """
    critical = core().liquid_critical_drop(100, 0, 0.5, 0.9)
    result = core().liquid_choke_flow(100, 75, 10, 1, critical)
    assert critical == 25
    assert result.flow_gpm == 50
    assert result.regime == "critical"


def test_unity_factor_boundaries_and_public_export():
    """Hand calculation: 1²*(100-1*10)=90 psi; unity is a ratio boundary.

    Equation: Fisher (2013), ch. 3 p. 3-5; inputs are synthetic.
    """
    trees = importlib.import_module("digitalmodel.subsea.trees")
    assert trees.liquid_critical_drop(100, 10, 1, 1) == 90


@pytest.mark.parametrize("index", range(4))  # Four required physical inputs.
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
def test_critical_drop_rejects_nonfinite_inputs(index, value):
    """The numerical domain excludes nonfinite values for every input."""
    args = [100, 10, 0.8, 0.9]  # Synthetic case worked above.
    args[index] = value
    with pytest.raises(ValueError, match="finite"):
        core().liquid_critical_drop(*args)


@pytest.mark.parametrize("args", [
    (0, 0, 0.8, 0.9), (-100, 10, 0.8, 0.9), (100, -10, 0.8, 0.9),
    (100, 100, 0.8, 0.9), (100, 110, 0.8, 0.9),
    (100, 10, 0, 0.9), (100, 10, -0.8, 0.9), (100, 10, 1.1, 0.9),
    (100, 10, 0.8, 0), (100, 10, 0.8, -0.9), (100, 10, 0.8, 1.1),
    (100, 10, 1e-300, 0.9),
])
def test_critical_drop_rejects_invalid_physical_or_underflow_inputs(args):
    """Fisher (2013), ch. 3 pp. 3-2, 3-5: absolute liquid-inlet domain.

    Synthetic probes cross zero/unity ratio boundaries or Pv=P1. The tiny
    recovery factor probes floating-point underflow, not a design threshold.
    """
    with pytest.raises(ValueError):
        core().liquid_critical_drop(*args)


def test_critical_drop_has_no_default_coefficients():
    """Missing fluid/recovery evidence is an input error, never a guessed value."""
    with pytest.raises(TypeError):
        core().liquid_critical_drop(100, 10)


@pytest.mark.parametrize("upstream, recovery, expected", [
    (1e300, 1e-200, 1e-100), (1e300, 1e-300, 1e-300),
])
def test_critical_drop_preserves_representable_extreme_products(
    upstream, recovery, expected,
):
    """Independent exponent arithmetic at Pv=0, FF=1 (synthetic stress cases).

    Fisher (2013), ch. 3 p. 3-5: (10^-200)^2*10^300=10^-100;
    (10^-300)^2*10^300=10^-300. Both final values are representable even
    though squaring FL first underflows. These are numerical probes only.
    """
    actual = core().liquid_critical_drop(upstream, 0, recovery, 1)
    # Binary64 arithmetic tolerance, not an engineering acceptance limit;
    # zero absolute tolerance prevents a zero result passing a tiny-value test.
    assert actual == pytest.approx(expected, rel=1e-12, abs=0)


# Attached-fittings choking differential and FF estimate, issue #2003.
# Fisher (2013), ch. 3: DPmax(LP) = (FLP/Fp)**2 * (P1 - FF*Pv), p. 3-5;
# FF = 0.96 - 0.28*sqrt(Pv/Pc), p. 3-4. Synthetic factors, no equipment data.
def test_fittings_drop_matches_hand_calculation():
    """FLP=0.72, Fp=0.9: quotient 0.8, so 0.64*(100-0.9*10) = 58.24 psi."""
    drop = core().liquid_critical_drop_with_fittings(100, 10, 0.72, 0.9, 0.9)
    assert drop == pytest.approx(58.24, rel=1e-12)
    # The same quotient gives the no-fittings result for FL=0.8 (p. 3-5).
    assert drop == pytest.approx(core().liquid_critical_drop(100, 10, 0.8, 0.9), rel=1e-12)


def test_fittings_drop_unity_factors_and_zero_vapor_pressure():
    """FLP=Fp=1 gives P1-FF*Pv = 91 psi; Pv=0, FLP=0.5, Fp=1 gives 25 psi."""
    assert core().liquid_critical_drop_with_fittings(100, 10, 1, 1, 0.9) == 91
    assert core().liquid_critical_drop_with_fittings(100, 0, 0.5, 1, 0.9) == 25


def test_fittings_drop_quotient_above_unity_is_kept():
    """FLP=0.9, Fp=0.6: quotient 1.5, 2.25*(100-0.9*10) = 204.75 psi."""
    assert core().liquid_critical_drop_with_fittings(100, 10, 0.9, 0.6, 0.9) == pytest.approx(
        204.75, rel=1e-12)


@pytest.mark.parametrize("args, error", [
    ((100, 100, 0.8, 0.9, 0.9), ValueError),  # Pv equal to P1
    ((0, 0, 0.8, 0.9, 0.9), ValueError),
    ((100, -1, 0.8, 0.9, 0.9), ValueError),
    ((100, 10, 0, 0.9, 0.9), ValueError),
    ((100, 10, 1.01, 0.9, 0.9), ValueError),
    ((100, 10, 0.8, 0, 0.9), ValueError),
    ((100, 10, 0.8, 1.01, 0.9), ValueError),
    ((100, 10, 0.8, 0.9, 0), ValueError),
    ((float("nan"), 10, 0.8, 0.9, 0.9), ValueError),
    ((100, 10, 0.8, float("inf"), 0.9), ValueError),
    ((True, 10, 0.8, 0.9, 0.9), TypeError),
    ((100, None, 0.8, 0.9, 0.9), TypeError),
    ((100, 10, 0.8 + 0j, 0.9, 0.9), TypeError),
    ((100, 10, 0.8, "0.9", 0.9), TypeError),
    ((100, 10, 0.8, 0.9, np.bool_(True)), TypeError),
    ((np.ma.masked, 10, 0.8, 0.9, 0.9), TypeError),
    ((100, 10, 0.8, np.timedelta64(1, "s"), 0.9), TypeError),
])
def test_fittings_drop_refuses_bad_inputs(args, error):
    with pytest.raises(error):
        core().liquid_critical_drop_with_fittings(*args)


def test_fittings_drop_accepts_numpy_scalars():
    drop = core().liquid_critical_drop_with_fittings(
        np.int32(100), np.int32(0), np.float32(0.5), np.int64(1), np.float64(0.9))
    assert drop == 25


@pytest.mark.parametrize("vapor, critical, expected", [
    (0, 3200, 0.96),           # Pv=0: 0.96
    (800, 3200, 0.82),         # sqrt(0.25)=0.5: 0.96-0.14
    (128, 3200, 0.904),        # sqrt(0.04)=0.2: 0.96-0.056
    (3200, 3200, 0.68),        # Pv=Pc: 0.96-0.28
    (0.1 + 0.2, 0.3, 0.68),    # Pv one rounding step above Pc counts as Pv=Pc
    (np.int32(800), np.int32(3200), 0.82),
])
def test_critical_pressure_ratio_hand_values(vapor, critical, expected):
    assert core().liquid_critical_pressure_ratio(vapor, critical) == pytest.approx(
        expected, rel=1e-12)


@pytest.mark.parametrize("args, error", [
    ((3300, 3200), ValueError),   # Pv above Pc
    ((-1, 3200), ValueError),
    ((0, 0), ValueError),
    ((float("nan"), 3200), ValueError),
    ((0, float("inf")), ValueError),
    ((True, 3200), TypeError),
    ((0, None), TypeError),
    ((1j, 3200), TypeError),
    ((0, "3200"), TypeError),
    ((np.ma.masked, 3200), TypeError),
    ((0, np.datetime64("2026-01-01")), TypeError),
])
def test_critical_pressure_ratio_refuses_bad_inputs(args, error):
    with pytest.raises(error):
        core().liquid_critical_pressure_ratio(*args)


def test_estimated_ratio_feeds_fittings_drop():
    """Pv=800, Pc=3200 gives FF=0.82; P1=1000, FLP/Fp=0.8: 0.64*344 = 220.16 psi."""
    ratio = core().liquid_critical_pressure_ratio(800, 3200)
    drop = core().liquid_critical_drop_with_fittings(1000, 800, 0.72, 0.9, ratio)
    assert drop == pytest.approx(220.16, rel=1e-12)


def test_fittings_factors_built_to_unity_count_as_unity():
    """0.33+0.56+0.11 is one rounding step above 1; it counts as 1 (91 psi)."""
    unity = 0.33 + 0.56 + 0.11
    assert unity > 1
    assert core().liquid_critical_drop_with_fittings(100, 10, unity, unity, 0.9) == 91
    with pytest.raises(ValueError):
        core().liquid_critical_drop_with_fittings(100, 10, 1 + 1e-6, 1, 0.9)


# Fp and FLP from attached-fitting coefficients, issue #2003.
# Fisher (2013), ch. 3 pp. 3-4–3-5: Fp = [1 + (SK/N2)(Cv/d**2)**2]**-0.5,
# FLP = [(KI/N2)(Cv/d**2)**2 + 1/FL**2]**-0.5, KI = K1 + KB1, KB = 1 - (d/D)**4,
# reducer K1 = 0.5(1 - d**2/D**2)**2, K2 = 1.0(1 - d**2/D**2)**2; N2 = 890 for
# inches (Table 3-2, p. 3-3). Worked example pp. 3-6 to 3-8 (NPS 3, 4 valves in
# NPS 8 line, Cv 121, 203, 121.7) reports SK 1.11, 0.84 and Fp 0.90, 0.93, 0.97.
def test_reducer_coefficients_match_source_example():
    """NPS 3 in NPS 8: 1.5*(55/64)**2 = 4537.5/4096; NPS 4: 1.5*(3/4)**2 = 0.84375."""
    k = core().reducer_resistance_coefficient
    assert k(3, 8, "inlet") + k(3, 8, "outlet") == pytest.approx(4537.5 / 4096, rel=1e-12)
    assert k(4, 8, "inlet") == 0.28125 and k(4, 8, "outlet") == 0.5625
    assert round(k(3, 8, "inlet") + k(3, 8, "outlet"), 2) == 1.11
    assert round(k(4, 8, "inlet") + k(4, 8, "outlet"), 2) == 0.84


def test_bernoulli_coefficient_hand_values():
    """1 - (4/8)**4 = 0.9375; equal sizes give 0; d=0.1+0.2, D=0.3 counts as equal."""
    assert core().bernoulli_coefficient(4, 8) == 0.9375
    assert core().bernoulli_coefficient(8, 8) == 0
    assert core().bernoulli_coefficient(0.1 + 0.2, 0.3) == 0
    assert core().reducer_resistance_coefficient(0.1 + 0.2, 0.3, "outlet") == 0


@pytest.mark.parametrize("valve, cv, expected", [
    (3, 121, 0.90),    # SK=4537.5/4096: 1/sqrt(1 + SK*(121/9)**2/890) = 0.9035
    (4, 203, 0.93),    # SK=0.84375: 1/sqrt(1 + 0.84375*(203/16)**2/890) = 0.93145
    (4, 121.7, 0.97),  # 1/sqrt(1 + 0.84375*(121.7/16)**2/890) = 0.9737
])
def test_piping_geometry_factor_matches_source_example(valve, cv, expected):
    k = core().reducer_resistance_coefficient
    sum_k = k(valve, 8, "inlet") + k(valve, 8, "outlet")
    fp = core().piping_geometry_factor(sum_k, cv, valve)
    x = sum_k * (cv / valve**2) ** 2 / 890
    assert fp == pytest.approx(1 / math.sqrt(1 + x), rel=1e-12)
    assert round(fp, 2) == expected


def test_piping_geometry_factor_hand_value_and_no_fittings():
    """SK=4.45, Cv/d**2=10: 4.45*100/890 = 0.5, Fp = 1/sqrt(1.5); SK=0 gives 1."""
    assert core().piping_geometry_factor(4.45, 40, 2) == pytest.approx(
        1 / math.sqrt(1.5), rel=1e-12)
    assert core().piping_geometry_factor(0, 40, 2) == 1


def test_combined_recovery_factor_hand_values():
    """KI=4.45, Cv/d**2=10, FL=0.8: 0.8/sqrt(1 + 0.64*0.5) = 0.8/sqrt(1.32)."""
    flp = core().combined_recovery_factor(0.8, 4.45, 40, 2)
    assert flp == pytest.approx(0.8 / math.sqrt(1.32), rel=1e-12)
    # Source form [(KI/N2)(Cv/d**2)**2 + 1/FL**2]**-0.5 = [0.5 + 1.5625]**-0.5.
    assert flp == pytest.approx(2.0625 ** -0.5, rel=1e-12)
    assert core().combined_recovery_factor(0.8, 0, 40, 2) == 0.8  # KI=0: FLP=FL
    assert core().combined_recovery_factor(1, 0, 40, 2) == 1


def test_derived_factors_feed_fittings_drop():
    """NPS 4 in NPS 8, Cv 203, FL 0.9: KI = 0.28125 + 0.9375 = 1.21875."""
    pc = core()
    ki = pc.reducer_resistance_coefficient(4, 8, "inlet") + pc.bernoulli_coefficient(4, 8)
    assert ki == 1.21875
    flp = pc.combined_recovery_factor(0.9, ki, 203, 4)
    expected_flp = (1.21875 * (203 / 16) ** 2 / 890 + 1 / 0.81) ** -0.5
    assert flp == pytest.approx(expected_flp, rel=1e-12)
    assert round(flp, 4) == 0.829
    fp = pc.piping_geometry_factor(0.84375, 203, 4)
    drop = pc.liquid_critical_drop_with_fittings(100, 10, flp, fp, 0.9)
    assert drop == pytest.approx((flp / fp) ** 2 * 91, rel=1e-12)


FITTING_GOOD = {
    "reducer_resistance_coefficient": (3.0, 8.0, "inlet"),
    "bernoulli_coefficient": (3.0, 8.0),
    "piping_geometry_factor": (1.0, 40.0, 2.0),
    "combined_recovery_factor": (0.8, 1.0, 40.0, 2.0),
}
FITTING_CASES = [(f, i) for f, args in FITTING_GOOD.items() for i, v in enumerate(args)
                 if not isinstance(v, str)]
NON_REAL = [True, np.bool_(True), None, 1 + 0j, "1", np.timedelta64(1, "s"),
            np.datetime64("2026-01-01"), np.ma.masked]


def _fitting_call(func, index, value):
    args = list(FITTING_GOOD[func])
    args[index] = value
    return getattr(core(), func)(*args)


@pytest.mark.parametrize(("func", "index"), FITTING_CASES)
@pytest.mark.parametrize("value", NON_REAL, ids=repr)
def test_fitting_factor_helpers_refuse_non_real_inputs(func, index, value):
    with pytest.raises(TypeError):
        _fitting_call(func, index, value)


@pytest.mark.parametrize(("func", "index"), FITTING_CASES)
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, -1.0], ids=repr)
def test_fitting_factor_helpers_refuse_nonfinite_or_negative(func, index, value):
    with pytest.raises(ValueError):
        _fitting_call(func, index, value)


@pytest.mark.parametrize("func, args", [
    ("reducer_resistance_coefficient", (8, 4, "inlet")),  # pipe below valve
    ("reducer_resistance_coefficient", (3, 3 * (1 - 1e-6), "outlet")),
    ("reducer_resistance_coefficient", (3, 8, "middle")),
    ("bernoulli_coefficient", (8, 4)),
    ("bernoulli_coefficient", (0, 8)),
    ("piping_geometry_factor", (1, 0, 2)),
    ("piping_geometry_factor", (1, 40, 0)),
    ("combined_recovery_factor", (0, 1, 40, 2)),
    ("combined_recovery_factor", (1.01, 1, 40, 2)),
])
def test_fitting_factor_helpers_refuse_out_of_domain(func, args):
    with pytest.raises(ValueError):
        getattr(core(), func)(*args)


@pytest.mark.parametrize("position", [None, 1, b"inlet"])
def test_reducer_position_must_be_text(position):
    with pytest.raises(TypeError):
        core().reducer_resistance_coefficient(3, 8, position)


def test_fitting_factor_helpers_accept_numpy_scalars_and_unity_edge():
    pc = core()
    assert pc.bernoulli_coefficient(np.int32(4), np.int64(8)) == 0.9375
    assert pc.piping_geometry_factor(np.float32(0), np.int32(40), np.int16(2)) == 1
    unity = 0.33 + 0.56 + 0.11  # one rounding step above 1 counts as FL = 1
    assert pc.combined_recovery_factor(unity, 0, 40, 2) == 1
    from digitalmodel.subsea import trees
    for name in ("reducer_resistance_coefficient", "bernoulli_coefficient",
                 "piping_geometry_factor", "combined_recovery_factor"):
        assert name in trees.__all__ and getattr(trees, name) is getattr(pc, name)


def test_fitting_factor_helpers_extreme_magnitudes():
    """SK=0 with Cv/d**2 = 1e300/1e-200**2 stays Fp = 1; an underflowing Fp raises."""
    pc = core()
    assert pc.piping_geometry_factor(0, 1e300, 1e-200) == 1
    assert pc.combined_recovery_factor(0.8, 0, 1e300, 1e-200) == 0.8
    with pytest.raises(ValueError):
        pc.piping_geometry_factor(1, 1e300, 1e-200)
    with pytest.raises(ValueError):
        pc.combined_recovery_factor(0.8, 1, 1e300, 1e-200)


@pytest.mark.parametrize("factor, prefix, inverse_square", [
    ("piping_geometry_factor", (), 1),
    ("combined_recovery_factor", (0.5,), 4),
])
@pytest.mark.parametrize("k, cv, d, loss", [
    # In Fisher's K Cv²/(890 d⁴), the powers of two cancel before rounding.
    (890 * 2.0**200, 2.0**1000, 2.0**550, 1.0),
    (890 * 2.0**-200, 2.0**-1000, 2.0**-550, 1.0),
    (2.0**-1074, 2.0**537, 0.125, 4096 / 890),
])
def test_fitting_loss_survives_intermediate_overflow_and_underflow(
    factor, prefix, inverse_square, k, cv, d, loss,
):
    # Fisher (2013), pp. 3-4–3-5. FL = 1 for Fp and 1/2 for this FLP case.
    expected = 1 / math.sqrt(loss + inverse_square)
    assert getattr(core(), factor)(*prefix, k, cv, d) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("k", [Decimal("-1e-999"), Decimal("1e-999")])
@pytest.mark.parametrize("func, index", [("piping_geometry_factor", 0),
                                         ("combined_recovery_factor", 1)])
def test_nonzero_k_must_not_convert_to_zero(func, index, k):
    with pytest.raises(ValueError, match="sum_k|inlet_k"):
        _fitting_call(func, index, k)


def test_choke_at_rounded_critical_onset():
    threshold = core().liquid_critical_drop(200, 10, 0.8, 0.9)
    assert threshold == pytest.approx(122.24)  # 0.8² (200 - 0.9 x 10)
    assert core().liquid_choke_flow(200, 77.76, 10, 1, threshold).regime == "critical"
    assert core().liquid_choke_flow(200, 77.77, 10, 1, threshold).regime == "subcritical"
