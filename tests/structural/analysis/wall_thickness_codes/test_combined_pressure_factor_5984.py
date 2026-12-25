"""Combined loading: gamma_m gamma_SC on the external-pressure term (#5984).

DNV-OS-F101 (October 2013) Sec. 5 D607, Eq. 5.28, external overpressure:
    {g M_Sd / M_p + (g S_Sd / S_p)^2}^2 + (g (p_e - p_min) / p_c)^2 <= 1,
    g = gamma_m gamma_SC, gamma_m 1.15 and gamma_SC from the row for the other
    limit states, 1.04 / 1.14 / 1.26, as the issue assumes. The table numbers
    for these factors (Tables 5-2 and 5-3 in the repository's edition audit and
    pipeline test) are not verified here against the licensed text.
With no moment and no tension this is p_e <= p_c(t2) / (gamma_m gamma_SC); it
equals the system collapse check (Eq. 5.10) here because t1 = t2 and the 2013
collapse divisor is the same gamma_m gamma_SC.

Pipe: D 0.6 m, t 0.02 m (D/t 30), no tolerance or corrosion, so t1 = t2.
Clause numbers are those of DNV-OS-F101 (October 2013), the checked edition;
the module's combined check is a simplified root-sum-square screen.
p_min (minimum sustainable internal pressure) is zero: DesignLoads holds the
incidental pressure, a maximum, so it is never credited as support.
Moment and tension terms take gamma_SC from the same other-limit-states row
(local buckling), not the pressure-containment row (1.046 / 1.138 / 1.308).

SMYS 450 MPa, seamless (alpha_fab 1.00), E 207 GPa, nu 0.3, f_0 0.005.
p_c is the root of (p - p_el)(p^2 - p_p^2) = p p_el p_p f_0 D/t, solved here
with numpy.roots (Eqs. 5.11 to 5.13): p_c = 15.0359 MPa, as in the issue table.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    FabricationType,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
    WallThicknessAnalyzer,
)

D, T, SMYS, E, NU, F0 = 0.6, 0.02, 450e6, 207e9, 0.3, 0.005
GAMMA_M = 1.15
GAMMA_SC_OTHER = {SafetyClass.LOW: 1.04, SafetyClass.MEDIUM: 1.14, SafetyClass.HIGH: 1.26}


def hand_p_c():
    p_el = 2 * E * (T / D) ** 3 / (1 - NU**2)
    p_p = 0.96 * SMYS * 1.0 * 2 * T / D
    c = p_el * p_p * F0 * D / T
    # p^3 - p_el p^2 - (p_p^2 + c) p + p_el p_p^2 = 0
    roots = np.roots([1.0, -p_el, -(p_p**2 + c), p_el * p_p**2])
    real = [r.real for r in roots if abs(r.imag) < 1e-6 * p_el and 0 < r.real < p_el]
    return min(real)


P_C = hand_p_c()
M_P = SMYS * 1.0 * (D - T) ** 2 * T


def run(p_e=10e6, p_i=0.0, moment=0.0, tension=0.0, safety_class=SafetyClass.MEDIUM):
    return WallThicknessAnalyzer(
        PipeGeometry(D, T, fabrication_tolerance=0.0),
        PipeMaterial("X65", SMYS, 535e6, youngs_modulus=E, poissons_ratio=NU,
                     fabrication_type=FabricationType.SEAMLESS),
        DesignLoads(internal_pressure=p_i, external_pressure=p_e,
                    bending_moment=moment, effective_tension=tension),
        DesignFactors(safety_class),
        DesignCode.DNV_ST_F101,
    )


def test_hand_collapse_pressure_matches_issue_table():
    assert P_C / 1e6 == pytest.approx(15.0359, abs=5e-4)


@pytest.mark.parametrize("safety_class", list(GAMMA_SC_OTHER))
def test_no_moment_combined_equals_collapse_check(safety_class):
    g = GAMMA_M * GAMMA_SC_OTHER[safety_class]
    a = run(safety_class=safety_class)
    util, _ = a.check_combined_loading()
    collapse_util, _ = a.check_collapse()
    assert util == pytest.approx(g * 10e6 / P_C, rel=1e-6)
    assert util == pytest.approx(collapse_util, rel=1e-7)


def test_moment_cell_fails_in_the_rss_screen():
    # Issue row D/t 30, M/M_p 0.4, p_e 10 MPa: the module's root-sum-square
    # screen gives 1.0175 (FAIL) with gamma_SC 1.14 on every term. This checks
    # implementation arithmetic only; it is not a direct Eq. 5.28 result, which
    # also carries capacity factors and coupled terms (unverified here).
    g = GAMMA_M * 1.14
    util, _ = run(moment=0.4 * M_P).check_combined_loading()
    assert math.sqrt((g * 0.4) ** 2 + (g * 10e6 / P_C) ** 2) == pytest.approx(1.0175, abs=5e-4)
    assert util == pytest.approx(math.hypot(g * 0.4, g * 10e6 / P_C), rel=1e-7)
    assert util > 1.0


def test_moment_term_uses_local_buckling_factor_at_the_boundary():
    # M/M_p 0.374: hypot(1.311 x 0.374, 1.311 x 10 / 15.03585) = 1.000322 (FAIL).
    # The containment factor 1.138 on the moment gave 0.999901, a false pass.
    g = GAMMA_M * 1.14
    util, details = run(moment=0.374 * M_P).check_combined_loading()
    expected = math.hypot(g * 0.374, g * 10e6 / P_C)
    assert expected == pytest.approx(1.000322, abs=1e-6)
    assert util == pytest.approx(expected, rel=1e-7)
    assert util > 1.0
    assert details["gamma_sc"] == 1.14


@pytest.mark.parametrize("safety_class", list(GAMMA_SC_OTHER))
def test_tension_term_uses_local_buckling_factor(safety_class):
    g = GAMMA_M * GAMMA_SC_OTHER[safety_class]
    s_p = SMYS * math.pi * (D - T) * T
    util, _ = run(p_e=0.0, tension=0.5 * s_p, safety_class=safety_class).check_combined_loading()
    assert util == pytest.approx(g * 0.5, rel=1e-7)


def test_incidental_internal_pressure_is_not_credited_as_support():
    # p_e 12, p_i 2 MPa: p_min is zero, so q = 1.311 x 12 / 15.03585 = 1.046299
    # (FAIL), equal to the collapse check; crediting p_i gave 0.871916 (pass).
    a = run(p_e=12e6, p_i=2e6)
    util, details = a.check_combined_loading()
    collapse_util, _ = a.check_collapse()
    assert util == pytest.approx(GAMMA_M * 1.14 * 12e6 / P_C, rel=1e-7)
    assert util == pytest.approx(1.046299, abs=1e-6)
    assert util == pytest.approx(collapse_util, rel=1e-7)
    assert details["p_min"] == 0.0
    assert details["pressure_ratio"] < 0


def test_equal_pressures_still_check_external_overpressure():
    # p_e = p_i = 10 MPa: no net internal overpressure; the pipe can sit at
    # p_min = 0, so the term is 1.311 x 10 / 15.03585 = 0.871916, not zero.
    util, _ = run(p_e=10e6, p_i=10e6).check_combined_loading()
    assert util == pytest.approx(GAMMA_M * 1.14 * 10e6 / P_C, rel=1e-7)


def test_moderate_internal_overpressure_keeps_external_term_when_larger():
    # p_i 20, p_e 10 MPa: internal (20 - 10) / 15.03585 = 0.665077 is below the
    # external 0.871916, so the external overpressure term governs.
    util, details = run(p_e=10e6, p_i=20e6).check_combined_loading()
    assert util == pytest.approx(GAMMA_M * 1.14 * 10e6 / P_C, rel=1e-7)
    assert details["pressure_ratio"] < 0


def test_strategy_and_analyzer_agree():
    a = run(moment=0.3 * M_P, tension=1e6)
    util, _ = a.check_combined_loading()
    assert util == pytest.approx(a.perform_analysis().checks["combined_loading"], rel=1e-12)


def test_internal_overpressure_term_stays_unfactored():
    # Eq. 5.20 regime (p_i > p_e): no gamma_m gamma_SC on the pressure term.
    # Internal (15 - 5) / 15.03585 = 0.665077 exceeds external 1.311 x 5 /
    # 15.03585 = 0.435958, so the unfactored internal term governs.
    util, details = run(p_e=5e6, p_i=15e6).check_combined_loading()
    assert util == pytest.approx(10e6 / P_C, rel=1e-6)
    assert util == pytest.approx(0.665077, abs=1e-6)
    assert details["pressure_ratio"] > 0


@pytest.mark.parametrize("kind", [np.int32, np.int64])
def test_numpy_integer_pressure_gives_same_result(kind):
    util_int, _ = run(p_e=kind(10_000_000), p_i=kind(2_000_000),
                      moment=kind(1_000_000)).check_combined_loading()
    util_float, _ = run(p_e=10e6, p_i=2e6, moment=1e6).check_combined_loading()
    assert util_int == pytest.approx(util_float, rel=1e-12)


@pytest.mark.parametrize("field", ["p_e", "p_i", "moment", "tension"])
def test_nan_load_is_rejected(field):
    with pytest.raises(ValueError):
        run(**{field: float("nan")})


@pytest.mark.parametrize("field", ["internal_pressure", "external_pressure"])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), np.float64("nan")])
def test_non_finite_pressure_set_after_construction_is_rejected(field, bad):
    # DesignLoads is mutable. A NaN p_i set later went through max(nan, 0.0)
    # and gave 0.97352 (p_i 20, p_e 10 MPa, M 1 MN m), a false pass; main gave nan.
    a = run(p_e=10e6, p_i=20e6, moment=1e6)
    setattr(a.loads, field, bad)
    with pytest.raises(ValueError, match="finite pressures"):
        a.check_combined_loading()


def test_strategy_direct_call_rejects_nan_internal_pressure():
    # The lookup builder calls the strategy directly, without perform_analysis.
    from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import (
        DnvStF101Strategy,
    )
    a = run(p_e=10e6, p_i=20e6)
    a.loads.internal_pressure = float("nan")
    with pytest.raises(ValueError, match="finite pressures"):
        DnvStF101Strategy()._check_combined_loading(
            a.geometry, a.material, a.loads, a.factors
        )
