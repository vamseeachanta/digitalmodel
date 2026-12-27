"""Effective span length Leff/L of a free-span case, DNV-RP-F105 (2006) Sec. 6.7.9 (#7298).

F105 (February 2006) Sec. 6.7.9, p. 33 (after Hobbs, 1986):
    beta = log10(K L^4 / ((1 + CSF) E I))
    Leff/L = 4.73 / (-0.066 beta^2 + 1.02 beta + 0.63)   for beta >= 2.7
    Leff/L = 4.73 / ( 0.036 beta^2 + 0.61 beta + 1.0)    for beta <  2.7

Hand case: bare pipe OD 0.3239 m, WT 0.0159 m, E 207 GPa, so
I = pi/64 (0.3239^4 - 0.2921^4) = 1.829216e-4 m^4 and EI = 3.786477e7 N m^2.
Span L = 20 m. Firm clay, undrained, KV 4393.591 kN/m/m (test_..._soil_stiffness_7298):
    beta = log10(4.393591e6 x 20^4 / 3.786477e7) = 4.268704
    Leff/L = 4.73 / (-0.066 x 18.22184 + 1.02 x 4.268704 + 0.63) = 1.250847
KL 2855.834 kN/m/m: beta = 4.081618, Leff/L = 1.280553.
"""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    effective_span_for_case,
    effective_span_ratio,
    expand_cases,
    soil_stiffness_for_case,
    with_soil_stiffness,
)

OD, WT, L = 0.3239, 0.0159, 20.0
EI = 207e9 * math.pi / 64 * (OD**4 - (OD - 2 * WT) ** 4)


def _case():
    return expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[L], gaps_m=[0.5], current_velocities_ms=[0.5],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]


def test_upper_branch_hand_value():
    out = effective_span_ratio(4393.591e3, L, EI)
    assert out["beta"] == pytest.approx(4.268704, rel=1e-6)
    assert out["leff_over_l"] == pytest.approx(1.250847, rel=1e-6)
    assert out["source"].startswith("DNV-RP-F105 (2006) Sec. 6.7.9")


def test_lower_branch_hand_value():
    # K chosen so that beta = 2: Leff/L = 4.73 / (0.144 + 1.22 + 1.0) = 2.000846.
    out = effective_span_ratio(100.0 * EI / L**4, L, EI)
    assert out["beta"] == pytest.approx(2.0, rel=1e-12)
    assert out["leff_over_l"] == pytest.approx(4.73 / 2.364, rel=1e-12)


def test_concrete_stiffness_factor_lowers_beta():
    plain = effective_span_ratio(4393.591e3, L, EI)
    stiff = effective_span_ratio(4393.591e3, L, EI, concrete_stiffness_factor=0.25)
    assert stiff["beta"] == pytest.approx(plain["beta"] - math.log10(1.25), rel=1e-12)


@pytest.mark.parametrize("kwargs", [
    {"soil_stiffness_n_per_m2": 0.0}, {"soil_stiffness_n_per_m2": math.nan},
    {"span_length_m": -1.0}, {"bending_stiffness_nm2": 0.0},
    {"concrete_stiffness_factor": -0.1},
])
def test_invalid_inputs_are_refused(kwargs):
    args = {"soil_stiffness_n_per_m2": 4393.591e3, "span_length_m": L,
            "bending_stiffness_nm2": EI, **kwargs}
    with pytest.raises(ValueError):
        effective_span_ratio(**args)


def test_case_uses_recorded_kv_and_kl():
    case = _case()
    case = with_soil_stiffness(case, soil_stiffness_for_case(
        case, soil="clay", soil_class="firm", drainage="undrained"))
    out = effective_span_for_case(case)
    assert out["cross_flow"]["leff_over_l"] == pytest.approx(1.250847, rel=1e-6)
    assert out["cross_flow"]["leff_m"] == pytest.approx(25.01694, rel=1e-6)
    assert out["in_line"]["beta"] == pytest.approx(4.081618, rel=1e-6)
    assert out["in_line"]["leff_over_l"] == pytest.approx(1.280553, rel=1e-6)
    assert out["bending_stiffness_nm2"] == pytest.approx(EI, rel=1e-12)
    assert any("static soil stiffness" in gap for gap in out["gaps"])


def test_case_without_recorded_stiffness_is_refused():
    with pytest.raises(ValueError, match="with_soil_stiffness"):
        effective_span_for_case(_case())


@pytest.mark.parametrize("beta", [1.999, 6.001, -2.139536])
def test_beta_outside_figure_6_1_is_refused(beta):
    # F105 Figure 6-1 (p. 34) plots Leff/L for beta 2 to 6 only. A 0.5 m span of the
    # hand pipe gives beta -2.139536 and a negative Leff/L from the lower branch.
    with pytest.raises(ValueError, match="Figure 6-1"):
        effective_span_ratio(10**beta * EI / L**4, L, EI)


def test_beta_at_figure_6_1_ends_is_accepted():
    assert effective_span_ratio(1e6 * EI / L**4, L, EI)["leff_over_l"] == pytest.approx(
        4.73 / (-0.066 * 36 + 1.02 * 6 + 0.63), rel=1e-12)


def test_short_span_case_is_refused():
    case = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[0.5], gaps_m=[0.5], current_velocities_ms=[0.5],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]
    case = with_soil_stiffness(case, soil_stiffness_for_case(
        case, soil="clay", soil_class="firm", drainage="undrained"))
    with pytest.raises(ValueError, match="Figure 6-1"):
        effective_span_for_case(case)
