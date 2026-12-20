"""Fail-closed regressions for issue #3279 (corroded-pipe / DNV-RP-F101 / API 579 Part 5).

Each test names its finding ID (A39-A47). Invalid or non-applicable inputs
must raise or return an explicit not-evaluated status, never a silent pass.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.asset_integrity.circumferential_defect import (
    api579_part5_circumferential_netsection,
    api579_part5_longitudinal_rsf,
)
from digitalmodel.asset_integrity.corroded_pipe import (
    b31g_original,
    modified_b31g,
    rstreng_effective_area,
)
from digitalmodel.asset_integrity.dnv_rp_f101 import (
    dnv_f101_interacting,
    dnv_f101_psf,
    dnv_f101_single_defect,
)

INF = math.inf
NAN = math.nan


# --- A39: strength, safety factor and demand validation (B31G family) -------
@pytest.mark.parametrize("fn", [b31g_original, modified_b31g])
@pytest.mark.parametrize("smys", [INF, NAN, 0.0, -52000.0])
def test_a39_invalid_strength_raises(fn, smys):
    with pytest.raises(ValueError):
        fn(12, 0.5, 0.2, 10, smys, maop_psi=1000)


@pytest.mark.parametrize("sf", [0.0, -1.0, 0.5, NAN, INF])
def test_a39_invalid_safety_factor_raises(sf):
    with pytest.raises(ValueError):
        modified_b31g(12, 0.5, 0.2, 10, 52000, maop_psi=1000, safety_factor=sf)


@pytest.mark.parametrize("maop", [0.0, -10.0, NAN, INF])
def test_a39_invalid_demand_raises(maop):
    with pytest.raises(ValueError):
        modified_b31g(12, 0.5, 0.2, 10, 52000, maop_psi=maop)


def test_a39_rstreng_invalid_strength_raises():
    with pytest.raises(ValueError):
        rstreng_effective_area(12, 0.5, [0, 1, 2], [0.1, 0.1, 0.1], INF, maop_psi=1000)


# --- A40: zero flaw length with nonzero depth --------------------------------
@pytest.mark.parametrize("fn", [b31g_original, modified_b31g])
def test_a40_zero_length_deep_flaw_raises(fn):
    with pytest.raises(ValueError, match="length"):
        fn(12, 0.5, 0.4, 0, 52000, maop_psi=2000)


def test_a40_dnv_zero_length_deep_flaw_raises():
    with pytest.raises(ValueError, match="length"):
        dnv_f101_single_defect(12, 0.5, 0.4, 0, 60000, maop_psi=2000)


@pytest.mark.parametrize("L", [NAN, INF])
def test_a40_non_finite_length_raises(L):
    with pytest.raises(ValueError):
        modified_b31g(12, 0.5, 0.2, L, 52000)


def test_a40_no_defect_zero_length_still_intact():
    res = modified_b31g(12, 0.5, 0.0, 0, 52000, maop_psi=1000)
    assert res.rsf == pytest.approx(1.0)


# --- A41: acceptance gated by applicability -----------------------------------
def test_a41_b31g_outside_applicability_not_accepted():
    res = modified_b31g(12, 0.5, 0.45, 1, 52000, maop_psi=10)
    assert res.applicability.ok is False
    assert res.acceptable is not True
    assert res.details["acceptance_status"] == "not_evaluated_outside_applicability"


def test_a41_b31g_outside_applicability_failure_preserved():
    res = modified_b31g(12, 0.5, 0.45, 20, 52000, maop_psi=1e6)
    assert res.applicability.ok is False
    assert res.acceptable is False


def test_a41_dnv_single_outside_applicability_not_accepted():
    res = dnv_f101_single_defect(12, 0.5, 0.45, 1, 60000, maop_psi=10)
    assert res.applicability.ok is False
    assert res.acceptable is not True


def test_a41_dnv_psf_outside_applicability_not_accepted():
    res = dnv_f101_psf(
        12, 0.5, 0.2, 1, 60000, maop_psi=10, std_rel_depth=0.25,
        edition="2010", safety_class="high", measurement_method="absolute",
    )
    assert res.applicability.ok is False
    assert res.acceptable is not True


def test_a41_dnv_interacting_outside_applicability_not_accepted():
    res = dnv_f101_interacting(12, 0.5, [(0.0, 1.0, 0.45)], 60000, maop_psi=10)
    assert res.applicability.ok is False
    assert res.acceptable is not True


# --- A42: NaN profile segments ------------------------------------------------
@pytest.mark.parametrize(
    "x, d",
    [
        ([0, 1, 2], [0.1, 0.1, NAN]),
        ([0, 1, NAN], [0.1, 0.1, 0.1]),
        ([0, 1, INF], [0.1, 0.1, 0.1]),
    ],
)
def test_a42_non_finite_profile_raises(x, d):
    with pytest.raises(ValueError, match="finite"):
        rstreng_effective_area(12, 0.5, x, d, 52000, maop_psi=1000)


# --- A44: DNV strength / usage factor / PSF overrides ------------------------
@pytest.mark.parametrize("smts", [INF, NAN, 0.0, -1.0])
def test_a44_dnv_invalid_strength_raises(smts):
    with pytest.raises(ValueError):
        dnv_f101_single_defect(12, 0.5, 0.2, 10, smts, maop_psi=1000)


@pytest.mark.parametrize("f", [0.0, -0.5, 1.5, NAN, INF])
def test_a44_dnv_invalid_legacy_usage_factor_raises(f):
    with pytest.raises(ValueError):
        dnv_f101_single_defect(12, 0.5, 0.2, 10, 60000, usage_factor=f)


def test_a44_dnv_psf_zero_depth_penalty_raises():
    with pytest.raises(ValueError, match="gamma_d"):
        dnv_f101_psf(
            12, 0.5, 0.4, 10, 60000, maop_psi=3000,
            gamma_d=0, epsilon_d=0, std_rel_depth=0,
            edition="2010", safety_class="high", measurement_method="absolute",
        )


@pytest.mark.parametrize(
    "override",
    [
        {"gamma_m": 0.0}, {"gamma_m": 1.5}, {"gamma_m": NAN},
        {"gamma_d": 0.5}, {"gamma_d": INF},
        {"epsilon_d": -1.0}, {"epsilon_d": NAN},
    ],
)
def test_a44_dnv_psf_invalid_override_raises(override):
    with pytest.raises(ValueError, match=next(iter(override))):
        dnv_f101_psf(
            12, 0.5, 0.2, 10, 60000, std_rel_depth=0.08,
            edition="2010", safety_class="high", measurement_method="absolute", **override,
        )


def test_a44_dnv_invalid_maop_raises():
    with pytest.raises(ValueError):
        dnv_f101_single_defect(12, 0.5, 0.2, 10, 60000, maop_psi=0.0)


# --- A45: sizing uncertainty --------------------------------------------------
@pytest.mark.parametrize("std", [-1.0, -0.01, NAN, INF])
def test_a45_invalid_sizing_std_raises(std):
    with pytest.raises(ValueError, match="std_rel_depth"):
        dnv_f101_psf(
            12, 0.5, 0.4, 10, 60000, std_rel_depth=std,
            edition="2010", safety_class="high", measurement_method="absolute",
        )


# --- A46: API 579 Part 5 longitudinal RSF ------------------------------------
def test_a46_fca_consumed_ligament_raises():
    with pytest.raises(ValueError, match="ligament"):
        api579_part5_longitudinal_rsf(12, 0.5, 0, 0, FCA=0.1)


def test_a46_zero_length_real_flaw_raises():
    with pytest.raises(ValueError, match="length"):
        api579_part5_longitudinal_rsf(12, 0.5, 0, 0.2)


@pytest.mark.parametrize("rsf_a", [0.0, -0.9, 1.5, NAN])
def test_a46_invalid_rsf_allowable_raises(rsf_a):
    with pytest.raises(ValueError, match="rsf_allowable"):
        api579_part5_longitudinal_rsf(12, 0.5, 2.0, 0.4, rsf_allowable=rsf_a)


@pytest.mark.parametrize(
    "args", [(NAN, 0.5, 2.0, 0.4), (12, 0.5, NAN, 0.4), (12, 0.5, 2.0, NAN)]
)
def test_a46_non_finite_geometry_raises(args):
    with pytest.raises(ValueError):
        api579_part5_longitudinal_rsf(*args)


def test_a46_tmm_above_reference_wall_raises():
    with pytest.raises(ValueError):
        api579_part5_longitudinal_rsf(12, 0.5, 2.0, 0.6)


# --- A47: API 579 Part 5 circumferential net-section --------------------------
def test_a47_zero_extent_real_flaw_raises():
    with pytest.raises(ValueError, match="width"):
        api579_part5_circumferential_netsection(12, 0.5, 0.4, 0, 52000)


@pytest.mark.parametrize(
    "args",
    [(INF, 0.5, 0.4, 2.0, 52000), (12, 0.5, 0.4, NAN, 52000), (12, 0.5, 0.4, 2.0, NAN),
     (12, 0.5, 0.4, 2.0, 0.0)],
)
def test_a47_non_finite_or_invalid_inputs_raise(args):
    with pytest.raises(ValueError):
        api579_part5_circumferential_netsection(*args)


def test_a47_missing_axial_extent_withholds_eligibility():
    res = api579_part5_circumferential_netsection(12, 0.5, 0.4, 2.0, 52000)
    assert res.level1_screen_ok is None
    assert res.applicability.ok is False
    assert res.details["level1_screen_status"] == "not_evaluated"


def test_a47_with_axial_extent_screen_evaluated():
    res = api579_part5_circumferential_netsection(12, 0.5, 0.4, 2.0, 52000, s=2.0)
    assert res.level1_screen_ok is True
    assert res.applicability.ok is True
    assert res.details["level1_screen_status"] == "evaluated"
