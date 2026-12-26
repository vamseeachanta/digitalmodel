# ABOUTME: Tests for dent / dent-gouge screening — depth-threshold behaviour,
# ABOUTME: Appendix R strain derivation anchor, monotonicity, routing, validation.
"""Tests for digitalmodel.asset_integrity.dent_assessment.

Validation basis
----------------
* DERIVATION-ANCHOR -- the strain expectations are computed inside the test
  from the same written-out ASME B31.8 Appendix R formulation documented in
  the module docstring (parabolic apex radii, reversed-curvature screening
  assumption).  No published worked dent-strain example with numeric output
  was embedded; the anchors guard the implemented formula, not a standard's
  table value.
* The 7 % OD plain-dent and 6 % strain thresholds are published values
  (EPRG plain-dent guideline; ASME B31.8 strain practice); the tests only
  exercise threshold *behaviour* around them.
"""

import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.asset_integrity.dent_assessment import (
    PLAIN_DENT_DEPTH_LIMIT,
    PLAIN_DENT_STRAIN_LIMIT,
    VERDICT_ORDER,
    WELD_DENT_DEPTH_LIMIT,
    DentAssessment,
    _effective_strain,
    assess_dent,
    dent_strain_b31_8,
)

# Reference pipe: 24 in OD x 0.500 in WT (depth-only screens unless noted).
OD, WT = 24.0, 0.500
# Clearance needs confirmed feature flags and both dent lengths (issue #3279, A29).
PLAIN = dict(on_weld=False, restrained=False, with_gouge_or_metal_loss=False)
# Long enough to keep a 7 % OD dent under the 6 % strain limit (0.0423).
L20 = (20.0, 20.0)


# --- Plain-dent depth screen around 7 % OD ----------------------------------
def test_defaults_are_the_published_values():
    assert PLAIN_DENT_DEPTH_LIMIT == pytest.approx(0.07)
    assert WELD_DENT_DEPTH_LIMIT == pytest.approx(0.02)
    assert PLAIN_DENT_STRAIN_LIMIT == pytest.approx(0.06)


def test_depth_just_below_7pct_accepts():
    r = assess_dent(OD, WT, 0.069 * OD, *L20, **PLAIN)
    assert isinstance(r, DentAssessment)
    assert r.verdict == "ACCEPT"
    assert r.depth_ratio == pytest.approx(0.069)
    assert "depth screen" in r.governing_criterion


def test_depth_just_above_7pct_needs_assessment_without_strain():
    r = assess_dent(OD, WT, 0.071 * OD)
    assert r.verdict == "NEEDS_ASSESSMENT"
    assert "exceeds" in r.governing_criterion
    # No lengths given -> no strain estimate, and the result says so.
    assert r.strain is None
    assert any("strain" in n for n in r.validity_notes)


def test_depth_exactly_at_limit_accepts():
    r = assess_dent(OD, WT, PLAIN_DENT_DEPTH_LIMIT * OD, *L20, **PLAIN)
    assert r.verdict == "ACCEPT"


def test_threshold_is_parameterized():
    # ASME B31.8 operational practice (6 % OD) via the parameter.
    r = assess_dent(OD, WT, 0.065 * OD, plain_dent_depth_limit=0.06)
    assert r.verdict == "NEEDS_ASSESSMENT"
    assert assess_dent(OD, WT, 0.065 * OD, *L20, **PLAIN).verdict == "ACCEPT"


# --- Appendix R strain estimate (DERIVATION-ANCHOR) --------------------------
def test_strain_hand_check_derivation_anchor():
    """DERIVATION-ANCHOR: expected strain computed here from the written-out
    Appendix R formulation (module docstring), independently of the module."""
    d, ll, lc = 1.2, 12.0, 10.0
    t, r0 = WT, OD / 2.0
    eps1 = (t / 2.0) * (1.0 / r0 + 8.0 * d / lc**2)   # 1/R1 = -8d/Lc^2
    eps2 = (t / 2.0) * (8.0 * d / ll**2)              # R2 = -LL^2/(8d)
    eps3 = 0.5 * (d / ll) ** 2
    y_i = eps2 + eps3
    eps_i = 2 / math.sqrt(3) * math.sqrt(eps1**2 + eps1 * y_i + y_i**2)
    y_o = eps3 - eps2
    eps_o = 2 / math.sqrt(3) * math.sqrt(eps1**2 - eps1 * y_o + y_o**2)

    s = dent_strain_b31_8(OD, WT, d, ll, lc)
    assert s.eps_circ_bending == pytest.approx(eps1, rel=1e-12)
    assert s.eps_long_bending == pytest.approx(eps2, rel=1e-12)
    assert s.eps_long_membrane == pytest.approx(eps3, rel=1e-12)
    assert s.eps_inside == pytest.approx(eps_i, rel=1e-12)
    assert s.eps_outside == pytest.approx(eps_o, rel=1e-12)
    assert s.eps_max == pytest.approx(max(eps_i, eps_o), rel=1e-12)
    # Signed radii carry the reversed-curvature screening assumption.
    assert s.r1_in == pytest.approx(-(lc**2) / (8 * d))
    assert s.r2_in == pytest.approx(-(ll**2) / (8 * d))
    assert s.r0_in == pytest.approx(12.0)


def test_strain_numeric_spot_value():
    # OD=24, t=0.5, d=1.68 (7 % OD), LL=Lc=12:
    # eps1 = 0.25*(2/24 + 8*1.68/144) = 0.0441667
    # eps2 = 0.25*(8*1.68/144)        = 0.0233333
    # eps3 = 0.5*(1.68/12)^2          = 0.0098
    s = dent_strain_b31_8(OD, WT, 1.68, 12.0, 12.0)
    assert s.eps_circ_bending == pytest.approx(0.0441667, rel=1e-5)
    assert s.eps_long_bending == pytest.approx(0.0233333, rel=1e-5)
    assert s.eps_long_membrane == pytest.approx(0.0098, rel=1e-5)
    assert s.eps_inside == pytest.approx(
        2 / math.sqrt(3)
        * math.sqrt(0.0441667**2 + 0.0441667 * 0.0331333 + 0.0331333**2),
        rel=1e-4)


def test_mcp_worked_case_5058():
    """OD 24, WT 0.500, d 1.0, LL 20, Lc 16 (in).

    eps1 = 0.25 (1/12 + 8/256)   = 0.0286458
    eps2 = 0.25 (8/400)          = 0.0050000
    eps3 = 0.5 (1/20)^2          = 0.0012500
    inside:  y = 0.00625: 1.154701 sqrt(8.20584e-4 + 1.79036e-4 + 3.90625e-5) = 0.037214
    outside: y = -0.00375, x = -eps1:
             1.154701 sqrt(8.20584e-4 + 1.07422e-4 + 1.40625e-5) = 0.035442
    The combination before #5058 gave 0.026088 and 0.026967.
    """
    s = dent_strain_b31_8(24.0, 0.500, 1.0, 20.0, 16.0)
    assert s.eps_circ_bending == pytest.approx(0.0286458, abs=1e-7)
    assert s.eps_long_bending == pytest.approx(0.005)
    assert s.eps_long_membrane == pytest.approx(0.00125)
    assert s.eps_inside == pytest.approx(0.037214, abs=2e-6)
    assert s.eps_outside == pytest.approx(0.035442, abs=2e-6)
    assert s.eps_max == s.eps_inside
    assert (s.r0_in, s.r1_in, s.r2_in) == (12.0, -32.0, -50.0)


@pytest.mark.parametrize("x, y, expected", [
    (0.02, -0.01, 0.02),   # uniaxial tension, no volume change: equal to the axial strain
    (0.02, 0.02, 0.04),    # equibiaxial: equal to the through-wall strain
    (0.02, 0.0, 0.04 / math.sqrt(3.0)),  # plane strain
])
def test_effective_strain_exact_cases(x, y, expected):
    """Exact von Mises equivalent strains, independent of the B31.8 text."""
    assert _effective_strain(x, y) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("name", [
    "od_in", "wt_in", "dent_depth_in", "dent_length_axial_in", "dent_length_circ_in"])
@pytest.mark.parametrize("value", [math.nan, math.inf, 0.0, -1.0, None])
def test_strain_names_the_bad_input(name, value):
    good = dict(od_in=24.0, wt_in=0.5, dent_depth_in=1.0,
                dent_length_axial_in=20.0, dent_length_circ_in=16.0)
    with pytest.raises(ValueError, match=name):
        dent_strain_b31_8(**{**good, name: value})


def test_strain_refuses_depth_beyond_the_pipe():
    with pytest.raises(ValueError, match="dent_depth_in"):
        dent_strain_b31_8(24.0, 0.5, 24.0, 40.0, 40.0)


def test_strain_increases_with_depth():
    strains = [dent_strain_b31_8(OD, WT, d, 12.0, 12.0).eps_max
               for d in (0.3, 0.8, 1.5, 2.4, 3.0)]
    assert all(b > a for a, b in zip(strains, strains[1:]))


def test_strain_governs_when_depth_screen_passes():
    # Sharp, short dent: depth 1.5 in (6.25 % OD, passes depth) but strains
    # over 6 % because the dent is only 5 in long in each direction.
    r = assess_dent(OD, WT, 1.5, 5.0, 5.0)
    assert r.strain is not None and r.strain.eps_max > PLAIN_DENT_STRAIN_LIMIT
    assert r.verdict == "NEEDS_ASSESSMENT"
    assert "strain" in r.governing_criterion


def test_deep_but_strain_qualified_dent_is_monitor():
    # Long smooth dent on a large pipe: 7.5 % OD (over the depth screen) but
    # estimated strain well under 6 % -> strain-qualified MONITOR.
    r = assess_dent(42.0, 0.5, 0.075 * 42.0, 60.0, 60.0, **PLAIN)
    assert r.strain is not None and r.strain.eps_max < PLAIN_DENT_STRAIN_LIMIT
    assert r.verdict == "MONITOR"
    assert "strain-qualified" in r.governing_criterion


# --- Monotonicity: deeper is never better ------------------------------------
def test_verdict_monotonic_in_depth_with_strain():
    depths = [0.2, 0.5, 1.0, 1.5, 1.9, 2.4, 3.0, 3.6]
    ranks = [VERDICT_ORDER[assess_dent(OD, WT, d, 12.0, 12.0, **PLAIN).verdict]
             for d in depths]
    assert ranks == sorted(ranks)
    assert ranks[0] == VERDICT_ORDER["ACCEPT"]
    assert ranks[-1] >= VERDICT_ORDER["NEEDS_ASSESSMENT"]


def test_verdict_monotonic_in_depth_depth_only():
    depths = [0.01 * OD, 0.05 * OD, 0.08 * OD, 0.15 * OD]
    ranks = [VERDICT_ORDER[assess_dent(OD, WT, d).verdict] for d in depths]
    assert ranks == sorted(ranks)


# --- Dent-gouge routing -------------------------------------------------------
def test_dent_gouge_always_needs_assessment():
    for depth in (0.005 * OD, 0.05 * OD, 0.12 * OD):
        r = assess_dent(OD, WT, depth, with_gouge_or_metal_loss=True)
        assert r.verdict == "NEEDS_ASSESSMENT"
        assert "fracture-controlled" in r.governing_criterion


def test_dent_gouge_preserves_worse_weld_rejection():
    # Issue #3279, A30: the worst independent criterion governs.
    r = assess_dent(OD, WT, 0.10 * OD, 12.0, 12.0, on_weld=True,
                    restrained=False, with_gouge_or_metal_loss=True)
    assert r.verdict == "REJECT"
    assert any("dent-gouge" in n for n in r.validity_notes)


# --- Weld and restraint modifiers --------------------------------------------
def test_on_weld_is_stricter_than_body():
    depth = 0.05 * OD  # ACCEPT on the body, over the 2 % OD weld screen
    body = assess_dent(OD, WT, depth, *L20, **PLAIN)
    weld = assess_dent(OD, WT, depth, *L20, **{**PLAIN, "on_weld": True})
    assert body.verdict == "ACCEPT"
    assert weld.verdict == "REJECT"
    assert VERDICT_ORDER[weld.verdict] > VERDICT_ORDER[body.verdict]


def test_shallow_dent_on_weld_is_monitor_not_accept():
    r = assess_dent(OD, WT, 0.015 * OD, *L20, **{**PLAIN, "on_weld": True})
    assert r.verdict == "MONITOR"
    assert "weld" in r.governing_criterion


def test_weld_threshold_parameterized():
    r = assess_dent(OD, WT, 0.015 * OD, on_weld=True,
                    weld_dent_depth_limit=0.01)
    assert r.verdict == "REJECT"


def test_restrained_caps_accept_at_monitor():
    depth = 0.04 * OD
    assert assess_dent(OD, WT, depth, *L20, **PLAIN).verdict == "ACCEPT"
    r = assess_dent(OD, WT, depth, *L20, **{**PLAIN, "restrained": True})
    assert r.verdict == "MONITOR"
    assert any("restrained" in n for n in r.validity_notes)


# --- Result metadata ----------------------------------------------------------
def test_citations_and_code_reference_present():
    r = assess_dent(OD, WT, 0.5, smys_psi=52_000.0)
    assert r.code_reference.startswith("API 579-1/ASME FFS-1")
    assert any("Appendix R" in c for c in r.citations)
    assert any("EPRG" in c for c in r.citations)
    assert r.thresholds["smys_psi"] == 52_000.0
    assert r.thresholds["plain_dent_depth_limit"] == pytest.approx(0.07)


def test_sharp_dent_gets_profile_reliability_note():
    r = assess_dent(OD, WT, 3.0, 5.0, 12.0)  # d/LL = 0.6 > 0.5
    assert any("half the axial length" in n for n in r.validity_notes)


def test_zero_depth_accepts_with_no_strain():
    r = assess_dent(OD, WT, 0.0, **PLAIN)
    assert r.verdict == "ACCEPT"
    assert r.strain is None
    assert r.depth_ratio == 0.0


# --- Validation ---------------------------------------------------------------
def test_validity_errors():
    with pytest.raises(ValueError):
        assess_dent(-24.0, WT, 0.5)                      # bad OD
    with pytest.raises(ValueError):
        assess_dent(OD, 0.0, 0.5)                        # bad WT
    with pytest.raises(ValueError):
        assess_dent(OD, 13.0, 0.5)                       # WT >= OD/2
    with pytest.raises(ValueError):
        assess_dent(OD, WT, -0.1)                        # negative depth
    with pytest.raises(ValueError):
        assess_dent(OD, WT, 25.0)                        # depth >= OD
    with pytest.raises(ValueError):
        assess_dent(OD, WT, 0.5, -1.0, 6.0)              # bad axial length
    with pytest.raises(ValueError):
        assess_dent(OD, WT, 0.5, 6.0, 0.0)               # bad circ length
    with pytest.raises(ValueError):
        assess_dent(OD, WT, 0.5, weld_dent_depth_limit=0.5)  # weld > plain


def test_strain_function_validates():
    with pytest.raises(ValueError):
        dent_strain_b31_8(OD, WT, 0.0, 12.0, 12.0)       # zero depth
    with pytest.raises(ValueError):
        dent_strain_b31_8(OD, WT, 0.5, 12.0, None)       # missing length


def test_boolean_geometry_and_limits_cannot_clear_dent():
    with pytest.raises(ValueError, match="dent_depth_in"):
        assess_dent(OD, WT, False, 12, 10, **PLAIN)
    with pytest.raises(ValueError, match="strain_limit"):
        assess_dent(OD, WT, 1.2, 12, 10, strain_limit=True, **PLAIN)
    with pytest.raises(ValueError, match="dent_length_circ_in"):
        dent_strain_b31_8(OD, WT, 1.2, 12, np.bool_(True))


@pytest.mark.parametrize("depth, length", [(1.5, np.int8(12)), (Decimal("1.5"), 12)])
def test_profile_arithmetic_uses_real_lengths(depth, length):
    # Both radii = -144/(8 x 1.5) = -12 in. Inside x = 1/24,
    # y = 1/48 + (1/8)^2/2. Equivalent strain = 2 sqrt((x² + xy + y²)/3).
    s = dent_strain_b31_8(OD, WT, depth, 12, length)
    assert s.r1_in == pytest.approx(-12)
    assert s.eps_max == pytest.approx(0.070713235606)
    assert assess_dent(OD, WT, depth, 12, length, **PLAIN).verdict == "NEEDS_ASSESSMENT"
