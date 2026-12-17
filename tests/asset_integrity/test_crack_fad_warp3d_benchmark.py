"""Benchmark: public WARP3D verification case for the crack FAD path (#4663).

Case: pressurized pipe with an internal axial semi-elliptical surface crack,
Ri/t = 10, a/t = 0.5, a/c = 0.4, under bore pressure plus crack-face pressure.
The case is benchmark BM-06b of the open-source Rust port of WARP3D
(https://github.com/ExMonsterJoker/WARP3D-RUST, MIT licence), which publishes:

- deepest-point elastic K_J = 6.2199 MPa*sqrt(m), +0.73 % against API 579-1
  Table 9B.12, +1.18 % against Raju and Newman (1982), +0.022 % against
  WARP3D 18.5.0;
- API 579-1 Option 2 FAD verdict SAFE at 5,703 psi (Lr = 1.045) and UNSAFE at
  6,003 psi (Lr = 1.100), with an FAD cutoff Lr_max = 1.18.

Data taken from the port's public repository (not from the post):

- geometry, mesh fixture ``bm06b_pipe_rt10_at05_ac04``: Ri = 100 mm,
  t = 10 mm, a = 5 mm, c = 12.5 mm;
- material, WARP3D golden fixture and test constants: E = 200,000 MPa,
  nu = 0.3, sigma_0 = 400 MPa, Ramberg-Osgood alpha = 1, n = 10;
- load scale, test ``bm06b_pipe_epfm_warp3d_and_api579a_parity``:
  Lr = p / p_ref with p_ref = sigma_0 t / (1.063074 Ri).

Assumptions (not published; stated so the pins can be revisited):

- Normal operating pressure is 600 psi.  The published K_J equals WARP3D's
  elastic K per unit pressure at 599.1 psi and the Raju-Newman value +1.2 %
  at 600.3 psi.
- Ultimate strength is 544 MPa, back-calculated from the stated cutoff
  Lr_max = 1.18 through Lr_max = (sigma_y + sigma_u) / (2 sigma_y).
- K_mat = 110 MPa*sqrt(m).  No toughness is published.  The published
  transition, the published elastic K and the published Lr scale, used with the
  material-specific (R6 Option 2 form) curve from the published Ramberg-Osgood
  data, bound K_mat to 97.2 to 117.1 MPa*sqrt(m); 110 lies inside.

What the module does with the case: ``crack_fad`` has no cylinder K-solution
and no cylinder reference stress, so the wall is assessed as a flat plate with
membrane stress p (Ri/t + 1): the Lame mean hoop stress plus the crack-face
pressure.  The Lame through-wall bending (about 0.5 % of the membrane term) is
omitted.  Results pinned below:

- K at 600 psi is 3.8 % above the published K_J (higher K = more severe).
- The Annex P flat-plate reference stress is 1.43 times the published
  reference stress, so the FAD crossing falls at about 4,077 psi with the
  assumed K_mat, and at 4,495 psi with no fracture contribution at all.  Both
  are below the published SAFE pressure of 5,703 psi.  The module therefore
  reports UNSAFE at 5,703 psi where the published Level 3 result is SAFE.
"""

import math

import pytest

from digitalmodel.asset_integrity.assessment.crack_fad import (
    assess_crack_like_flaw,
    reference_stress_surface_flaw,
)

MPA_PER_PSI = 0.00689475729

# Geometry (mm), from the port's BM-06b mesh fixture.
RI, T, A, C = 100.0, 10.0, 5.0, 12.5
RO = RI + T

# Material, from the port's BM-06b WARP3D golden fixture.
E_MPA = 200_000.0
SIGMA_Y = 400.0
RO_ALPHA, RO_N = 1.0, 10.0
LR_MAX_PUBLISHED = 1.18
SIGMA_U = SIGMA_Y * (2.0 * LR_MAX_PUBLISHED - 1.0)  # assumed: 544 MPa

# Published results.
K_J_PUBLISHED = 6.2199  # MPa*sqrt(m), deepest point, elastic
P_SAFE_PSI, P_UNSAFE_PSI = 5_703.0, 6_003.0
LR_SAFE, LR_UNSAFE = 1.045, 1.100
H_REF = 1.063074  # published reference-stress factor: sigma_ref = H p Ri / t

# Assumed (see module docstring).
P_NOP_PSI = 600.0
K_MAT = 110.0


def _p_ref_psi() -> float:
    """Pressure at Lr = 1 on the published scale."""
    return SIGMA_Y * T / (H_REF * RI) / MPA_PER_PSI


def _raju_newman_1982_k(p_mpa: float) -> float:
    """Deepest-point K (MPa*sqrt(m)), internal axial crack, Raju-Newman (1982).

    Influence coefficients G0..G3 at Ri/t = 10, a/t = 0.5, a/c = 0.4,
    phi = 90 deg (Raju and Newman 1982, Table 1, as used in the port's BM-06b
    test), loading = bore pressure plus crack-face pressure.
    """
    g0, g1, g2, g3 = 1.217, 0.723, 0.549, 0.456
    q = 1.0 + 1.464 * (A / C) ** 1.65
    ar = A / RI
    f_i = (T / RI) * (RO**2 / (RO**2 - RI**2)) * (
        2 * g0 - 2 * ar * g1 + 3 * ar**2 * g2 - 4 * ar**3 * g3
    )
    k_mpa_sqrt_mm = (p_mpa * RI / T) * math.sqrt(math.pi * A / q) * f_i
    return k_mpa_sqrt_mm / math.sqrt(1000.0)


def _option2_curve(lr: float) -> float:
    """Material-specific FAD curve (R6 Option 2 form), Ramberg-Osgood data.

    Kr = [E eps_ref / (Lr sigma_y) + Lr^3 sigma_y / (2 E eps_ref)]^-0.5 with
    eps_ref = Lr sigma_y / E + alpha (sigma_y / E) Lr^n.
    """
    x = 1.0 + RO_ALPHA * lr ** (RO_N - 1.0)
    return (x + lr**2 / (2.0 * x)) ** -0.5


def _assess(p_psi: float, k_mat: float = K_MAT):
    p = p_psi * MPA_PER_PSI
    return assess_crack_like_flaw(
        a_mm=A, c_mm=C, t_mm=T,
        sigma_m_mpa=p * (RI / T + 1.0),
        sigma_y_mpa=SIGMA_Y, sigma_u_mpa=SIGMA_U,
        k_mat=k_mat, e_mpa=E_MPA,
    )


def _crossing_psi(k_mat: float) -> float:
    """Lowest pressure (psi) at which the module's assessment turns UNSAFE."""
    lo, hi = 100.0, 10_000.0
    assert _assess(lo, k_mat).acceptable
    assert not _assess(hi, k_mat).acceptable
    while hi - lo > 0.01:
        mid = 0.5 * (lo + hi)
        if _assess(mid, k_mat).acceptable:
            lo = mid
        else:
            hi = mid
    return lo


# ---------------------------------------------------------------------------
# Published scale and anchors
# ---------------------------------------------------------------------------
def test_published_lr_scale_reproduces_published_pressures():
    """Lr = p / p_ref with the port's p_ref gives every published (Lr, psi) pair."""
    p_ref = _p_ref_psi()
    assert p_ref == pytest.approx(5_457.3, abs=0.1)
    for lr, p_psi in ((1.045, 5_703.0), (1.100, 6_003.0), (1.155, 6_303.0)):
        assert lr * p_ref == pytest.approx(p_psi, abs=1.0)


def test_raju_newman_anchor_matches_published_offset():
    """Published K_J is +1.18 % on Raju-Newman (1982); the anchor gives +1.23 %
    at the assumed 600 psi (the 0.05 % gap is the pressure assumption)."""
    k_rn = _raju_newman_1982_k(P_NOP_PSI * MPA_PER_PSI)
    assert k_rn == pytest.approx(6.1445, abs=5e-4)
    offset = K_J_PUBLISHED / k_rn - 1.0
    assert offset == pytest.approx(0.0118, abs=0.001)


def test_assumed_kmat_lies_inside_bracket_implied_by_published_transition():
    p_ref_mpa = _p_ref_psi() * MPA_PER_PSI
    k_per_mpa = K_J_PUBLISHED / (P_NOP_PSI * MPA_PER_PSI)
    kmat_low = k_per_mpa * LR_SAFE * p_ref_mpa / _option2_curve(LR_SAFE)
    kmat_high = k_per_mpa * LR_UNSAFE * p_ref_mpa / _option2_curve(LR_UNSAFE)
    assert kmat_low == pytest.approx(97.2, abs=0.1)
    assert kmat_high == pytest.approx(117.1, abs=0.1)
    assert kmat_low < K_MAT < kmat_high
    # with that K_mat the published scale reproduces the published verdicts
    for lr, safe in ((LR_SAFE, True), (LR_UNSAFE, False)):
        kr = k_per_mpa * lr * p_ref_mpa / K_MAT
        assert (kr <= _option2_curve(lr)) is safe


# ---------------------------------------------------------------------------
# crack_fad against the published numbers
# ---------------------------------------------------------------------------
def test_module_k_at_operating_pressure_vs_published():
    """Flat-plate Newman-Raju K is 3.8 % above the published K_J."""
    r = _assess(P_NOP_PSI)
    assert r.k_applied == pytest.approx(6.4542, rel=1e-3)
    ratio = r.k_applied / K_J_PUBLISHED
    assert ratio == pytest.approx(1.038, abs=0.002)
    assert 1.0 < ratio < 1.05  # within 5 %, on the higher-K side
    assert not any("surface point governs" in n for n in r.notes)


def test_module_reference_stress_vs_published():
    """Annex P flat-plate sigma_ref is 1.43 x the published reference stress."""
    p = 1.0
    sigma_ref = reference_stress_surface_flaw(A, C, T, p * (RI / T + 1.0))
    ratio = sigma_ref / (H_REF * p * RI / T)
    assert ratio == pytest.approx(1.433, abs=0.002)
    assert _assess(P_NOP_PSI).lr_max == pytest.approx(LR_MAX_PUBLISHED)


def test_module_fad_crossing_vs_published_bracket():
    """The module's FAD crossing lies 28.5 % below the published SAFE pressure."""
    p_cross = _crossing_psi(K_MAT)
    assert p_cross == pytest.approx(4_077.0, abs=10.0)
    assert p_cross < P_SAFE_PSI
    assert p_cross / P_SAFE_PSI == pytest.approx(0.715, abs=0.005)
    r = _assess(p_cross + 1.0)
    assert r.lr < r.lr_max  # fracture, not the cutoff, sets this crossing


def test_module_crossing_below_published_for_any_toughness():
    """With no fracture contribution the cutoff alone fails the case at 4,495 psi,
    so the module cannot reach the published bracket for any K_mat."""
    p_collapse = _crossing_psi(1.0e6)
    assert p_collapse == pytest.approx(4_495.0, abs=10.0)
    assert p_collapse < P_SAFE_PSI
    assert _crossing_psi(K_MAT) < p_collapse


def test_module_verdicts_at_published_pressures():
    """Published: SAFE at 5,703 psi, UNSAFE at 6,003 psi.  Module: UNSAFE at both."""
    assert not _assess(P_SAFE_PSI).acceptable
    assert not _assess(P_UNSAFE_PSI).acceptable
    assert _assess(P_NOP_PSI).acceptable
