#!/usr/bin/env python3
"""
Diffraction Report Computations

ABOUTME: Pure computation functions for derived report data (stability, natural
periods, coupling, peak responses, executive warnings).
Extracted from report_generator.py as part of WRK-591 God Object split.

Imports from report_data_models only (no circular deps).
"""

from __future__ import annotations

import math
from typing import Any, Dict, List, Optional

import numpy as np

from digitalmodel.hydrodynamics.diffraction.diffraction_units import (
    period_s_to_rad_per_s,
    rad_per_s_to_period_s,
    radians_to_degrees,
)
from digitalmodel.hydrodynamics.diffraction.report_data_models import (
    DOF_NAMES,
    DOF_UNITS,
    DiffractionReportData,
    HydrostaticData,
)


def _find_closest_idx(values: List[float], target: float) -> int:
    """Find index of closest value in a list."""
    return min(range(len(values)), key=lambda i: abs(values[i] - target))


def compute_stability(
    hydrostatics: HydrostaticData,
    rho: float = 1025.0,
    g: float = 9.81,
) -> Dict[str, Optional[float]]:
    """Compute stability parameters from hydrostatic data.

    GM_i = (Cii - C3i² / C33) / (rho * g * V) for roll and pitch.
    Eliminate heave at constant displacement (OrcaWave, Hydrostatics).
    BM_T = I_xx / V
    BM_L = I_yy / V
    KB   = z_B (from CoB z-coordinate)

    A non-finite or non-positive volume gives all-None results; a non-finite
    restoring term gives a None GM (D2-08). Non-finite or non-positive
    ``rho``/``g`` raise ValueError.
    """
    for label, value in (("rho", rho), ("g", g)):
        if not (math.isfinite(value) and value > 0):
            raise ValueError(f"compute_stability: {label} must be finite and "
                             f"positive, got {value!r}")
    C = hydrostatics.restoring_matrix
    V = hydrostatics.volume

    result: Dict[str, Optional[float]] = {
        "gm_transverse": None,
        "gm_longitudinal": None,
        "bm_transverse": None,
        "bm_longitudinal": None,
        "kb": None,
    }

    if V is None or not math.isfinite(V) or V <= 0:
        return result

    rho_g_v = rho * g * V
    c33 = float(C[2][2])
    for axis, key in ((3, "gm_transverse"), (4, "gm_longitudinal")):
        stiffness = float(C[axis][axis])
        coupling = float(C[2][axis])
        if coupling:
            if not math.isfinite(c33) or c33 <= 0:
                continue
            stiffness -= coupling * coupling / c33
        if math.isfinite(stiffness):
            result[key] = stiffness / rho_g_v
    if hydrostatics.Lxx is not None:
        result["bm_transverse"] = hydrostatics.Lxx / V
    if hydrostatics.Lyy is not None:
        result["bm_longitudinal"] = hydrostatics.Lyy / V
    result["kb"] = hydrostatics.centre_of_buoyancy[2]  # z-coordinate

    return result


def compute_radii_of_gyration(
    hydrostatics: HydrostaticData,
) -> Dict[str, Optional[float]]:
    """Compute radii of gyration from inertia matrix and mass.

    r_xx = sqrt(I_44 / M)
    r_yy = sqrt(I_55 / M)
    r_zz = sqrt(I_66 / M)

    A radius is None (not evaluated) when M or its diagonal inertia is not
    finite and positive (D2-16).
    """
    M = hydrostatics.mass
    I = hydrostatics.inertia_matrix
    result: Dict[str, Optional[float]] = {}

    if I is not None:
        for label, idx in [("r_xx", 3), ("r_yy", 4), ("r_zz", 5)]:
            val = I[idx][idx]
            valid = all(math.isfinite(v) and v > 0 for v in (val, M))
            result[label] = math.sqrt(val / M) if valid else None

    return result


def compute_natural_periods(
    hydrostatics: HydrostaticData,
    added_mass_diagonal: Dict[str, List[float]],
    frequencies_rad_s: List[float],
) -> Dict[str, Optional[float]]:
    """Compute natural periods for restoring DOFs (heave, roll, pitch).

    T_n = 2*pi * sqrt((M_ii + A_ii(omega_n)) / C_ii)

    Solves omega^2 = C_ii / (M_ii + A_ii(omega)) by bracketed root-finding
    on the linearly interpolated A_ii(omega). When no root is bracketed
    inside the solved frequency range, or inputs are non-finite, the period
    is None (D2-07): a resonance outside the grid is not clamped to the grid
    endpoint. Each period has the "solver" basis of
    `naval_architecture.seakeeping.resonance_margin` (#9109). A_ii is
    interpolated in frequency; `capytaine.screening.natural_period` (the
    "added_inertia" basis) interpolates in period, so the two agree for a
    constant added mass and can differ slightly between grid points.
    """
    C = hydrostatics.restoring_matrix
    I = hydrostatics.inertia_matrix
    freq = np.asarray(frequencies_rad_s, dtype=float)

    result: Dict[str, Optional[float]] = {
        "surge": None, "sway": None,
        "heave": None, "roll": None, "pitch": None,
        "yaw": None,
    }

    if I is None:
        return result

    # Only compute for DOFs with restoring stiffness
    for dof_name, dof_idx, key in [
        ("heave", 2, "heave"),
        ("roll", 3, "roll"),
        ("pitch", 4, "pitch"),
    ]:
        c_ii = float(C[dof_idx][dof_idx])
        m_ii = float(I[dof_idx][dof_idx])

        if not (math.isfinite(c_ii) and math.isfinite(m_ii)):
            continue
        if c_ii <= 0 or m_ii <= 0:
            continue

        a_ii = np.asarray(added_mass_diagonal.get(dof_name, []), dtype=float)
        if len(a_ii) != len(freq) or len(freq) == 0:
            continue

        omega_n = _bracketed_natural_frequency(freq, a_ii, c_ii, m_ii)
        if omega_n is not None:
            result[key] = float(rad_per_s_to_period_s(omega_n))

    return result


def _bracketed_natural_frequency(
    freq: np.ndarray, a_ii: np.ndarray, c_ii: float, m_ii: float,
) -> Optional[float]:
    """Return the lowest omega in the grid range with omega^2 (M+A) = C.

    The residual r(omega) = omega^2 - C / (M + A(omega)) is evaluated with
    A(omega) linearly interpolated; a root is accepted only where r changes
    sign (or is zero) within the grid. Returns None otherwise.
    """
    if not (np.all(np.isfinite(freq)) and np.all(np.isfinite(a_ii))):
        return None
    order = np.argsort(freq)
    w, a = freq[order], a_ii[order]
    # A zero-frequency sample is valid: r(0) = -C / (M + A(0)). Only a
    # negative frequency is refused.
    if w[0] < 0 or np.any(m_ii + a <= 0):
        return None

    def residual(omega: float) -> float:
        return omega ** 2 - c_ii / (m_ii + float(np.interp(omega, w, a)))

    r = np.array([residual(float(x)) for x in w])
    for k in range(len(w)):
        if r[k] == 0.0:
            return float(w[k])
        if k + 1 < len(w) and r[k] * r[k + 1] < 0.0:
            lo, hi = float(w[k]), float(w[k + 1])
            r_lo = r[k]
            for _ in range(100):
                mid = 0.5 * (lo + hi)
                r_mid = residual(mid)
                if r_mid == 0.0 or hi - lo < 1e-12 * hi:
                    return mid
                if r_lo * r_mid < 0.0:
                    hi = mid
                else:
                    lo, r_lo = mid, r_mid
            return 0.5 * (lo + hi)
    return None


def compute_peak_responses(
    raw_raos: np.ndarray,
    periods_s: List[float],
    headings_deg: List[float],
) -> Dict[str, Dict[str, float]]:
    """Scan displacement RAO arrays to find peak amplitude per DOF.

    Args:
        raw_raos: Complex displacement RAOs, shape (nfreq, nheading, 6).
                  Rotational DOFs assumed in radians/m (converted to deg/m).
        periods_s: Period array in seconds, length nfreq.
        headings_deg: Heading array in degrees, length nheading.

    Returns:
        Dict of DOF -> {amplitude, period_s, heading_deg, unit}.
    """
    result: Dict[str, Dict[str, float]] = {}

    for i, dof in enumerate(DOF_NAMES):
        amp = np.abs(raw_raos[:, :, i])
        # Convert rotational RAOs from rad/m to deg/m
        if i >= 3:
            amp = radians_to_degrees(amp)
        if amp.size == 0 or np.max(amp) < 1e-12:
            continue

        peak_idx = np.unravel_index(np.argmax(amp), amp.shape)
        peak_amp = float(amp[peak_idx])
        peak_period = float(periods_s[peak_idx[0]])
        peak_heading = float(headings_deg[peak_idx[1]])

        result[dof] = {
            "amplitude": round(peak_amp, 4),
            "period_s": round(peak_period, 2),
            "heading_deg": round(peak_heading, 1),
            "unit": DOF_UNITS[i],
        }

    return result


def compute_coupling_significance(
    added_mass_diagonal: Dict[str, List[float]],
    damping_diagonal: Dict[str, List[float]],
    added_mass_full: Optional[np.ndarray] = None,
    damping_full: Optional[np.ndarray] = None,
) -> Dict[str, float]:
    """Scan off-diagonal A_ij, B_ij for significance.

    Threshold: |A_ij(omega)| / max(|A_ii(omega)|, |A_jj(omega)|) > 5%.

    Returns dict like {"A_15": 0.12, "A_24": 0.08} with max ratios.
    """
    result: Dict[str, float] = {}

    if added_mass_full is None:
        return result

    # added_mass_full shape: (nfreq, 6, 6)
    for i in range(6):
        for j in range(6):
            if i == j:
                continue
            off_diag = np.abs(added_mass_full[:, i, j])
            diag_i = np.abs(added_mass_full[:, i, i])
            diag_j = np.abs(added_mass_full[:, j, j])
            denominator = np.maximum(diag_i, diag_j)
            denominator = np.where(denominator < 1e-30, 1e-30, denominator)
            ratio = off_diag / denominator
            max_ratio = float(np.max(ratio))
            if max_ratio > 0.05:
                key = f"A_{i+1}{j+1}"
                result[key] = round(max_ratio, 4)

    if damping_full is not None:
        for i in range(6):
            for j in range(6):
                if i == j:
                    continue
                off_diag = np.abs(damping_full[:, i, j])
                diag_i = np.abs(damping_full[:, i, i])
                diag_j = np.abs(damping_full[:, j, j])
                denominator = np.maximum(diag_i, diag_j)
                denominator = np.where(
                    denominator < 1e-30, 1e-30, denominator
                )
                ratio = off_diag / denominator
                max_ratio = float(np.max(ratio))
                if max_ratio > 0.05:
                    key = f"B_{i+1}{j+1}"
                    result[key] = round(max_ratio, 4)

    return result


def generate_executive_warnings(
    report_data: DiffractionReportData,
) -> List[str]:
    """Generate auto-alerts for the executive summary.

    Checks: low GM, mesh quality issues, low roll damping, solver disagreement.
    """
    warnings: List[str] = []

    # GM check. A missing or non-finite GM_T is reported as not evaluated
    # rather than silently skipping the stability warnings (D2-08).
    gm_t = report_data.gm_transverse
    if gm_t is None or not math.isfinite(gm_t):
        warnings.append(
            f"NOT_EVALUATED: GM_T is not established (value {gm_t!r}); "
            "the static roll stability check was not performed."
        )
    else:
        if report_data.gm_transverse <= 0:
            warnings.append(
                f"CRITICAL: Negative GM_T ({report_data.gm_transverse:.3f}m) "
                "-- vessel is statically unstable in roll."
            )
        elif report_data.gm_transverse < 1.0:
            warnings.append(
                f"WARNING: Low GM_T ({report_data.gm_transverse:.3f}m) "
                "-- below the 1.0 m screening floor (Noble Denton 0030/ND Rev 6.1 "
                "10.2.4 normally requires about 1.0 m for marine transportations; "
                "DNV-OS-C301 (April 2011) states no GM minimum)."
            )

    # Mesh quality
    if report_data.mesh_quality:
        if report_data.mesh_quality.area_ratio > 10:
            warnings.append(
                f"NOTE: Global mesh area ratio is "
                f"{report_data.mesh_quality.area_ratio:.1f}. "
                "Gradual size variation is acceptable; "
                "only abrupt transitions between adjacent panels "
                "affect BEM solver accuracy."
            )
        if report_data.mesh_quality.panel_count < 100:
            warnings.append(
                f"WARNING: Low panel count "
                f"({report_data.mesh_quality.panel_count}) -- "
                "mesh may be too coarse for accurate results."
            )

    # Roll damping
    if (
        report_data.roll_damping
        and report_data.roll_damping.zeta_at_peak is not None
    ):
        zeta = report_data.roll_damping.zeta_at_peak
        if not math.isfinite(zeta):
            warnings.append(
                f"NOT_EVALUATED: radiation roll damping at resonance is not "
                f"established (zeta = {zeta!r}); the low-damping check was "
                "not performed."
            )
        elif zeta < 2.0:
            warnings.append(
                f"WARNING: Low radiation roll damping "
                f"({zeta:.2f}% critical at resonance) -- "
                "viscous damping contributions are essential. "
                "Add bilge keel, skin friction, and eddy-making "
                "damping per DNV-RP-C205 S7."
            )

    return warnings
