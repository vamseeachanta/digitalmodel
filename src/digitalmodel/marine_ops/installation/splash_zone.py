"""Splash zone assessment per DNV-RP-H103 Section 4.

Implements hydrodynamic forces during the splash zone phase of subsea
structure installation, including:
- Slamming forces at water entry (§4.3)
- Varying buoyancy forces (§4.4)
- Dynamic hook loads in the splash zone

Reference: DNV-RP-H103 (2011) Modelling and Analysis of Marine Operations.
"""
from __future__ import annotations

import numpy as np

from digitalmodel.marine_ops._checks import finite, non_negative, positive
from .models import Structure, InstallationCase, SplashZoneResult


def slamming_force(
    structure: Structure,
    lowering_velocity_m_s: float,
    wave_particle_velocity_m_s: float = 0.0,
    rho_w: float = 1025.0,
) -> float:
    """Slamming force at water entry per DNV-RP-H103 §4.3.4.

    F_slam = 0.5 * rho * C_s * A_p * v^2

    where v is the relative velocity between structure and water surface.

    Parameters
    ----------
    structure : Structure
        Structure with slamming coefficient C_s and projected area.
    lowering_velocity_m_s : float
        Crane tip lowering velocity [m/s].
    wave_particle_velocity_m_s : float
        Wave surface vertical particle velocity [m/s] (upward positive).
    rho_w : float
        Seawater density [kg/m3].

    Returns
    -------
    float
        Slamming force [N].
    """
    finite(
        lowering_velocity_m_s=lowering_velocity_m_s,
        wave_particle_velocity_m_s=wave_particle_velocity_m_s,
    )
    positive(rho_w=rho_w, C_s=structure.C_s, A_projected_m2=structure.A_projected_m2)
    v_rel = abs(lowering_velocity_m_s + wave_particle_velocity_m_s)
    return 0.5 * rho_w * structure.C_s * structure.A_projected_m2 * v_rel**2


def varying_buoyancy_force(
    structure: Structure,
    wave_amplitude_m: float,
    rho_w: float = 1025.0,
) -> float:
    """Peak varying buoyancy force in splash zone per DNV-RP-H103 §4.4.

    When the structure is partially submerged, wave surface variations cause
    buoyancy oscillation. The peak varying buoyancy equals:

        F_var = rho * g * A_wp * zeta_a

    where A_wp is the waterplane area and zeta_a is wave amplitude.

    Parameters
    ----------
    structure : Structure
        Structure with length and width for waterplane area.
    wave_amplitude_m : float
        Wave single amplitude [m] (= Hs/2 for significant).
    rho_w : float
        Seawater density [kg/m3].

    Returns
    -------
    float
        Peak varying buoyancy force [N].

    Raises
    ------
    ValueError
        If ``wave_amplitude_m`` is not finite or is negative, or ``rho_w``
        is not finite and > 0 (#6011). A negative force would raise the
        minimum hook load in :func:`splash_zone_assessment`.
    """
    non_negative(wave_amplitude_m=wave_amplitude_m)
    positive(rho_w=rho_w)
    A_wp = structure.length_m * structure.width_m
    return rho_w * 9.80665 * A_wp * wave_amplitude_m


# DNV-RP-H103 (2011 and 2014 editions) 4.3.4.3: characteristic wave amplitude
# for a lowering through the splash zone within 30 min (#6307).
_WAVE_AMPLITUDE_PER_HS = 0.9
# Tp / Tz for the Pierson-Moskowitz spectrum, DNV-RP-C205 (October 2010) 3.5.5.4.
_TP_PER_TZ_PM = 1.4049


def splash_zone_assessment(
    case: InstallationCase,
    crane_tip_velocity_m_s: float,
    lowering_velocity_m_s: float = 0.25,
    crane_tip_amplitude_m: float = 0.0,
) -> SplashZoneResult:
    """Complete splash zone force assessment per DNV-RP-H103 §4.

    Computes all splash zone forces and determines min/max hook loads with
    the simplified-method wave kinematics of DNV-RP-H103 4.3 (#6307):

    - characteristic wave amplitude zeta_a = 0.9 Hs (4.3.4.3), valid for a
      lowering through the splash zone within 30 min; the 1.10 factor for
      longer operations is not applied;
    - surface vertical water particle velocity vw = zeta_a 2 pi / Tz
      (4.3.4.4 at d = 0), with Tz = Tp / 1.4049 (PM spectrum, DNV-RP-C205
      3.5.5.4);
    - slamming impact velocity vs = vc + sqrt(vct^2 + vw^2) (4.3.5.2);
    - change in displaced volume dV = Aw sqrt(zeta_a^2 + eta_ct^2)
      (4.3.6.2).

    Parameters
    ----------
    case : InstallationCase
        Installation case with structure, vessel, environment.
    crane_tip_velocity_m_s : float
        Significant crane tip vertical velocity [m/s] from spectral analysis.
    lowering_velocity_m_s : float
        Steady lowering velocity through crane [m/s].
    crane_tip_amplitude_m : float
        Characteristic single-amplitude vertical crane-tip motion eta_ct [m]
        for the change in displaced volume (4.3.6.2). The default 0.0
        leaves crane-tip motion out of the varying buoyancy.

    Returns
    -------
    SplashZoneResult
        Complete splash zone assessment results.

    Raises
    ------
    ValueError
        If ``case.wave_tp_s`` is not finite and > 0 (#6308), or
        ``case.wave_hs_m`` or ``crane_tip_amplitude_m`` is not finite and
        >= 0.
    """
    positive(wave_tp_s=case.wave_tp_s)
    non_negative(
        wave_hs_m=case.wave_hs_m, crane_tip_amplitude_m=crane_tip_amplitude_m
    )
    s = case.structure
    rho = case.rho_w_kg_m3

    # Characteristic wave amplitude, DNV-RP-H103 4.3.4.3
    zeta_a = _WAVE_AMPLITUDE_PER_HS * case.wave_hs_m

    # Vertical water particle velocity at the surface, 4.3.4.4 with d = 0
    tz_s = case.wave_tp_s / _TP_PER_TZ_PM
    v_wave = zeta_a * 2.0 * np.pi / tz_s

    # Slamming impact velocity, 4.3.5.2
    v_total = lowering_velocity_m_s + float(
        np.hypot(crane_tip_velocity_m_s, v_wave)
    )

    # Slamming force
    F_slam = slamming_force(s, v_total, rho_w=rho)

    # Varying buoyancy, 4.3.6.2: dV = Aw sqrt(zeta_a^2 + eta_ct^2)
    dv_amplitude = float(np.hypot(zeta_a, crane_tip_amplitude_m))
    F_var = varying_buoyancy_force(s, dv_amplitude, rho_w=rho)

    # Static weight in air
    W_air = s.weight_air_N

    # Submerged weight (half-submerged approximation for splash zone)
    W_sub_half = W_air - 0.5 * rho * 9.80665 * s.length_m * s.width_m * s.height_m

    # Dynamic hook loads in splash zone
    # Max: static weight + slamming + varying buoyancy (structure pulled down)
    F_max = W_sub_half + F_slam + F_var

    # Min: static weight - varying buoyancy (snap risk — DNV-RP-H103 §4.7)
    F_min = W_sub_half - F_var

    # Dynamic amplification factor
    daf = F_max / W_air if W_air > 0 else float("inf")

    return SplashZoneResult(
        slamming_force_N=F_slam,
        varying_buoyancy_N=F_var,
        total_hydrodynamic_force_N=F_slam + F_var,
        min_crane_load_N=F_min,
        max_crane_load_N=F_max,
        daf=daf,
        details={
            "lowering_velocity_m_s": lowering_velocity_m_s,
            "crane_tip_velocity_m_s": crane_tip_velocity_m_s,
            "wave_particle_velocity_m_s": v_wave,
            "total_relative_velocity_m_s": v_total,
            "wave_amplitude_m": zeta_a,
            "wave_amplitude_basis": "0.9 Hs, DNV-RP-H103 4.3.4.3 (operation within 30 min)",
            "wave_tz_s": tz_s,
            "crane_tip_amplitude_m": crane_tip_amplitude_m,
            "displaced_volume_amplitude_m": dv_amplitude,
            "weight_air_N": W_air,
            "weight_submerged_half_N": W_sub_half,
            "snap_risk": F_min < 0,
        },
    )
