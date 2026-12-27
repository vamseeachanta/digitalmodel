"""Splash zone screening per DNV-RP-H103 Section 4.

Estimates hydrodynamic forces during the splash zone phase of subsea
structure installation:
- Slamming forces at water entry (§4.3)
- Varying buoyancy forces (§4.4)
- Additive estimates of the hook loads in the splash zone

Drag and mass (inertia) forces are not included, and the force groups are
added, not combined as the published simplified method combines them.

Reference: DNV-RP-H103 (2011) Modelling and Analysis of Marine Operations.
"""
from __future__ import annotations

import numpy as np

from digitalmodel.common import validate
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
        Structure with uniform waterplane area V / height, using the box
        volume when displacement is omitted.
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
        minimum hook load in :func:`splash_zone_assessment`. Also when the
        structure dimensions or ``displaced_volume_m3`` fail
        :meth:`Structure.checked_volume_m3` (not finite and > 0, or a volume
        above the bounding box).
    TypeError
        If an input is not a real scalar (boolean, None, text, complex,
        datetime, timedelta, masked).
    """
    amplitude = validate.non_negative("wave_amplitude_m", wave_amplitude_m)
    rho = validate.positive("rho_w", rho_w)
    # The same displacement checks as Structure.submerged_weight_N: a volume
    # that is not finite and positive, or exceeds the bounding box, is refused.
    volume = structure.checked_volume_m3()
    # Assume uniform displacement over the height of an open frame.
    A_wp = (float(structure.length_m) * float(structure.width_m)
            if structure.displaced_volume_m3 is None
            else volume / float(structure.height_m))
    return rho * 9.80665 * A_wp * amplitude


# DNV-RP-H103 (2011 and 2014 editions) 4.3.4.3: characteristic wave amplitude
# for a lowering through the splash zone within 30 min (#6307).
_WAVE_AMPLITUDE_PER_HS = 0.9
# Tp / Tz for the Pierson-Moskowitz spectrum, DNV-RP-C205 (October 2010) 3.5.5.4.
_TP_PER_TZ_PM = 1.4049
# Characteristic / significant single amplitude for a short lift: 3.6 sigma /
# 2 sigma (TU Delft splash-zone thesis, eqs. 2.49-2.51). The crane-tip
# functions in crane_tip_motion.py return significant values (2 sigma).
_CHARACTERISTIC_PER_SIGNIFICANT = 1.8


def splash_zone_assessment(
    case: InstallationCase,
    crane_tip_velocity_m_s: float,
    lowering_velocity_m_s: float = 0.25,
    crane_tip_amplitude_m: float = 0.0,
) -> SplashZoneResult:
    """Splash-zone slamming and varying-buoyancy estimate, DNV-RP-H103 §4.

    Computes slamming and varying buoyancy with the simplified-method wave
    kinematics of DNV-RP-H103 4.3 (#6307). The minimum compares the
    entry load (air weight minus upward slam) with the half-immersed
    weight minus varying buoyancy. This is not the
    full simplified method: drag and mass forces are left out and the load
    groups are added, so ``total_hydrodynamic_force_N``,
    ``max_crane_load_N`` and ``min_crane_load_N`` are estimates (#6326).
    The kinematics are:

    - characteristic wave amplitude zeta_a = 0.9 Hs (4.3.4.3), valid for a
      lowering through the splash zone within 30 min; the 1.10 factor for
      longer operations is not applied;
    - surface vertical water particle velocity vw = zeta_a 2 pi / Tz
      (4.3.4.4 at d = 0), with Tz = Tp / 1.4049 (PM spectrum, DNV-RP-C205
      3.5.5.4);
    - characteristic crane-tip velocity vct = 1.8 x the significant input
      (3.6 sigma / 2 sigma, short lift);
    - slamming impact velocity vs = vc + sqrt(vct^2 + vw^2) (4.3.5.2);
    - change in displaced volume dV = Aw sqrt(zeta_a^2 + eta_ct^2)
      (4.3.6.2), bounded by the box geometry: the still-water level is at
      half height, so the structure is fully immersed or fully emerged after
      a relative excursion of height / 2, and dV <= Aw height / 2.

    Parameters
    ----------
    case : InstallationCase
        Installation case with structure, vessel, environment.
    crane_tip_velocity_m_s : float
        Significant single-amplitude (2 sigma) crane tip vertical velocity
        [m/s], as returned by ``crane_tip_significant_velocity``. It is
        multiplied by 1.8 to give the characteristic velocity vct.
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
        If ``case.wave_tp_s`` is not finite and > 0 (#6308),
        ``case.wave_hs_m``, ``crane_tip_velocity_m_s`` or
        ``crane_tip_amplitude_m`` is not finite and >= 0, or
        ``lowering_velocity_m_s`` is not finite.
    """
    positive(wave_tp_s=case.wave_tp_s)
    non_negative(
        wave_hs_m=case.wave_hs_m,
        crane_tip_velocity_m_s=crane_tip_velocity_m_s,
        crane_tip_amplitude_m=crane_tip_amplitude_m,
    )
    finite(lowering_velocity_m_s=lowering_velocity_m_s)
    s = case.structure
    rho = case.rho_w_kg_m3

    # Characteristic wave amplitude, DNV-RP-H103 4.3.4.3
    zeta_a = _WAVE_AMPLITUDE_PER_HS * case.wave_hs_m

    # Vertical water particle velocity at the surface, 4.3.4.4 with d = 0
    tz_s = case.wave_tp_s / _TP_PER_TZ_PM
    v_wave = zeta_a * 2.0 * np.pi / tz_s

    # Characteristic crane-tip velocity from the significant input
    v_ct = _CHARACTERISTIC_PER_SIGNIFICANT * float(crane_tip_velocity_m_s)

    # Slamming impact velocity, 4.3.5.2
    v_total = float(lowering_velocity_m_s) + float(np.hypot(v_ct, v_wave))

    # Slamming force
    F_slam = slamming_force(s, v_total, rho_w=rho)

    # Varying buoyancy, 4.3.6.2: dV = Aw sqrt(zeta_a^2 + eta_ct^2), bounded
    # by the geometry: from half immersion the box is fully immersed or fully
    # emerged after a relative excursion of height / 2.
    dv_amplitude_unbounded = float(np.hypot(zeta_a, crane_tip_amplitude_m))
    dv_amplitude = min(dv_amplitude_unbounded, 0.5 * float(s.height_m))
    F_var = varying_buoyancy_force(s, dv_amplitude, rho_w=rho)

    # Static weight in air
    W_air = s.weight_air_N

    # Submerged weight (half-submerged approximation for splash zone)
    W_sub_half = 0.5 * (W_air + s.submerged_weight_N(rho))

    # Dynamic hook loads in splash zone
    # Retain the additive upper estimate using force magnitudes.
    F_max = W_sub_half + F_slam + F_var

    # Upward impact at first contact precedes the immersed buoyancy case.
    F_min = W_sub_half - F_var
    if v_total > 0:
        F_min = min(F_min, W_air - F_slam)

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
            "crane_tip_velocity_basis": "significant (2 sigma) input x 1.8 = characteristic (3.6 sigma, short lift)",
            "crane_tip_characteristic_velocity_m_s": v_ct,
            "wave_particle_velocity_m_s": v_wave,
            "total_relative_velocity_m_s": v_total,
            "wave_amplitude_m": zeta_a,
            "wave_amplitude_basis": "0.9 Hs, DNV-RP-H103 4.3.4.3 (operation within 30 min)",
            "wave_tz_s": tz_s,
            "crane_tip_amplitude_m": crane_tip_amplitude_m,
            "displaced_volume_amplitude_m": dv_amplitude,
            "displaced_volume_amplitude_unbounded_m": dv_amplitude_unbounded,
            "displaced_volume_bounded_by_height": dv_amplitude < dv_amplitude_unbounded,
            "load_combination": "additive estimate; drag and mass forces not included",
            "weight_air_N": W_air,
            "weight_submerged_half_N": W_sub_half,
            "snap_risk": F_min <= 0,
        },
    )
