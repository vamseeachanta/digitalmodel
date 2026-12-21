"""Unit environmental comparison composed from the current, wave and wind engines."""
from __future__ import annotations

import math

from digitalmodel.current_loads.loads import member_load
from digitalmodel.current_loads.profiles import PowerLawProfile, TabulatedProfile, slab_profile, linear_shear_profile
from digitalmodel.current_loads.sources import load_register
from digitalmodel.wave_loads.loads import morison_member_load
from digitalmodel.wave_loads.theory import AiryWave, apparent_period, select_theory
from digitalmodel.wind.loads import wind_force


def profiles(depth=100.0, speed=1.0):
    """Common surface speed; synthetic river and loop shapes are not design rules."""
    reg = load_register()
    return {
        "slab": (slab_profile(speed, depth), "uniform reference; analyst definition"),
        "river": (PowerLawProfile(speed, depth, 1/6),
                  "not established; synthetic open-channel power exponent 1/6"),
        "tidal": (PowerLawProfile(speed, depth, float(reg['dnv.profile.tidal_exponent'].require())),
                  reg['dnv.profile.tidal_exponent'].cite()),
        "wind-generated": (linear_shear_profile(speed, depth, shear_depth=float(
            reg['dnv.profile.wind_current_reference_depth'].require())),
            reg['dnv.profile.wind_current_reference_depth'].cite()),
        "loop": (TabulatedProfile(tuple(depth*x for x in (0, .1, .3, .6, 1)),
                                  tuple(speed*x for x in (1, .9, .6, .2, 0)), depth),
                 "not established; synthetic surface-intensified table, not a regional design profile"),
    }


def profile_rows(depth=100.0, speed=1.0):
    rows = []
    for name, (profile, source) in profiles(depth, speed).items():
        load = member_load(profile, 1, 1)
        slab = member_load(slab_profile(speed, depth), 1, 1)
        rows.append(dict(profile=name, depth_m=depth, surface_speed_m_s=speed,
                         diameter_m=1, cd=1, rho_kg_m3=1025,
                         force_N=load.force, moment_Nm=load.moment_seabed,
                         force_over_slab=load.force/slab.force if slab.force else 0,
                         moment_over_slab=load.moment_seabed/slab.moment_seabed if slab.force else 0,
                         source=source))
    return rows


def comparison(depth=100.0, height=2.0, period=16.0, current_speed=1.0,
               wind_speed=30.0, wind_height=10.0, cd=1.0, cm=1.0,
               n_z=64, n_phase=720):
    """Seven aligned combinations; Airy to SWL, Doppler enabled, steady wind.

    Positive and negative wave phases are searched for absolute shear and
    moment independently. Unit diameter and wind area; water/air density
    1025/1.225 kg/m3. Wind is a supplied steady 60 s mean, without conversion.
    """
    for key, value in dict(depth=depth, height=height, period=period,
                           wind_height=wind_height, cd=cd, cm=cm).items():
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{key} must be positive and finite")
    for value in (current_speed, wind_speed):
        if not math.isfinite(value) or value < 0:
            raise ValueError("speeds must be nonnegative and finite")
    for value in (n_z, n_phase):
        if isinstance(value, bool) or not isinstance(value, int) or value < 8:
            raise ValueError("quadrature and phase counts must be integers >= 8")
    if wind_height <= height/2:
        raise ValueError("wind area centre must be above the wave crest")
    cur = slab_profile(current_speed, depth)
    tap, _, _ = apparent_period(period, depth, current_speed)
    for t in (period, tap):
        if select_theory(height, t, depth).region != "linear":
            raise ValueError("this comparison requires the existing chart's linear wave region")
    wind = wind_force(1.225, wind_speed, 1, 1).force
    current = member_load(cur, 1, cd)
    wave_only = morison_member_load(AiryWave(height, period, depth, stretching="none"),
                                   1, cd, cm, n_z=n_z, n_phase=n_phase)
    alone = {"wind": (wind, wind*(depth+wind_height)),
             "current": (current.force, current.moment_seabed),
             "wave": (wave_only.base_shear, wave_only.overturning_moment)}
    rows = []
    for parts in (("wind",), ("wave",), ("current",), ("wind", "wave"),
                  ("wind", "current"), ("wave", "current"), ("wind", "wave", "current")):
        simple_f, simple_m = (sum(alone[p][i] for p in parts) for i in (0, 1))
        f, m, fp, mp = simple_f, simple_m, 0.0, 0.0
        if "wave" in parts:
            has_current = "current" in parts
            t = tap if has_current else period
            load = morison_member_load(
                AiryWave(height, t, depth, stretching="none"), 1, cd, cm,
                current=cur if has_current else None, accel_scale=t/period,
                n_z=n_z, n_phase=n_phase,
                steady_force=alone['wind'][0] if 'wind' in parts else 0,
                steady_moment=alone['wind'][1] if 'wind' in parts else 0)
            f, m = load.base_shear, load.overturning_moment
            fp, mp = load.base_shear_phase, load.overturning_moment_phase
        rows.append(dict(case=" + ".join(parts), simple_force_N=simple_f, peak_force_N=f,
                         force_bias_percent=100*(simple_f/f-1) if f else 0,
                         simple_moment_Nm=simple_m, peak_moment_Nm=m,
                         moment_bias_percent=100*(simple_m/m-1) if m else 0,
                         force_phase_rad=fp, moment_phase_rad=mp))
    return rows
