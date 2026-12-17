"""Foundation layer: screening monopile sizing for a fixed-bottom turbine.

Steps (after Arany et al. 2017, "Design of monopiles for offshore wind
turbines in 10 steps", Soil Dyn. Earthq. Eng. 92):

1. Loads. Peak steady rotor thrust from the turbine curve, applied at hub
   height, plus the Morison load of the maximum wave (1.86 Hs, capped at
   breaking) on the pile. Both are factored by ``gamma_f`` and added (the
   peaks are taken as coincident, which is the screening simplification).
2. Strength. Thin wall bending check M / (pi D^2 t / 4) <= fy / gamma_m, with
   the API minimum wall t >= 6.35 mm + D / 100.
3. Stiffness. First fore-aft natural frequency of tower plus pile, fixed at an
   effective fixity depth below the mudline, by Rayleigh's method with the
   static deflection shape. It must sit in the soft-stiff band between the
   1P and 3P rotor frequencies with a margin (DNV-ST-0126 practice, 10%).
4. Pick the lightest diameter that passes 2 and 3; report the steel mass.

Not covered: fatigue, soil capacity, buckling, pile driving, secondary steel
and dynamic amplification. This is a screening estimate for cost and layout
studies, not a design.
"""

from __future__ import annotations

from dataclasses import asdict, dataclass

import numpy as np

from .waves import RHO_SEAWATER, design_wave, morison_pile_load

STEEL_E = 210e9  # Pa
STEEL_RHO = 7850.0  # kg/m3
G = 9.80665


@dataclass
class SupportInputs:
    water_depth_m: float
    hs_design_m: float  # 50 year significant wave height
    tp_design_s: float  # associated peak period
    peak_thrust_kn: float
    hub_height_m: float  # above still water level
    rotor_rpm_min: float
    rotor_rpm_max: float
    rna_mass_t: float
    tower_mass_t: float
    tower_base_diameter_m: float
    tower_top_diameter_m: float
    tower_top_elevation_m: float
    interface_elevation_m: float = 15.0
    embedment_over_d: float = 4.5
    fixity_depth_over_d: float = 3.5
    fy_mpa: float = 355.0
    gamma_m: float = 1.1
    gamma_f: float = 1.35
    cd: float = 1.0
    cm: float = 2.0
    freq_margin: float = 0.10
    steel_e_pa: float = STEEL_E


def api_min_wall_mm(diameter_m: float) -> float:
    """API RP 2A minimum wall: 6.35 mm + D / 100 (D in mm)."""
    return 6.35 + diameter_m * 1000.0 / 100.0


def _tower_d_over_t(inp: SupportInputs) -> float:
    """Constant D/t ratio of a linearly tapered tower that has the stated mass.

    Mass = rho pi integral(D^2 / r) dz, so r = rho pi L mean(D^2) / mass.
    """
    L = inp.tower_top_elevation_m - inp.interface_elevation_m
    d0, d1 = inp.tower_base_diameter_m, inp.tower_top_diameter_m
    mean_d2 = (d0**2 + d0 * d1 + d1**2) / 3.0
    return STEEL_RHO * np.pi * L * mean_d2 / (inp.tower_mass_t * 1000.0)


def first_frequency_hz(inp: SupportInputs, pile_d_m: float, pile_t_m: float, n: int = 400) -> float:
    """Rayleigh estimate of the first bending frequency of the support structure.

    Cantilever from the fixity point (``fixity_depth_over_d`` D below the
    mudline) to the tower top, carrying the RNA as a tip mass. The pile runs
    to the interface; the tower tapers linearly above it with a constant D/t
    ratio chosen to match the stated tower mass.
    """
    z0 = -inp.water_depth_m - inp.fixity_depth_over_d * pile_d_m
    z = np.linspace(z0, inp.tower_top_elevation_m, n + 1)
    zm = 0.5 * (z[1:] + z[:-1])
    dz = np.diff(z)
    in_tower = zm > inp.interface_elevation_m
    frac = (zm - inp.interface_elevation_m) / (inp.tower_top_elevation_m - inp.interface_elevation_m)
    d = np.where(in_tower, inp.tower_base_diameter_m + frac * (inp.tower_top_diameter_m - inp.tower_base_diameter_m), pile_d_m)
    t = np.where(in_tower, d / _tower_d_over_t(inp), pile_t_m)
    EI = inp.steel_e_pa * np.pi / 8.0 * d**3 * t  # thin wall
    m = STEEL_RHO * np.pi * d * t * dz  # kg per segment
    # lateral load = weight of each segment plus the tip mass (static shape)
    m_tip = inp.rna_mass_t * 1000.0
    F = m * G
    # bending moment at each segment midpoint from loads above it
    s0 = np.concatenate([np.cumsum(F[::-1])[::-1][1:], [0.0]])  # load above i
    s1 = np.concatenate([np.cumsum((F * zm)[::-1])[::-1][1:], [0.0]])
    M = s1 - zm * s0 + F * dz / 8.0 + m_tip * G * (inp.tower_top_elevation_m - zm)
    kappa = M / EI
    slope = np.concatenate([[0.0], np.cumsum(kappa * dz)])
    y_nodes = np.concatenate([[0.0], np.cumsum(0.5 * (slope[1:] + slope[:-1]) * dz)])
    y = 0.5 * (y_nodes[1:] + y_nodes[:-1])
    y_tip = y_nodes[-1]
    num = G * (np.sum(m * y) + m_tip * y_tip)
    den = np.sum(m * y**2) + m_tip * y_tip**2
    return float(np.sqrt(num / den) / (2.0 * np.pi))


def size_monopile(inp: SupportInputs, diameters=None) -> dict:
    """Lightest pile diameter that passes the strength and frequency checks."""
    diameters = np.arange(5.0, 14.01, 0.1) if diameters is None else np.asarray(diameters, float)
    h = inp.water_depth_m
    H, broke = design_wave(inp.hs_design_m, h)
    f1p = inp.rotor_rpm_max / 60.0
    f3p = 3.0 * inp.rotor_rpm_min / 60.0
    f_lo, f_hi = f1p * (1 + inp.freq_margin), f3p * (1 - inp.freq_margin)
    sigma_a = inp.fy_mpa * 1e6 / inp.gamma_m
    arm = inp.hub_height_m + h
    best, trials = None, []
    for D in diameters:
        wave = morison_pile_load(H, inp.tp_design_s, h, D, inp.cd, inp.cm, RHO_SEAWATER)
        m_wind = inp.peak_thrust_kn * arm
        m_design = inp.gamma_f * (m_wind + wave["mudline_moment_knm"])  # kN m
        t_req = 4.0 * m_design * 1e3 / (np.pi * D**2 * sigma_a)  # m
        t_min = api_min_wall_mm(D) / 1000.0
        # round wall up to the next millimetre
        t = np.ceil(max(t_req, t_min) * 1000.0) / 1000.0
        # stiffen the wall (not only the diameter) until the frequency passes
        f1 = first_frequency_hz(inp, D, t)
        while f1 < f_lo and t < D / 40.0:
            t += 0.001
            f1 = first_frequency_hz(inp, D, t)
        ok = f_lo <= f1 <= f_hi
        L = inp.embedment_over_d * D + h + inp.interface_elevation_m
        mass_t = STEEL_RHO * np.pi * (D - t) * t * L / 1000.0
        row = {"diameter_m": round(float(D), 2), "wall_mm": round(t * 1000.0, 3), "f1_hz": f1,
               "mass_t": mass_t, "passes": bool(ok), "strength_wall_mm": t_req * 1000.0}
        trials.append(row)
        if ok and (best is None or mass_t < best["mass_t"]):
            best = dict(row, wave=wave, moment_wind_knm=m_wind, moment_design_knm=m_design,
                        pile_length_m=L, embedment_m=inp.embedment_over_d * D)
    if best is None:
        raise ValueError("no diameter in range passes the strength and frequency checks")
    best.update(
        design_wave_height_m=H, wave_breaking_capped=broke,
        band_hz=(f_lo, f_hi), f1p_hz=f1p, f3p_hz=f3p,
        inputs=asdict(inp),
    )
    best["trials"] = trials
    return best
