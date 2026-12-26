"""Foundation layer: screening monopile sizing for a fixed-bottom turbine.

Follows Arany et al. (2017), "Design of monopiles for offshore wind turbines
in 10 steps", Soil Dyn. Earthq. Eng. 92, 126-152:

1. Wind loads (section 2.2). Thrust 0.5 rho A Ct (U_R + u)^2 with Ct locked at
   its rated value:
   * ETM at rated (U-2, Eqs. 20-24): sigma_ETM from IEC 61400-1 with the
     site mean speed; only the part of the Kaimal spectrum above 1P max acts,
     u = 2 sigma_ETM (1 + 6 Lk f1P / U_R)^(-1/3).
   * EOG at rated (U-3, Eqs. 25-29): U50 from the hub height Weibull,
     U1 = 0.8 U50, sigma_c = 0.11 U1, u = min(1.35 (U1 - U_R),
     3.3 sigma_c / (1 + 0.1 D / Lambda1)), Lambda1 = Lk / 8.
2. Load combinations (Table 1): E-2 = ETM with the 50-year maximum wave;
   E-3 = EOG with the 1-year maximum wave. Wind and wave collinear, peaks
   added, factored by ``gamma_f``.
3. Strength. Annular bending check M / Z <= fy / gamma_m, with
   the API minimum wall t >= 6.35 mm + D / 100 (Eq. 1).
4. Stiffness. First fore-aft natural frequency of tower plus pile, fixed at an
   effective fixity depth below the mudline, by Rayleigh's method with the
   static deflection shape. Masses: steel, RNA, transition piece, and for the
   submerged pile the hydrodynamic added mass (Ca = 1) and the internal water.
   The frequency must sit between 1P and 3P with a margin (10%).
5. Pick the lightest diameter that passes 3 and 4; report the steel mass and
   which check governs.

Not covered: fatigue, soil capacity, buckling, pile driving, secondary steel,
dynamic amplification and nonlinear wave kinematics. This is a screening
estimate for cost and layout studies, not a design.
"""

from __future__ import annotations

from dataclasses import asdict, dataclass, field

import numpy as np

from digitalmodel.common.limits import within_limit

from .waves import RHO_SEAWATER, design_wave, morison_pile_load
from digitalmodel.common import validate as _v

STEEL_E = 210e9  # Pa
STEEL_RHO = 7850.0  # kg/m3
G = 9.80665
TEN_MIN_PER_YEAR = 52596.0


@dataclass
class WindLoadInputs:
    """Rotor and site wind data for Arany's ETM and EOG thrust cases."""

    rho_air: float
    rotor_diameter_m: float
    rated_speed_ms: float
    ct_rated: float
    hub_weibull_k: float
    hub_weibull_A: float
    hub_mean_speed_ms: float
    i_ref: float = 0.14  # IEC 61400-1 class B
    length_scale_m: float = 340.2  # Lk, Arany Table 6
    rotor_rpm_max: float = 7.56


def arany_wind_cases(w: WindLoadInputs) -> dict:
    """Thrust (kN) for ETM and EOG at rated speed (Arany 2017, section 2.2)."""
    _v.positive("w.rotor_diameter_m", w.rotor_diameter_m)
    for _name in ("rated_speed_ms", "hub_mean_speed_ms", "hub_weibull_A", "hub_weibull_k", "i_ref", "length_scale_m", "rho_air"):
        _v.positive(f"w.{_name}", getattr(w, _name))
    _v.non_negative("w.ct_rated", w.ct_rated)
    area = np.pi * w.rotor_diameter_m**2 / 4.0
    ur = w.rated_speed_ms
    f1p = w.rotor_rpm_max / 60.0
    above_1p = (1.0 + 6.0 * w.length_scale_m * f1p / ur) ** (-1.0 / 3.0)
    c = 2.0
    sigma_etm = c * w.i_ref * (0.072 * (w.hub_mean_speed_ms / c + 3.0) * (ur / c - 4.0) + 10.0)
    u_etm = 2.0 * sigma_etm * above_1p
    u50 = w.hub_weibull_A * (-np.log(1.0 - 0.98 ** (1.0 / TEN_MIN_PER_YEAR))) ** (1.0 / w.hub_weibull_k)
    u1 = 0.8 * u50
    sigma_c = 0.11 * u1
    u_eog = min(1.35 * (u1 - ur), 3.3 * sigma_c / (1.0 + 0.1 * w.rotor_diameter_m / (w.length_scale_m / 8.0)))

    def thrust(u):
        return 0.5 * w.rho_air * area * w.ct_rated * (ur + u) ** 2 / 1000.0

    return {"mean_kn": thrust(0.0), "etm_kn": thrust(u_etm), "eog_kn": thrust(u_eog),
            "u_etm_ms": u_etm, "u_eog_ms": u_eog, "u50_ms": float(u50), "sigma_etm_ms": sigma_etm}


@dataclass
class SupportInputs:
    water_depth_m: float
    hub_height_m: float  # above still water level
    rotor_rpm_min: float
    rotor_rpm_max: float
    rna_mass_t: float
    tower_mass_t: float
    tower_base_diameter_m: float
    tower_top_diameter_m: float
    tower_top_elevation_m: float
    # load cases: name -> (thrust kN, Hs m, Tp s)
    load_cases: dict = field(default_factory=dict)
    interface_elevation_m: float = 15.0
    tp_mass_t: float = 0.0
    embedment_over_d: float = 4.5
    fixity_depth_over_d: float = 3.5
    fy_mpa: float = 355.0
    gamma_m: float = 1.1
    gamma_f: float = 1.35
    cd: float = 1.0
    cm: float = 2.0
    ca: float = 1.0
    freq_margin: float = 0.10
    steel_e_pa: float = STEEL_E


def api_min_wall_mm(diameter_m: float) -> float:
    """API minimum wall: 6.35 mm + D / 100 (D in mm); Arany Eq. 1."""
    _v.positive("diameter_m", diameter_m)
    return 6.35 + diameter_m * 1000.0 / 100.0


def _tower_d_over_t(inp: SupportInputs) -> float:
    """Constant D/t ratio of a linearly tapered tower that has the stated mass.

    Mass = rho pi integral(D^2 / r) dz, so r = rho pi L mean(D^2) / mass.
    """
    L = inp.tower_top_elevation_m - inp.interface_elevation_m
    d0, d1 = inp.tower_base_diameter_m, inp.tower_top_diameter_m
    mean_d2 = (d0**2 + d0 * d1 + d1**2) / 3.0
    return STEEL_RHO * np.pi * L * mean_d2 / (inp.tower_mass_t * 1000.0)


def first_frequency_hz(inp: SupportInputs, pile_d_m: float, pile_t_m, n: int = 400) -> float:
    """First fore-aft bending frequency, Hz; see :func:`first_mode`."""
    _v.positive("pile_d_m", pile_d_m)
    if not callable(pile_t_m):
        _v.positive("pile_t_m", pile_t_m)
    _v.positive("inp.water_depth_m", inp.water_depth_m)
    _v.non_negative("inp.rna_mass_t", inp.rna_mass_t)
    _v.non_negative("inp.tp_mass_t", inp.tp_mass_t)
    _v.positive("inp.tower_top_elevation_m", inp.tower_top_elevation_m)
    _v.finite("inp.interface_elevation_m", inp.interface_elevation_m)
    _v.non_negative("inp.ca", inp.ca)
    _v.non_negative("inp.fixity_depth_over_d", inp.fixity_depth_over_d)
    return first_mode(inp, pile_d_m, pile_t_m, n)["f1_hz"]


def first_mode(inp: SupportInputs, pile_d_m: float, pile_t_m, n: int = 400) -> dict:
    """Rayleigh estimate of the first bending mode of the support structure.

    Cantilever from the fixity point (``fixity_depth_over_d`` D below the
    mudline) to the tower top, carrying the RNA as a tip mass and the
    transition piece as a point mass at the interface. The pile runs to the
    interface; the tower tapers linearly above it with a constant D/t ratio
    chosen to match the stated tower mass. Between seabed and still water the
    pile carries added mass (Ca) and its internal water. ``pile_t_m`` is the
    pile wall, constant or a function of elevation (tapered pile).
    """
    _v.positive("pile_d_m", pile_d_m)
    if not callable(pile_t_m):
        _v.positive("pile_t_m", pile_t_m)
    _v.positive("inp.water_depth_m", inp.water_depth_m)
    _v.non_negative("inp.rna_mass_t", inp.rna_mass_t)
    _v.non_negative("inp.tp_mass_t", inp.tp_mass_t)
    _v.positive("inp.tower_top_elevation_m", inp.tower_top_elevation_m)
    _v.finite("inp.interface_elevation_m", inp.interface_elevation_m)
    _v.non_negative("inp.ca", inp.ca)
    _v.non_negative("inp.fixity_depth_over_d", inp.fixity_depth_over_d)
    z0 = -inp.water_depth_m - inp.fixity_depth_over_d * pile_d_m
    z = np.linspace(z0, inp.tower_top_elevation_m, n + 1)
    zm = 0.5 * (z[1:] + z[:-1])
    dz = np.diff(z)
    in_tower = zm > inp.interface_elevation_m
    frac = (zm - inp.interface_elevation_m) / (inp.tower_top_elevation_m - inp.interface_elevation_m)
    d = np.where(in_tower, inp.tower_base_diameter_m + frac * (inp.tower_top_diameter_m - inp.tower_base_diameter_m), pile_d_m)
    t = np.where(in_tower, d / _tower_d_over_t(inp), pile_t_m(zm) if callable(pile_t_m) else pile_t_m)
    EI = inp.steel_e_pa * np.pi / 8.0 * d**3 * t  # thin wall
    m = STEEL_RHO * np.pi * d * t * dz  # kg per segment
    wet = (zm > -inp.water_depth_m) & (zm < 0.0)
    m = m + np.where(wet, RHO_SEAWATER * np.pi / 4.0 * (inp.ca * d**2 + (d - 2 * t) ** 2) * dz, 0.0)
    i_tp = int(np.argmin(np.abs(zm - inp.interface_elevation_m)))
    m[i_tp] += inp.tp_mass_t * 1000.0
    m_tip = inp.rna_mass_t * 1000.0
    F = m * G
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
    return {"f1_hz": float(np.sqrt(num / den) / (2.0 * np.pi)),
            # segment elevations, masses (kg) and shape; the RNA is the tip mass
            "z_m": zm, "mass_kg": m, "shape": y / y_tip, "tip_mass_kg": m_tip,
            "modal_mass_kg": float(den / y_tip**2)}


def design_moment(inp: SupportInputs, diameter_m: float) -> dict:
    """Governing factored mudline moment (kN m) over the load cases."""
    h = inp.water_depth_m
    gamma_f = _v.positive("gamma_f", inp.gamma_f)
    arm = inp.hub_height_m + h
    cases = {}
    for name, (thrust, hs, tp) in inp.load_cases.items():
        thrust = _v.finite(f"{name} thrust", thrust)
        H, capped = design_wave(hs, h)
        wave = morison_pile_load(H, tp, h, diameter_m, inp.cd, inp.cm, RHO_SEAWATER)
        m_wind = thrust * arm
        cases[name] = {"thrust_kn": thrust, "moment_wind_knm": m_wind, "wave": wave, "wave_capped": capped,
                       "moment_design_knm": gamma_f * (m_wind + wave["mudline_moment_knm"])}
    gov = max(cases, key=lambda k: cases[k]["moment_design_knm"])
    return {"governing_case": gov, "cases": cases, "moment_design_knm": cases[gov]["moment_design_knm"]}


def size_monopile(inp: SupportInputs, diameters=None) -> dict:
    """Lightest pile diameter that passes the strength and frequency checks."""
    if not inp.load_cases:
        raise ValueError("at least one load case is required")
    diameters = np.arange(5.0, 14.01, 0.1) if diameters is None else np.asarray(diameters, float)
    h = inp.water_depth_m
    f1p = inp.rotor_rpm_max / 60.0
    f3p = 3.0 * inp.rotor_rpm_min / 60.0
    f_lo, f_hi = f1p * (1 + inp.freq_margin), f3p * (1 - inp.freq_margin)
    _v.positive("embedment_over_d", inp.embedment_over_d)
    sigma_a = _v.positive("fy_mpa", inp.fy_mpa) * 1e6 / _v.positive("gamma_m", inp.gamma_m)
    best, trials = None, []
    for D in diameters:
        dm = design_moment(inp, D)
        # Invert Z = pi (D^4 - d^4) / (32 D) for the largest permissible bore d.
        z_req = dm["moment_design_knm"] * 1e3 / sigma_a
        bore_fourth = D**4 - 32 * D * z_req / np.pi
        if bore_fourth <= 0:
            continue  # even a solid section would be needed or insufficient
        t_req = (D - bore_fourth**0.25) / 2
        t_min = api_min_wall_mm(D) / 1000.0
        t = np.ceil(max(t_req, t_min) * 1000.0) / 1000.0  # next millimetre
        governs = "strength" if t_req >= t_min else "API minimum wall"
        f1 = first_frequency_hz(inp, D, t)
        while f1 < f_lo and t < D / 40.0:  # stiffen the wall until the frequency passes
            t += 0.001
            f1 = first_frequency_hz(inp, D, t)
            governs = "frequency"
        z = np.pi * (D**4 - (D - 2 * t)**4) / (32 * D)
        ok = (not within_limit(D, 2 * t) and within_limit(z_req, z)
              and within_limit(f_lo, f1) and within_limit(f1, f_hi))
        L = inp.embedment_over_d * D + h + inp.interface_elevation_m
        mass_t = STEEL_RHO * np.pi * (D - t) * t * L / 1000.0
        row = {"diameter_m": round(float(D), 2), "wall_mm": round(t * 1000.0, 3), "f1_hz": f1,
               "mass_t": mass_t, "passes": bool(ok), "strength_wall_mm": t_req * 1000.0, "governs": governs}
        trials.append(row)
        if ok and (best is None or mass_t < best["mass_t"]):
            best = dict(row, load=dm, pile_length_m=L, embedment_m=inp.embedment_over_d * D)
    if best is None:
        raise ValueError("no diameter in range passes the strength and frequency checks")
    best.update(band_hz=(f_lo, f_hi), f1p_hz=f1p, f3p_hz=f3p, inputs=asdict(inp))
    best["trials"] = trials
    return best
