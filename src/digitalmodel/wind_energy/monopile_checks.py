"""Soil, fatigue and tapered-wall checks for the screening monopile.

Extends :mod:`.monopile` (constant wall, strength and frequency) with checks
that reuse the geotechnical and fatigue packages. The standard named in the
checks is DNV-OS-J101 (October 2007, amended December 2008); later editions
and DNV-ST-0126 are not held, so anything that depends on them is an input.

1. Tapered wall. The pile is a stack of cans. Each can takes the larger of the
   strength wall for its own bending moment and axial load and the API minimum
   wall. Material factor 1.10 for tubulars: Sec. 7 C103.
2. Lateral capacity, ULS (Sec. 10 C202 and C204 (1)). Design soil strength:
   1.15 on tan(phi), 1.25 on undrained strength (Sec. 10 C106). Resistance
   from the cyclic p-y curves of App. F B200 and B300, with force and moment
   equilibrium of a rigid pile. The clause asks for the force balance only, so
   this is stricter.
3. Pile head rotation (Sec. 10 C204 (2), C206) from the beam on nonlinear
   springs with characteristic soil strength. The limit is an input: the
   standard leaves it to the design basis.
4. Axial capacity, ULS (Sec. 10 C203): API RP 2GEO (2011) Sec. 8.1.2 to 8.1.4
   with the factor 1.25 of Sec. 10 C107, the pile open-ended with its toe wall.
5. Fatigue from the hourly wave record (Sec. 7 J400 to J700): narrow-band
   Miner sum on the girth weld curve D (Table J1; DNV-RP-C203), thickness
   effect, stress concentration at each wall step (App. C) and the design
   fatigue factor (Table J2). Wave inertia load with the MacCamy-Fuchs
   correction (Sec. 4 E408); dynamic amplification of the first mode (J306) by
   the mode acceleration method.

Limits. J306 asks for a time domain analysis when the natural period is above
2.5 s; a monopile turbine is near 6 s, so the frequency domain fatigue result
is a screening value. It is reported as a check and does not set the wall
unless ``fatigue_sets_wall`` is true. Waves, wind and bending are taken in one
plane, so the operating damping is the fore-aft value; a wave across the rotor
plane meets less damping. The first mode keeps the fixity depth of
:mod:`.monopile`; it does not follow the p-y curves. Wind turbulence fatigue is
not calculated: it needs an aero-elastic load set. It can be given as
``wind_moment_ranges``; without it the result says that wind is missing and
states the wind moment range the wall could still take. The p-y curves come
from small piles and are not calibrated at monopile diameter (Sec. 10 C103).
Shell buckling, driving fatigue and accumulated tilt are not checked.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field

import numpy as np
from scipy.special import h1vp

from digitalmodel.fatigue.damage import thickness_correction
from digitalmodel.fatigue.scf_library import scf_butt_weld_misalignment
from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.geotechnical.lateral_soil_response import (
    SandPoint,
    sand_loading_factor_one,
    sand_resistance_n_per_m,
    sand_ultimate_resistance_n_per_m,
)
from digitalmodel.geotechnical.piles import axial_capacity
from digitalmodel.geotechnical.py_curves import Curve, SoftClay, soft_clay_py, solve_lateral_pile
from digitalmodel.subsea.pipeline.free_span.wave_velocity import jonswap_spectrum
from digitalmodel.common.limits import within_limit

from .monopile import G, STEEL_RHO, SupportInputs, api_min_wall_mm, first_frequency_hz, first_mode
from .waves import RHO_SEAWATER, design_wave, kinematics, wave_number
from digitalmodel.common import validate as _v

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

# DNV-OS-J101 (October 2007) Sec. 10 C106 and C107
GAMMA_M_TAN_PHI = 1.15
GAMMA_M_UNDRAINED = 1.25
GAMMA_M_AXIAL = 1.25
HOURS_PER_YEAR = 8760.0


# --- soil -------------------------------------------------------------------

@dataclass(frozen=True)
class SoilLayer:
    """One layer, depths in m below the mudline. No strength has a default.

    Sand needs ``friction_angle_deg``, ``subgrade_modulus_kn_m3`` (initial
    modulus k of the p-y curve) and ``relative_density`` (API RP 2GEO Table 1
    class, axial capacity only). Clay needs ``su_kpa``, ``eps50`` and ``j``.
    """

    top_m: float
    bottom_m: float
    kind: str
    effective_unit_weight_kn_m3: float
    friction_angle_deg: float | None = None
    subgrade_modulus_kn_m3: float | None = None
    relative_density: str | None = None
    su_kpa: float | None = None
    eps50: float | None = None
    j: float | None = None

    def __post_init__(self) -> None:
        need = {"sand": ("friction_angle_deg", "subgrade_modulus_kn_m3", "relative_density"),
                "clay": ("su_kpa", "eps50", "j")}
        if self.kind not in need:
            raise ValueError(f"soil kind must be sand or clay, got {self.kind!r}")
        missing = [n for n in need[self.kind] if getattr(self, n) is None]
        if missing:
            raise ValueError(f"{self.kind} layer at {self.top_m} m needs {missing}")
        if not 0.0 <= self.top_m < self.bottom_m:
            raise ValueError("layer bottom must lie below its top")


def _layer_at(layers: list[SoilLayer], z: float) -> SoilLayer:
    for s in layers:
        if s.top_m <= z <= s.bottom_m:
            return s
    raise ValueError(f"the soil profile stops above {z:.1f} m")


def _effective_stress_kpa(layers: list[SoilLayer], z: float) -> float:
    return sum(max(0.0, min(z, s.bottom_m) - s.top_m) * s.effective_unit_weight_kn_m3 for s in layers)


def sand_coefficients(friction_angle_deg: float) -> tuple[float, float, float]:
    """C1, C2, C3 of the API and J101 sand p-y curve from the wedge theory.

    J101 App. F B301 gives them as a figure only. The expressions are those of
    the OpenPile function ``api_sand`` (read 19 Dec 2026), which cites Mosher
    and Dawkins (2008); K0 = 0.4, alpha = phi / 2, beta = 45 deg + phi / 2,
    Ka = tan^2(45 deg - phi / 2).
    https://openpile.readthedocs.io/en/latest/_modules/openpile/utils/py_curves.html
    """
    if not 20.0 <= friction_angle_deg <= 40.0:
        raise ValueError("friction angle must be between 20 and 40 degrees")
    phi = math.radians(friction_angle_deg)
    a, b, k0 = phi / 2.0, math.pi / 4.0 + phi / 2.0, 0.4
    ka = math.tan(math.pi / 4.0 - phi / 2.0) ** 2
    tb, tbf = math.tan(b), math.tan(b - phi)
    c1 = (k0 * math.tan(phi) * math.sin(b) / (tbf * math.cos(a)) + tb**2 * math.tan(a) / tbf
          + k0 * tb * (math.tan(phi) * math.sin(b) - math.tan(a)))
    return c1, tb / tbf - ka, ka * (tb**8 - 1.0) + k0 * math.tan(phi) * tb**4


def _sand_point(layers: list[SoilLayer], s: SoilLayer, z: float, d: float, phi_deg: float) -> SandPoint:
    c1, c2, c3 = sand_coefficients(phi_deg)
    gamma = _effective_stress_kpa(layers, z) / z if z > 0.0 else s.effective_unit_weight_kn_m3
    return SandPoint(z, d, gamma * 1000.0, c1, c2, c3, s.subgrade_modulus_kn_m3 * 1000.0)


def lateral_resistance_kn_m(layers: list[SoilLayer], z: float, diameter_m: float, design: bool = True) -> float:
    """Cyclic ultimate lateral resistance per metre of pile at depth z (kN/m)."""
    s = _layer_at(layers, z)
    if s.kind == "sand":
        tan_phi = math.tan(math.radians(s.friction_angle_deg)) / (GAMMA_M_TAN_PHI if design else 1.0)
        p = _sand_point(layers, s, z, diameter_m, math.degrees(math.atan(tan_phi)))
        return sand_loading_factor_one(p, cyclic=True) * sand_ultimate_resistance_n_per_m(p) / 1000.0
    strength = s.su_kpa / (GAMMA_M_UNDRAINED if design else 1.0)
    r = soft_clay_py(SoftClay(strength, s.effective_unit_weight_kn_m3, s.eps50, s.j), depth_m=z,
                     diameter_m=diameter_m, displacements_m=(0.0, 1.0),
                     effective_stress_kpa=_effective_stress_kpa(layers, z))
    return 0.72 * min(z / r.transition_depth_m, 1.0) * r.ultimate_kn_m  # residual plateau, App. F B201


def rigid_pile_capacity_kn(depths_m, resistance_kn_m, eccentricity_m: float) -> float:
    """Largest lateral load (kN) acting ``eccentricity_m`` above the mudline.

    Rigid pile with the soil fully plastic and the resistance reversed below
    the rotation depth r. With H = P1 - P2 (soil force above and below r),
    moments about the mudline give H e = S2 - S1 (first moments of depth).
    """
    z = np.asarray(depths_m, dtype=float)
    p = np.asarray(resistance_kn_m, dtype=float)
    dz = np.diff(z)
    force = np.concatenate([[0.0], np.cumsum(0.5 * (p[1:] + p[:-1]) * dz)])
    first = np.concatenate([[0.0], np.cumsum(0.5 * (p[1:] * z[1:] + p[:-1] * z[:-1]) * dz)])
    h = 2.0 * force - force[-1]
    unbalance = h * eccentricity_m - (first[-1] - 2.0 * first)  # rises with r
    return float(max(np.interp(0.0, unbalance, h), 0.0))


def axial_check(layers: list[SoilLayer], diameter_m: float, embedment_m: float, toe_wall_m: float,
                design_load_kn: float) -> dict:
    """Axial compression against API RP 2GEO capacity / 1.25 (Sec. 10 C107)."""
    n = max(int(math.ceil(embedment_m)), 1)
    edges = np.unique(np.concatenate([np.linspace(0.0, embedment_m, n + 1),
                                      [s.top_m for s in layers if 0.0 < s.top_m < embedment_m]]))
    rows = []
    for top, bottom in zip(edges[:-1], edges[1:]):
        mid = float(0.5 * (top + bottom))
        s = _layer_at(layers, mid)
        row = {"type": s.kind, "thickness_m": float(bottom - top), "sigma_v_kpa": _effective_stress_kpa(layers, mid)}
        row.update({"su_kpa": s.su_kpa} if s.kind == "clay" else {"relative_density": s.relative_density})
        rows.append(row)
    r = axial_capacity(diameter_m, float(embedment_m), rows, wall_thickness_m=toe_wall_m)
    resistance = r.total_capacity_kn / GAMMA_M_AXIAL
    return {"design_load_kn": design_load_kn, "design_resistance_kn": resistance,
            "utilisation": design_load_kn / resistance, "tip_condition": r.tip_condition}


def solve_pile(layers: list[SoilLayer], diameter_m: float, embedment_m: float, wall_m: float,
               shear_kn: float, moment_knm: float, e_pa: float, nodes: int = 41) -> dict:
    """Pile head rotation and the embedded moment, characteristic cyclic p-y curves."""
    depths = [embedment_m * i / (nodes - 1) for i in range(nodes)]
    grid = np.concatenate([[0.0], np.geomspace(1e-4, 0.2 * diameter_m, 30)])
    curves = []
    for z in depths:
        s = _layer_at(layers, z)
        if s.kind == "sand":
            p = _sand_point(layers, s, z, diameter_m, s.friction_angle_deg)
            curves.append(Curve(tuple(map(float, grid)), tuple(
                sand_resistance_n_per_m(p, float(y), cyclic=True) / 1000.0 for y in grid), "kN/m", True))
        else:
            curves.append(soft_clay_py(
                SoftClay(s.su_kpa, s.effective_unit_weight_kn_m3, s.eps50, s.j), depth_m=z, diameter_m=diameter_m,
                displacements_m=tuple(map(float, grid)), cyclic=True,
                effective_stress_kpa=_effective_stress_kpa(layers, z)).curve)
    ei = e_pa * math.pi / 8.0 * (diameter_m - wall_m) ** 3 * wall_m / 1000.0  # kN m2
    # a load above the mudline is a negative head moment in solve_lateral_pile
    r = solve_lateral_pile(depths_m=depths, ei_kn_m2=ei, curves=curves, head_shear_kn=shear_kn,
                           head_moment_kn_m=-moment_knm, displacement_tolerance_m=1e-6,
                           force_tolerance_kn=1.0, max_iterations=2000, relaxation=0.7)
    z, y, q = np.array(r.depths_m), np.array(r.displacements_m), np.array(r.soil_reaction_kn_m)
    h = z[1]
    w = np.full(nodes, h)
    w[0] = w[-1] = h / 2.0
    moment = np.array([moment_knm + shear_kn * zi - np.sum((q * w * (zi - z))[z <= zi]) for zi in z])
    i = int(np.argmax(moment))
    return {"rotation_deg": math.degrees((y[0] - y[1]) / h), "displacement_m": float(y[0]),
            "depths_m": z, "moment_knm": moment, "max_moment_knm": float(moment[i]),
            "max_moment_depth_m": float(z[i])}


# --- loads along the pile ---------------------------------------------------

class UnitWaveLoads:
    """Wave shear and moment above given elevations for a pile of any diameter.

    Drag scales with D and inertia with D^2, so one integration of the crest to
    trough cycle per sea state serves every diameter. Same kinematics and
    Wheeler stretching as :func:`.waves.morison_pile_load`.
    """

    def __init__(self, hs_m, tp_s, depth_m, elevations_m, cd, cm, n_z=80, n_phase=144):
        height, _ = design_wave(hs_m, depth_m)
        phases = np.linspace(0.0, 2.0 * np.pi, n_phase, endpoint=False)
        surface = height / 2.0 * np.cos(phases)
        # [phase, elevation, (shear, moment)]; zero where the surface is below the elevation
        drag, inertia = np.zeros((2, n_phase, len(elevations_m), 2))
        for j, z0 in enumerate(elevations_m):
            wet = surface > z0
            if not wet.any():
                continue
            eta, phase = surface[wet][:, None], phases[wet][:, None]
            z = np.ascontiguousarray(np.linspace(z0, eta[:, 0], n_z, axis=-1))  # one row per phase
            stretched = depth_m * (z - eta) / (depth_m + eta)
            # The analytical bed and surface can round just outside [-d, 0].
            u, a = kinematics(height, tp_s, depth_m, np.clip(stretched, -depth_m, 0), -phase)
            fd, fi = 0.5 * RHO_SEAWATER * cd * np.abs(u) * u, RHO_SEAWATER * cm * np.pi / 4.0 * a
            for out, f in ((drag, fd), (inertia, fi)):
                out[wet, j, 0] = _trapezoid(f, z)
                out[wet, j, 1] = _trapezoid(f * (z - z0), z)
        self.drag, self.inertia = drag / 1000.0, inertia / 1000.0

    def envelope(self, diameter_m: float) -> tuple[np.ndarray, np.ndarray]:
        """Largest shear (kN) and moment (kN m) at each elevation over the cycle."""
        total = np.abs(self.drag * diameter_m + self.inertia * diameter_m**2)
        return total[:, :, 0].max(axis=0), total[:, :, 1].max(axis=0)


def strength_wall_m(diameter_m: float, moment_knm: float, axial_kn: float, stress_mpa: float) -> float:
    """Thin-wall thickness for bending plus axial load: (4 |M| / (pi D^2) + N / (pi D)) / stress."""
    _v.positive("diameter_m", diameter_m)
    _v.finite("moment_knm", moment_knm)
    _v.finite("axial_kn", axial_kn)
    _v.positive("stress_mpa", stress_mpa)
    return (4.0 * abs(moment_knm) / (math.pi * diameter_m**2) + axial_kn / (math.pi * diameter_m)) / (stress_mpa * 1000.0)


# --- fatigue ----------------------------------------------------------------

def maccamy_fuchs_cm(ka) -> np.ndarray:
    """Inertia coefficient 4 / (pi (ka)^2 |H1'(ka)|) of a large cylinder; 2 for small ka."""
    _v.non_negative_values("ka", ka)
    ka = np.asarray(ka, dtype=float)
    return 4.0 / (np.pi * ka**2 * np.abs(h1vp(1, ka)))


def wave_moment_transfer(freq_hz, diameter_m: float, depth_m: float,
                         height_above_bed_m) -> tuple[np.ndarray, np.ndarray]:
    """Shear (kN) and moment (kN m) per metre of wave amplitude, linear inertia load.

    dF/dz = rho g Cm (pi D^2 / 4) k cosh(k s) / cosh(k h), s above the seabed,
    integrated from s0 to still water. Rows: frequency; columns: s0.
    """
    k = np.array([wave_number(1.0 / f, depth_m) for f in freq_hz])[:, None]
    s0 = np.atleast_1d(np.asarray(height_above_bed_m, dtype=float))[None, :]
    c = (RHO_SEAWATER * G * maccamy_fuchs_cm(k * diameter_m / 2.0) * np.pi * diameter_m**2 / 4.0 * k
         / np.cosh(k * depth_m)) / 1000.0
    arm = np.clip(depth_m - s0, 0.0, None)
    wet = s0 < depth_m
    shear = c * (np.sinh(k * depth_m) - np.sinh(k * s0)) / k
    moment = c * (arm * np.sinh(k * depth_m) / k - (np.cosh(k * depth_m) - np.cosh(k * s0)) / k**2)
    return np.where(wet, shear, 0.0), np.where(wet, moment, 0.0)


def resonant_moment_transfer(freq_hz, diameter_m: float, depth_m: float, mode: dict, damping: float,
                             elevations_m) -> np.ndarray:
    """First-mode moment (kN m, complex) per metre of wave amplitude beyond the quasi-static part.

    Mode acceleration method: M = M_qs + (H - 1) q0 M1, with q0 = F1 / K1 the
    static modal response to the wave load, M1 the moment of the modal inertia
    forces w1^2 m phi above the section, and H = 1 / (1 - r^2 + 2 i xi r),
    r = f / f1. Rows: frequency; columns: elevation.
    """
    z, phi, mass = mode["z_m"], mode["shape"], mode["mass_kg"]
    wet = (z > -depth_m) & (z < 0.0)
    dz = z[1] - z[0]
    k = np.array([wave_number(1.0 / f, depth_m) for f in freq_hz])
    load = (RHO_SEAWATER * G * maccamy_fuchs_cm(k * diameter_m / 2.0) * np.pi * diameter_m**2 / 4.0 * k
            / np.cosh(k * depth_m))[:, None] * np.cosh(np.outer(k, z[wet] + depth_m))  # N/m
    q_per_w2 = (load @ phi[wet]) * dz / mode["modal_mass_kg"]  # q0 x w1^2
    z_tip = z[-1] + 0.5 * dz
    m1 = np.array([np.sum(mass * phi * np.clip(z - z0, 0.0, None)) + mode["tip_mass_kg"] * (z_tip - z0)
                   for z0 in np.atleast_1d(elevations_m)])  # M1 / w1^2
    r = np.asarray(freq_hz) / mode["f1_hz"]
    h = 1.0 / (1.0 - r**2 + 2j * damping * r)
    return ((h - 1.0) * q_per_w2)[:, None] * m1[None, :] / 1000.0


def rayleigh_mean_damage(sigma_mpa, curve) -> np.ndarray:
    """Mean Miner damage per cycle for Rayleigh stress ranges of a narrow-band stress.

    E[1 / N(S)] with p(S) = S / (4 s^2) exp(-S^2 / (8 s^2)); ``curve`` gives N(S).
    """
    x = np.linspace(0.0, 14.0, 1401)[1:]  # S / sigma; the tail beyond 14 is 2e-11
    weight = x / 4.0 * np.exp(-(x**2) / 8.0)
    sigma = np.atleast_1d(np.asarray(sigma_mpa, dtype=float))
    out = np.zeros(sigma.size)
    for i, s in enumerate(sigma):
        if s > 0.0:
            out[i] = _trapezoid(weight / curve.cycles(s * x), x)
    return out


@dataclass
class FatigueInputs:
    """Fatigue basis. The curve, the design fatigue factor and the total damping
    ratios of the first mode (turbine operating, turbine parked) have no default."""

    sn_curve: str
    dff: float
    damping_operating: float
    damping_parked: float
    life_years: float
    weld_offset_mm: float = 0.0  # fabrication offset above 10% of the thinner wall (App. C A104)
    # [{"range_knm": mudline moment range, "cycles": in the design life}], none by default
    wind_moment_ranges: list = field(default_factory=list)


class SeaStates:
    """Distinct (Hs, Tp) pairs of an hourly record with their share of the valid hours.

    ``operating`` is the part of each hour the turbine runs (0 to 1); the
    default is parked throughout. ``share`` has one row operating, one parked.
    """

    def __init__(self, hs_m, tp_s, operating=None, freq_hz=None):
        hs, tp = np.asarray(hs_m, dtype=float), np.asarray(tp_s, dtype=float)
        run = np.zeros(hs.size) if operating is None else np.asarray(operating, dtype=float)
        if np.any(~np.isfinite(run) | (run < 0.0) | (run > 1.0)):
            raise ValueError("operating must be between 0 and 1 for every hour")
        ok = np.isfinite(hs) & np.isfinite(tp) & (hs > 0.0) & (tp > 0.0)
        pairs, index = np.unique(np.round(np.column_stack([hs[ok], tp[ok]]), 2), axis=0, return_inverse=True)
        index = np.ravel(index)
        self.valid_hours = int(ok.sum())
        self.share = np.array([np.bincount(index, weights=w, minlength=len(pairs))
                               for w in (run[ok], 1.0 - run[ok])]) / self.valid_hours
        self.freq = np.arange(0.03, 0.5, 0.0005) if freq_hz is None else np.asarray(freq_hz, dtype=float)
        omega = 2.0 * np.pi * self.freq
        self.spectra = np.array([2.0 * np.pi * jonswap_spectrum(omega, h, t) for h, t in pairs])  # m2/Hz
        self._tables: dict[str, RayleighDamage] = {}

    def table(self, curve) -> "RayleighDamage":
        """Damage table of an S-N curve, kept for the next diameter."""
        if curve.curve_id not in self._tables:
            self._tables[curve.curve_id] = RayleighDamage(curve)
        return self._tables[curve.curve_id]


def wave_moment_statistics(sea: SeaStates, diameter_m: float, depth_m: float, heights_m, mode: dict,
                           damping: float, below_m: float = 0.0) -> tuple[np.ndarray, np.ndarray]:
    """Moment standard deviation (kN m) and zero-crossing rate (Hz) [sea state, section].

    The last section is the pile at ``below_m`` under the mudline, where the
    quasi-static moment is taken as M + V x below_m with no relief from the soil.
    """
    heights = np.append(np.asarray(heights_m, float), 0.0)
    shear, moment = wave_moment_transfer(sea.freq, diameter_m, depth_m, heights)
    moment[:, -1] += shear[:, -1] * below_m
    elevations = heights - depth_m
    elevations[-1] -= below_m
    t2 = np.abs(moment + resonant_moment_transfer(sea.freq, diameter_m, depth_m, mode, damping, elevations)) ** 2
    df = np.gradient(sea.freq)[:, None]
    m0 = sea.spectra @ (t2 * df)
    m2 = sea.spectra @ (t2 * df * sea.freq[:, None] ** 2)
    return np.sqrt(m0), np.sqrt(np.divide(m2, m0, out=np.zeros_like(m0), where=m0 > 0.0))


class RayleighDamage:
    """Mean damage per cycle against stress standard deviation, tabulated once per curve."""

    def __init__(self, curve):
        self.curve = curve
        self.log_sigma = np.linspace(math.log(1e-2), math.log(1e3), 600)
        self.log_damage = np.log(rayleigh_mean_damage(np.exp(self.log_sigma), curve))

    def __call__(self, sigma_mpa) -> np.ndarray:
        sigma = np.asarray(sigma_mpa, dtype=float)
        if sigma.max(initial=0.0) > 1e3:
            raise ValueError("stress standard deviation above 1,000 MPa")
        return np.exp(np.interp(np.log(np.maximum(sigma, 1e-2)), self.log_sigma, self.log_damage))


def weld_damage(sigma_mpa, rate_hz, share, life_years: float, mean_damage: RayleighDamage, wind_stress=()) -> float:
    """Miner sum over the design life for one weld; stresses include SCF and thickness effect."""
    sigma_mpa = _v.non_negative_values("sigma_mpa", sigma_mpa)
    rate_hz = _v.non_negative_values("rate_hz", rate_hz)
    share = _v.non_negative_values("share", share)
    wind_stress = _v.non_negative_values("wind_stress", list(wind_stress))
    cycles = rate_hz * share * _v.non_negative("life_years", life_years) * HOURS_PER_YEAR * 3600.0
    wave = float(np.sum(mean_damage(sigma_mpa) * cycles))
    return wave + math.fsum(n / float(mean_damage.curve.cycles(x)) for x, n in wind_stress if x > 0.0)


# --- sizing -----------------------------------------------------------------

@dataclass
class Can:
    """One constant-wall section; elevations in m, still water level = 0."""

    bottom_m: float
    top_m: float
    wall_m: float = 0.0
    governs: str = ""

    def mass_t(self, diameter_m: float) -> float:
        return STEEL_RHO * math.pi * (diameter_m - self.wall_m) * self.wall_m * (self.top_m - self.bottom_m) / 1000.0


def can_layout(water_depth_m: float, embedment_m: float, interface_m: float, can_length_m: float) -> list[Can]:
    """Cans of ``can_length_m`` measured up and down from the mudline, toe first."""
    _v.positive("water_depth_m", water_depth_m)
    _v.non_negative("embedment_m", embedment_m)
    # interface_m is a signed elevation above still water level; it must be above the mudline.
    _v.finite("interface_m", interface_m)
    if not interface_m > -water_depth_m:
        raise ValueError(
            f"interface_m must be above the mudline (-{water_depth_m} m), got {interface_m}")
    _v.positive("can_length_m", can_length_m)
    up = np.append(np.arange(-water_depth_m, interface_m - 1e-9, can_length_m), interface_m)
    down = np.append(np.arange(-water_depth_m, -water_depth_m - embedment_m + 1e-9, -can_length_m),
                     -water_depth_m - embedment_m)
    z = np.unique(np.round(np.concatenate([down, up]), 6))
    return [Can(float(a), float(b)) for a, b in zip(z[:-1], z[1:])]


def _wall_at(cans: list[Can]):
    tops = np.array([c.top_m for c in cans])
    walls = np.array([c.wall_m for c in cans])
    return lambda z: walls[np.minimum(np.searchsorted(tops, z, side="left"), len(cans) - 1)]


@dataclass
class CheckInputs:
    """Soil profile, fatigue basis and sizing controls for :func:`size_tapered_monopile`."""

    layers: list[SoilLayer]
    fatigue: FatigueInputs
    can_length_m: float
    api_minimum_wall: bool = True
    rotation_limit_deg: float | None = None  # at the mudline, characteristic loads; not judged when None
    embedment_step_m: float = 1.0
    # False: fatigue is checked on the strength walls and reported; True: it thickens them
    fatigue_sets_wall: bool = False


def _set_strength_walls(cans: list[Can], d: float, h: float, levels, factored, pile: dict, topside_kn: float,
                        gamma_f: float, stress_mpa: float, t_min: float, extra: float) -> None:
    """Wall of each can from the moment in it, top can first so the weight above is known."""
    above = 0.0
    for c in reversed(cans):
        if c.bottom_m >= -h - 1e-6:
            mo = float(np.interp(c.bottom_m, levels, factored))
        else:
            low = (-h - c.top_m, -h - c.bottom_m)
            inside = (pile["depths_m"] >= low[0] - 1e-6) & (pile["depths_m"] <= low[1] + 1e-6)
            ends = np.interp(low, pile["depths_m"], pile["moment_knm"])
            mo = float(max(ends.max(), pile["moment_knm"][inside].max(initial=0.0)))
        t = strength_wall_m(d, mo, gamma_f * (topside_kn + above), stress_mpa)
        c.governs = "frequency" if extra else ("strength" if t >= t_min else "API minimum wall")
        c.wall_m = math.ceil(max(t, t_min) * 1000.0 - 1e-9) / 1000.0 + extra
        above += c.mass_t(d) * G


class _NoWall(Exception):
    """Fatigue asks for a wall above D / 20."""


def _size_one(inp: SupportInputs, chk: CheckInputs, d: float, waves: dict, levels, sea: SeaStates) -> dict:
    h, sigma_a = inp.water_depth_m, inp.fy_mpa / inp.gamma_m
    hub, gf = inp.hub_height_m, inp.gamma_f
    f_lo = inp.rotor_rpm_max / 60.0 * (1.0 + inp.freq_margin)
    f_hi = 3.0 * inp.rotor_rpm_min / 60.0 * (1.0 - inp.freq_margin)
    t_min = api_min_wall_mm(d) / 1000.0 if chk.api_minimum_wall else 0.0
    topside_kn = (inp.rna_mass_t + inp.tower_mass_t + inp.tp_mass_t) * G

    # factored moment at each elevation, envelope over the load cases; mudline loads per case
    factored, mudline = np.zeros(len(levels)), {}
    for name, (thrust, _, _) in inp.load_cases.items():
        shear, moment = waves[name].envelope(d)
        total = thrust * (hub - levels) + moment
        factored = np.maximum(factored, gf * total)
        mudline[name] = (float(thrust + shear[0]), float(total[0]))  # levels[0] is the mudline
    max_mudline = max(mm for _, mm in mudline.values())

    # 1. embedment: rigid pile capacity for every case, ULS
    z_max = min(chk.layers[-1].bottom_m, 8.0 * d)
    z = np.arange(0.0, z_max + 1e-9, 0.25)
    p = np.array([lateral_resistance_kn_m(chk.layers, float(x), d) for x in z])

    def lateral(length):
        n = z <= length + 1e-9
        return max(gf * vv / max(rigid_pile_capacity_kn(z[n], p[n], mm / vv), 1e-9) for vv, mm in mudline.values())

    length = math.ceil(2.0 * d / chk.embedment_step_m) * chk.embedment_step_m
    while lateral(length) > 1.0:
        length += chk.embedment_step_m
        if length > z_max:
            return {"diameter_m": d, "passes": False, "reason": "lateral capacity"}

    # 2. walls: strength, frequency, fatigue; the embedment grows if an axial or rotation check asks for it
    wall = max(strength_wall_m(d, gf * max_mudline, gf * topside_kn, sigma_a), t_min)
    extra, pile, solved = 0.0, None, None
    while True:
        if solved != length:
            # Each shear-to-moment ratio gives a different soil response.
            piles = {name: solve_pile(chk.layers, d, length, wall, gf * vv, gf * mm, inp.steel_e_pa)
                     for name, (vv, mm) in mudline.items()}
            moments = {name: np.abs(r["moment_knm"]) for name, r in piles.items()}
            gov = max(moments, key=lambda name: moments[name].max())
            v, m = mudline[gov]
            envelope = np.maximum.reduce(list(moments.values()))
            peak = np.argmax(envelope)
            pile = dict(piles[gov], moment_knm=envelope, max_moment_knm=float(envelope[peak]),
                        max_moment_depth_m=float(piles[gov]["depths_m"][peak]))
            solved = length
        cans = can_layout(h, length, inp.interface_elevation_m, chk.can_length_m)
        _set_strength_walls(cans, d, h, levels, factored, pile, topside_kn, gf, sigma_a, t_min, extra)
        f1 = first_frequency_hz(inp, d, _wall_at(cans))
        if f1 < f_lo and max(c.wall_m for c in cans) < d / 40.0:
            extra += 0.001
            continue
        if chk.fatigue_sets_wall:
            try:
                _fatigue(inp, chk, d, cans, sea, pile["max_moment_depth_m"], thicken=True)
            except _NoWall:
                return {"diameter_m": d, "passes": False, "reason": "fatigue"}
            f1 = first_frequency_hz(inp, d, _wall_at(cans))
        pile_mass = sum(c.mass_t(d) for c in cans)
        axial = axial_check(chk.layers, d, length, cans[0].wall_m, gf * (topside_kn + pile_mass * G))
        service = {name: solve_pile(chk.layers, d, length, wall, vv, mm, inp.steel_e_pa)
                   for name, (vv, mm) in mudline.items()}
        rotation_case = max(service, key=lambda name: abs(service[name]["rotation_deg"]))
        sls = service[rotation_case]
        rotation_ok = chk.rotation_limit_deg is None or within_limit(
            abs(sls["rotation_deg"]), chk.rotation_limit_deg
        )
        if within_limit(axial["utilisation"], 1.0) and rotation_ok:
            break
        length += chk.embedment_step_m
        if length > z_max:
            return {"diameter_m": d, "passes": False, "reason": "axial capacity or rotation"}
    if not (within_limit(f_lo, f1) and within_limit(f1, f_hi)):
        return {"diameter_m": d, "passes": False, "reason": "frequency", "f1_hz": f1}
    walls = [c.wall_m * 1000.0 for c in cans]
    return {
        "diameter_m": d, "passes": True, "mass_t": pile_mass, "f1_hz": f1,
        "wall_mm": round(max(walls), 3), "wall_min_mm": round(min(walls), 3),
        "embedment_m": float(length), "pile_length_m": length + h + inp.interface_elevation_m,
        "governs": max(cans, key=lambda c: c.wall_m).governs,
        "cans": [{"bottom_m": c.bottom_m, "top_m": c.top_m, "wall_mm": round(c.wall_m * 1000.0, 3),
                  "governs": c.governs} for c in cans],
        "lateral": {"load_case": gov, "design_load_kn": gf * v, "design_moment_knm": gf * m,
                    "utilisation": lateral(length), "max_moment_knm": pile["max_moment_knm"],
                    "max_moment_depth_m": pile["max_moment_depth_m"]},
        "rotation": {"load_case": rotation_case, "head_rotation_deg": sls["rotation_deg"],
                     "head_displacement_m": sls["displacement_m"],
                     "limit_deg": chk.rotation_limit_deg,
                     "passes": None if chk.rotation_limit_deg is None else bool(rotation_ok)},
        "axial": axial, "band_hz": (f_lo, f_hi), "_cans": cans,
    }


def _fatigue(inp: SupportInputs, chk: CheckInputs, d: float, cans: list[Can], sea: SeaStates,
             below_m: float, thicken: bool = False) -> dict:
    """Fatigue damage at every weld; ``thicken`` first raises cans in place until DFF x damage <= 1.

    Welds sit at each can joint from the mudline to still water, plus one at
    the depth of the largest embedded moment, in the can found there.
    """
    fat, h = chk.fatigue, inp.water_depth_m
    curve = get_library_curve(fat.sn_curve)
    mean_damage = sea.table(curve)
    joints = [i for i in range(1, len(cans)) if -h - 1e-6 <= cans[i].bottom_m < 0.0]
    heights = [cans[i].bottom_m + h for i in joints]
    deep = next(i for i, c in enumerate(cans) if c.bottom_m - 1e-6 <= -h - below_m <= c.top_m + 1e-6)
    mode = first_mode(inp, d, _wall_at(cans))
    states = [wave_moment_statistics(sea, d, h, heights, mode, xi, below_m)
              for xi in (fat.damping_operating, fat.damping_parked)]
    sigma_m, rate = (np.concatenate([x[i] for x in states]) for i in (0, 1))
    share = sea.share.ravel()  # operating rows, then parked rows, as the statistics
    arm = inp.hub_height_m + h

    def stress_factor(lower: Can, upper: Can) -> float:  # MPa per kN m, on the thinner wall
        t = min(lower.wall_m, upper.wall_m)
        scf = scf_butt_weld_misalignment(lower.wall_m * 1000.0, upper.wall_m * 1000.0, fat.weld_offset_mm)
        thick = float(thickness_correction(1.0, t * 1000.0, curve.thickness_ref, curve.thickness_exponent))
        return 4.0 / (math.pi * d**2 * t) / 1000.0 * scf * thick

    def damage(lower: int, upper: int, col: int, scale: float) -> tuple[float, float]:
        f = stress_factor(cans[lower], cans[upper])
        wind = [(x["range_knm"] * scale * f, x["cycles"]) for x in fat.wind_moment_ranges]
        return weld_damage(sigma_m[:, col] * f, rate[:, col], share, fat.life_years, mean_damage, wind), f

    # (lower can, upper can, column of the statistics, wind moment relative to the mudline)
    spots = [(i - 1, i, col, (arm - s) / arm) for col, (i, s) in enumerate(zip(joints, heights))]
    spots.append((deep, deep, len(joints), (arm + below_m) / arm))
    changed = thicken
    while changed:
        changed = False
        for lower, upper, col, scale in spots:
            while fat.dff * damage(lower, upper, col, scale)[0] > 1.0:
                thin = min(cans[lower].wall_m, cans[upper].wall_m)
                for c in {lower, upper}:
                    if cans[c].wall_m <= thin + 1e-9:
                        cans[c].wall_m += 0.001
                        cans[c].governs = "fatigue"
                changed = True
                if cans[lower].wall_m > d / 20.0:
                    raise _NoWall
    rows = []
    for lower, upper, col, scale in spots:
        dam, f = damage(lower, upper, col, scale)
        rows.append({"elevation_m": -h - below_m if lower == upper else cans[upper].bottom_m, "damage": dam,
                     "dff_x_damage": fat.dff * dam, "mpa_per_knm": f, "scale": scale})
    worst = max(rows, key=lambda r: r["dff_x_damage"])

    def allowance(r: dict) -> float:
        """Mudline wind moment range, 1e7 cycles in the life, that brings DFF x damage to 1."""
        left = max(1.0 / fat.dff - r["damage"], 0.0)
        lo, hi = 0.0, 1000.0
        for _ in range(60):
            mid = 0.5 * (lo + hi)
            lo, hi = (mid, hi) if 1e7 / float(curve.cycles(mid)) < left else (lo, mid)
        return lo / (r["mpa_per_knm"] * r["scale"])

    return {"sn_curve": fat.sn_curve, "dff": fat.dff, "life_years": fat.life_years,
            "damping_operating": fat.damping_operating, "damping_parked": fat.damping_parked,
            "operating_share_of_hours": float(sea.share[0].sum()), "valid_hours": sea.valid_hours,
            "passes": within_limit(worst["dff_x_damage"], 1.0), "sets_wall": chk.fatigue_sets_wall,
            "max_dff_x_damage": worst["dff_x_damage"], "worst_elevation_m": worst["elevation_m"],
            "wind_included": bool(fat.wind_moment_ranges),
            "wind_range_allowance_knm_at_1e7": min(allowance(r) for r in rows),
            "welds": [{k: r[k] for k in ("elevation_m", "damage", "dff_x_damage")} for r in rows]}


def size_tapered_monopile(inp: SupportInputs, chk: CheckInputs, hs_m, tp_s, operating=None,
                          diameters=None) -> dict:
    """Lightest diameter that passes strength, frequency, lateral and axial capacity.

    Wave fatigue is checked on that pile and reported with ``passes``; with
    ``fatigue_sets_wall`` it also thickens the wall during the sizing.
    ``hs_m``, ``tp_s`` and ``operating`` are hourly series (see :class:`SeaStates`).
    """
    if not inp.load_cases:
        raise ValueError("at least one load case is required")
    diameters = np.arange(5.0, 14.01, 0.1) if diameters is None else np.asarray(diameters, dtype=float)
    h = inp.water_depth_m
    levels = np.append(np.arange(-h, inp.interface_elevation_m, 1.0), inp.interface_elevation_m)
    waves = {k: UnitWaveLoads(hs, tp, h, levels, inp.cd, inp.cm) for k, (_, hs, tp) in inp.load_cases.items()}
    sea = SeaStates(hs_m, tp_s, operating)
    trials = [_size_one(inp, chk, round(float(d), 3), waves, levels, sea) for d in diameters]
    passing = [t for t in trials if t["passes"]]
    if not passing:
        raise ValueError("no diameter passes: " + ", ".join(sorted({t["reason"] for t in trials})))
    best = dict(min(passing, key=lambda t: t["mass_t"]))
    best["fatigue"] = _fatigue(inp, chk, best["diameter_m"], best.pop("_cans"), sea,
                               best["lateral"]["max_moment_depth_m"])
    best["trials"] = [{k: t[k] for k in ("diameter_m", "passes", "mass_t", "wall_mm", "embedment_m", "f1_hz",
                                         "reason") if k in t} for t in trials]
    return best


def check_inputs(d: dict, life_years: float) -> CheckInputs:
    """Build :class:`CheckInputs` from the ``foundation.checks`` block of a case."""
    layers = [SoilLayer(**x) for x in d["soil_layers"]]
    if layers[0].top_m != 0.0 or any(a.bottom_m != b.top_m for a, b in zip(layers, layers[1:])):
        raise ValueError("soil layers must start at the mudline and leave no gap")
    return CheckInputs(layers=layers, fatigue=FatigueInputs(life_years=life_years, **d["fatigue"]),
                       **{k: d[k] for k in ("can_length_m", "api_minimum_wall", "rotation_limit_deg",
                                            "embedment_step_m", "fatigue_sets_wall") if k in d})
