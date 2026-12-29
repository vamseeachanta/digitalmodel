"""Quasi-static operating envelopes for a generic drilling riser, by operation.

The model is a tensioned beam from the lower to the upper flex joint, solved with
Hermite beam elements. It differs from :mod:`digitalmodel.drilling_riser.envelope`
in three ways that matter in deep water:

* effective tension varies along the riser (the lower angle depends on the tension
  at the bottom, not at mid-length; issue #4860);
* current drag acts on the hydrodynamic diameter, which is the foam diameter on
  buoyant joints (issue #4873);
* the current profile is integrated over depth.

For a fixed tension the response is linear in vessel offset and in current speed
squared, so two unit solutions give every point of an envelope.

Sign convention: offset and current are positive in the same direction. ``z`` is
measured upward from the lower flex joint. SI units throughout.

Out of scope: wave dynamics (entered only as stated allowances), vortex-induced
vibration, fatigue, recoil, layered soil. This is a screening model. It does not
replace a time-domain global analysis and does not qualify a rig or a well.

Tension equations: ABS, Guidance Notes on Drilling Riser Analysis (2017),
Section 3, Eqs. (3.1) and (3.2). Conductor: Hetenyi beam on elastic foundation.
"""

from __future__ import annotations

from digitalmodel.common import validate as _v

import math
from dataclasses import dataclass
from typing import Optional, Sequence

import numpy as np
from scipy.linalg import solveh_banded

from digitalmodel.drilling_riser.conductor_response import _peak_moment_nm

G = 9.80665
#: Beyond this slope the small-angle beam is no longer used for a verdict.
SMALL_ANGLE_LIMIT_DEG = 10.0

LIMIT_NAMES = (
    "lower_flex_joint",
    "upper_flex_joint",
    "stroke",
    "conductor_bending",
    "riser_stress",
)


@dataclass(frozen=True)
class JointType:
    """One riser joint type, per metre of length."""

    name: str
    outer_diameter_m: float
    wall_thickness_m: float
    dry_mass_kg_m: float  #: steel mass in air, auxiliary lines included, foam excluded
    drag_diameter_m: float
    drag_coefficient: float
    foam_lift_fraction: float = 0.0  #: share of submerged steel weight carried by foam
    auxiliary_bore_area_m2: float = 0.0
    smys_pa: float = 552.0e6
    youngs_modulus_pa: float = 207.0e9
    steel_density_kg_m3: float = 7850.0

    def __post_init__(self) -> None:
        # F44 (#7102): every property is checked; a wall of half the diameter or more
        # would give a zero or negative bore that the tension budget and beam model use.
        try:
            for name in ("outer_diameter_m", "wall_thickness_m", "dry_mass_kg_m",
                         "drag_diameter_m", "smys_pa", "youngs_modulus_pa",
                         "steel_density_kg_m3"):
                _v.positive(name, getattr(self, name))
            for name in ("drag_coefficient", "foam_lift_fraction", "auxiliary_bore_area_m2"):
                _v.non_negative(name, getattr(self, name))
        except TypeError as exc:
            raise ValueError(str(exc)) from None
        if 2.0 * self.wall_thickness_m >= self.outer_diameter_m:
            raise ValueError(f"wall_thickness_m {self.wall_thickness_m!r} must be less than half "
                             f"of outer_diameter_m {self.outer_diameter_m!r}")

    @property
    def inner_diameter_m(self) -> float:
        return self.outer_diameter_m - 2.0 * self.wall_thickness_m

    @property
    def steel_area_m2(self) -> float:
        return math.pi / 4.0 * (self.outer_diameter_m**2 - self.inner_diameter_m**2)

    @property
    def bore_area_m2(self) -> float:
        return math.pi / 4.0 * self.inner_diameter_m**2

    @property
    def second_moment_m4(self) -> float:
        return math.pi / 64.0 * (self.outer_diameter_m**4 - self.inner_diameter_m**4)

    @property
    def ei_nm2(self) -> float:
        return self.youngs_modulus_pa * self.second_moment_m4

    def steel_weight_in_water_n_m(self, water_density: float) -> float:
        return self.dry_mass_kg_m * G * (1.0 - water_density / self.steel_density_kg_m3)


@dataclass(frozen=True)
class RiserString:
    """Riser from lower to upper flex joint, listed from the bottom up."""

    joints: tuple[tuple[JointType, float], ...]  #: (joint type, length in m)
    water_depth_m: float
    lower_flex_joint_height_m: float  #: above the mudline
    drill_floor_height_m: float  #: above mean sea level
    lower_flex_joint_stiffness_nm_rad: float = 0.0
    upper_flex_joint_stiffness_nm_rad: float = 0.0
    seawater_density_kg_m3: float = 1025.0

    def __post_init__(self) -> None:
        if not self.joints:
            raise ValueError("joints must be non-empty with positive lengths")
        try:
            for _, length in self.joints:
                _v.positive("joint length_m", length)
            _v.positive("water_depth_m", self.water_depth_m)
            _v.non_negative("lower_flex_joint_height_m", self.lower_flex_joint_height_m)
            _v.non_negative("drill_floor_height_m", self.drill_floor_height_m)
            _v.non_negative("lower_flex_joint_stiffness_nm_rad", self.lower_flex_joint_stiffness_nm_rad)
            _v.non_negative("upper_flex_joint_stiffness_nm_rad", self.upper_flex_joint_stiffness_nm_rad)
            _v.positive("seawater_density_kg_m3", self.seawater_density_kg_m3)
        except TypeError as exc:
            raise ValueError(str(exc)) from None
        if not math.isfinite(self.length_m):
            raise ValueError("the total riser length must be finite")
        if self.waterline_z_m <= 0:
            raise ValueError("the lower flex joint must sit below mean sea level")
        if self.length_m <= self.waterline_z_m:
            raise ValueError("the riser must reach above mean sea level")

    @property
    def length_m(self) -> float:
        return sum(length for _, length in self.joints)

    @property
    def waterline_z_m(self) -> float:
        return self.water_depth_m - self.lower_flex_joint_height_m

    def joint_at(self, z_m: float) -> JointType:
        top = 0.0
        for joint, length in self.joints:
            top += length
            if z_m <= top:
                return joint
        return self.joints[-1][0]


@dataclass(frozen=True)
class CurrentProfileShape:
    """Current speed divided by surface speed, against depth below sea level."""

    name: str
    depths_m: tuple[float, ...]
    ratios: tuple[float, ...]

    def __post_init__(self) -> None:
        if len(self.depths_m) != len(self.ratios) or len(self.depths_m) < 2:
            raise ValueError("depths_m and ratios must have the same length (>= 2)")
        # F45 (#7102): a NaN depth passed the ``b <= a`` test and gave NaN ratios.
        try:
            for name, values in (("depths_m", self.depths_m), ("ratios", self.ratios)):
                if _v.finite_values(name, list(values)).ndim != 1:
                    raise ValueError(f"{name} must be one-dimensional")
        except TypeError as exc:
            raise ValueError(str(exc)) from None
        if any(b <= a for a, b in zip(self.depths_m, self.depths_m[1:])):
            raise ValueError("depths_m must increase")

    def ratio(self, depth_m: float) -> float:
        return 0.0 if depth_m < 0 else float(np.interp(depth_m, self.depths_m, self.ratios))


@dataclass(frozen=True)
class Conductor:
    outer_diameter_m: float
    wall_thickness_m: float
    smys_pa: float
    soil_modulus_n_m2: float
    youngs_modulus_pa: float = 207.0e9

    @property
    def second_moment_m4(self) -> float:
        inner = self.outer_diameter_m - 2.0 * self.wall_thickness_m
        return math.pi / 64.0 * (self.outer_diameter_m**4 - inner**4)

    @property
    def ei_nm2(self) -> float:
        return self.youngs_modulus_pa * self.second_moment_m4

    @property
    def yield_moment_nm(self) -> float:
        return self.smys_pa * self.second_moment_m4 / (self.outer_diameter_m / 2.0)


@dataclass(frozen=True)
class OperatingCriteria:
    """Limits for one operating condition. The caller supplies every value."""

    name: str
    mean_angle_limit_deg: float
    max_angle_limit_deg: float
    stress_fraction_of_yield: float
    conductor_fraction_of_yield: float
    stroke_limit_m: float  #: usable stroke-out from the mean setting
    wave_angle_allowance_deg: float = 0.0
    heave_allowance_m: float = 0.0  #: heave amplitude plus tide

    def __post_init__(self) -> None:
        for name in ("mean_angle_limit_deg", "max_angle_limit_deg", "stress_fraction_of_yield",
                     "conductor_fraction_of_yield", "stroke_limit_m"):
            _v.positive(name, getattr(self, name))
        for name in ("wave_angle_allowance_deg", "heave_allowance_m"):
            _v.non_negative(name, getattr(self, name))


@dataclass(frozen=True)
class MinimumTension:
    """Static tension budget (forces in N)."""

    steel_weight_n: float
    foam_lift_n: float
    mud_term_n: float
    slip_ring_minimum_n: float
    vertical_minimum_n: float  #: at the ring, with all tensioners working
    setting_minimum_n: float


def minimum_tension(
    string: RiserString,
    mud_density_kg_m3: float,
    *,
    tensioners: int,
    failed: int,
    reduction_factor: float,
    weight_factor: float = 1.05,
    buoyancy_factor: float = 0.96,
) -> MinimumTension:
    """ABS 2017 Eqs. (3.1) and (3.2), taken at the lower flex joint.

    Eq. (3.1) is the wire-rope form. Direct-acting cylinders need the extra rod
    and ring terms of Eq. (3.3), which depend on rig data.
    """
    for name, count in (("tensioners", tensioners), ("failed", failed)):
        if isinstance(count, (bool, np.bool_)) or not isinstance(count, (int, np.integer)):
            raise ValueError(f"{name} must be a whole number, got {count!r}")
    if not 0 <= failed < tensioners:
        raise ValueError("failed must be at least 0 and less than tensioners")
    try:
        mud_density_kg_m3 = _v.non_negative("mud_density_kg_m3", mud_density_kg_m3)
        reduction_factor = _v.positive("reduction_factor", reduction_factor)
        weight_factor = _v.positive("weight_factor", weight_factor)
        buoyancy_factor = _v.non_negative("buoyancy_factor", buoyancy_factor)
    except TypeError as exc:
        raise ValueError(str(exc)) from None
    if reduction_factor > 1:
        raise ValueError("reduction_factor must be in (0, 1]")
    rho_w = string.seawater_density_kg_m3
    steel = foam = 0.0
    z0 = 0.0
    for joint, length in string.joints:
        wet = max(0.0, min(z0 + length, string.waterline_z_m) - z0)
        submerged = joint.steel_weight_in_water_n_m(rho_w)
        steel += submerged * wet + joint.dry_mass_kg_m * G * (length - wet)
        foam += joint.foam_lift_fraction * submerged * wet
        z0 += length
    joint = string.joints[0][0]
    bore = joint.bore_area_m2 + joint.auxiliary_bore_area_m2
    mud_head = string.waterline_z_m + string.drill_floor_height_m
    mud = bore * G * (mud_density_kg_m3 * mud_head - rho_w * string.waterline_z_m)
    ring = steel * weight_factor - foam * buoyancy_factor + mud
    vertical = ring * tensioners / (tensioners - failed)
    budget = (steel, foam, mud, ring, vertical, vertical / reduction_factor)
    if not all(math.isfinite(value) for value in budget):
        raise ValueError("the tension budget is not finite for these inputs")
    return MinimumTension(*budget)


@dataclass(frozen=True)
class ResponseState:
    """Response at one offset and one surface current."""

    offset_m: float
    surface_current_m_s: float
    lower_angle_deg: float
    upper_angle_deg: float
    stroke_out_m: float
    shear_on_stack_n: float
    conductor_moment_nm: float
    max_stress_pa: float
    stress_ratio: float  #: largest von Mises stress over yield
    small_angle_valid: bool


class RiserModel:
    """Riser at one top tension and mud weight, with its two unit solutions."""

    def __init__(
        self,
        string: RiserString,
        current: CurrentProfileShape,
        *,
        top_tension_n: float,
        mud_density_kg_m3: float,
        conductor: Optional[Conductor] = None,
        element_m: float = 5.0,
        end_element_m: float = 1.0,
        end_zone_m: float = 60.0,
    ) -> None:
        self.string = string
        self.current = current
        self.conductor = conductor
        self.mud_density = mud_density_kg_m3
        self.top_tension_n = top_tension_n
        self.z = self._mesh(element_m, end_element_m, end_zone_m)
        mid = 0.5 * (self.z[:-1] + self.z[1:])
        self._h = np.diff(self.z)
        self._joint = [string.joint_at(v) for v in mid]
        weight = np.array([self._apparent_weight(j, v) for j, v in zip(self._joint, mid)])
        above = np.concatenate([np.cumsum((weight * self._h)[::-1])[::-1], [0.0]])
        self.effective_tension_n = top_tension_n - above
        if self.effective_tension_n.min() <= 0:
            raise ValueError("effective tension is not positive along the whole riser")
        self._t_mid = 0.5 * (self.effective_tension_n[:-1] + self.effective_tension_n[1:])
        self._ei = np.array([j.ei_nm2 for j in self._joint])
        self._w_unit = np.array([self._unit_drag(j, v) for j, v in zip(self._joint, mid)])
        self._band = self._stiffness()
        self._unit_offset = self._solve(1.0, 0.0)
        self._unit_current = self._solve(0.0, 1.0)

    # -- set-up ---------------------------------------------------------------

    def _mesh(self, element: float, end_element: float, end_zone: float) -> np.ndarray:
        length = self.string.length_m
        zone = min(end_zone, length / 3.0)
        breaks = {0.0, zone, length - zone, length, self.string.waterline_z_m}
        z = 0.0
        for _, joint_length in self.string.joints:
            z += joint_length
            breaks.add(min(z, length))
        points = sorted(breaks)
        nodes = [0.0]
        for a, b in zip(points, points[1:]):
            if b - a < 1e-9:
                continue
            size = end_element if b <= zone + 1e-9 or a >= length - zone - 1e-9 else element
            nodes.extend(np.linspace(a, b, max(1, math.ceil((b - a) / size)) + 1)[1:])
        return np.array(nodes)

    def _apparent_weight(self, joint: JointType, z_m: float) -> float:
        rho_w = self.string.seawater_density_kg_m3
        bore = joint.bore_area_m2 + joint.auxiliary_bore_area_m2
        if z_m > self.string.waterline_z_m:
            return joint.dry_mass_kg_m * G + bore * self.mud_density * G
        steel = joint.steel_weight_in_water_n_m(rho_w)
        return steel * (1.0 - joint.foam_lift_fraction) + bore * (self.mud_density - rho_w) * G

    def _unit_drag(self, joint: JointType, z_m: float) -> float:
        """Morison drag 0.5 rho Cd D r|r| per unit surface speed squared, r = U(z)/U_s."""
        ratio = self.current.ratio(self.string.waterline_z_m - z_m)
        rho_w = self.string.seawater_density_kg_m3
        drag = 0.5 * rho_w * joint.drag_coefficient * joint.drag_diameter_m
        return drag * ratio * abs(ratio)

    def _stiffness(self) -> np.ndarray:
        """Lower-banded stiffness, two unknowns per node (deflection, slope)."""
        n = 2 * self.z.size
        band = np.zeros((4, n))
        h, ei, t = self._h, self._ei, self._t_mid
        local = np.zeros((h.size, 4, 4))
        a, b = 12 * ei / h**3 + 1.2 * t / h, 6 * ei / h**2 + t / 10
        c, d = 4 * ei / h + 2 * t * h / 15, 2 * ei / h - t * h / 30
        for (i, j), value in {
            (0, 0): a, (1, 0): b, (2, 0): -a, (3, 0): b,
            (1, 1): c, (2, 1): -b, (3, 1): d,
            (2, 2): a, (3, 2): -b, (3, 3): c,
        }.items():
            local[:, i, j] = value
        start = 2 * np.arange(h.size)
        for i in range(4):
            for j in range(i + 1):
                np.add.at(band[i - j], start + j, local[:, i, j])
        band[0, 1] += self.string.lower_flex_joint_stiffness_nm_rad
        band[0, n - 1] += self.string.upper_flex_joint_stiffness_nm_rad
        return band

    def _solve(self, offset: float, current_squared: float) -> dict:
        n = 2 * self.z.size
        h = self._h
        w = self._w_unit * current_squared
        load = np.zeros(n)
        np.add.at(load, 2 * np.arange(h.size), w * h / 2)
        np.add.at(load, 2 * np.arange(h.size) + 1, w * h**2 / 12)
        np.add.at(load, 2 * np.arange(h.size) + 2, w * h / 2)
        np.add.at(load, 2 * np.arange(h.size) + 3, -w * h**2 / 12)
        band, rhs = self._band.copy(), load.copy()
        for dof, value in ((0, 0.0), (n - 2, offset)):
            for k in range(1, 4):
                if dof + k < n:
                    rhs[dof + k] -= band[k, dof] * value
                    band[k, dof] = 0.0
                if dof - k >= 0:
                    rhs[dof - k] -= band[k, dof - k] * value
                    band[k, dof - k] = 0.0
            band[0, dof], rhs[dof] = 1.0, value
        u = solveh_banded(band, rhs, lower=True)
        y, slope = u[0::2], u[1::2]
        ei, t = self._ei, self._t_mid
        # bending moment EI y'' at both ends of each element, then nodal average
        dy = y[1:] - y[:-1]
        start = ei * (6 * dy / h**2 - (4 * slope[:-1] + 2 * slope[1:]) / h)
        end = ei * (-6 * dy / h**2 + (2 * slope[:-1] + 4 * slope[1:]) / h)
        fixed_end = w * h**2 / 12
        start, end = start + fixed_end, end + fixed_end
        moment = np.zeros_like(y)
        moment[:-1] += start
        moment[1:] += end
        moment[1:-1] /= 2.0
        # lateral force of the riser on the stack: -(reaction at the bottom node)
        a, b = 12 * ei[0] / h[0] ** 3 + 1.2 * t[0] / h[0], 6 * ei[0] / h[0] ** 2 + t[0] / 10
        reaction = a * (y[0] - y[1]) + b * (slope[0] + slope[1]) - w[0] * h[0] / 2
        return {"y": y, "slope": slope, "moment": moment, "shear": -reaction}

    # -- response -------------------------------------------------------------

    def _combine(self, key: str, offset: float, speed: float):
        return self._unit_offset[key] * offset + self._unit_current[key] * speed * abs(speed)

    def deflection(self, offset_m: float, surface_current_m_s: float) -> np.ndarray:
        return self._combine("y", offset_m, surface_current_m_s)

    def response(self, offset_m: float, surface_current_m_s: float) -> ResponseState:
        slope = self._combine("slope", offset_m, surface_current_m_s)
        shear = float(self._combine("shear", offset_m, surface_current_m_s))
        dy = np.diff(self._combine("y", offset_m, surface_current_m_s))
        stroke = float(0.5 * np.sum(dy**2 / self._h))
        stress, ratio = self._von_mises(self._combine("moment", offset_m, surface_current_m_s))
        conductor_moment = math.nan
        if self.conductor is not None:
            # Signed mudline loads: the shear over the stack height plus the
            # flex-joint moment. They can oppose each other (an up-current
            # offset), so each is applied separately; the beam-on-elastic-
            # foundation solution is linear in shear and head moment.
            joint_moment = self.string.lower_flex_joint_stiffness_nm_rad * float(slope[0])
            head_moment = shear * self.string.lower_flex_joint_height_m + joint_moment
            k = _v.positive("soil_modulus_n_m2", self.conductor.soil_modulus_n_m2)
            ei = _v.positive("ei_nm2", self.conductor.ei_nm2)
            beta = _v.positive("beta", (k / (4 * ei)) ** 0.25)
            conductor_moment = _peak_moment_nm(shear, head_moment, beta)
        return ResponseState(
            offset_m=offset_m,
            surface_current_m_s=surface_current_m_s,
            lower_angle_deg=math.degrees(float(slope[0])),
            upper_angle_deg=math.degrees(float(slope[-1])),
            stroke_out_m=stroke,
            shear_on_stack_n=shear,
            conductor_moment_nm=conductor_moment,
            max_stress_pa=stress,
            stress_ratio=ratio,
            small_angle_valid=bool(
                np.degrees(np.abs(slope)).max() <= SMALL_ANGLE_LIMIT_DEG
            ),
        )

    def _von_mises(self, moment: np.ndarray) -> tuple[float, float]:
        """Largest mid-wall von Mises stress and its ratio to yield."""
        s = self.string
        joints = self._joint + [self._joint[-1]]
        ao = np.array([math.pi / 4 * j.outer_diameter_m**2 for j in joints])
        ai = np.array([j.bore_area_m2 for j in joints])
        area = np.array([j.steel_area_m2 for j in joints])
        inertia = np.array([j.second_moment_m4 for j in joints])
        mid = np.array([(j.outer_diameter_m - j.wall_thickness_m) / 2 for j in joints])
        wall = np.array([j.wall_thickness_m for j in joints])
        smys = np.array([j.smys_pa for j in joints])
        depth = s.waterline_z_m - self.z
        pi = self.mud_density * G * (depth + s.drill_floor_height_m)
        po = s.seawater_density_kg_m3 * G * np.maximum(depth, 0.0)
        axial = (self.effective_tension_n + pi * ai - po * ao) / area
        bending = np.abs(moment) * mid / inertia
        hoop = (pi - po) * mid / wall - (pi + po) / 2
        radial = -(pi + po) / 2
        worst = np.zeros_like(axial)
        for sign in (1.0, -1.0):
            a = axial + sign * bending
            vm = np.sqrt(0.5 * ((a - hoop) ** 2 + (hoop - radial) ** 2 + (radial - a) ** 2))
            worst = np.maximum(worst, vm)
        return float(worst.max()), float((worst / smys).max())

    def utilisation(self, state: ResponseState, criteria: OperatingCriteria) -> dict[str, float]:
        """Demand over limit for each check. A check without data is NaN."""

        def angle(value: float) -> float:
            mean = abs(value)
            return max(
                mean / criteria.mean_angle_limit_deg,
                (mean + criteria.wave_angle_allowance_deg) / criteria.max_angle_limit_deg,
            )

        conductor = math.nan
        if self.conductor is not None:
            allowed = criteria.conductor_fraction_of_yield * self.conductor.yield_moment_nm
            conductor = state.conductor_moment_nm / allowed
        checks = {
            "lower_flex_joint": angle(state.lower_angle_deg),
            "upper_flex_joint": angle(state.upper_angle_deg),
            "stroke": (state.stroke_out_m + criteria.heave_allowance_m) / criteria.stroke_limit_m,
            "conductor_bending": conductor,
            "riser_stress": state.stress_ratio / criteria.stress_fraction_of_yield,
        }

        for name, value in checks.items():
            if name != "conductor_bending" or self.conductor is not None:
                _v.finite(name, value)
        return checks

    def offset_window(
        self,
        surface_current_m_s: float,
        criteria: OperatingCriteria,
        offsets_m: Sequence[float],
    ) -> Optional["OffsetWindow"]:
        """Widest run of offsets inside every limit, or ``None`` if there is none.

        Offsets outside the small-angle range count as not acceptable. An edge
        that coincides with the end of the sweep has the limit name ``"sweep"``.
        """
        offsets = np.asarray(offsets_m, dtype=float)
        if offsets.size < 2 or np.any(np.diff(offsets) <= 0):
            raise ValueError("offsets_m must increase and hold at least two values")
        worst = np.empty(offsets.size)
        names = []
        for i, offset in enumerate(offsets):
            state = self.response(float(offset), surface_current_m_s)
            use = self.utilisation(state, criteria)
            name = max(use, key=lambda k: -math.inf if math.isnan(use[k]) else use[k])
            worst[i] = use[name]
            names.append(name)
            if not state.small_angle_valid and worst[i] <= 1.0:
                worst[i], names[-1] = math.inf, "small_angle_range"
        good = worst <= 1.0
        if not good.any():
            i = int(np.argmin(worst))
            return None if not np.isfinite(worst[i]) else OffsetWindow(
                None, None, names[i], names[i], float(worst[i]))
        edges = np.flatnonzero(np.diff(np.concatenate([[0], good.astype(int), [0]])))
        runs = list(zip(edges[0::2], edges[1::2] - 1))
        lo, hi = max(runs, key=lambda r: offsets[r[1]] - offsets[r[0]])

        def edge(inside: int, outside: int) -> tuple[float, str]:
            if not 0 <= outside < offsets.size:
                return float(offsets[inside]), "sweep"
            if not np.isfinite(worst[outside]):
                return float(offsets[inside]), names[outside]
            f = (1.0 - worst[inside]) / (worst[outside] - worst[inside])
            return float(offsets[inside] + f * (offsets[outside] - offsets[inside])), names[outside]

        low, low_name = edge(lo, lo - 1)
        high, high_name = edge(hi, hi + 1)
        return OffsetWindow(low, high, low_name, high_name, float(worst[lo : hi + 1].min()))

    # -- current-induced vibration indicator ------------------------------------

    def natural_period_s(self, mode: int, added_mass_coefficient: float = 1.0) -> float:
        """Transverse period of ``mode`` for a string with varying tension (WKB)."""
        rho_w = self.string.seawater_density_kg_m3
        mass = np.array([
            j.dry_mass_kg_m
            + _foam_mass(j, rho_w)
            + self.mud_density * (j.bore_area_m2 + j.auxiliary_bore_area_m2)
            + added_mass_coefficient * rho_w * math.pi / 4 * j.drag_diameter_m**2
            for j in self._joint
        ])
        return float(2.0 * np.sum(self._h * np.sqrt(mass / self._t_mid)) / mode)


def _foam_mass(joint: JointType, water_density: float, foam_density: float = 500.0) -> float:
    """Dry foam mass per metre that gives the stated net lift (assumed foam density)."""
    lift = joint.foam_lift_fraction * joint.steel_weight_in_water_n_m(water_density) / G
    return lift * foam_density / (water_density - foam_density)


@dataclass(frozen=True)
class OffsetWindow:
    """Acceptable offsets. ``low_m`` and ``high_m`` are ``None`` when none exist."""

    low_m: Optional[float]
    high_m: Optional[float]
    low_limit: str
    high_limit: str
    best_utilisation: float

    @property
    def exists(self) -> bool:
        return self.low_m is not None


def shedding_frequency_hz(speed_m_s: float, diameter_m: float, strouhal: float = 0.2) -> float:
    """Vortex shedding frequency St U / D. The Strouhal number is an input.

    Speed [m/s] >= 0, diameter [m] > 0 and the Strouhal number > 0 are finite
    real scalars; booleans, text and a result that overflows raise ValueError.
    """
    try:
        speed = _v.non_negative("speed_m_s", speed_m_s)
        diameter = _v.positive("diameter_m", diameter_m)
        st = _v.positive("strouhal", strouhal)
    except TypeError as exc:
        raise ValueError(str(exc)) from None
    frequency = st * speed / diameter
    if not math.isfinite(frequency):
        raise ValueError("shedding frequency is not finite for these inputs")
    return frequency
