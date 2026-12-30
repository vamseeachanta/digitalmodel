"""S-lay of a pipe with a rigid in-line structure (ILS): static strain at its ends.

The structure is moved from the firing line to the seabed. Each position is a
separate static solution at constant lay tension. Reported bending strains are
the outer-fibre values in the pipe at the two structure ends.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, replace

import numpy as np

from digitalmodel.installation.pipelay.ils.beam import (
    BeamConvergenceError,
    BeamMesh,
    BeamState,
    StaticBeam,
    Supports,
)
from digitalmodel.installation.pipelay.ils.closed_form import LayLine, lay_line
from digitalmodel.installation.pipelay.ils.section import PipeSection

RIGID_FACTOR = 2000.0  # structure body bending stiffness over pipe stiffness
BODY_ELEMENT_M = 0.25  # contact with the stinger is checked at these points
# Contact stiffness when the stinger ends: a pipe hanging on a harder nose does
# not settle reliably. Costs up to 10 % of strain for a very short structure.
TIP_CONTACT_STIFFNESS = 2.0e8
END_ELEMENT_M = 0.1  # length over which the end rotation is concentrated
# Each solution slides along a stiff curved contact, so it is found on a softer
# contact first. Shares of the contact stiffness; the last one is the model.
_CONTACT_STAGES = (0.001, 0.01, 0.1, 1.0)
# Fallback for a heavy structure: shares of its weight, added in steps.
_WEIGHT_STEPS = (0.0, 0.1, 0.2, 0.35, 0.5, 0.65, 0.8, 0.9, 1.0)


@dataclass(frozen=True)
class InLineStructure:
    """Rigid body in the pipe string; weight is submerged and net of buoyancy aids."""

    length_m: float
    submerged_weight_n: float
    end_rotational_stiffness_nm_per_rad: float

    def __post_init__(self) -> None:
        for name in ("length_m", "end_rotational_stiffness_nm_per_rad"):
            value = getattr(self, name)
            if not math.isfinite(value) or value <= 0:
                raise ValueError(f"{name} must be finite and positive")
        if not math.isfinite(self.submerged_weight_n) or self.submerged_weight_n < 0:
            raise ValueError("submerged_weight_n must be finite and not negative")
        if self.length_m <= 4 * END_ELEMENT_M:
            raise ValueError(f"length_m must exceed {4 * END_ELEMENT_M} m")


@dataclass(frozen=True)
class SlayCase:
    """One S-lay configuration in m, N, Pa."""

    section: PipeSection
    submerged_weight_n_per_m: float
    water_depth_m: float
    firing_line_height_m: float  # pipe centreline above the sea surface
    stinger_radius_m: float
    tension_n: float
    structure: InLineStructure | None = None
    stinger_exit_angle_deg: float | None = None  # None: stinger longer than needed
    roller_spacing_m: float | None = None  # None: continuous support
    weight_in_air_n_per_m: float | None = None  # None: submerged weight throughout
    seabed_stiffness_n_per_m2: float = 2.0e5

    def __post_init__(self) -> None:
        for name in ("submerged_weight_n_per_m", "water_depth_m", "stinger_radius_m",
                     "tension_n", "seabed_stiffness_n_per_m2"):
            value = getattr(self, name)
            if not math.isfinite(value) or value <= 0:
                raise ValueError(f"{name} must be finite and positive")
        if not math.isfinite(self.firing_line_height_m) or self.firing_line_height_m < 0:
            raise ValueError("firing_line_height_m must be finite and not negative")
        if self.stinger_exit_angle_deg is not None and not 0 < self.stinger_exit_angle_deg < 90:
            raise ValueError("stinger_exit_angle_deg must be between 0 and 90")
        if self.roller_spacing_m is not None and not self.roller_spacing_m > 0:
            raise ValueError("roller_spacing_m must be positive")
        if (self.weight_in_air_n_per_m is not None
                and not self.weight_in_air_n_per_m >= self.submerged_weight_n_per_m):
            raise ValueError("weight_in_air_n_per_m must not be below the submerged weight")

    @property
    def top_height_m(self) -> float:
        return self.water_depth_m + self.firing_line_height_m

    def line(self) -> LayLine:
        air = self.weight_in_air_n_per_m or self.submerged_weight_n_per_m
        extra = (air - self.submerged_weight_n_per_m) * self.firing_line_height_m
        return lay_line(tension_n=self.tension_n - extra, top_height_m=self.top_height_m,
                        submerged_weight_n_per_m=self.submerged_weight_n_per_m,
                        stinger_radius_m=self.stinger_radius_m)


@dataclass(frozen=True)
class PositionResult:
    """Structure centre measured along the pipe from the start of the stinger."""

    position_m: float
    centre_x_m: float
    centre_height_m: float
    hog_strain: float  # largest hogging bending strain at either end, >= 0
    sag_strain: float
    lift_off_angle_deg: float
    iterations: int


@dataclass(frozen=True)
class SweepResult:
    """Envelope over all structure positions, with the pipe-only reference."""

    pipe_hog_strain: float
    pipe_sag_strain: float
    pipe_lift_off_angle_deg: float
    ils_hog_strain: float
    ils_sag_strain: float
    hog_position_m: float
    sag_position_m: float
    sag_centre_height_m: float
    max_lift_off_angle_deg: float
    line: LayLine
    positions: tuple[PositionResult, ...]


class SlayModel:
    """Solve a case with or without the structure at a given position."""

    def __init__(self, case: SlayCase, *, fine_m: float = 0.5, coarse_m: float = 4.0) -> None:
        for name, step in (("fine_m", fine_m), ("coarse_m", coarse_m)):
            if not math.isfinite(step) or step <= 0:
                raise ValueError(f"{name} must be finite and positive")
        self.case = case
        self.line = case.line()
        pipe, line = case.section, self.line
        self.bending_length = math.sqrt(pipe.bending_stiffness_nm2 / line.horizontal_tension_n)
        ils = case.structure.length_m if case.structure else 0.0
        self.fine, self.coarse = fine_m, coarse_m
        margin = max(8 * self.bending_length, 60.0) + 3 * ils
        self.deck = margin
        self.arc = line.lift_off_angle_rad * case.stinger_radius_m
        self.touchdown = self.arc + line.suspended_length_m
        self.total = self.deck + self.touchdown + margin + 20.0
        self.supports = Supports(case.top_height_m, case.stinger_radius_m, math.radians(89.0),
                                 case.roller_spacing_m,
                                 seabed_stiffness_n_per_m2=case.seabed_stiffness_n_per_m2,
                                 water_depth_m=case.water_depth_m)
        if case.stinger_exit_angle_deg is not None:
            self.supports = replace(
                self.supports, exit_angle_rad=math.radians(case.stinger_exit_angle_deg),
                stinger_stiffness_n_per_m2=TIP_CONTACT_STIFFNESS)
        self._pipe_state: tuple[np.ndarray, BeamState] | None = None
        self._last: tuple[np.ndarray, BeamState] | None = None

    # -- geometry -------------------------------------------------------------------

    def _guess(self, s: np.ndarray) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """Arc and natural catenary through the mesh points; s from the stinger start."""
        r, phi, a = self.case.stinger_radius_m, self.line.lift_off_angle_rad, \
            self.line.catenary_parameter_m
        top = self.case.top_height_m
        psi = np.clip(s / r, 0, phi)
        x = np.where(s < 0, s, r * np.sin(psi))
        y = top - r * (1 - np.cos(psi))
        theta = -psi
        free = s > self.arc
        left = np.clip(self.touchdown - s, 0, None)  # length to touchdown
        x_td = r * math.sin(phi) + self.line.layback_m
        x = np.where(free, x_td - a * np.arcsinh(left / a), x)
        y = np.where(free, np.sqrt(a * a + left**2) - a, y)
        theta = np.where(free, -np.arctan(left / a), theta)
        x = np.where(s > self.touchdown, x_td + s - self.touchdown, x)
        return x, y, theta

    def _mesh(self, centre: float | None, weight_fraction: float = 1.0) -> BeamMesh:
        """Fine near the structure and the two ends of the suspended length."""
        case, ils = self.case, self.case.structure
        marks = [0.0, self.arc, self.touchdown]
        tip = (None if case.stinger_exit_angle_deg is None
               else math.radians(case.stinger_exit_angle_deg) * case.stinger_radius_m)
        edges: list[float] = []
        if centre is not None and ils is not None:
            half = ils.length_m / 2
            inner = np.linspace(-half + END_ELEMENT_M, half - END_ELEMENT_M,
                                max(5, math.ceil(ils.length_m / BODY_ELEMENT_M) + 1))
            edges = [centre - half, *(centre + inner), centre + half]
        lo, hi = -self.deck, self.total - self.deck

        def size(s: float) -> float:
            h = self.coarse
            for m in marks:
                h = min(h, 2 * self.fine + 0.10 * max(0.0, abs(s - m) - self.bending_length))
            for e in edges[:1] + edges[-1:]:
                h = min(h, self.fine / 2 + 0.08 * abs(s - e))
            # A discrete support needs several nodes wherever the pipe may slide.
            if case.roller_spacing_m is not None and -5 < s < self.arc + 20:
                h = min(h, self.fine / 2)
            if tip is not None:
                h = min(h, self.fine / 4 + 0.10 * max(0.0, abs(s - tip) - 5.0))
            return h

        def march(a: float, b: float) -> list[float]:
            pts = [a]
            while pts[-1] < b:
                here = pts[-1]
                following = here + min(size(here), size(here + size(here)))
                if not following > here:
                    raise ValueError("Mesh step does not advance")
                pts.append(following)
            scale = (b - a) / (pts[-1] - a)
            return [a + (p - a) * scale for p in pts]

        if edges:
            nodes = march(lo, edges[0])[:-1] + edges + march(edges[-1], hi)[1:]
        else:
            nodes = march(lo, hi)
        s = np.asarray(nodes)
        n = s.size - 1
        ei, weight = np.zeros(n), np.full(n, case.submerged_weight_n_per_m)
        ea = np.full(n, case.section.axial_stiffness_n)
        if edges:
            i0 = len(nodes) - len(march(edges[-1], hi)) - len(edges) + 1
            i1 = i0 + len(edges) - 1
            ei[i0:i1] = RIGID_FACTOR * case.section.bending_stiffness_nm2
            spring = ils.end_rotational_stiffness_nm_per_rad * END_ELEMENT_M
            ei[i0] = ei[i1 - 1] = min(spring, ei[i0])
            weight[i0:i1] = weight_fraction * ils.submerged_weight_n / ils.length_m
            ea[i0:i1] *= 10
            self._ends = (i0, i1)
        air = case.weight_in_air_n_per_m
        emerged = 0.0 if air is None else air - case.submerged_weight_n_per_m
        return BeamMesh(s, ei, weight, ea, emerged)

    # -- solutions ------------------------------------------------------------------

    def solve(self, centre: float | None = None) -> tuple[BeamMesh, BeamState]:
        """Static solution; ``centre`` is the structure position, None for pipe only."""
        starts = [st for st in (self._last, self._pipe_state) if st is not None] + [None]
        error: BeamConvergenceError | None = None
        for start in starts:
            try:
                mesh, state = self._attempt(centre, 1.0, start)
                break
            except BeamConvergenceError as exc:
                error = exc
        else:
            if centre is None:
                raise error
            # A heavy structure can move the pipe far: add its weight in steps.
            start = self._pipe_state
            for fraction in _WEIGHT_STEPS:
                mesh, state = start = self._attempt(centre, fraction, start)
        if centre is None:
            self._pipe_state = (mesh.s, state)
        self._last = (mesh.s, state)
        return mesh, state

    def _attempt(self, centre: float | None, fraction: float, start) -> tuple:
        """One solution from a previous state, or from the closed form."""
        mesh = self._mesh(centre, fraction)
        if start is None:
            guess = self._guess(mesh.s)
        else:
            s0, st = start
            s0 = s0 if isinstance(s0, np.ndarray) else s0.s
            guess = tuple(np.interp(mesh.s, s0, v) for v in (st.x, st.y, st.theta))
        iterations = 0
        for share in _CONTACT_STAGES:
            supports = replace(
                self.supports,
                stinger_stiffness_n_per_m2=share * self.supports.stinger_stiffness_n_per_m2,
                roller_stiffness_n_per_m=share * self.supports.roller_stiffness_n_per_m)
            beam = StaticBeam(self.case.section, mesh, supports, self.case.tension_n)
            state = beam.solve(*guess)
            iterations += state.iterations
            guess = state.x, state.y, state.theta
        state.iterations = iterations
        return mesh, state

    def strains(self, state: BeamState) -> np.ndarray:
        """Bending strain at each node of a pipe-only solution, sagging positive."""
        m = np.concatenate([state.moment_start, state.moment_end[-1:]])
        return self.case.section.bending_strain(self.case.section.curvature(m))

    def _lift_off_deg(self, state: BeamState) -> float:
        on_arc = state.stinger_contact > 0
        if not on_arc.any():
            return 0.0
        i = np.flatnonzero(on_arc)[-1]
        yc = self.case.top_height_m - self.case.stinger_radius_m
        return math.degrees(math.atan2(state.x[i], state.y[i] - yc))

    def position(self, centre: float) -> PositionResult:
        if self.case.structure is None:
            raise ValueError("position needs an in-line structure")
        if centre is None or not math.isfinite(centre):
            raise ValueError("centre must be finite")
        _, state = self.solve(centre)
        i0, i1 = self._ends
        section = self.case.section
        # Pipe side of each end: end moment before, start moment after the structure.
        strain = section.bending_strain(section.curvature(
            np.array([state.moment_end[i0 - 1], state.moment_start[i1]])))
        mid = (i0 + i1) // 2
        return PositionResult(centre, float(state.x[mid]), float(state.y[mid]),
                              max(0.0, float(-strain.min())), max(0.0, float(strain.max())),
                              self._lift_off_deg(state), state.iterations)

    def sweep(self, *, points_per_bending_length: float = 8.0, sagbend_points: int = 12,
              refinements: int = 6) -> SweepResult:
        """Move the structure from the stinger to the seabed and envelope the strains.

        The overbend strain peaks just before the pipe ahead of the structure
        loses its landing point on the stinger, a cusp about half a bending
        length wide; the grid is dense there and both maxima are bisected.
        """
        if self.case.structure is None:
            raise ValueError("a sweep needs an in-line structure")
        if (isinstance(sagbend_points, bool) or not isinstance(sagbend_points, (int, np.integer))
                or sagbend_points <= 0):
            raise ValueError("sagbend_points must be a positive integer")
        _, state = self.solve(None)
        bare = self.strains(state)
        angle = self._lift_off_deg(state)
        half, lam = self.case.structure.length_m / 2, self.bending_length
        lift = math.radians(angle) * self.case.stinger_radius_m
        start = max(-half, lift - half - 3 * lam)
        reach = lift + half + lam / 2
        count = math.ceil((reach - start) / lam * points_per_bending_length) + 1
        grid = np.concatenate([[start / 2] if start > 0 else [],
                               np.linspace(start, reach, count),
                               np.linspace(reach, self.touchdown + half + lam,
                                           sagbend_points + 1)[1:]])
        found = [self.position(float(c)) for c in grid]
        for key in ("hog_strain", "sag_strain"):
            for _ in range(refinements):
                found.sort(key=lambda p: p.position_m)
                i = max(range(len(found)), key=lambda j: getattr(found[j], key))
                for j in (i - 1, i + 1):
                    if 0 <= j < len(found):
                        self._last = None
                        found.append(self.position(
                            (found[i].position_m + found[j].position_m) / 2))
        found.sort(key=lambda p: p.position_m)
        hog = max(found, key=lambda p: p.hog_strain)
        sag = max(found, key=lambda p: p.sag_strain)
        return SweepResult(float(-bare.min()), float(bare.max()), angle,
                           hog.hog_strain, sag.sag_strain, hog.position_m, sag.position_m,
                           sag.centre_height_m,
                           max(angle, *(p.lift_off_angle_deg for p in found)),
                           self.line, tuple(found))
