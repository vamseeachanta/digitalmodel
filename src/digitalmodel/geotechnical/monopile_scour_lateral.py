"""Monopile lateral response with and without scour, on the p-y chain (#5832).

Benchmark: Shen et al. (2023), "Numerical Study on Lateral Response of
Offshore Monopile in Sand under Local Scouring Conditions", J. Mar. Sci. Eng.
11(1), 183, doi 10.3390/jmse11010183 (CC BY 4.0). The D = 3 m case: Tables
2-4 and Fig. 5b give the soil, pile and scour hole; Figs. 6, 7 and 14 give
the published response. Inputs and digitised results are recorded in
``data/geotechnical/benchmarks/shen2023_monopile_scour.yaml``.

Chain: API sand p-y backbones from ``lateral_soil_response`` (public API sand
notes), sampled into ``py_curves.Curve`` and solved with
``py_curves.solve_lateral_pile``. Scour removes the springs above the scour
base and replaces depth in each backbone by the equivalent depth
sigma'v / gamma', where sigma'v is from
``scour.post_scour_vertical_stress_kpa``.

Units: m, kN, kPa, kN/m3, EI in kN m2, rotation in rad.
Not modelled: base shear and moment at the toe, pile-soil gapping, soil
stress history, cyclic loading. Design acceptance is NOT_EVALUATED.
"""

from __future__ import annotations

from dataclasses import dataclass, replace
import math
import numbers

import numpy as np

from digitalmodel.common import validate
from digitalmodel.geotechnical.lateral_soil_response import SandPoint, sand_resistance_n_per_m
from digitalmodel.geotechnical.py_curves import Curve, solve_lateral_pile
from digitalmodel.geotechnical.scour import post_scour_vertical_stress_kpa


def reese_sand_coefficients(friction_angle_deg: float, k0: float) -> tuple[float, float, float]:
    """Return (C1, C2, C3) from the closed-form wedge and flow equations.

    Reese, Cox and Koop (1974), OTC 2080: shallow wedge
    pst = (C1 H + C2 D) gamma' H and deep flow psd = C3 D gamma' H, with
    alpha = phi/2, beta = 45 + phi/2, Ka = tan^2(45 - phi/2). These are the
    equations behind the API RP 2A sand chart; chart conformance is
    NOT_EVALUATED.
    """
    for name, value in (("friction angle", friction_angle_deg), ("k0", k0)):
        if isinstance(value, bool) or not isinstance(value, numbers.Real):
            raise ValueError(f"{name} must be a real number")
    if not math.isfinite(friction_angle_deg) or not 0 < friction_angle_deg < 90:
        raise ValueError("friction angle must be in (0, 90) degrees")
    if not math.isfinite(k0) or k0 < 0:
        raise ValueError("k0 must be finite and nonnegative")
    phi = math.radians(friction_angle_deg)
    alpha = phi / 2
    beta = math.radians(45) + phi / 2
    ka = math.tan(math.radians(45) - phi / 2) ** 2
    tb, tbp = math.tan(beta), math.tan(beta - phi)
    c1 = (k0 * math.tan(phi) * math.sin(beta) / (tbp * math.cos(alpha))
          + tb ** 2 * math.tan(alpha) / tbp
          + k0 * tb * (math.tan(phi) * math.sin(beta) - math.tan(alpha)))
    c2 = tb / tbp - ka
    c3 = ka * (tb ** 8 - 1) + k0 * math.tan(phi) * tb ** 4
    return c1, c2, c3


@dataclass(frozen=True)
class MonopileScourCase:
    """Pile, soil and scour inputs. Elevations are depths below the pile head."""

    diameter_m: float
    embedded_length_m: float
    head_above_mudline_m: float
    ei_kn_m2: float
    effective_unit_weight_kn_m3: float
    friction_angle_deg: float
    k0: float
    subgrade_modulus_kn_m3: float
    scour_depth_m: float = 0.0
    scour_top_width_m: float | None = None
    mesh_m: float = 0.1

    @property
    def length_m(self) -> float:
        return self.head_above_mudline_m + self.embedded_length_m

    @property
    def soil_top_m(self) -> float:
        """Depth below the head of the soil surface at the pile face."""
        return self.head_above_mudline_m + self.scour_depth_m


# Shen et al. (2023): Table 2 (soil), Table 3 (D = 3 m pile), Table 4 and
# Fig. 5b (h = D above the original seabed, Sd = 1.5D, Sw = 6 m).
# EI = Ep' pi D^4 / 64 with the equivalent solid-section modulus 21.5 GPa.
# k: dense sand below the water table, 125 lb/in3 (Reese et al. 1974 value
# as republished); not given by Shen et al., see the sensitivity runs.
SHEN_D3 = MonopileScourCase(
    diameter_m=3.0,
    embedded_length_m=24.0,
    head_above_mudline_m=3.0,
    ei_kn_m2=21.5e6 * math.pi * 3.0 ** 4 / 64,
    effective_unit_weight_kn_m3=10.4,
    friction_angle_deg=39.0,
    k0=0.4,
    subgrade_modulus_kn_m3=125 * 4.4482216152605 / 0.0254 ** 3 / 1000,
)

_ZERO = Curve((0.0, 1.0), (0.0, 0.0), "kN/m", True)
_GRID = (0.0,) + tuple(1e-5 * 10 ** (i / 20) for i in range(0, 121))  # 1e-5 m to 10 m


def _intervals(case: MonopileScourCase) -> int:
    try:
        spacing = validate.positive("mesh_m", case.mesh_m)
        validate.non_negative("head_above_mudline_m", case.head_above_mudline_m)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if not 0 <= case.scour_depth_m < case.embedded_length_m:
        raise ValueError("scour_depth_m must leave embedded soil below the surface")
    count = round(case.length_m / spacing)
    if count < 2:
        raise ValueError("mesh_m must allow at least two intervals")
    return count


def equivalent_depths(case: MonopileScourCase) -> tuple[tuple[float, float], ...]:
    """Return (depth below head, equivalent depth) for each mesh node in soil."""
    n = _intervals(case)
    out = []
    for i in range(n + 1):
        z = i * case.length_m / n
        local = z - case.soil_top_m
        if local < -1e-9:
            continue
        local = max(local, 0.0)
        stress = post_scour_vertical_stress_kpa(
            depth_below_scour_base_m=local,
            effective_unit_weight_kn_m3=case.effective_unit_weight_kn_m3,
            scour_depth_m=case.scour_depth_m,
            pile_diameter_m=case.diameter_m,
            top_width_m=case.scour_top_width_m,
        )
        out.append((z, stress / case.effective_unit_weight_kn_m3))
    return tuple(out)


@dataclass(frozen=True)
class _Mesh:
    case: MonopileScourCase
    depths: tuple[float, ...]
    curves: tuple[Curve, ...]

    def __iter__(self):
        # Keep depths, curves = build_curves(case) available to callers.
        yield self.depths
        yield self.curves


def build_curves(case: MonopileScourCase) -> _Mesh:
    """Uniform mesh from the head and an API sand curve (kN/m) at each soil node."""
    n = _intervals(case)
    depths = tuple(i * case.length_m / n for i in range(n + 1))
    c1, c2, c3 = reese_sand_coefficients(case.friction_angle_deg, case.k0)
    equivalent = dict(equivalent_depths(case))
    curves = []
    for z in depths:
        h = equivalent.get(z, 0.0)
        if h <= 0:
            curves.append(_ZERO)
            continue
        point = SandPoint(h, case.diameter_m, case.effective_unit_weight_kn_m3 * 1000,
                          c1, c2, c3, case.subgrade_modulus_kn_m3 * 1000)
        p = tuple(sand_resistance_n_per_m(point, y, cyclic=False) / 1000 for y in _GRID)
        curves.append(Curve(_GRID, p, "kN/m", True))
    return _Mesh(case, depths, tuple(curves))


@dataclass(frozen=True)
class HeadLoadResult:
    head_force_kn: float
    head_displacement_m: float
    soil_top_displacement_m: float
    soil_top_rotation_rad: float
    original_mudline_rotation_rad: float
    max_shear_kn: float
    min_shear_kn: float
    min_shear_depth_m: float
    max_moment_kn_m: float


def _rotation(depths, y, z):
    """Interpolate nodal rotations at the requested elevation."""
    slopes = np.gradient(y, depths[1] - depths[0], edge_order=2)
    return float(np.interp(z, depths, -slopes))


def solve_head_load(case: MonopileScourCase, head_force_kn: float, *, mesh=None) -> HeadLoadResult:
    """Solve one static head load and extract the three checks."""
    if mesh is None:
        mesh = build_curves(case)
    elif not isinstance(mesh, _Mesh) or mesh.case != case:
        raise ValueError("mesh must be built for this pile, soil and scour case")
    depths, curves = mesh
    for relaxation in (1.0, 0.5, 0.25):
        # Secant iteration can cycle on stiff backbones; damping is a
        # numerical control only and does not change the converged answer.
        try:
            result = solve_lateral_pile(
                depths_m=depths, ei_kn_m2=case.ei_kn_m2, curves=curves,
                head_shear_kn=head_force_kn, displacement_tolerance_m=1e-6,
                force_tolerance_kn=max(1e-5 * abs(head_force_kn), 1e-3),
                max_iterations=500, relaxation=relaxation,
            )
            break
        except RuntimeError:
            if relaxation == 0.25:
                raise
    h = depths[1] - depths[0]
    w = [h] * len(depths)
    w[0] = w[-1] = h / 2
    # Statics from the head down with the lumped nodal soil forces:
    # shear[i] acts on the segment between node i and node i+1;
    # moment[i] is the section moment at node i.
    shear, moment, v, m = [], [0.0], head_force_kn, 0.0
    for p, wi in zip(result.soil_reaction_kn_m[:-1], w[:-1]):
        v -= p * wi
        m += v * h
        shear.append(v)
        moment.append(m)
    shear_all = [head_force_kn] + shear
    i_min = min(range(len(shear)), key=shear.__getitem__)
    y = result.displacements_m
    return HeadLoadResult(
        head_force_kn=head_force_kn,
        head_displacement_m=y[0],
        soil_top_displacement_m=float(np.interp(case.soil_top_m, depths, y)),
        soil_top_rotation_rad=_rotation(depths, y, case.soil_top_m),
        original_mudline_rotation_rad=_rotation(depths, y, case.head_above_mudline_m),
        max_shear_kn=max(shear_all),
        min_shear_kn=shear[i_min],
        min_shear_depth_m=0.5 * (depths[i_min] + depths[i_min + 1]),
        max_moment_kn_m=max(moment, key=abs),
    )


def response_at_head_displacements(
    case: MonopileScourCase, targets_m: tuple[float, ...], *, tolerance_m: float = 1e-4,
) -> tuple[HeadLoadResult, ...]:
    """Find the head force giving each head displacement (bracketed search).

    A force beyond the pile's lateral capacity has no static solution; the
    search treats it as an upper bracket. Displacement control in the source
    analysis maps to force control here because the backbones do not soften.
    """
    mesh = build_curves(case)
    out = []
    low = (0.0, 0.0)
    if any(not math.isfinite(t) or t <= 0 for t in targets_m) or any(
            b <= a for a, b in zip(targets_m, targets_m[1:])):
        raise ValueError("targets must be finite, positive and strictly increasing")
    for target in targets_m:
        high = None
        force = 1000.0 if not low[1] else low[0] * target / low[1]
        for _ in range(200):
            try:
                trial = solve_head_load(case, force, mesh=mesh)
            except RuntimeError:
                high = (force, math.inf)
            else:
                if abs(trial.head_displacement_m - target) <= tolerance_m:
                    break
                if trial.head_displacement_m < target:
                    low = (force, trial.head_displacement_m)
                else:
                    high = (force, trial.head_displacement_m)
            if high is None:
                force = 2.0 * force
            elif math.isinf(high[1]):
                force = 0.5 * (low[0] + high[0])
            else:
                # Linear interpolation inside the bracket, kept off its ends.
                ratio = (target - low[1]) / (high[1] - low[1])
                force = low[0] + min(max(ratio, 0.05), 0.95) * (high[0] - low[0])
        else:
            raise RuntimeError("head displacement search did not converge")
        out.append(trial)
        low = (force, trial.head_displacement_m)
    return tuple(out)


@dataclass(frozen=True)
class ScourStiffnessRow:
    """One row of the head stiffness against scour table."""

    scour_to_diameter: float
    scour_depth_m: float
    head_displacement_m: float
    secant_stiffness_kn_m: float
    stiffness_ratio: float  # secant stiffness over the unscoured value


def _finite_positive(name: str, value) -> float:
    if isinstance(value, bool) or not isinstance(value, numbers.Real):
        raise ValueError(f"{name} must be a real number")
    value = float(value)
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return value


def head_stiffness_vs_scour(
    case: MonopileScourCase,
    scour_to_diameter,
    *,
    head_force_kn: float,
    top_width_to_scour_depth: float | None = None,
) -> tuple[ScourStiffnessRow, ...]:
    """Secant head stiffness H / y_head against scour depth over diameter (#5832 step 5).

    ``case`` is the unscoured pile; each row sets scour depth S = ratio * D.
    ``top_width_to_scour_depth=None`` is general scour (the layer removed);
    a value gives a local conical hole of top width ratio * S (Shen et al.
    2023: 6.0 / 4.5). The stiffness is the secant at ``head_force_kn``, not
    the initial tangent, so a table is valid for that load only. The
    unscoured run is always solved and is the base of ``stiffness_ratio``.
    A force beyond the lateral capacity at any row raises ``RuntimeError``.
    Screening-level candidate for a lookup table; design acceptance is
    NOT_EVALUATED.
    """
    if case.scour_depth_m != 0 or case.scour_top_width_m is not None:
        raise ValueError("case must be the unscoured pile (scour_depth_m=0, no hole width)")
    force = _finite_positive("head_force_kn", head_force_kn)
    width = (None if top_width_to_scour_depth is None
             else _finite_positive("top_width_to_scour_depth", top_width_to_scour_depth))
    ratios = []
    for value in scour_to_diameter:
        if isinstance(value, bool) or not isinstance(value, numbers.Real):
            raise ValueError("scour_to_diameter values must be real numbers")
        value = float(value)
        if not math.isfinite(value) or value < 0:
            raise ValueError("scour_to_diameter values must be finite and nonnegative")
        if value * case.diameter_m >= case.embedded_length_m:
            raise ValueError("scour depth must be less than the embedded length")
        ratios.append(value)
    if not ratios or any(b <= a for a, b in zip(ratios, ratios[1:])):
        raise ValueError("scour_to_diameter must be non-empty and strictly increasing")
    base = solve_head_load(case, force).head_displacement_m
    rows = []
    for ratio in ratios:
        depth = ratio * case.diameter_m
        if depth == 0:
            y = base
        else:
            scoured = replace(case, scour_depth_m=depth,
                              scour_top_width_m=None if width is None else width * depth)
            y = solve_head_load(scoured, force).head_displacement_m
        rows.append(ScourStiffnessRow(ratio, depth, y, force / y, base / y))
    return tuple(rows)
