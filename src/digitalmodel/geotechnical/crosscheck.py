# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Thin adapters that run the same pile case through our functions and two
# ABOUTME: open-source libraries (openpile, groundhog) for cross-checking only.
"""Cross-check adapters for open-source geotechnical libraries.

Purpose: run one pile case through digitalmodel's own functions and through an
external library, and return both answers side by side. Nothing here is used in
production calculations. The external libraries are optional and imported
lazily; a missing library raises ``ImportError`` from the adapter call only.

Libraries (both GPL-3.0, used by reference at run time, never vendored):

- openpile 1.0.3, https://github.com/TchilDill/openpile: Matlock (API) soft
  clay p-y curves and a Winkler beam solver.
- groundhog 0.15.0, https://github.com/snakesonabrain/groundhog: API RP 2GEO
  unit shaft friction and end bearing (alpha method in clay, beta table with
  limits in sand).

Run the cross-check tests with the libraries added to the test environment:

    uv run --no-project --python 3.11 --no-sources --with-editable '.[test]' \
        --with openpile --with groundhog --with "numba<0.60" \
        python -m pytest tests/geotechnical/test_crosscheck_open_source.py

``numba<0.60`` is needed because the test extra pins coverage 7.3.2, which
newer numba releases cannot import.

Units: m, kN, kPa, kN/m3, kN m2. Conventions are stated per function.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

from .piles import end_bearing_clay, end_bearing_sand, skin_friction_clay, skin_friction_sand
from .py_curves import Curve, SoftClay, soft_clay_py, solve_lateral_pile

# API RP 2GEO static soft clay p-y table: (y/yc, p/pu), linear between points.
API_CLAY_STATIC_TABLE = ((0.0, 0.0), (0.1, 0.23), (0.3, 0.33), (1.0, 0.50), (3.0, 0.72), (8.0, 1.00))

# API RP 2GEO (2011) Table 1 sand classes, as coded in groundhog 0.15.0.
RP2GEO_SAND_CLASSES = ("Medium dense", "Dense", "Very dense")


def _positive(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return float(value)


# ---------------------------------------------------------------------------
# Lateral: Matlock soft clay p-y curves and a free-head pile under head load
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class LateralCase:
    """Single uniform soft clay layer, free-head pile, load above the mudline.

    ``load_height_m`` is the height of the lateral load above the mudline.
    ``effective_unit_weight_kn_m3`` is used directly as effective stress per
    metre (no water table correction is applied by either side).
    """

    diameter_m: float
    embedded_length_m: float
    load_height_m: float
    lateral_load_kn: float
    ei_kn_m2: float
    su_kpa: float
    effective_unit_weight_kn_m3: float
    eps50: float
    j: float = 0.5

    def __post_init__(self) -> None:
        for name in ("diameter_m", "embedded_length_m", "lateral_load_kn", "ei_kn_m2",
                     "su_kpa", "effective_unit_weight_kn_m3", "eps50", "j"):
            _positive(name, getattr(self, name))
        if not math.isfinite(self.load_height_m) or self.load_height_m < 0:
            raise ValueError("load_height_m must be finite and nonnegative")


@dataclass(frozen=True)
class LateralHeadResult:
    """Pile head deflection and the largest bending moment below the load point."""

    source: str
    head_deflection_m: float
    mudline_deflection_m: float
    max_moment_kn_m: float
    max_moment_depth_below_head_m: float


def ours_lateral_head(case: LateralCase, *, nodes: int = 241, curve: str = "matlock") -> LateralHeadResult:
    """Solve ``case`` with ``soft_clay_py`` and ``solve_lateral_pile``.

    ``curve="matlock"`` uses the continuous Matlock (1970) cube-root backbone
    from ``soft_clay_py``. ``curve="api_table"`` keeps its pu and y50 but uses
    the piecewise-linear API RP 2GEO table (``API_CLAY_STATIC_TABLE``), the
    form used by openpile's ``API_clay`` model. The two differ most below
    0.1 y50, where the table is a straight line from the origin.

    The solver takes shear and moment at the mudline. A load P at height e above
    the mudline becomes shear P and moment P*e. In ``solve_lateral_pile`` a
    positive head moment acts against a positive head shear, so the moment is
    passed as -P*e. The free length above the mudline is added back as a rigid
    rotation plus a cantilever term, y_head = y0 + theta0*e + P*e**3/(3*EI).
    """
    if not isinstance(nodes, int) or nodes < 5:
        raise ValueError("nodes must be an integer >= 5")
    length, e, load = case.embedded_length_m, case.load_height_m, case.lateral_load_kn
    depths = [length * i / (nodes - 1) for i in range(nodes)]
    y50 = 2.5 * case.eps50 * case.diameter_m
    grid = [0.0] + [y50 * f for f in (0.01, 0.03, 0.1, 0.3, 0.6, 1, 1.5, 2, 3, 4, 6, 8,
                                     10, 13, 16, 20, 30, 50, 100, 1000)]
    soil = SoftClay(case.su_kpa, case.effective_unit_weight_kn_m3, case.eps50, case.j)
    if curve not in ("matlock", "api_table"):
        raise ValueError("curve must be 'matlock' or 'api_table'")
    backbones = [soft_clay_py(soil, depth_m=z, diameter_m=case.diameter_m, displacements_m=grid)
                 for z in depths]
    if curve == "matlock":
        curves = [b.curve for b in backbones]
    else:
        curves = [Curve(tuple(r * b.y50_m for r, _ in API_CLAY_STATIC_TABLE) + (1000 * b.y50_m,),
                        tuple(f * b.ultimate_kn_m for _, f in API_CLAY_STATIC_TABLE) + (b.ultimate_kn_m,),
                        "kN/m", True) for b in backbones]
    result = solve_lateral_pile(
        depths_m=depths, ei_kn_m2=case.ei_kn_m2, curves=curves, head_shear_kn=load,
        head_moment_kn_m=-load * e, displacement_tolerance_m=1e-7, force_tolerance_kn=1e-3,
        max_iterations=500, relaxation=0.5,
    )
    y, h = result.displacements_m, depths[1]
    rotation = (y[0] - y[1]) / h
    head = y[0] + rotation * e + load * e**3 / (3 * case.ei_kn_m2)
    weights = [h] * nodes
    weights[0] = weights[-1] = h / 2
    forces = [w * p for w, p in zip(weights, result.soil_reaction_kn_m)]
    moments = [load * (e + z) - math.fsum(f * (z - zj) for f, zj in zip(forces[:i + 1], depths[:i + 1]))
               for i, z in enumerate(depths)]
    peak = max(range(nodes), key=lambda i: abs(moments[i]))
    return LateralHeadResult(f"digitalmodel ({curve})", head, y[0], abs(moments[peak]), e + depths[peak])


def py_spring_table(case: LateralCase, *, spacing_m: float,
                    ratios: Sequence[float] = (0.1, 0.3, 1, 2, 4, 8, 16, 40)) -> list[dict]:
    """Discrete nonlinear springs for an external solver (OrcaFlex benchmark).

    One spring per node from the mudline to the toe at ``spacing_m``; tributary
    length is ``spacing_m`` (half at both ends). Each spring holds
    (displacement m, force kN) pairs from ``soft_clay_py`` at ``ratios`` of y50,
    starting at (0, 0). Forces are p times tributary length.
    """
    spacing = _positive("spacing_m", spacing_m)
    count = round(case.embedded_length_m / spacing)
    if count < 4 or not math.isclose(count * spacing, case.embedded_length_m, rel_tol=1e-9):
        raise ValueError("spacing_m must divide the embedded length into at least four parts")
    y50 = 2.5 * case.eps50 * case.diameter_m
    grid = [0.0] + [y50 * r for r in ratios]
    soil = SoftClay(case.su_kpa, case.effective_unit_weight_kn_m3, case.eps50, case.j)
    table = []
    for i in range(count + 1):
        depth = i * spacing
        width = spacing / 2 if i in (0, count) else spacing
        curve = soft_clay_py(soil, depth_m=depth, diameter_m=case.diameter_m, displacements_m=grid).curve
        table.append({"depth_m": depth, "tributary_m": width,
                      "points": [(y, p * width) for y, p in zip(curve.displacements_m, curve.resistances)]})
    return table


def openpile_lateral_head(case: LateralCase, *, coarseness: float = 0.5) -> LateralHeadResult:
    """Solve ``case`` with openpile's Winkler model and its ``API_clay`` p-y model.

    The pile is a tube of fixed 50 mm wall whose Young's modulus is set so that
    E*I equals ``case.ei_kn_m2``; the p-y curves use ``case.diameter_m``.
    openpile takes total unit weight (above 10 kN/m3) and subtracts 10 kN/m3
    below its water line. The adapter puts the water line at the mudline and
    passes gamma' + 10, so openpile's effective weight equals the case's. Elevations are rounded to 1 mm because
    openpile matches supports and layer bottoms to mesh nodes by value.
    """
    from openpile.construct import CircularPileSection, Layer, Model, Pile, SoilProfile
    from openpile.materials import PileMaterial
    from openpile.soilmodels import API_clay

    d, wall = case.diameter_m, 0.05
    if d <= 2 * wall:
        raise ValueError("diameter_m must exceed twice the 50 mm adapter wall")
    inertia = math.pi * (d**4 - (d - 2 * wall) ** 4) / 64
    top, bottom = round(case.load_height_m, 3), -round(case.embedded_length_m, 3)
    material = PileMaterial.custom(unitweight=24.0, young_modulus=case.ei_kn_m2 / inertia,
                                   poisson_ratio=0.2, name="crosscheck")
    pile = Pile(name="crosscheck", material=material,
                sections=[CircularPileSection(top=top, bottom=bottom, diameter=d, thickness=wall)])
    soil = SoilProfile(name="clay", top_elevation=0, water_line=0, layers=[
        Layer(name="clay", top=0, bottom=bottom, weight=case.effective_unit_weight_kn_m3 + 10.0,
              lateral_model=API_clay(Su=case.su_kpa, eps50=case.eps50, J=case.j, kind="static"))])
    model = Model(name="crosscheck", pile=pile, soil=soil, coarseness=coarseness)
    model.set_support(elevation=bottom, Tz=True)
    model.set_pointload(elevation=top, Py=case.lateral_load_kn)
    result = model.solve()
    disp, forces = result.displacements, result.forces
    deflection = disp["Deflection [m]"]
    if not all(math.isfinite(v) for v in deflection):
        raise RuntimeError("openpile did not converge")
    elevation = disp["Elevation [m]"]
    mudline = min(range(len(elevation)), key=lambda i: abs(elevation.iloc[i]))
    peak = forces["M [kNm]"].abs().idxmax()
    return LateralHeadResult(
        "openpile", float(deflection.iloc[0]), float(deflection.iloc[mudline]),
        float(abs(forces.loc[peak, "M [kNm]"])), float(top - forces.loc[peak, "Elevation [m]"]),
    )


def matlock_curve_difference(
    *, su_kpa: float, effective_stress_kpa: float, depth_m: float, diameter_m: float,
    eps50: float, j: float = 0.5,
) -> float:
    """Largest relative difference in p between ``soft_clay_py`` and openpile.

    Both curves are sampled at openpile's own displacement points for the static
    Matlock (1970) backbone. Returns max |p_ours - p_openpile| / p_ultimate.
    """
    from openpile.utils.py_curves import matlock_1970

    y, p = matlock_1970(sig=effective_stress_kpa, X=depth_m, Su=su_kpa, eps50=eps50,
                        D=diameter_m, J=j, kind="static", output_length=40)
    points = sorted({float(v) for v in y})
    gamma = effective_stress_kpa / depth_m if depth_m else 1.0
    soil = SoftClay(su_kpa, gamma, eps50, j)
    ours = soft_clay_py(soil, depth_m=depth_m, diameter_m=diameter_m, displacements_m=points,
                        effective_stress_kpa=effective_stress_kpa)
    lookup = dict(zip(points, ours.curve.resistances))
    return max(abs(lookup[float(yi)] - float(pi)) for yi, pi in zip(y, p)) / ours.ultimate_kn_m


# ---------------------------------------------------------------------------
# Axial: API unit shaft friction and end bearing, integrated over a layer
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class AxialResult:
    """Compression capacity of a closed-ended (plugged) pile, unfactored."""

    source: str
    shaft_kn: float
    base_kn: float

    @property
    def total_kn(self) -> float:
        return self.shaft_kn + self.base_kn


def _slices(length_m: float, count: int) -> list[float]:
    step = length_m / count
    return [step * (i + 0.5) for i in range(count)]


def axial_clay(
    *, diameter_m: float, length_m: float, su_kpa: float, effective_unit_weight_kn_m3: float,
    library: str, slices: int = 200, cap_alpha: bool = True,
) -> AxialResult:
    """Uniform clay, alpha method, Nc = 9, midpoint integration over ``slices``.

    ``library`` is ``"digitalmodel"`` (``piles.skin_friction_clay``) or
    ``"groundhog"`` (``API_unit_shaft_friction_clay``). groundhog 0.15.0 does
    not apply the API RP 2GEO limit alpha <= 1.0 (it returns alpha = 1.97 at
    Su/sigma'v = 0.064). ``cap_alpha=True`` applies that limit to groundhog's
    alpha so that the two sides are compared like for like; ``False`` returns
    groundhog's value as published.
    """
    d, length = _positive("diameter_m", diameter_m), _positive("length_m", length_m)
    su, gamma = _positive("su_kpa", su_kpa), _positive("effective_unit_weight_kn_m3", effective_unit_weight_kn_m3)
    step = length / slices
    if library == "digitalmodel":
        unit = [skin_friction_clay(su, gamma * z).unit_friction_kpa for z in _slices(length, slices)]
        base = end_bearing_clay(su).unit_bearing_kpa
    elif library == "groundhog":
        from groundhog.deepfoundations.axialcapacity.endbearing import API_unit_end_bearing_clay
        from groundhog.deepfoundations.axialcapacity.skinfriction import API_unit_shaft_friction_clay

        alphas = [API_unit_shaft_friction_clay(undrained_shear_strength=su, sigma_vo_eff=gamma * z)
                  ["alpha [-]"] for z in _slices(length, slices)]
        unit = [(min(a, 1.0) if cap_alpha else a) * su for a in alphas]
        base = API_unit_end_bearing_clay(undrained_shear_strength=su)["q_b_plugged [kPa]"]
    else:
        raise ValueError("library must be 'digitalmodel' or 'groundhog'")
    return AxialResult(library, math.pi * d * step * math.fsum(unit), base * math.pi * d**2 / 4)


def axial_sand(
    *, diameter_m: float, length_m: float, effective_unit_weight_kn_m3: float, library: str,
    friction_angle_deg: float | None = None, k0: float = 0.8, nq: float = 40.0,
    rp2geo_class: str | None = None, slices: int = 200,
) -> AxialResult:
    """Uniform sand, compression, midpoint integration over ``slices``.

    ``"digitalmodel"`` uses ``piles.skin_friction_sand`` (beta = K tan(phi - 5))
    and ``piles.end_bearing_sand`` (Nq * sigma'v), with no limiting values.
    ``"groundhog"`` uses the API RP 2GEO beta table with its limiting unit
    friction and end bearing for ``rp2geo_class`` (one of RP2GEO_SAND_CLASSES).
    """
    d, length = _positive("diameter_m", diameter_m), _positive("length_m", length_m)
    gamma = _positive("effective_unit_weight_kn_m3", effective_unit_weight_kn_m3)
    step = length / slices
    if library == "digitalmodel":
        if friction_angle_deg is None:
            raise ValueError("friction_angle_deg is required for digitalmodel")
        unit = [skin_friction_sand(gamma * z, friction_angle_deg, k0).unit_friction_kpa
                for z in _slices(length, slices)]
        base = end_bearing_sand(gamma * length, nq).unit_bearing_kpa
    elif library == "groundhog":
        if rp2geo_class not in RP2GEO_SAND_CLASSES:
            raise ValueError(f"rp2geo_class must be one of {RP2GEO_SAND_CLASSES}")
        from groundhog.deepfoundations.axialcapacity.endbearing import API_unit_end_bearing_sand_rp2geo
        from groundhog.deepfoundations.axialcapacity.skinfriction import API_unit_shaft_friction_sand_rp2geo

        unit = [API_unit_shaft_friction_sand_rp2geo(rp2geo_class, "Sand", sigma_vo_eff=gamma * z,
                                                    fs_limit=True)["f_s_comp_out [kPa]"]
                for z in _slices(length, slices)]
        base = API_unit_end_bearing_sand_rp2geo(rp2geo_class, "Sand", sigma_vo_eff=gamma * length,
                                                qb_limit=True)["q_b_plugged [kPa]"]
    else:
        raise ValueError("library must be 'digitalmodel' or 'groundhog'")
    return AxialResult(library, math.pi * d * step * math.fsum(unit), base * math.pi * d**2 / 4)


def relative_difference(ours: float, reference: float) -> float:
    """(ours - reference) / reference."""
    return (ours - reference) / _positive("reference", reference)


__all__: Sequence[str] = (
    "API_CLAY_STATIC_TABLE", "RP2GEO_SAND_CLASSES", "LateralCase", "LateralHeadResult", "ours_lateral_head",
    "openpile_lateral_head", "py_spring_table", "matlock_curve_difference", "AxialResult", "axial_clay",
    "axial_sand", "relative_difference",
)
