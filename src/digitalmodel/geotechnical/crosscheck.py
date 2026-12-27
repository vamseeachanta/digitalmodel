# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Thin adapters that run the same pile case through our functions and two
# ABOUTME: open-source libraries (openpile, groundhog) for cross-checking only.
"""Cross-check adapters for open-source geotechnical libraries.

Purpose: run one pile case through digitalmodel's own functions and through an
external library, and return both answers side by side. Nothing here is used in
production calculations.

Libraries (both GPL-3.0, never vendored and never imported into this process):

- openpile 1.0.3, https://github.com/TchilDill/openpile: Matlock (API) soft
  clay p-y curves and a Winkler beam solver.
- groundhog 0.15.0, https://github.com/snakesonabrain/groundhog: API RP 2GEO
  unit shaft friction and end bearing (alpha method in clay, beta table with
  limits in sand).

GPL boundary (#5773): every library call goes through ``run_gpl_worker``,
which starts ``scripts/oss_pilots/geotech_gpl_worker.py`` in a separate
interpreter and exchanges JSON on stdin and stdout. The interpreter command
is ``DIGITALMODEL_GPL_PYTHON`` (split with ``shlex``), by default::

    uv run --no-project --python 3.11 --with openpile==1.0.3 \
        --with groundhog==0.15.0 --with "numba<0.60" --with "pandas<3" python

``numba<0.60`` keeps openpile importable with the numpy it resolves;
``pandas<3`` avoids the read-only arrays that stop openpile 1.0.3 solves. A
missing interpreter, worker or library raises ``GplWorkerUnavailable`` (an
``ImportError``) from the adapter call only. The library tests run only when
``DIGITALMODEL_GPL_PYTHON`` is set, for example to the command above.

Units: m, kN, kPa, kN/m3, kN m2. Conventions are stated per function.
"""

from __future__ import annotations

import json
import math
import os
import shlex
import shutil
import subprocess
from dataclasses import dataclass
from numbers import Integral
from pathlib import Path
from typing import Any, Sequence

from digitalmodel.common.validate import non_negative

from .piles import (
    end_bearing_clay,
    end_bearing_sand,
    sand_design_parameters,
    skin_friction_clay,
    skin_friction_sand,
)
from .py_curves import Curve, SoftClay, soft_clay_py, solve_lateral_pile

# API RP 2GEO static soft clay p-y table: (y/yc, p/pu), linear between points.
API_CLAY_STATIC_TABLE = ((0.0, 0.0), (0.1, 0.23), (0.3, 0.33), (1.0, 0.50), (3.0, 0.72), (8.0, 1.00))

# API RP 2GEO (2011) Table 1 sand classes, as coded in groundhog 0.15.0.
RP2GEO_SAND_CLASSES = ("Medium dense", "Dense", "Very dense")


GPL_PYTHON_ENV = "DIGITALMODEL_GPL_PYTHON"
GPL_WORKER_ENV = "DIGITALMODEL_GPL_WORKER"
DEFAULT_GPL_PYTHON = ("uv run --no-project --python 3.11 --with openpile==1.0.3 "
                      "--with groundhog==0.15.0 --with numba<0.60 --with pandas<3 python")
GPL_WORKER = Path(__file__).resolve().parents[3] / "scripts" / "oss_pilots" / "geotech_gpl_worker.py"


class GplWorkerUnavailable(ImportError):
    """The GPL worker interpreter, script or library could not be run."""


def run_gpl_worker(op: str, args: dict[str, Any], *, timeout_s: float = 900.0) -> dict[str, Any]:
    """Run one operation of the GPL worker in a separate process; return its result.

    Raises ``GplWorkerUnavailable`` when the interpreter or worker script is
    missing or a library cannot be imported there, and ``RuntimeError`` for
    any other failure reported by the worker.
    """
    command = shlex.split(os.environ.get(GPL_PYTHON_ENV) or DEFAULT_GPL_PYTHON)
    worker = Path(os.environ.get(GPL_WORKER_ENV) or GPL_WORKER)
    if not command or shutil.which(command[0]) is None:
        raise GplWorkerUnavailable(f"GPL worker interpreter not found: {command[:1]}")
    if not worker.is_file():
        raise GplWorkerUnavailable(f"GPL worker script not found: {worker}")
    try:
        done = subprocess.run([*command, str(worker)], input=json.dumps({"op": op, "args": args}),
                              capture_output=True, text=True, timeout=timeout_s, check=False)
    except subprocess.TimeoutExpired as exc:
        raise RuntimeError(f"GPL worker {op!r} timed out after {timeout_s} s") from exc
    try:
        reply = json.loads(done.stdout.strip().splitlines()[-1])
    except (IndexError, json.JSONDecodeError):
        raise GplWorkerUnavailable(
            f"GPL worker {op!r} gave no reply (exit {done.returncode}): {done.stderr.strip()[-500:]}"
        ) from None
    if not reply.get("ok"):
        error = str(reply.get("error"))
        if error.startswith(("ModuleNotFoundError", "ImportError")):
            raise GplWorkerUnavailable(f"GPL worker {op!r}: {error}")
        raise RuntimeError(f"GPL worker {op!r} failed: {error}")
    return reply["result"]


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
        non_negative("load_height_m", self.load_height_m)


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
    # Resolve the cube-root branch to the plateau at 8 y50.
    grid = [0.0] + [y50 * 10**(i / 20) for i in range(-160, 19)] + [8 * y50, 1000 * y50]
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
    d, wall = case.diameter_m, 0.05
    if d <= 2 * wall:
        raise ValueError("diameter_m must exceed twice the 50 mm adapter wall")
    top, bottom = round(case.load_height_m, 3), -round(case.embedded_length_m, 3)
    out = run_gpl_worker("openpile_lateral_head", {
        "diameter_m": d, "wall_m": wall, "top_m": top, "bottom_m": bottom,
        "ei_kn_m2": case.ei_kn_m2, "total_unit_weight_kn_m3": case.effective_unit_weight_kn_m3 + 10.0,
        "su_kpa": case.su_kpa, "eps50": case.eps50, "j": case.j,
        "lateral_load_kn": case.lateral_load_kn, "coarseness": coarseness,
    })
    deflection, elevation = out["deflection_m"], out["elevation_m"]
    if not deflection or not all(math.isfinite(v) for v in deflection):
        raise RuntimeError("openpile did not converge")
    mudline = min(range(len(elevation)), key=lambda i: abs(elevation[i]))
    moments = out["moment_kn_m"]
    peak = max(range(len(moments)), key=lambda i: abs(moments[i]))
    return LateralHeadResult(
        "openpile", float(deflection[0]), float(deflection[mudline]),
        float(abs(moments[peak])), float(top - out["moment_elevation_m"][peak]),
    )


def matlock_curve_difference(
    *, su_kpa: float, effective_stress_kpa: float, depth_m: float, diameter_m: float,
    eps50: float, j: float = 0.5,
) -> float:
    """Largest relative difference in p between ``soft_clay_py`` and openpile.

    Both curves are sampled at openpile's own displacement points for the static
    Matlock (1970) backbone. Returns max |p_ours - p_openpile| / p_ultimate.
    """
    out = run_gpl_worker("matlock_1970", {"sig": effective_stress_kpa, "X": depth_m, "Su": su_kpa,
                                          "eps50": eps50, "D": diameter_m, "J": j, "output_length": 40})
    y, p = out["y_m"], out["p_kn_m"]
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


def _slice_count(slices: int) -> int:
    if isinstance(slices, bool) or not isinstance(slices, Integral) or slices < 1:
        raise ValueError("slices must be a positive integer")
    return int(slices)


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
    slices = _slice_count(slices)
    step = length / slices
    if library == "digitalmodel":
        unit = [skin_friction_clay(su, gamma * z).unit_friction_kpa for z in _slices(length, slices)]
        base = end_bearing_clay(su).unit_bearing_kpa
    elif library == "groundhog":
        out = run_gpl_worker("groundhog_clay", {
            "su_kpa": su, "sigma_vo_eff_kpa": [gamma * z for z in _slices(length, slices)]})
        unit = [(min(a, 1.0) if cap_alpha else a) * su for a in out["alpha"]]
        base = out["q_b_plugged_kpa"]
    else:
        raise ValueError("library must be 'digitalmodel' or 'groundhog'")
    return AxialResult(library, math.pi * d * step * math.fsum(unit), base * math.pi * d**2 / 4)


def axial_sand(
    *, diameter_m: float, length_m: float, effective_unit_weight_kn_m3: float, library: str,
    rp2geo_class: str, slices: int = 200,
) -> AxialResult:
    """Uniform sand, compression, midpoint integration over ``slices``.

    Both libraries use the API RP 2GEO Table 1 beta and Nq with the limiting unit
    friction and end bearing for ``rp2geo_class`` (one of RP2GEO_SAND_CLASSES).
    """
    d, length = _positive("diameter_m", diameter_m), _positive("length_m", length_m)
    gamma = _positive("effective_unit_weight_kn_m3", effective_unit_weight_kn_m3)
    if rp2geo_class not in RP2GEO_SAND_CLASSES:
        raise ValueError(f"rp2geo_class must be one of {RP2GEO_SAND_CLASSES}")
    slices = _slice_count(slices)
    step = length / slices
    if library == "digitalmodel":
        parameters = sand_design_parameters(rp2geo_class)
        unit = [skin_friction_sand(gamma * z, parameters).unit_friction_kpa
                for z in _slices(length, slices)]
        base = end_bearing_sand(gamma * length, parameters).unit_bearing_kpa
    elif library == "groundhog":
        out = run_gpl_worker("groundhog_sand", {
            "rp2geo_class": rp2geo_class, "sigma_vo_eff_base_kpa": gamma * length,
            "sigma_vo_eff_kpa": [gamma * z for z in _slices(length, slices)]})
        unit, base = out["f_s_comp_kpa"], out["q_b_plugged_kpa"]
    else:
        raise ValueError("library must be 'digitalmodel' or 'groundhog'")
    return AxialResult(library, math.pi * d * step * math.fsum(unit), base * math.pi * d**2 / 4)


def relative_difference(ours: float, reference: float) -> float:
    """(ours - reference) / reference."""
    return (ours - reference) / _positive("reference", reference)


__all__: Sequence[str] = (
    "API_CLAY_STATIC_TABLE", "RP2GEO_SAND_CLASSES", "GplWorkerUnavailable", "run_gpl_worker", "LateralCase", "LateralHeadResult", "ours_lateral_head",
    "openpile_lateral_head", "py_spring_table", "matlock_curve_difference", "AxialResult", "axial_clay",
    "axial_sand", "relative_difference",
)
