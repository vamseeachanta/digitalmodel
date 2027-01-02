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
  clay and API sand p-y curves, PISA Cowden clay and Dunkirk sand p-y,
  distributed moment, base shear and base moment springs and a Winkler beam
  solver. Matched cases and their results (#5773):
  ``tests/geotechnical/test_openpile_matched_cases.py`` and
  ``docs/oss-landscape/openpile-matched-cases.md``.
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
import numbers
import os
import shlex
import shutil
import subprocess
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Sequence

from .lateral_soil_response import SandPoint, sand_resistance_n_per_m
from .monopile_scour_lateral import MonopileScourCase, reese_sand_coefficients
from .piles import (
    end_bearing_clay,
    end_bearing_sand,
    sand_design_parameters,
    skin_friction_clay,
    skin_friction_sand,
)
from digitalmodel.common import validate

from .pisa_py import (
    PisaSpring,
    pisa_cowden_clay_hb,
    pisa_cowden_clay_mb,
    pisa_cowden_clay_mt,
    pisa_cowden_clay_py,
    pisa_dunkirk_sand_hb,
    pisa_dunkirk_sand_mb,
    pisa_dunkirk_sand_mt,
    pisa_dunkirk_sand_py,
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


def _finite(name: str, value: float) -> float:
    # numbers.Real admits NumPy scalars such as np.int32 and np.float32; bool and np.bool_ are refused,
    # and so is any NumPy value whose dtype is not integer or float (np.timedelta64 is a signed integer
    # to numbers.Real on numpy 1.26, but float() of it is a raw count in its unit).
    dtype = getattr(value, "dtype", None)
    if (isinstance(value, bool) or not isinstance(value, numbers.Real)
            or (dtype is not None and dtype.kind not in "iuf")):
        raise ValueError(f"{name} must be a finite real number")
    try:
        number = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be a finite real number") from None
    if not math.isfinite(number):
        raise ValueError(f"{name} must be a finite real number")
    return number


def _friction_angle(value: float) -> float:
    phi = _positive("friction_angle_deg", value)
    if phi >= 90:
        raise ValueError("friction_angle_deg must be in (0, 90) degrees")
    return phi


def _positive(name: str, value: float) -> float:
    try:
        number = _finite(name, value)
    except ValueError:
        raise ValueError(f"{name} must be finite and positive") from None
    if number <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return number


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
            object.__setattr__(self, name, _positive(name, getattr(self, name)))
        object.__setattr__(self, "load_height_m", _finite("load_height_m", self.load_height_m))
        if self.load_height_m < 0:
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


def openpile_lateral_head(case: LateralCase, *, coarseness: float = 0.5,
                          element_type: str = "Timoshenko") -> LateralHeadResult:
    """Solve ``case`` with openpile's Winkler model and its ``API_clay`` p-y model.

    The pile is a tube of fixed 50 mm wall whose Young's modulus is set so that
    E*I equals ``case.ei_kn_m2``; the p-y curves use ``case.diameter_m``.
    openpile takes total unit weight (above 10 kN/m3) and subtracts 10 kN/m3
    below its water line. The adapter puts the water line at the mudline and
    passes gamma' + 10, so openpile's effective weight equals the case's. Elevations are rounded to 1 mm because
    openpile matches supports and layer bottoms to mesh nodes by value.

    ``element_type`` is openpile's beam element, ``"Timoshenko"`` (its default)
    or ``"EulerBernoulli"``. ``solve_lateral_pile`` is an Euler-Bernoulli beam;
    the Timoshenko shear term depends on the 50 mm adapter wall and Poisson
    ratio 0.2, which the case does not define (#5773 matched cases).
    """
    _element_type(element_type)
    d, wall = case.diameter_m, 0.05
    if d <= 2 * wall:
        raise ValueError("diameter_m must exceed twice the 50 mm adapter wall")
    top, bottom = round(case.load_height_m, 3), -round(case.embedded_length_m, 3)
    _positive("embedded_length_m after rounding", -bottom)
    coarseness = _positive("coarseness", coarseness)
    out = run_gpl_worker("openpile_lateral_head", {
        "diameter_m": d, "wall_m": wall, "top_m": top, "bottom_m": bottom,
        "ei_kn_m2": case.ei_kn_m2, "total_unit_weight_kn_m3": case.effective_unit_weight_kn_m3 + 10.0,
        "su_kpa": case.su_kpa, "eps50": case.eps50, "j": case.j,
        "lateral_load_kn": case.lateral_load_kn, "coarseness": coarseness,
        "element_type": element_type,
    })
    return _head_result(out, top)


def _element_type(element_type: str) -> None:
    if not isinstance(element_type, str) or element_type not in ("Timoshenko", "EulerBernoulli"):
        raise ValueError("element_type must be 'Timoshenko' or 'EulerBernoulli'")


def _result_column(out: dict[str, Any], key: str, label: str) -> list[float]:
    values = out.get(key) if isinstance(out, dict) else None
    if not isinstance(values, list) or not values:
        raise RuntimeError(f"openpile {label} lacks a non-empty {key} column")
    try:
        return [_finite(key, v) for v in values]
    except ValueError as exc:
        raise RuntimeError(f"openpile {label} has invalid {key} values") from exc


def _head_result(out: dict[str, Any], top: float) -> LateralHeadResult:
    elevation = _result_column(out, "elevation_m", "result")
    deflection = _result_column(out, "deflection_m", "result")
    moments = _result_column(out, "moment_kn_m", "result")
    moment_elevation = _result_column(out, "moment_elevation_m", "result")
    if len(elevation) != len(deflection) or len(moments) != len(moment_elevation):
        raise RuntimeError("openpile result columns are uneven")
    mudline = min(range(len(elevation)), key=lambda i: abs(elevation[i]))
    peak = max(range(len(moments)), key=lambda i: abs(moments[i]))
    return LateralHeadResult(
        "openpile", float(deflection[0]), float(deflection[mudline]),
        float(abs(moments[peak])), float(top - moment_elevation[peak]),
    )


# ---------------------------------------------------------------------------
# Matched cases (#5773): API sand and API clay p-y springs, a sand pile, PISA
# ---------------------------------------------------------------------------

def _paired_curve(out: dict[str, Any], length: int, x_key: str = "y_m",
                  y_key: str = "p_kn_m") -> tuple[list[float], list[float]]:
    """``y_m`` and ``p_kn_m`` (or ``x_key``, ``y_key``) from a worker curve reply, checked before any comparison.

    Both columns must be present, hold ``length`` finite real numbers each, and
    so pair one to one. A short, uneven, missing or NaN column raises
    ``RuntimeError``; otherwise a comparison over ``zip`` could pass while
    checking fewer points than requested (#5773 review round 2).
    """
    y = _result_column(out, x_key, "curve")
    p = _result_column(out, y_key, "curve")
    if len(y) != length or len(p) != length:
        raise RuntimeError(f"openpile curve needs {length} pairs, got {len(y)} and {len(p)}")
    if y[0] != 0 or p[0] != 0 or any(b <= a for a, b in zip(y, y[1:])) or min(p[1:]) <= 0:
        raise RuntimeError("openpile curve needs an origin, increasing displacement and positive resistance")
    return y, p


API_SAND_K0 = 0.4  # openpile 1.0.3 api_sand: fixed b = 0.4 in C1 and C3 (Reese et al. 1974 K0)
API_SAND_POINTS = 20  # points requested from py_curves.api_sand (its standalone default)
API_CLAY_POINTS = 8  # api_clay static: y/y50 = 0, 0.1, 0.3, 1, 3, 8 and the plateau
PISA_POINTS = 20  # points requested from py_curves.cowden_clay / dunkirk_sand


def api_sand_curve_difference(
    *, friction_angle_deg: float, effective_unit_weight_kn_m3: float, depth_m: float,
    diameter_m: float, subgrade_modulus_kn_m3: float, cyclic: bool = False,
) -> dict[str, Any]:
    """Compare openpile's API sand p-y curve with ``lateral_soil_response``.

    Same input on both sides: sigma'v = gamma' z, C1/C2/C3 from
    ``monopile_scour_lateral.reese_sand_coefficients(phi, 0.4)`` on ours (the
    closed form openpile codes with b = 0.4), and the same initial modulus k
    (openpile's phi fit is bypassed). The curves are compared at openpile's own
    displacement points. Returns openpile's points, ours, A*pu (kN/m) and
    ``max_relative`` = max |p_ours - p_openpile| / (A pu).
    """
    gamma = _positive("effective_unit_weight_kn_m3", effective_unit_weight_kn_m3)
    depth, d = _positive("depth_m", depth_m), _positive("diameter_m", diameter_m)
    k = _positive("subgrade_modulus_kn_m3", subgrade_modulus_kn_m3)
    phi = _friction_angle(friction_angle_deg)
    c1, c2, c3 = reese_sand_coefficients(phi, API_SAND_K0)
    if not isinstance(cyclic, bool):
        raise ValueError("cyclic must be a boolean")
    a = 0.9 if cyclic else max(3 - 0.8 * depth / d, 0.9)
    pu = min((c1 * depth + c2 * d) * gamma * depth, c3 * d * gamma * depth)
    _positive("sand resistance limit in N/m", a * pu * 1000)
    point = SandPoint(depth, d, gamma * 1000, c1, c2, c3, k * 1000)
    out = run_gpl_worker("api_sand_py", {"sig": gamma * depth, "X": depth, "phi": phi,
                                         "D": d, "k": k, "kind": "cyclic" if cyclic else "static",
                                         "output_length": API_SAND_POINTS})
    y_m, p_kn_m = _paired_curve(out, API_SAND_POINTS)
    ours = [sand_resistance_n_per_m(point, y, cyclic=cyclic) / 1000 for y in y_m]
    worst = max(abs(o - p) for o, p in zip(ours, p_kn_m)) / (a * pu)
    return {"y_m": y_m, "openpile_kn_m": p_kn_m, "ours_kn_m": ours,
            "a_pu_kn_m": a * pu, "max_relative": worst}


def api_clay_curve_points(
    *, su_kpa: float, effective_unit_weight_kn_m3: float, depth_m: float, diameter_m: float,
    eps50: float, j: float = 0.5,
) -> dict[str, Any]:
    """openpile's ``api_clay`` static curve beside ``soft_clay_py`` (Matlock) and the API table.

    ``api_clay`` is the function behind openpile's ``API_clay`` soil model. It
    samples 0.5 (y/y50)**0.33 at y/y50 = 0, 0.1, 0.3, 1, 3, 8 and holds pu
    beyond 8 y50. Returns y/y50 and p/pu at those points for openpile, for
    ``soft_clay_py`` (exponent 1/3) and for ``API_CLAY_STATIC_TABLE``, plus
    both pu values (kN/m).
    """
    gamma = _positive("effective_unit_weight_kn_m3", effective_unit_weight_kn_m3)
    depth, d = _positive("depth_m", depth_m), _positive("diameter_m", diameter_m)
    su_kpa = _positive("su_kpa", su_kpa)
    eps50, j = _positive("eps50", eps50), _positive("j", j)
    out = run_gpl_worker("api_clay_py", {"sig": gamma * depth, "X": depth, "Su": su_kpa,
                                         "eps50": eps50, "D": d, "J": j, "output_length": API_CLAY_POINTS})
    y_m, p_kn_m = _paired_curve(out, API_CLAY_POINTS)
    y50 = 2.5 * eps50 * d
    points = [(y, p) for y, p in zip(y_m, p_kn_m) if y <= 8 * y50 * (1 + 1e-6)]
    ratios = [round(y / y50, 6) for y, _ in points]
    table = dict(API_CLAY_STATIC_TABLE)
    if [round(r, 3) for r in ratios] != list(table):
        raise RuntimeError("openpile curve does not cover the static clay table")
    ours = soft_clay_py(SoftClay(su_kpa, gamma, eps50, j), depth_m=depth, diameter_m=d,
                        displacements_m=[y for y, _ in points])
    pu = ours.ultimate_kn_m
    return {"y_over_y50": ratios, "openpile_p_over_pu": [p / pu for _, p in points],
            "matlock_p_over_pu": [p / pu for p in ours.curve.resistances],
            "api_table_p_over_pu": list(table.values()),
            "pu_ours_kn_m": pu, "pu_openpile_kn_m": max(p_kn_m)}


def openpile_pisa_curve(model: str, **args: float) -> tuple[list[float], list[float]]:
    """openpile PISA p-y curve: ``model`` is ``"cowden_clay"`` (X, Su, G0, D) or
    ``"dunkirk_sand"`` (sig, X, Dr, G0, D, L). Returns (y m, p kN/m), ``PISA_POINTS`` finite pairs (else ``RuntimeError``).

    X, D and L are in m, Su, sig and G0 in kPa and Dr in percent.
    Check the calibration domain with digitalmodel before calling openpile,
    which otherwise substitutes a secant when the initial slope is too low.
    """
    if not isinstance(model, str) or model not in ("cowden_clay", "dunkirk_sand"):
        raise ValueError("model must be 'cowden_clay' or 'dunkirk_sand'")
    expected = {"X", "Su", "G0", "D"} if model == "cowden_clay" else {"sig", "X", "Dr", "G0", "D", "L"}
    if args.keys() != expected:
        raise ValueError(f"{model} missing or unexpected arguments: {sorted(expected ^ args.keys())}")
    args = {key: _finite(key, value) for key, value in args.items()}
    # Only the domain check is shared. The worker computes every returned point.
    if model == "cowden_clay":
        pisa_cowden_clay_py(depth_m=args["X"], su_kpa=args["Su"], g0_kpa=args["G0"],
                            diameter_m=args["D"], normalized_displacements=(1.0,))
    else:
        pisa_dunkirk_sand_py(depth_m=args["X"], sigma_v_kpa=args["sig"], relative_density=args["Dr"] / 100,
                             g0_kpa=args["G0"], diameter_m=args["D"], embedded_length_m=args["L"],
                             normalized_displacements=(1.0,))
    out = run_gpl_worker("pisa_py", {"model": model, "output_length": PISA_POINTS, **args})
    return _paired_curve(out, PISA_POINTS)


# openpile 1.0.3 modules and the digitalmodel spring for each PISA component and calibration.
# The base springs take openpile's base depth X as the embedded length L.
_PISA_SPRINGS = {
    ("distributed_moment", "cowden_clay"): ({"X", "Su", "G0", "D"}, lambda a, f: pisa_cowden_clay_mt(
        depth_m=a["X"], su_kpa=a["Su"], g0_kpa=a["G0"], diameter_m=a["D"], normalized_displacements=f)),
    ("base_shear", "cowden_clay"): ({"Su", "G0", "D", "L"}, lambda a, f: pisa_cowden_clay_hb(
        su_kpa=a["Su"], g0_kpa=a["G0"], diameter_m=a["D"], embedded_length_m=a["L"], normalized_displacements=f)),
    ("base_moment", "cowden_clay"): ({"Su", "G0", "D", "L"}, lambda a, f: pisa_cowden_clay_mb(
        su_kpa=a["Su"], g0_kpa=a["G0"], diameter_m=a["D"], embedded_length_m=a["L"], normalized_displacements=f)),
    ("distributed_moment", "dunkirk_sand"): ({"sig", "X", "Dr", "G0", "p", "D", "L"}, lambda a, f: pisa_dunkirk_sand_mt(
        depth_m=a["X"], sigma_v_kpa=a["sig"], relative_density=a["Dr"] / 100, g0_kpa=a["G0"], p_kn_per_m=a["p"],
        diameter_m=a["D"], embedded_length_m=a["L"], normalized_displacements=f)),
    ("base_shear", "dunkirk_sand"): ({"sig", "Dr", "G0", "D", "L"}, lambda a, f: pisa_dunkirk_sand_hb(
        sigma_v_kpa=a["sig"], relative_density=a["Dr"] / 100, g0_kpa=a["G0"], diameter_m=a["D"],
        embedded_length_m=a["L"], normalized_displacements=f)),
    ("base_moment", "dunkirk_sand"): ({"sig", "Dr", "G0", "D", "L"}, lambda a, f: pisa_dunkirk_sand_mb(
        sigma_v_kpa=a["sig"], relative_density=a["Dr"] / 100, g0_kpa=a["G0"], diameter_m=a["D"],
        embedded_length_m=a["L"], normalized_displacements=f)),
}


def _pisa_spring_case(component: str, model: str, args: dict[str, Any],
                      fractions: Sequence[float] = (1.0,)) -> tuple[dict[str, float], PisaSpring]:
    """Checked inputs as floats and digitalmodel's spring at ``fractions`` of the ultimate deformation.

    Accepted: ``component`` one of ``distributed_moment``, ``base_shear``, ``base_moment``;
    ``model`` ``cowden_clay`` or ``dunkirk_sand``; exactly the keys that pair needs, each a
    finite real number (``validate.finite``: bool, NumPy bool, NaN, inf, None, complex,
    text and time values are refused). The digitalmodel spring then checks the calibration
    domain (positive Su, G0, sig, D and L, finite p including zero; 0 <= X <= L for sand; Dr in [0, 100] %;
    a positive conic). openpile instead replaces a conic below its secant by a line.
    """
    key = (component, model)
    if not isinstance(component, str) or not isinstance(model, str) or key not in _PISA_SPRINGS:
        raise ValueError(f"no PISA spring {key!r}; components distributed_moment, base_shear, base_moment "
                         "for cowden_clay and dunkirk_sand")
    expected, ours = _PISA_SPRINGS[key]
    if args.keys() != expected:
        raise ValueError(f"{model} {component} missing or unexpected arguments: {sorted(expected ^ args.keys())}")
    try:
        args = {name: validate.finite(name, value) for name, value in args.items()}
    except TypeError as exc:  # this module reports every refused input as ValueError
        raise ValueError(str(exc)) from None
    return args, ours(args, fractions)


def pisa_spring_ultimate(component: str, model: str, **args: float) -> tuple[float, float]:
    """digitalmodel's ultimate (deformation, resistance) of a PISA spring; inputs as ``openpile_pisa_spring``."""
    _, spring = _pisa_spring_case(component, model, args)
    return spring.deformations[-1], spring.resistances[-1]


def openpile_pisa_spring(component: str, model: str, **args: float) -> tuple[list[float], list[float]]:
    """openpile PISA moment or base spring (``mt_curves``, ``Hb_curves``, ``Mb_curves``), out of process.

    Arguments use openpile's names and units: X, D and L in m, Su, sig and G0 in kPa,
    p in kN/m (lateral load at X; sign ignored) and Dr in percent. Returns (deformation
    in m or rad, resistance in kN*m/m, kN or kN*m), ``PISA_POINTS`` finite pairs from
    the origin, else ``RuntimeError``. This comparison requires a positive
    resistance scale. The dimensional spring itself permits zero lateral load.
    """
    args, spring = _pisa_spring_case(component, model, args)
    if spring.resistances[-1] == 0:
        raise ValueError("relative comparison is undefined for zero ultimate resistance")
    request = {"component": component, "model": model, "output_length": PISA_POINTS, **args}
    if component != "distributed_moment":
        request["X"] = args["L"]
    out = run_gpl_worker("pisa_spring", request)
    return _paired_curve(out, PISA_POINTS, "deformation", "resistance")


def pisa_spring_difference(component: str, model: str, **args: float) -> dict[str, float]:
    """Largest |openpile - digitalmodel| resistance over the ultimate, at openpile's points.

    digitalmodel's conic is evaluated at each openpile deformation as a fraction of
    its own ultimate deformation (the ultimate beyond it). Inputs as ``openpile_pisa_spring``.
    """
    x, r = openpile_pisa_spring(component, model, **args)
    x_u, r_u = pisa_spring_ultimate(component, model, **args)
    # openpile returns float32 values: a point within 1e-6 of x_u is on it.
    inside = [(xi, ri) for xi, ri in zip(x[1:], r[1:]) if xi < x_u * (1 - 1e-6)]
    _, spring = _pisa_spring_case(component, model, args, [xi / x_u for xi, _ in inside] + [1.0])
    ours = list(spring.resistances[1:-1]) + [r_u] * (len(x) - 1 - len(inside))
    return {"points": len(x), "ultimate_ours": r_u, "ultimate_openpile": r[-1],
            "max_abs_difference_over_ultimate": max(abs(a - b) for a, b in zip(r[1:], ours)) / r_u}


def openpile_sand_head(case: MonopileScourCase, lateral_load_kn: float, *, wall_m: float, coarseness: float = 0.5,
                       element_type: str = "EulerBernoulli") -> LateralHeadResult:
    """Solve a ``MonopileScourCase`` without scour in openpile.

    openpile ``API_sand`` with the case's phi and subgrade modulus k, a tube of
    ``wall_m`` whose Young's modulus gives the case EI, water line at the
    mudline and total weight gamma' + 10 kN/m3 (as ``openpile_lateral_head``),
    load at the pile head, ``case.head_above_mudline_m`` above the mudline.
    Compare with ``monopile_scour_lateral.solve_head_load``; both use
    Euler-Bernoulli beams when ``element_type="EulerBernoulli"``. Every case
    value openpile uses is checked before the worker starts (finite, positive;
    phi in (0, 90); head height nonnegative), so a missing k is refused rather
    than replaced by openpile's own phi fit. ``case.k0`` must equal
    ``API_SAND_K0`` = 0.4, because openpile API_sand fixes K0 = 0.4; scour
    must be 0. openpile itself then refuses phi outside [15, 45] degrees
    (RuntimeError from the worker).
    """
    load = _positive("lateral_load_kn", lateral_load_kn)
    args = _sand_model_args(case, wall_m, coarseness, element_type)
    out = run_gpl_worker("openpile_sand_head", {**args, "lateral_load_kn": load})
    return _head_result(out, args["top_m"])


def openpile_sand_springs(case: MonopileScourCase, *, wall_m: float, coarseness: float = 0.5) -> dict[str, Any]:
    """The p-y springs openpile's ``Model`` builds for ``openpile_sand_head``.

    openpile 1.0.3 ``Model`` asks every soil model for 15 spring points, not
    the 20 that ``py_curves.api_sand`` returns when called on its own. Returns
    ``points`` (the count), ``depth_m`` and ``first_chord_over_kz``: the
    secant p1/y1 of the first spring segment divided by k z at each element
    bottom below the mudline; the worker refuses a failed spring there. With
    n points the backbone is sampled at y = 0 .. 4 A pu/(k z), so this ratio
    is tanh(4/(n-1))/(4/(n-1)) for z >= 0.1 m. At shallower nodes openpile
    uses 0.1 m in place of z when setting the displacement range.
    """
    out = run_gpl_worker("openpile_sand_springs", _sand_model_args(case, wall_m, coarseness, "EulerBernoulli"))
    depth = _result_column(out, "depth_m", "springs")
    ratio = _result_column(out, "first_chord_over_kz", "springs")
    points = out.get("points")
    if (type(points) is not int or points < 2 or len(depth) != len(ratio)
            or min(depth) <= 0 or min(ratio) <= 0):
        raise RuntimeError("openpile springs need a point count and paired positive depths and stiffnesses")
    return out


def _sand_model_args(case: MonopileScourCase, wall_m: float, coarseness: float,
                     element_type: str) -> dict[str, Any]:
    _element_type(element_type)
    if _finite("scour_depth_m", case.scour_depth_m) != 0:
        raise ValueError("openpile_sand_head models no scour; scour_depth_m must be 0")
    wall = _positive("wall_m", wall_m)
    # Every case value goes to openpile, which would replace a missing k by its own phi fit.
    diameter = _positive("diameter_m", case.diameter_m)
    if diameter <= 2 * wall:
        raise ValueError("diameter_m must exceed twice wall_m")
    head = _finite("head_above_mudline_m", case.head_above_mudline_m)
    if head < 0:
        raise ValueError("head_above_mudline_m must be finite and nonnegative")
    phi = _friction_angle(case.friction_angle_deg)
    # openpile API_sand has no K0 input (py_curves.api_sand fixes b = 0.4), so any other k0 is other soil.
    if _finite("k0", case.k0) != API_SAND_K0:
        raise ValueError(f"k0 must be {API_SAND_K0}: openpile API_sand fixes K0 = {API_SAND_K0}")
    top, bottom = round(head, 3), -round(_positive("embedded_length_m", case.embedded_length_m), 3)
    _positive("embedded_length_m after rounding", -bottom)
    return {
        "diameter_m": diameter, "wall_m": wall, "top_m": top, "bottom_m": bottom,
        "ei_kn_m2": _positive("ei_kn_m2", case.ei_kn_m2),
        "total_unit_weight_kn_m3": _positive("effective_unit_weight_kn_m3", case.effective_unit_weight_kn_m3) + 10.0,
        "phi_deg": phi, "k_kn_m3": _positive("subgrade_modulus_kn_m3", case.subgrade_modulus_kn_m3),
        "coarseness": _positive("coarseness", coarseness), "element_type": element_type,
    }


# Burd et al. (2020), Geotechnique 70(11) 1048-1066, eq. (7) and Table 3: Dunkirk sand G0.
DUNKIRK_G0_B, DUNKIRK_G0_PREF_KPA = 875.0, 101.3
# Burd et al. (2020) calibrate the GDSM for 45 % <= DR <= 90 %, 5 m <= D <= 10 m and 2 <= L/D <= 6.
DUNKIRK_DR_RANGE = (0.45, 0.90)


def dunkirk_g0_kpa(depth_m: float, *, effective_unit_weight_kn_m3: float, k0: float, void_ratio: float) -> float:
    """Small-strain shear modulus (kPa) of Dunkirk sand, Burd et al. (2020) eq. (7).

    G0 = B p'ref / (0.3 + 0.7 e0^2) sqrt(p'/p'ref), p' = gamma' z (1 + 2 K0) / 3.
    Domain: depth and K0 finite and >= 0; gamma' and e0 finite and > 0.
    """
    z = validate.non_negative("depth_m", depth_m)
    gamma = validate.positive("effective_unit_weight_kn_m3", effective_unit_weight_kn_m3)
    k = validate.non_negative("k0", k0)
    e0 = validate.positive("void_ratio", void_ratio)
    p_mean = gamma * z * (1 + 2 * k) / 3
    return DUNKIRK_G0_B * DUNKIRK_G0_PREF_KPA / (0.3 + 0.7 * e0**2) * math.sqrt(p_mean / DUNKIRK_G0_PREF_KPA)


def openpile_dunkirk_scour_head(case: MonopileScourCase, head_displacement_m: float, *, wall_m: float,
                                relative_density: float, void_ratio: float, layers: int = 20,
                                coarseness: float = 0.25) -> dict[str, float]:
    """PISA Dunkirk sand (openpile 1.0.3, all four spring components) under a head displacement.

    The soil starts ``case.scour_depth_m`` below the original seabed (general
    scour; a local hole, ``scour_top_width_m`` set, is refused) and runs to the
    toe in ``layers`` equal layers, each with the eq. (7) G0 at its midpoint
    depth below the soil top. Euler-Bernoulli tube of ``wall_m`` with the case
    EI, total weight gamma' + 10 kN/m3, water above the head.

    Domain: head displacement, wall, void ratio and coarseness finite and > 0;
    ``relative_density`` a fraction in ``DUNKIRK_DR_RANGE`` (edges within
    rel 1e-9 count as on them); ``layers`` a whole number >= 1. Returns
    ``head_force_kn``, ``min_shear_kn``, ``soil_top_rotation_rad`` and
    ``embedded_l_over_d``. PISA was calibrated for embedded L/D 2 to 6 and D 5 to 10 m;
    outside it a result may still be returned (``SHEN_D3`` without scour, L/D 8,
    converges at DR 45 %). A failed solve or non-finite worker result (the same
    case at DR 75 and 90 %) raises ``RuntimeError``.
    """
    travel = validate.positive("head_displacement_m", head_displacement_m)
    wall = validate.positive("wall_m", wall_m)
    e0 = validate.positive("void_ratio", void_ratio)
    dr = validate.real("relative_density", relative_density)
    for edge in DUNKIRK_DR_RANGE:
        if math.isclose(dr, edge, rel_tol=1e-9):
            dr = edge
    dr = validate.in_range("relative_density", dr, *DUNKIRK_DR_RANGE)
    n = validate.positive("layers", layers)
    if not n.is_integer():
        raise ValueError("layers must be a whole number")
    n = int(n)
    if case.scour_top_width_m is not None:
        raise ValueError("openpile_dunkirk_scour_head models general scour only; scour_top_width_m must be None")
    d = validate.positive("diameter_m", case.diameter_m)
    if d <= 2 * wall:
        raise ValueError("diameter_m must exceed twice wall_m")
    top = validate.non_negative("head_above_mudline_m", case.head_above_mudline_m)
    scour = validate.non_negative("scour_depth_m", case.scour_depth_m)
    gamma = validate.positive("effective_unit_weight_kn_m3", case.effective_unit_weight_kn_m3)
    bottom = -validate.positive("embedded_length_m", case.embedded_length_m)
    embedded = validate.positive("embedded length below the scour base", -bottom - scour)
    soil = [{"top_m": -scour - embedded * i / n, "bottom_m": -scour - embedded * (i + 1) / n,
             "g0_kpa": dunkirk_g0_kpa(embedded * (i + 0.5) / n, effective_unit_weight_kn_m3=gamma,
                                      k0=case.k0, void_ratio=e0)} for i in range(n)]
    out = run_gpl_worker("openpile_dunkirk_scour_head", {
        "diameter_m": d, "wall_m": wall, "top_m": top, "bottom_m": bottom, "soil_top_m": -scour,
        "ei_kn_m2": validate.positive("ei_kn_m2", case.ei_kn_m2), "total_unit_weight_kn_m3": gamma + 10.0,
        "dr_percent": 100.0 * dr, "layers": soil, "head_displacement_m": travel,
        "coarseness": validate.positive("coarseness", coarseness)})
    keys = ("head_force_kn", "min_shear_kn", "soil_top_rotation_rad")
    try:
        result = {k: validate.finite(k, out[k]) for k in keys}
    except (KeyError, TypeError, ValueError) as exc:
        raise RuntimeError(f"PISA response not established: {exc}") from None
    return result | {"embedded_l_over_d": embedded / d}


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
    "axial_sand", "relative_difference", "API_SAND_K0", "api_sand_curve_difference",
    "api_clay_curve_points", "openpile_pisa_curve", "openpile_pisa_spring", "pisa_spring_ultimate",
    "pisa_spring_difference", "openpile_sand_head", "openpile_sand_springs",
)
