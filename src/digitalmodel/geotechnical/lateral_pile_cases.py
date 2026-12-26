# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Lateral pile (p-y) case specs: method catalogue, matrix expander and runner.

Units: m, kN, kPa, kN/m³, EI in kN m². The method catalogue is
``data/lateral_pile/`` (data.json, schema.json, sources.yml). A case spec is a
solver-neutral mapping with ``geometry``, ``soil``, ``load_case`` and
``numerics`` blocks; ``run_lateral_pile_case`` solves it with the in-repository
beam-on-springs solver (``py_curves.solve_lateral_pile``) and returns plain
values suitable for a later MCP tool.

Supported soil methods: ``matlock_1970_soft_clay`` (layered soft clay),
``api_rp2a_soft_clay_table`` (the API RP 2A-WSD point table of the same
curve, static and cyclic; layered, with no defaults),
``api_sand`` (sand; C1, C2, C3, k and the effective unit weight are caller
inputs per layer, with no figure fits built in; layered profiles use the
integrated vertical effective stress), ``pisa_cowden_clay_py``,
``pisa_bothkennar_clay_py`` and
``pisa_dunkirk_sand_py`` (PISA springs; su, G0 and relative density per
layer, no defaults; ``soil.pisa_components`` is ``all`` (default: distributed
lateral load, distributed moment, base shear and base moment) or
``distributed_load``) and ``linear_winkler``
(verification springs). Catalogue rows with status
``not_established`` are refused with their recorded gap. Numerical controls are
recorded in every spec; they are solver settings, not engineering limits.
Free-head, free-toe loading only; group effects, scour and design acceptance
are NOT_EVALUATED.
"""

from __future__ import annotations

import copy
import itertools
import json
import math
from pathlib import Path
from typing import Any, Mapping, Sequence

import numpy as np
import yaml
from jsonschema import Draft202012Validator

from digitalmodel.common import validate
from digitalmodel.geotechnical.api_clay_table_py import api_soft_clay_table_py
from digitalmodel.geotechnical.lateral_soil_response import SandPoint, sand_resistance_n_per_m
from digitalmodel.geotechnical.pisa_py import (
    DEFAULT_NORMALIZED_DISPLACEMENTS,
    PisaSpring,
    pisa_bothkennar_clay_hb,
    pisa_bothkennar_clay_mb,
    pisa_bothkennar_clay_mt,
    pisa_bothkennar_clay_py,
    pisa_cowden_clay_hb,
    pisa_cowden_clay_mb,
    pisa_cowden_clay_mt,
    pisa_cowden_clay_py,
    pisa_dunkirk_sand_hb,
    pisa_dunkirk_sand_mb,
    pisa_dunkirk_sand_mt,
    pisa_dunkirk_sand_py,
)
from digitalmodel.geotechnical.py_curves import (
    ClayLayer,
    Curve,
    SoftClay,
    assemble_py_family,
    solve_lateral_pile,
)

from digitalmodel.geotechnical.reese_stiff_clay_py import (
    ReeseStiffClay,
    reese_1975_stiff_clay_static_py,
)
from digitalmodel.geotechnical.stiff_clay_py import modified_matlock_stiff_clay_py
from digitalmodel.geotechnical.welch_reese_stiff_clay_py import (
    WelchReeseStiffClay,
    welch_reese_1972_stiff_clay_static_py,
)
from digitalmodel.geotechnical.weak_rock_py import reese_1997_weak_rock_py

CASE_SCHEMA = "lateral-pile-case/1"
_DATA = Path(__file__).resolve().parents[3] / "data" / "lateral_pile"

# Solver controls, recorded in each generated spec (not geotechnical values).
DEFAULT_NUMERICS: dict[str, Any] = {
    "nodes": 121,
    "displacement_tolerance_m": 1e-8,
    "force_tolerance_kn": 1e-5,
    "max_iterations": 1000,
    "relaxation": 0.5,
    "grid_first_m": 1e-5,
    "grid_ratio": 1.15,
    "grid_points": 100,
    # Fractions of the PISA ultimate normalised displacement at which the
    # conic is sampled (PISA methods only).
    "pisa_normalized_displacements": list(DEFAULT_NORMALIZED_DISPLACEMENTS),
}


def load_py_methods(directory: Path | str | None = None) -> dict[str, dict[str, Any]]:
    """Load and validate the p-y method catalogue; key rows by method id."""
    folder = Path(directory) if directory is not None else _DATA
    document = json.loads((folder / "data.json").read_text(encoding="utf-8"))
    schema = json.loads((folder / "schema.json").read_text(encoding="utf-8"))
    Draft202012Validator(schema).validate(document)
    sources = yaml.safe_load((folder / "sources.yml").read_text(encoding="utf-8"))["sources"]
    methods: dict[str, dict[str, Any]] = {}
    for row in document["methods"]:
        if row["id"] in methods:
            raise ValueError(f"duplicate method id {row['id']}")
        missing = [s for s in row["source_ids"] if s not in sources]
        if missing:
            raise ValueError(f"{row['id']}: unknown sources {missing}")
        implemented = row["status"] == "implemented"
        if implemented != isinstance(row["function"], str):
            raise ValueError(f"{row['id']}: implemented rows name a function, others none")
        if not implemented and (row["constants"] or "not established" not in row["gap"]):
            raise ValueError(f"{row['id']}: a not_established row carries no constants")
        methods[row["id"]] = row
    return methods


def _set_path(spec: dict[str, Any], path: str, value: Any) -> None:
    keys = path.split(".")
    node: Any = spec
    for key in keys[:-1]:
        node = node[int(key)] if isinstance(node, list) else node[key]
    last = keys[-1]
    if isinstance(node, list):
        node[int(last)] = value
    elif last in node:
        node[last] = value
    else:
        raise KeyError(f"unknown case path {path}")


def _case_id(values: Sequence[tuple[str, Any]]) -> str:
    parts = [f"{path.split('.')[-1]}={value:g}" if isinstance(value, (int, float))
             else f"{path.split('.')[-1]}={value}" for path, value in values]
    return "lp-" + "-".join(parts) if parts else "lp-base"


def expand_case_matrix(base: Mapping[str, Any],
                       axes: Mapping[str, Sequence[Any]]) -> list[dict[str, Any]]:
    """Expand a base spec over a full-factorial matrix of dotted-path axes.

    Paths address existing keys, e.g. ``geometry.diameter_m`` or
    ``soil.layers.0.su_kpa``. The base mapping is not modified.
    """
    for path, values in axes.items():
        if not list(values):
            raise ValueError(f"axis {path} has no values")
    template = copy.deepcopy(dict(base))
    template["numerics"] = DEFAULT_NUMERICS | dict(template.get("numerics", {}))
    paths = list(axes)
    cases = []
    for combination in itertools.product(*(list(axes[p]) for p in paths)):
        spec = copy.deepcopy(template)
        for path, value in zip(paths, combination):
            _set_path(spec, path, value)
        pairs = list(zip(paths, combination))
        cases.append({"schema": CASE_SCHEMA, "case_id": _case_id(pairs),
                      "matrix": {p: v for p, v in pairs}} | spec)
    return cases


def write_case_specs(cases: Sequence[Mapping[str, Any]], directory: Path | str) -> list[Path]:
    """Write one YAML file per case; return the paths in case order."""
    folder = Path(directory)
    folder.mkdir(parents=True, exist_ok=True)
    paths = []
    for case in cases:
        path = folder / f"{case['case_id']}.yml"
        path.write_text(yaml.safe_dump(dict(case), sort_keys=False), encoding="utf-8")
        paths.append(path)
    return paths


def _curves(spec: Mapping[str, Any], depths: tuple[float, ...],
            numerics: Mapping[str, Any]) -> tuple[Curve, ...]:
    soil, geometry = spec["soil"], spec["geometry"]
    method = soil["method"]
    row = load_py_methods().get(method)
    if row is None:
        raise ValueError(f"unknown p-y method {method}")
    if row["status"] != "implemented":
        raise ValueError(f"{method}: {row['gap']}")
    if method == "linear_winkler":
        k = float(soil["modulus_kn_m2"])
        if not math.isfinite(k) or k <= 0:
            raise ValueError("modulus_kn_m2 must be positive and finite")
        # Ten metres of linear branch: no plateau inside the loading range.
        return (Curve((0, 10.0), (0, 10.0 * k), "kN/m", True),) * len(depths)
    if method == "matlock_1970_soft_clay":
        layers = [ClayLayer(float(layer["top_m"]), float(layer["bottom_m"]),
                            SoftClay(float(layer["su_kpa"]),
                                     float(layer["effective_unit_weight_kn_m3"]),
                                     float(layer["eps50"]), float(layer["j"])))
                  for layer in soil["layers"]]
        grid = (0.0,) + tuple(numerics["grid_first_m"] * numerics["grid_ratio"] ** i
                              for i in range(int(numerics["grid_points"])))
        family = assemble_py_family(layers=layers, depths_m=depths,
                                    diameter_m=float(geometry["diameter_m"]),
                                    displacements_m=grid,
                                    cyclic=bool(spec["load_case"].get("cyclic", False)))
        return family.curves
    if method == "api_rp2a_soft_clay_table":
        return _api_clay_table_curves(soil["layers"], depths, float(geometry["diameter_m"]),
                                      bool(spec["load_case"].get("cyclic", False)))
    if method == "api_sand":
        return _sand_curves(soil["layers"], depths, float(geometry["diameter_m"]),
                            numerics, bool(spec["load_case"].get("cyclic", False)))
    if method == "reese_1997_weak_rock":
        return _weak_rock_curves(soil["layers"], depths, float(geometry["diameter_m"]))
    if method == "bhattacharya_2006_stiff_clay_cyclic":
        if not bool(spec["load_case"].get("cyclic", False)):
            raise ValueError(f"{method} is a cyclic curve; for static loading use "
                             "matlock_1970_soft_clay (the method keeps the Matlock static curve)")
        grid = (0.0,) + tuple(numerics["grid_first_m"] * numerics["grid_ratio"] ** i
                              for i in range(int(numerics["grid_points"])))
        return _stiff_clay_curves(soil["layers"], depths, float(geometry["diameter_m"]), grid)
    if method == "reese_1975_stiff_clay":
        if bool(spec["load_case"].get("cyclic", False)):
            raise ValueError(f"{method}: only the static curve is built; the cyclic curve "
                             "(FHWA-SA-91-048 Eqs. 3.23-3.26) is not established")
        grid = (0.0,) + tuple(numerics["grid_first_m"] * numerics["grid_ratio"] ** i
                              for i in range(int(numerics["grid_points"])))
        return _reese_stiff_clay_curves(soil["layers"], depths, float(geometry["diameter_m"]),
                                        grid)
    if method == "welch_reese_1972_stiff_clay":
        if bool(spec["load_case"].get("cyclic", False)):
            raise ValueError(f"{method}: only the static curve is built; the cyclic curve "
                             "(FHWA-SA-91-048 Eqs. 3.28-3.29) is not established")
        grid = (0.0,) + tuple(numerics["grid_first_m"] * numerics["grid_ratio"] ** i
                              for i in range(int(numerics["grid_points"])))
        return _welch_reese_curves(soil["layers"], depths, float(geometry["diameter_m"]),
                                   grid)
    if method in _PISA_INPUTS:
        return _pisa_curves(method, soil["layers"], depths, geometry,
                            tuple(float(f) for f in numerics["pisa_normalized_displacements"]))
    raise ValueError(f"{method}: no spring builder in this generator yet")


_PISA_INPUTS = {
    "pisa_cowden_clay_py": ("su_kpa", "g0_kpa"),
    "pisa_bothkennar_clay_py": ("su_kpa", "g0_kpa"),
    "pisa_dunkirk_sand_py": ("effective_unit_weight_kn_m3", "relative_density", "g0_kpa"),
}
PISA_COMPONENTS = ("all", "distributed_load")
# Clay methods: p-y, distributed moment, base shear and base moment builders.
_PISA_CLAY = {
    "pisa_cowden_clay_py": (pisa_cowden_clay_py, pisa_cowden_clay_mt,
                            pisa_cowden_clay_hb, pisa_cowden_clay_mb),
    "pisa_bothkennar_clay_py": (pisa_bothkennar_clay_py, pisa_bothkennar_clay_mt,
                                pisa_bothkennar_clay_hb, pisa_bothkennar_clay_mb),
}
PISA_NOT_ESTABLISHED = (
    "distributed moment, base shear and base moment springs are not carried by "
    "the beam solver (they exist as springs in pisa_py); these results use the "
    "PISA distributed lateral load springs only and do not reproduce a PISA "
    "monopile analysis"
)
PISA_ALL_NOT_ESTABLISHED = (
    "the four PISA components are solved together, but the calibrations are read "
    "through OpenPile 1.0.3 and not from Byrne et al. (2020) or Burd et al. (2020); "
    "no comparison with a published field test or 3D finite element benchmark is "
    "made, and the relative-density calibration range is not established"
)


def _layer_at(ordered: Sequence[Mapping[str, Any]], depth: float, method: str) -> Mapping[str, Any]:
    layer = next((item for item in ordered
                  if float(item["top_m"]) <= depth <= float(item["bottom_m"])), None)
    if layer is None:
        raise ValueError(f"{method} layers do not cover depth {depth:g} m")
    return layer


def _effective_stress_kpa(ordered: Sequence[Mapping[str, Any]], depth: float) -> float:
    total = 0.0
    for item in ordered:
        top, bottom = float(item["top_m"]), float(item["bottom_m"])
        if depth > top:
            total += float(item["effective_unit_weight_kn_m3"]) * (min(depth, bottom) - top)
    return total


def _pisa_rotational_springs(method: str, layers: Sequence[Mapping[str, Any]],
                             depths: tuple[float, ...], geometry: Mapping[str, Any],
                             fractions: tuple[float, ...],
                             ) -> tuple[tuple[PisaSpring, ...], PisaSpring, PisaSpring]:
    """PISA distributed moment springs per element, base shear and base moment.

    Each element takes the moment spring at its midpoint depth, in the layer
    that holds the midpoint. The base springs take su (clay) or sigma'_v and
    relative density (sand) and G0 of the bottom layer at the pile toe. The
    General Dunkirk Sand Model moment spring is built for |p| = 1 kN/m; the
    solver scales it by the element's lateral reaction in each iteration.
    """
    ordered = _ordered_layers(layers, method)
    diameter = float(geometry["diameter_m"])
    length = float(geometry["embedded_length_m"])
    mids = tuple(0.5 * (a + b) for a, b in zip(depths, depths[1:]))
    toe = _layer_at(ordered, length, method)
    if method in _PISA_CLAY:
        _, clay_mt, clay_hb, clay_mb = _PISA_CLAY[method]
        moments = tuple(
            clay_mt(depth_m=z, su_kpa=float(layer["su_kpa"]),
                                g0_kpa=float(layer["g0_kpa"]), diameter_m=diameter,
                                normalized_displacements=fractions)
            for z, layer in ((z, _layer_at(ordered, z, method)) for z in mids))
        base = {"su_kpa": float(toe["su_kpa"]), "g0_kpa": float(toe["g0_kpa"]),
                "diameter_m": diameter, "embedded_length_m": length,
                "normalized_displacements": fractions}
        return moments, clay_hb(**base), clay_mb(**base)
    moments = tuple(
        pisa_dunkirk_sand_mt(depth_m=z, sigma_v_kpa=_effective_stress_kpa(ordered, z),
                             relative_density=float(layer["relative_density"]),
                             g0_kpa=float(layer["g0_kpa"]), p_kn_per_m=1.0,
                             diameter_m=diameter, embedded_length_m=length,
                             normalized_displacements=fractions)
        for z, layer in ((z, _layer_at(ordered, z, method)) for z in mids))
    base = {"sigma_v_kpa": _effective_stress_kpa(ordered, length),
            "relative_density": float(toe["relative_density"]),
            "g0_kpa": float(toe["g0_kpa"]), "diameter_m": diameter,
            "embedded_length_m": length, "normalized_displacements": fractions}
    return moments, pisa_dunkirk_sand_hb(**base), pisa_dunkirk_sand_mb(**base)


def _ordered_layers(layers: Sequence[Mapping[str, Any]], method: str) -> list[Mapping[str, Any]]:
    """Sort layers and require them contiguous from the mudline."""
    if not layers:
        raise ValueError(f"{method} needs at least one layer")
    ordered = sorted(layers, key=lambda layer: float(layer["top_m"]))
    if float(ordered[0]["top_m"]) != 0.0:
        raise ValueError(f"{method} layers must be contiguous from the mudline (top_m = 0)")
    for upper, lower in zip(ordered, ordered[1:]):
        if float(lower["top_m"]) != float(upper["bottom_m"]):
            raise ValueError(f"{method} layers must be contiguous: top_m of each layer "
                             "equals bottom_m of the layer above (no gaps or overlaps)")
    return ordered


def _pisa_curves(method: str, layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                 geometry: Mapping[str, Any],
                 fractions: tuple[float, ...]) -> tuple[Curve, ...]:
    """PISA distributed lateral load springs (``pisa_py``) at each solver node.

    Each layer carries its own su (clay) or effective unit weight and relative
    density (sand) and its own G0; none has a default. For sand, sigma'_v is
    integrated layer by layer. At the mudline sigma'_v = 0, so the sand
    ultimate resistance and its displacement are zero: the spring there is a
    zero curve. A node on a layer interface takes the upper layer, as in the
    api_sand builder.
    """
    for layer in layers:
        missing = [name for name in _PISA_INPUTS[method] if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
    ordered = _ordered_layers(layers, method)
    diameter = float(geometry["diameter_m"])
    length = float(geometry["embedded_length_m"])

    def stress_kpa(depth: float) -> float:
        total = 0.0
        for item in ordered:
            top, bottom = float(item["top_m"]), float(item["bottom_m"])
            if depth > top:
                total += float(item["effective_unit_weight_kn_m3"]) * (min(depth, bottom) - top)
        return total

    curves = []
    for depth in depths:
        layer = next((item for item in ordered
                      if float(item["top_m"]) <= depth <= float(item["bottom_m"])), None)
        if layer is None:
            raise ValueError(f"{method} layers do not cover depth {depth:g} m")
        if method in _PISA_CLAY:
            curves.append(_PISA_CLAY[method][0](depth_m=depth, su_kpa=float(layer["su_kpa"]),
                                              g0_kpa=float(layer["g0_kpa"]),
                                              diameter_m=diameter,
                                              normalized_displacements=fractions))
            continue
        weight = float(layer["effective_unit_weight_kn_m3"])
        if not math.isfinite(weight) or weight <= 0:
            raise ValueError(f"{method} effective_unit_weight_kn_m3 must be positive and finite")
        dr = layer["relative_density"]
        if isinstance(dr, bool) or not isinstance(dr, (int, float)) or not 0.0 <= dr <= 1.0:
            raise ValueError(f"{method} relative_density must be a fraction in [0, 1]")
        sigma = stress_kpa(depth)
        if sigma == 0.0:
            curves.append(Curve((0.0, 1.0), (0.0, 0.0), "kN/m", True))
            continue
        curves.append(pisa_dunkirk_sand_py(depth_m=depth, sigma_v_kpa=sigma,
                                           relative_density=float(dr),
                                           g0_kpa=float(layer["g0_kpa"]),
                                           diameter_m=diameter, embedded_length_m=length,
                                           normalized_displacements=fractions))
    return tuple(curves)


_SAND_INPUTS = ("effective_unit_weight_kn_m3", "c1", "c2", "c3", "subgrade_modulus_kn_m3")


def _sand_curves(layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                 diameter_m: float, numerics: Mapping[str, Any],
                 cyclic: bool) -> tuple[Curve, ...]:
    """API sand springs (OpenPile api_sand notes) sampled on the solver grid.

    The ultimate resistance uses the vertical effective stress sigma'_v, as in
    OpenPile 1.0.3 ``py_curves.api_sand`` (Pmax = min(C3 s D, C1 s X + C2 s D)).
    sigma'_v is integrated layer by layer (sum of gamma' dz); for one layer it
    equals gamma' z. Layers must be contiguous from the mudline.
    """
    if not layers:
        raise ValueError("api_sand needs at least one layer")
    for layer in layers:
        missing = [name for name in _SAND_INPUTS if name not in layer]
        if missing:
            raise ValueError(f"api_sand layer is missing {', '.join(missing)}; no defaults")
    for layer in layers:
        weight = float(layer["effective_unit_weight_kn_m3"])
        if not math.isfinite(weight) or weight <= 0:
            raise ValueError("api_sand effective_unit_weight_kn_m3 must be positive and finite")
    ordered = sorted(layers, key=lambda layer: float(layer["top_m"]))
    if float(ordered[0]["top_m"]) != 0.0:
        raise ValueError("api_sand layers must be contiguous from the mudline (top_m = 0)")
    for upper, lower in zip(ordered, ordered[1:]):
        if float(lower["top_m"]) != float(upper["bottom_m"]):
            raise ValueError("api_sand layers must be contiguous: top_m of each layer "
                             "equals bottom_m of the layer above (no gaps or overlaps)")

    def stress_kpa(depth: float) -> float:
        total = 0.0
        for item in ordered:
            top, bottom = float(item["top_m"]), float(item["bottom_m"])
            if depth > top:
                total += float(item["effective_unit_weight_kn_m3"]) * (min(depth, bottom) - top)
        return total

    grid = (0.0,) + tuple(numerics["grid_first_m"] * numerics["grid_ratio"] ** i
                          for i in range(int(numerics["grid_points"])))
    curves = []
    for depth in depths:
        layer = next((item for item in ordered
                      if float(item["top_m"]) <= depth <= float(item["bottom_m"])), None)
        if layer is None:
            raise ValueError(f"api_sand layers do not cover depth {depth:g} m")
        # SandPoint forms gamma' z; an equivalent unit weight sigma'_v / z
        # reproduces sigma'_v exactly (at the mudline both are zero).
        gamma = (stress_kpa(depth) / depth if depth > 0
                 else float(layer["effective_unit_weight_kn_m3"]))
        point = SandPoint(depth, diameter_m, gamma * 1e3,
                          float(layer["c1"]), float(layer["c2"]), float(layer["c3"]),
                          float(layer["subgrade_modulus_kn_m3"]) * 1e3)
        resistances = tuple(sand_resistance_n_per_m(point, y, cyclic=cyclic) / 1e3
                            for y in grid)
        curves.append(Curve(grid, resistances, "kN/m", True))
    return tuple(curves)


_WEAK_ROCK_INPUTS = ("initial_modulus_kpa", "ucs_kpa", "rqd_percent", "k_rm")


def _weak_rock_curves(layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                      diameter_m: float) -> tuple[Curve, ...]:
    """Reese (1997) weak-rock springs; the rock surface is at the mudline.

    x_r is the depth below the mudline: every layer of this method is rock,
    so a soil overburden above the rock is not represented.
    """
    method = "reese_1997_weak_rock"
    ordered = _ordered_layers(layers, method)
    for layer in ordered:
        missing = [name for name in _WEAK_ROCK_INPUTS if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
    curves = []
    for depth in depths:
        layer = _layer_at(ordered, depth, method)
        curves.append(reese_1997_weak_rock_py(
            depth_below_rock_m=depth, diameter_m=diameter_m,
            **{name: float(layer[name]) for name in _WEAK_ROCK_INPUTS}))
    return tuple(curves)


_STIFF_CLAY_INPUTS = ("su_kpa", "effective_unit_weight_kn_m3", "eps50", "j")


def _stiff_clay_curves(layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                       diameter_m: float, grid: tuple[float, ...]) -> tuple[Curve, ...]:
    """Modified Matlock cyclic stiff-clay springs with integrated sigma'_v.

    su, gamma', eps50 and J have no defaults; each layer supplies them.
    """
    method = "bhattacharya_2006_stiff_clay_cyclic"
    ordered = _ordered_layers(layers, method)
    for layer in ordered:
        missing = [name for name in _STIFF_CLAY_INPUTS if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
    curves = []
    for depth in depths:
        layer = _layer_at(ordered, depth, method)
        soil = SoftClay(*(float(layer[name]) for name in _STIFF_CLAY_INPUTS))
        curves.append(modified_matlock_stiff_clay_py(
            soil, depth_m=depth, diameter_m=diameter_m, displacements_m=grid,
            effective_stress_kpa=_effective_stress_kpa(ordered, depth)).curve)
    return tuple(curves)


_REESE_STIFF_CLAY_INPUTS = ("su_kpa", "effective_unit_weight_kn_m3", "eps50", "a_s",
                            "k_kn_m3")


def _average_su_kpa(ordered: Sequence[Mapping[str, Any]], depth: float) -> float:
    """Average undrained strength over 0..depth (c_a of FHWA-SA-91-048 Eq. 3.14)."""
    if depth == 0:
        return float(ordered[0]["su_kpa"])
    total = 0.0
    for item in ordered:
        top, bottom = float(item["top_m"]), float(item["bottom_m"])
        if depth > top:
            total += float(item["su_kpa"]) * (min(depth, bottom) - top)
    return total / depth


def _reese_stiff_clay_curves(layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                             diameter_m: float, grid: tuple[float, ...]) -> tuple[Curve, ...]:
    """Reese et al. (1975) static stiff-clay springs with layered c_a and sigma'_v.

    su, gamma', eps50, A_s and k have no defaults; each layer supplies them.
    """
    method = "reese_1975_stiff_clay"
    ordered = _ordered_layers(layers, method)
    for layer in ordered:
        missing = [name for name in _REESE_STIFF_CLAY_INPUTS if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
    curves = []
    for depth in depths:
        layer = _layer_at(ordered, depth, method)
        soil = ReeseStiffClay(*(float(layer[name]) for name in _REESE_STIFF_CLAY_INPUTS))
        curves.append(reese_1975_stiff_clay_static_py(
            soil, depth_m=depth, diameter_m=diameter_m, displacements_m=grid,
            average_su_kpa=_average_su_kpa(ordered, depth),
            effective_stress_kpa=_effective_stress_kpa(ordered, depth)).curve)
    return tuple(curves)


# Layer fields of the Welch and Reese method; the unit weight sits in the
# effective_unit_weight_kn_m3 field shared by the profile, and above the water
# table it is the total unit weight (FHWA-SA-91-048 p. 336, step 2).
_WELCH_REESE_INPUTS = ("su_kpa", "effective_unit_weight_kn_m3", "eps50")


def _welch_reese_curves(layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                        diameter_m: float, grid: tuple[float, ...]) -> tuple[Curve, ...]:
    """Welch and Reese (1972) static stiff-clay springs with layered c_a and sigma_v.

    su, unit weight and eps50 have no defaults; each layer supplies them.
    """
    method = "welch_reese_1972_stiff_clay"
    ordered = _ordered_layers(layers, method)
    for layer in ordered:
        missing = [name for name in _WELCH_REESE_INPUTS if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
    curves = []
    for depth in depths:
        layer = _layer_at(ordered, depth, method)
        soil = WelchReeseStiffClay(*(float(layer[name]) for name in _WELCH_REESE_INPUTS))
        curves.append(welch_reese_1972_stiff_clay_static_py(
            soil, depth_m=depth, diameter_m=diameter_m, displacements_m=grid,
            average_su_kpa=_average_su_kpa(ordered, depth),
            vertical_stress_kpa=_effective_stress_kpa(ordered, depth)).curve)
    return tuple(curves)


# The SoftClay fields, in order; the same inputs as the Matlock and stiff-clay methods.
_API_CLAY_TABLE_INPUTS = _STIFF_CLAY_INPUTS


def _api_clay_table_curves(layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                           diameter_m: float, cyclic: bool) -> tuple[Curve, ...]:
    """API RP 2A-WSD point-table soft-clay springs with integrated sigma'_v.

    su, gamma', eps50 and J have no defaults; each layer supplies them.
    """
    method = "api_rp2a_soft_clay_table"
    ordered = _ordered_layers(layers, method)
    for layer in ordered:
        missing = [name for name in _API_CLAY_TABLE_INPUTS if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
    curves = []
    for depth in depths:
        layer = _layer_at(ordered, depth, method)
        soil = SoftClay(*(float(layer[name]) for name in _API_CLAY_TABLE_INPUTS))
        curves.append(api_soft_clay_table_py(
            soil, depth_m=depth, diameter_m=diameter_m, cyclic=cyclic,
            effective_stress_kpa=_effective_stress_kpa(ordered, depth)).curve)
    return tuple(curves)


def _checked_spec(spec: Mapping[str, Any]) -> tuple[dict[str, Any], float, float, float, float]:
    """Check every numeric input of a case spec with ``digitalmodel.common.validate``.

    Returns the merged numerics and the length, EI, head shear and head moment
    as floats. Booleans, NaN, infinities, None, text, complex, datetime and
    timedelta values (``np.timedelta64`` included) and masked entries are refused.
    """
    geometry, load, soil = spec["geometry"], spec["load_case"], spec["soil"]
    numerics = DEFAULT_NUMERICS | dict(spec.get("numerics", {}))
    length = validate.positive("geometry.embedded_length_m", geometry["embedded_length_m"])
    ei = validate.positive("geometry.ei_kn_m2", geometry["ei_kn_m2"])
    if "diameter_m" in geometry:
        validate.positive("geometry.diameter_m", geometry["diameter_m"])
    if "head_shear_kn" not in load:
        raise KeyError("load_case.head_shear_kn is required; no default")
    shear = validate.finite("load_case.head_shear_kn", load["head_shear_kn"])
    moment = validate.finite("load_case.head_moment_kn_m", load.get("head_moment_kn_m", 0.0))
    if not isinstance(load.get("cyclic", False), (bool, np.bool_)):
        raise TypeError(f"load_case.cyclic must be a boolean, got {load['cyclic']!r}")
    if "modulus_kn_m2" in soil:
        validate.positive("soil.modulus_kn_m2", soil["modulus_kn_m2"])
    for index, layer in enumerate(soil.get("layers", ())):
        for key, value in layer.items():
            validate.finite(f"soil.layers.{index}.{key}", value)
    # Counts: whole numbers; the upper bound is the exact-integer range of a float.
    for key, low in (("nodes", 5), ("max_iterations", 1), ("grid_points", 1)):
        count = validate.in_range(f"numerics.{key}", numerics[key], low, 2**53)
        if not count.is_integer():
            raise ValueError(f"numerics.{key} must be a whole number, got {numerics[key]!r}")
        numerics[key] = int(count)
    for key in ("displacement_tolerance_m", "force_tolerance_kn", "grid_first_m"):
        numerics[key] = validate.positive(f"numerics.{key}", numerics[key])
    numerics["relaxation"] = validate.in_range(
        "numerics.relaxation", numerics["relaxation"], 0.0, 1.0, low_inclusive=False)
    numerics["grid_ratio"] = validate.positive("numerics.grid_ratio", numerics["grid_ratio"])
    if numerics["grid_ratio"] <= 1.0:
        raise ValueError(f"numerics.grid_ratio must exceed 1, got {numerics['grid_ratio']!r}")
    numerics["pisa_normalized_displacements"] = validate.finite_values(
        "numerics.pisa_normalized_displacements",
        numerics["pisa_normalized_displacements"]).tolist()
    return numerics, length, ei, shear, moment


def run_lateral_pile_case(spec: Mapping[str, Any]) -> dict[str, Any]:
    """Solve one case spec; return head response, peak moment and equilibrium.

    For every method the result carries the head rotation and the displacement
    and bending-moment profiles at the solver nodes (``depths_m``,
    ``displacement_profile_m``, ``moment_profile_kn_m``).

    Sign convention: z is downward from the mudline and y is positive in the
    direction of positive head shear. The profile moment is EI y'' (central
    difference at interior nodes), so it is positive under positive head shear.
    A positive ``head_moment_kn_m`` is conjugate to +dy/dz and gives negative
    moments; an eccentric load H at height e above the mudline is
    ``head_moment_kn_m = -H e``. The end values are the natural boundary
    conditions: EI y''(0) = -M at the head, and EI y''(L) = -M_b at the toe,
    where M_b is ``base_moment_kn_m`` of the PISA base moment spring (0 for a
    free toe, every other method). ``max_moment_kn_m`` is the largest |moment|
    over all nodes, the head and toe included.

    ``head_rotation_rad`` is the head value: dy/dz at z = 0 from the
    second-order one-sided difference. The PISA ``element_rotation_rad[0]`` is
    the first-order rotation of the first element, at its midpoint z = h/2.

    Accepted inputs, checked with ``digitalmodel.common.validate``:
    ``embedded_length_m``, ``ei_kn_m2`` and ``diameter_m`` (when given) finite
    and positive; ``head_shear_kn`` finite (required) and ``head_moment_kn_m``
    finite (0 when absent); ``cyclic`` a boolean; ``modulus_kn_m2`` finite and
    positive; every layer field finite (each method checks its own range);
    ``nodes`` a whole number >= 5, ``max_iterations`` and ``grid_points`` whole
    numbers >= 1, tolerances and ``grid_first_m`` positive, ``grid_ratio`` > 1,
    ``relaxation`` in (0, 1], ``pisa_normalized_displacements`` finite values.
    """
    numerics, length, ei, shear, head_moment = _checked_spec(spec)
    geometry = spec["geometry"]
    nodes = numerics["nodes"]
    depths = tuple(length * i / (nodes - 1) for i in range(nodes))
    curves = _curves(spec, depths, numerics)
    method = spec["soil"]["method"]
    pisa = method in _PISA_INPUTS
    components = spec["soil"].get("pisa_components", "all") if pisa else None
    extra: dict[str, Any] = {}
    if pisa:
        if components not in PISA_COMPONENTS:
            raise ValueError(f"pisa_components must be one of {', '.join(PISA_COMPONENTS)}")
        if components == "all":
            moments, base_shear, base_moment = _pisa_rotational_springs(
                method, spec["soil"]["layers"], depths, geometry,
                tuple(float(f) for f in numerics["pisa_normalized_displacements"]))
            extra = {"moment_springs": moments,
                     "moment_scales_with_reaction": method == "pisa_dunkirk_sand_py",
                     "base_shear_spring": base_shear, "base_moment_spring": base_moment}
    result = solve_lateral_pile(
        depths_m=depths, ei_kn_m2=ei, curves=curves,
        head_shear_kn=shear,
        head_moment_kn_m=head_moment,
        displacement_tolerance_m=numerics["displacement_tolerance_m"],
        force_tolerance_kn=numerics["force_tolerance_kn"],
        max_iterations=numerics["max_iterations"],
        relaxation=numerics["relaxation"],
        **extra,
    )
    y, h = result.displacements_m, depths[1]
    # End values are the natural boundary conditions EI y''(0) = -M and
    # EI y''(L) = -M_b (0.0 - x keeps an unloaded end at +0.0).
    moments = ([0.0 - head_moment]
               + [ei * (y[i - 1] - 2 * y[i] + y[i + 1]) / h**2 for i in range(1, nodes - 1)]
               + [0.0 - result.base_moment_kn_m])
    peak = max(range(nodes), key=lambda i: abs(moments[i]))
    # Second-order one-sided difference at the head (positive y in the load
    # direction, z downward): rotation dy/dz in rad.
    head_rotation = (-3.0 * y[0] + 4.0 * y[1] - y[2]) / (2.0 * h)
    output: dict[str, Any] = {
        "case_id": spec.get("case_id", "lp-base"),
        "method": spec["soil"]["method"],
        "head_displacement_m": y[0],
        "head_rotation_rad": head_rotation,
        "max_moment_kn_m": abs(moments[peak]),
        "max_moment_depth_m": depths[peak],
        "iterations": result.iterations,
        "residual_kn": result.residual_kn,
        "force_balance_kn": result.force_balance_kn,
        "moment_balance_kn_m": result.moment_balance_kn_m,
        "depths_m": list(depths),
        "displacement_profile_m": list(y),
        "moment_profile_kn_m": moments,
        "numerics": numerics,
    }
    if pisa:
        rotations = [(b - a) / h for a, b in zip(y, y[1:])]
        output |= {
            "pisa_components": components,
            "toe_displacement_m": y[-1],
            "toe_rotation_rad": rotations[-1],
            "base_shear_kn": result.base_shear_kn,
            "base_moment_kn_m": result.base_moment_kn_m,
            "soil_reaction_kn_m": list(result.soil_reaction_kn_m),
            "element_rotation_rad": rotations,
            "distributed_moment_kn_m_per_m": list(result.distributed_moment_kn_m_per_m),
            "not_established": (PISA_ALL_NOT_ESTABLISHED if components == "all"
                                else PISA_NOT_ESTABLISHED),
        }
    return output
