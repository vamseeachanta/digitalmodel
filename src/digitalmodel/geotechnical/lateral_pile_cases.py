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
import re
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
    ClayGrid,
    PisaSpring,
    _check_fractions,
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
    welch_reese_1972_stiff_clay_cyclic_py,
    welch_reese_1972_stiff_clay_static_py,
)
from digitalmodel.geotechnical.weak_rock_py import K_RM_RANGE, reese_1997_weak_rock_py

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


# Characters kept in a case id; it is also the spec file name, so a path
# separator or any other character is replaced by "_" (#7330 after-merge read).
_CASE_ID_UNSAFE = re.compile(r"[^A-Za-z0-9._=+-]")
_CASE_ID_SAFE = re.compile(r"[A-Za-z0-9][A-Za-z0-9._=+-]*")


def _case_id(values: Sequence[tuple[str, Any]]) -> str:
    """Join ``key=value`` parts; numbers to 12 significant figures (``:.12g``)."""
    parts = [f"{path.split('.')[-1]}={value:.12g}" if isinstance(value, (int, float))
             else f"{path.split('.')[-1]}={value}" for path, value in values]
    return _CASE_ID_UNSAFE.sub("_", "lp-" + "-".join(parts)) if parts else "lp-base"


def _get_path(spec: Mapping[str, Any], path: str) -> Any:
    node: Any = spec
    for key in path.split("."):
        if isinstance(node, list):
            if not re.fullmatch(r"0|[1-9][0-9]*", key):
                raise ValueError(f"invalid list index {key!r} in axis {path}")
            node = node[int(key)]
        elif key in node:
            node = node[key]
        else:
            raise KeyError(f"unknown case path {path}")
    return node


def _axis_value(path: str, current: Any, value: Any) -> Any:
    """Check one axis value against the type of the base value it replaces.

    A boolean flag takes ``bool`` or ``np.bool_``; a text field takes ``str``;
    a mapping or list takes the same kind of container. Any other base value is
    a number, and the axis value must pass ``validate.finite``: booleans, NaN,
    None, masked entries, complex, time values and text are refused. A NumPy
    or Decimal number is stored as a Python ``int`` (integral, over an ``int``
    base value) or ``float``, so the spec stays YAML-safe.
    """
    name = f"axis {path}"
    if isinstance(current, (bool, np.bool_)):
        if not isinstance(value, (bool, np.bool_)):
            raise TypeError(f"{name} is a boolean flag, got {value!r}")
        return bool(value)
    if isinstance(current, str):
        if not isinstance(value, str):
            raise TypeError(f"{name} is text, got {value!r}")
        return value
    if isinstance(current, Mapping):
        if not isinstance(value, Mapping):
            raise TypeError(f"{name} is a mapping, got {value!r}")
        return copy.deepcopy(dict(value))
    if isinstance(current, list):
        if not isinstance(value, (list, tuple)):
            raise TypeError(f"{name} is a list, got {value!r}")
        return copy.deepcopy(list(value))
    number = validate.finite(name, value)
    if isinstance(current, int) and number.is_integer():
        return int(number)
    return 0.0 if number == 0.0 else number


def _axis_values(path: str, values: Any) -> list[Any]:
    if isinstance(values, (str, bytes, Mapping)) or not isinstance(values, (Sequence, np.ndarray)):
        raise TypeError(f"axis {path} must be a list of values, got {values!r}")
    if np.ma.isMaskedArray(values) and np.ma.getmask(values).any():
        raise ValueError(f"axis {path} has a masked entry")
    if isinstance(values, np.ndarray) and values.ndim != 1:
        raise ValueError(f"axis {path} must be one-dimensional")
    items = list(values)
    if not items:
        raise ValueError(f"axis {path} has no values")
    return items


def _check_unique_ids(cases: Sequence[Mapping[str, Any]]) -> None:
    """Refuse a repeated case id; ids that differ only in letter case also collide."""
    seen: dict[str, str] = {}
    for case in cases:
        case_id = case["case_id"]
        if not isinstance(case_id, str) or not _CASE_ID_SAFE.fullmatch(case_id):
            raise ValueError(f"case_id must be a file-name-safe string "
                             f"([A-Za-z0-9._=+-], not starting with '.' or '-'), got {case_id!r}")
        key = case_id.casefold()
        if key in seen:
            raise ValueError(f"duplicate case_id {case_id!r} (also {seen[key]!r}); "
                             "each case needs its own spec file")
        seen[key] = case_id


def expand_case_matrix(base: Mapping[str, Any],
                       axes: Mapping[str, Sequence[Any]]) -> list[dict[str, Any]]:
    """Expand a base spec over a full-factorial matrix of dotted-path axes.

    Paths address existing keys, e.g. ``geometry.diameter_m`` or
    ``soil.layers.0.su_kpa``. List indices start at zero and contain no sign or
    leading zeros. An axis cannot replace another axis's parent. Generated
    metadata replaces any earlier case ID, schema and matrix in the copy.

    The base case and axes are mappings. Each axis is a non-empty list,
    tuple or one-dimensional array without masked entries. Values match
    the field type, with numeric scalars checked by ``validate.finite``.
    Each combination must meet the runner's scalar input requirements.
    IDs must be unique even after rounding numbers to 12 significant figures.
    PISA fractions are finite, strictly increasing in (0, 1] and nonempty.
    Replacing the grid or any fraction fixes the clay sampling, including
    when the supplied fractions equal the defaults.
    """
    if not isinstance(base, Mapping) or not isinstance(axes, Mapping):
        raise TypeError("base and axes must be mappings")
    template = copy.deepcopy(dict(base))
    for key in ("schema", "case_id", "matrix"):
        template.pop(key, None)
    controls = dict(_block(template, "numerics")) if "numerics" in template else {}
    template["numerics"] = controls
    grid = "pisa_normalized_displacements"
    paths = list(axes)
    columns = []
    for path in paths:
        if not isinstance(path, str):
            raise TypeError(f"axis path must be a string, got {path!r}")
        keys = path.split(".")
        if any(".".join(keys[:i]) in axes for i in range(1, len(keys))):
            raise ValueError(f"overlapping matrix axes at {path}")
        # Materialise only controls addressed by an axis. An omitted grid
        # must still be absent when the runner's validator selects sampling.
        if len(keys) > 1 and keys[0] == "numerics" and keys[1] in DEFAULT_NUMERICS:
            controls.setdefault(keys[1], DEFAULT_NUMERICS[keys[1]])
            if keys[1] == grid:
                controls[grid] = list(_check_fractions(controls[grid]))
                controls.pop("pisa_clay_grid", None)  # supersede a replayed mode
        current = _get_path(template, path)
        columns.append([_axis_value(path, current, value)
                        for value in _axis_values(path, axes[path])])
    cases = []
    for combination in itertools.product(*columns):
        spec = copy.deepcopy(template)
        for path, value in zip(paths, combination):
            _set_path(spec, path, copy.deepcopy(value))
        if grid in spec["numerics"]:
            spec["numerics"][grid] = list(_check_fractions(spec["numerics"][grid]))
        # Record the supplied axes before the runner fills in defaults.
        pairs = [(path, _get_path(spec, path)) for path in paths]
        spec, _ = _checked_case(spec)
        cases.append({"schema": CASE_SCHEMA, "case_id": _case_id(pairs),
                      "matrix": {p: copy.deepcopy(v) for p, v in pairs}} | spec)
    _check_unique_ids(cases)
    return cases


def write_case_specs(cases: Sequence[Mapping[str, Any]], directory: Path | str) -> list[Path]:
    """Write one YAML file per case; return the paths in case order.

    Input domain: each case is a mapping whose ``case_id`` is a
    file-name-safe string ([A-Za-z0-9._=+-], first character a letter or
    digit). The ids must be unique, also ignoring letter case (a
    case-insensitive file system would merge them). Existing file names are checked
    before writing the batch. Each file is created exclusively.
    """
    cases = list(cases)
    for case in cases:
        if not isinstance(case, Mapping):
            raise TypeError(f"each case must be a mapping, got {case!r}")
    _check_unique_ids(cases)
    folder = Path(directory)
    folder.mkdir(parents=True, exist_ok=True)
    paths = [folder / f"{case['case_id']}.yml" for case in cases]
    existing = {entry.name.casefold() for entry in folder.iterdir()}
    for path in paths:
        if path.name.casefold() in existing:
            raise FileExistsError(f"case spec already exists: {path}")
    for case, path in zip(cases, paths):
        content = yaml.safe_dump(dict(case), sort_keys=False)
        with path.open("x", encoding="utf-8") as stream:
            stream.write(content)
    return paths


def _curves(spec: Mapping[str, Any], depths: tuple[float, ...],
            numerics: Mapping[str, Any]) -> tuple[Curve, ...]:
    """Build curves at finite nonnegative depths from the checked case and solver controls."""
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
        return _weak_rock_curves(soil["layers"], depths, geometry["diameter_m"])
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
        load = spec["load_case"]
        cycles = load.get("cycles")
        if bool(load.get("cyclic", False)):
            if cycles is None:
                raise ValueError(f"{method}: cyclic loading needs load_case.cycles "
                                 "(number of load cycles N >= 1); no default")
        elif cycles is not None:
            raise ValueError(f"{method}: load_case.cycles is given but load_case.cyclic "
                             "is false")
        grid = (0.0,) + tuple(numerics["grid_first_m"] * numerics["grid_ratio"] ** i
                              for i in range(int(numerics["grid_points"])))
        return _welch_reese_curves(soil["layers"], depths, float(geometry["diameter_m"]),
                                   grid, cycles)
    if method in _PISA_INPUTS:
        fractions = numerics["pisa_normalized_displacements"]
        if method in _PISA_CLAY and (numerics is DEFAULT_NUMERICS
                                     or numerics.get("pisa_clay_grid") == "adaptive"):
            fractions = ClayGrid.ADAPTIVE
        return _pisa_curves(method, soil["layers"], depths, geometry, fractions)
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
_PISA_ALL_COMMON = (
    "Agreement with field tests is not established. The default solver uses an "
    "Euler-Bernoulli beam and the PISA 1D model uses Timoshenko elements. "
    "The calibration range is not enforced.")
# Scope of a four-component run, by method: where its calibration was read and
# which published response it has been compared with.
PISA_ALL_NOT_ESTABLISHED = {
    "pisa_cowden_clay_py": (
        "All four components use the calibration from Byrne et al. (2020) Table 4. "
        "No published pile response is compared. " + _PISA_ALL_COMMON),
    "pisa_bothkennar_clay_py": (
        "All four components use the Bothkennar calibration in Burd et al. (2020) Table 12 "
        "(layered soils), matching OpenPile 1.0.3. No published pile response "
        "is compared. " + _PISA_ALL_COMMON),
    "pisa_dunkirk_sand_py": (
        "All four components use the calibration from Burd et al. (2020) Table 6 "
        "(marine sand). The default beam matches the 1D loads in Table 7 (piles C1 and C4, "
        "DR 75 %) within 1.7 %. For C1 in homogeneous sand at DR 45% and 90%, "
        "the 81-node benchmark gives lower H_sd and higher H_ult than the 3D finite element "
        "loads in Burd et al. (2020) Table 2 (layered soils), both within 10%. "
        + _PISA_ALL_COMMON),
}


def _layer_at(ordered: Sequence[Mapping[str, Any]], depth: float, method: str) -> Mapping[str, Any]:
    """Locate a finite nonnegative depth in a profile checked by _ordered_layers.

    The method name selects the interface rule. Only PISA solver nodes and
    midpoints allow two floating-point steps of roundoff at a layer bottom.
    """
    if not isinstance(method, str) or not method.strip():
        raise ValueError("method must be a nonempty name")
    depth = validate.non_negative("depth", depth)
    for item in ordered:
        top = validate.non_negative("top_m", item["top_m"])
        bottom = validate.positive("bottom_m", item["bottom_m"])
        if method in _PISA_INPUTS:
            bottom += 2 * math.ulp(bottom)
        if top <= depth <= bottom:
            return item
    raise ValueError(f"{method} layers do not cover depth {depth:g} m")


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
    ordered = _checked_pisa_layers(method, layers)
    diameter = validate.positive("geometry.diameter_m", geometry["diameter_m"])
    length = validate.positive("geometry.embedded_length_m", geometry["embedded_length_m"])
    validate.non_negative_values("depths", depths)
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
    """Sort layers and require them contiguous from the mudline, each of positive thickness.

    Accepted domain, checked with ``digitalmodel.common.validate``: ``top_m``
    finite and non-negative, ``bottom_m`` finite, and the thickness
    ``bottom_m - top_m`` positive. A zero-thickness layer is refused: an
    interface node takes the upper layer, so a zero-thickness row would take
    the node on its boundary.
    """
    if not layers:
        raise ValueError(f"{method} needs at least one layer")
    for i, layer in enumerate(layers):
        missing = [name for name in ("top_m", "bottom_m") if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
        top = validate.non_negative(f"{method} layers[{i}].top_m", layer["top_m"])
        bottom = validate.finite(f"{method} layers[{i}].bottom_m", layer["bottom_m"])
        if bottom <= top:
            raise ValueError(f"{method} layers[{i}] must have bottom_m > top_m "
                             f"(positive thickness), got top_m {top:g}, bottom_m {bottom:g}")
    ordered = sorted(layers, key=lambda layer: float(layer["top_m"]))
    if float(ordered[0]["top_m"]) != 0.0:
        raise ValueError(f"{method} layers must be contiguous from the mudline (top_m = 0)")
    for upper, lower in zip(ordered, ordered[1:]):
        if float(lower["top_m"]) != float(upper["bottom_m"]):
            raise ValueError(f"{method} layers must be contiguous: top_m of each layer "
                             "equals bottom_m of the layer above (no gaps or overlaps)")
    return ordered


def _checked_pisa_layers(method: str,
                         layers: Sequence[Mapping[str, Any]]) -> list[Mapping[str, Any]]:
    """Check every PISA layer before any integration; return the ordered layers.

    Every layer is checked, including a thin layer that holds no solver node:
    sigma'_v below it sums its weight. Accepted domain, checked with
    ``digitalmodel.common.validate``: the layer bounds as in ``_ordered_layers``;
    clay ``su_kpa`` and ``g0_kpa`` finite and positive; sand
    ``effective_unit_weight_kn_m3`` and ``g0_kpa`` finite and positive and
    ``relative_density`` a fraction in [0, 1]. Booleans, NaN, infinities,
    None, complex, timedelta/datetime and text are refused.
    """
    for layer in layers:
        missing = [name for name in _PISA_INPUTS[method] if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
    ordered = _ordered_layers(layers, method)
    for layer in ordered:
        name = f"{method} layer {float(layer['top_m']):g}-{float(layer['bottom_m']):g} m"
        validate.positive(f"{name} g0_kpa", layer["g0_kpa"])
        if method in _PISA_CLAY:
            validate.positive(f"{name} su_kpa", layer["su_kpa"])
            continue
        validate.positive(f"{name} effective_unit_weight_kn_m3",
                          layer["effective_unit_weight_kn_m3"])
        validate.in_range(f"{name} relative_density (a fraction)",
                          layer["relative_density"], 0.0, 1.0)
    return ordered


def _pisa_curves(method: str, layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                 geometry: Mapping[str, Any],
                 fractions: Sequence[float] | ClayGrid) -> tuple[Curve, ...]:
    """PISA distributed lateral load springs (``pisa_py``) at each solver node.

    Each layer carries its own su (clay) or effective unit weight and relative
    density (sand) and its own G0; none has a default. For sand, sigma'_v is
    integrated layer by layer. At the mudline sigma'_v = 0, so the sand
    ultimate resistance and its displacement are zero: the spring there is a
    zero curve. A node on a layer interface takes the upper layer, as in the
    api_sand builder.

    Accepted domain: every layer as in ``_checked_pisa_layers`` (checked
    before sigma'_v is integrated, so a thin layer that holds no node is
    checked too); ``diameter_m`` and ``embedded_length_m`` finite and
    positive; ``depths`` finite and non-negative, all through
    ``digitalmodel.common.validate``. Fixed fractions increase in (0, 1].
    Adaptive clay sampling starts from the standard grid only.
    """
    ordered = _checked_pisa_layers(method, layers)
    diameter = validate.positive("geometry.diameter_m", geometry["diameter_m"])
    length = validate.positive("geometry.embedded_length_m", geometry["embedded_length_m"])
    validate.non_negative_values("depths", depths)

    def stress_kpa(depth: float) -> float:
        total = 0.0
        for item in ordered:
            top, bottom = float(item["top_m"]), float(item["bottom_m"])
            if depth > top:
                total += float(item["effective_unit_weight_kn_m3"]) * (min(depth, bottom) - top)
        return total

    curves = []
    for depth in depths:
        layer = _layer_at(ordered, depth, method)
        depth = min(depth, float(layer["bottom_m"]))
        if method in _PISA_CLAY:
            curves.append(_PISA_CLAY[method][0](depth_m=depth, su_kpa=float(layer["su_kpa"]),
                                              g0_kpa=float(layer["g0_kpa"]),
                                              diameter_m=diameter,
                                              normalized_displacements=fractions))
            continue
        dr = layer["relative_density"]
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

    Accepted domain, checked with ``digitalmodel.common.validate`` before any
    curve is built: ``diameter_m`` finite and positive; the layer bounds as
    in ``_ordered_layers``; in every layer ``initial_modulus_kpa`` and
    ``ucs_kpa`` finite and positive, ``rqd_percent`` in [0, 100] and ``k_rm``
    in [0.00005, 0.0005]. ``depths`` is a possibly empty one-dimensional
    sequence of finite, non-negative depths covered by the layers. A node
    on an interface takes the upper layer. Booleans, masked values, NaN,
    None, time values, complex values and text (including "5000") are refused.
    """
    method = "reese_1997_weak_rock"
    diameter = validate.positive("geometry.diameter_m", diameter_m)
    ordered = _ordered_layers(layers, method)
    inputs = {}
    for i, layer in enumerate(layers):
        missing = [name for name in _WEAK_ROCK_INPUTS if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
        name = f"{method} layers[{i}]"
        inputs[id(layer)] = {
            "initial_modulus_kpa": validate.positive(f"{name}.initial_modulus_kpa",
                                                     layer["initial_modulus_kpa"]),
            "ucs_kpa": validate.positive(f"{name}.ucs_kpa", layer["ucs_kpa"]),
            "rqd_percent": validate.in_range(f"{name}.rqd_percent", layer["rqd_percent"],
                                             0.0, 100.0),
            "k_rm": validate.in_range(f"{name}.k_rm", layer["k_rm"], *K_RM_RANGE),
        }
    # Compare nodes and layer bounds in the same precision at interfaces.
    depths_m = validate.non_negative_values("depths", depths)
    if depths_m.ndim != 1:
        raise ValueError("depths must be one-dimensional")
    curves = []
    for depth in depths_m:
        layer = _layer_at(ordered, depth, method)
        curves.append(reese_1997_weak_rock_py(depth_below_rock_m=depth, diameter_m=diameter,
                                              **inputs[id(layer)]))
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
        for name in ("su_kpa", "eps50", "a_s", "k_kn_m3"):
            validate.positive(name, layer[name])
        validate.non_negative("effective_unit_weight_kn_m3", layer["effective_unit_weight_kn_m3"])
    curves = []
    for depth in depths:
        layer = _layer_at(ordered, depth, method)
        soil = ReeseStiffClay(*(float(layer[name]) for name in _REESE_STIFF_CLAY_INPUTS))
        # FHWA-SA-91-048 Eqs. 3.18-3.21 change branches at these displacements.
        ay = soil.a_s * (soil.eps50 * diameter_m)
        # Space points uniformly in sqrt(y) along the curved branches.
        # 96 intervals resolve the layered 970 kN case to within 0.02%.
        curved = (6 * ay * (i / 96)**2 for i in range(1, 96))
        knots = tuple(sorted(set(grid).union((ay, 6 * ay, 18 * ay), curved)))
        curves.append(reese_1975_stiff_clay_static_py(
            soil, depth_m=depth, diameter_m=diameter_m, displacements_m=knots,
            average_su_kpa=_average_su_kpa(ordered, depth),
            effective_stress_kpa=_effective_stress_kpa(ordered, depth)).curve)
    return tuple(curves)


# Layer fields of the Welch and Reese method; the unit weight sits in the
# effective_unit_weight_kn_m3 field shared by the profile, and above the water
# table it is the total unit weight (FHWA-SA-91-048 p. 336, step 2).
_WELCH_REESE_INPUTS = ("su_kpa", "effective_unit_weight_kn_m3", "eps50")


def _welch_reese_curves(layers: Sequence[Mapping[str, Any]], depths: tuple[float, ...],
                        diameter_m: float, grid: tuple[float, ...],
                        cycles: float | None = None) -> tuple[Curve, ...]:
    """Welch and Reese (1972) stiff-clay springs with layered c_a and sigma_v.

    su, unit weight and eps50 have no defaults; each layer supplies them.
    ``cycles`` None gives the static curve; a number N >= 1 gives the curve
    after N cycles (Welch and Reese 1972, Eqs. 9.6 and 10.8, base-10 log).
    """
    method = "welch_reese_1972_stiff_clay"
    ordered = _ordered_layers(layers, method)
    for layer in ordered:
        missing = [name for name in _WELCH_REESE_INPUTS if name not in layer]
        if missing:
            raise ValueError(f"{method} layer is missing {', '.join(missing)}; no defaults")
        # Even layers between nodes contribute to integrated strength and stress.
        validate.positive("su_kpa", layer["su_kpa"])
        validate.positive("eps50", layer["eps50"])
        validate.non_negative("effective_unit_weight_kn_m3", layer["effective_unit_weight_kn_m3"])
    curves = []
    for depth in depths:
        layer = _layer_at(ordered, depth, method)
        soil = WelchReeseStiffClay(*(float(layer[name]) for name in _WELCH_REESE_INPUTS))
        stress = {"average_su_kpa": _average_su_kpa(ordered, depth),
                  "vertical_stress_kpa": _effective_stress_kpa(ordered, depth)}
        if cycles is None:
            built = welch_reese_1972_stiff_clay_static_py(
                soil, depth_m=depth, diameter_m=diameter_m, displacements_m=grid, **stress)
        else:
            built = welch_reese_1972_stiff_clay_cyclic_py(
                soil, depth_m=depth, diameter_m=diameter_m, displacements_m=grid,
                cycles=cycles, **stress)
        curves.append(built.curve)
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


# Layer keys that hold text; every other layer field is a number.
_LAYER_TEXT_KEYS = ("name", "description", "label")


def _whole(name: str, value: Any, minimum: int) -> int:
    """A whole number >= ``minimum``: ``validate.in_range`` plus an integrality test."""
    number = validate.in_range(name, value, minimum, float(2**53))
    if not number.is_integer():
        raise ValueError(f"{name} must be a whole number, got {value!r}")
    return int(number)


def _block(spec: Mapping[str, Any], key: str) -> Mapping[str, Any]:
    block = spec[key]
    if not isinstance(block, Mapping):
        raise TypeError(f"{key} must be a mapping, got {block!r}")
    return block


def _checked_case(spec: Mapping[str, Any]) -> tuple[dict[str, Any], dict[str, Any]]:
    """Check the input domain of ``run_lateral_pile_case`` for direct and matrix cases.

    Geometry, loads and soil are mappings. Dimensions, stiffnesses (including
    optional shear rigidity) and tolerances are positive. Signed loads and
    numeric layer entries are finite. Each spring law checks its layer limits.

    Numbers go through ``digitalmodel.common.validate``, which refuses booleans
    (also ``np.bool_``), masked entries, NaN, infinities, None, complex,
    ``timedelta``/``datetime`` (also ``np.timedelta64``, a NumPy integer) and
    text; the flag ``load_case.cyclic`` must be ``bool`` or ``np.bool_`` (the
    string "false" is refused, not read as True).
    """
    if not isinstance(spec, Mapping):
        raise TypeError(f"spec must be a mapping, got {spec!r}")
    checked = copy.deepcopy(dict(spec))
    geometry = dict(_block(spec, "geometry"))
    for key in ("diameter_m", "shear_rigidity_kn"):
        if key in geometry:
            geometry[key] = validate.positive(f"geometry.{key}", geometry[key])
    for key in ("embedded_length_m", "ei_kn_m2"):
        geometry[key] = validate.positive(f"geometry.{key}", geometry[key])
    load = dict(_block(spec, "load_case"))
    load["head_shear_kn"] = validate.finite("load_case.head_shear_kn", load["head_shear_kn"])
    load["head_moment_kn_m"] = validate.finite("load_case.head_moment_kn_m",
                                               load.get("head_moment_kn_m", 0.0))
    cyclic = load.get("cyclic", False)
    if not isinstance(cyclic, (bool, np.bool_)):
        raise TypeError(f"load_case.cyclic must be a boolean, got {cyclic!r}")
    load["cyclic"] = bool(cyclic)
    if "cycles" in load:
        load["cycles"] = validate.positive("load_case.cycles", load["cycles"])
    soil = copy.deepcopy(dict(_block(spec, "soil")))
    if not isinstance(soil["method"], str):
        raise TypeError(f"soil.method must be a string, got {soil['method']!r}")
    if "pisa_components" in soil and not isinstance(soil["pisa_components"], str):
        raise TypeError(f"soil.pisa_components must be a string, got {soil['pisa_components']!r}")
    if "modulus_kn_m2" in soil:
        soil["modulus_kn_m2"] = validate.positive("soil.modulus_kn_m2", soil["modulus_kn_m2"])
    if "layers" in soil:
        layers = soil["layers"]
        if isinstance(layers, (str, bytes, Mapping)) or not isinstance(layers, Sequence):
            raise TypeError(f"soil.layers must be a list of mappings, got {layers!r}")
        checked_layers = []
        for i, layer in enumerate(layers):
            if not isinstance(layer, Mapping):
                raise TypeError(f"soil.layers[{i}] must be a mapping, got {layer!r}")
            row = {}
            for key, value in layer.items():
                name = f"soil.layers[{i}].{key}"
                if key in _LAYER_TEXT_KEYS:
                    if not isinstance(value, str):
                        raise TypeError(f"{name} must be a string, got {value!r}")
                    row[key] = value
                else:
                    row[key] = validate.finite(name, value)
            checked_layers.append(row)
        soil["layers"] = checked_layers
    raw = spec.get("numerics", {})
    if not isinstance(raw, Mapping):
        raise TypeError(f"numerics must be a mapping, got {raw!r}")
    numerics = DEFAULT_NUMERICS | dict(raw)
    numerics["nodes"] = _whole("numerics.nodes", numerics["nodes"], 5)
    numerics["max_iterations"] = _whole("numerics.max_iterations", numerics["max_iterations"], 1)
    numerics["grid_points"] = _whole("numerics.grid_points", numerics["grid_points"], 1)
    for key in ("displacement_tolerance_m", "force_tolerance_kn", "grid_first_m"):
        numerics[key] = validate.positive(f"numerics.{key}", numerics[key])
    ratio = validate.positive("numerics.grid_ratio", numerics["grid_ratio"])
    if ratio <= 1.0:
        raise ValueError(f"numerics.grid_ratio must be greater than 1, got {ratio!r}")
    numerics["grid_ratio"] = ratio
    numerics["relaxation"] = validate.in_range("numerics.relaxation", numerics["relaxation"],
                                               0.0, 1.0, low_inclusive=False)
    fractions = numerics["pisa_normalized_displacements"]
    if isinstance(fractions, (str, bytes)):
        raise ValueError("numerics.pisa_normalized_displacements must be finite numbers")
    fractions = validate.non_negative_values("numerics.pisa_normalized_displacements", fractions)
    if fractions.ndim != 1:
        raise ValueError("numerics.pisa_normalized_displacements must be one-dimensional")
    numerics["pisa_normalized_displacements"] = [float(f) for f in fractions]
    if soil["method"] in _PISA_CLAY:
        default = "fixed" if "pisa_normalized_displacements" in raw else "adaptive"
        mode = numerics.setdefault("pisa_clay_grid", default)
        if not isinstance(mode, str) or mode not in ("fixed", "adaptive"):
            raise ValueError("pisa_clay_grid must be fixed or adaptive")
        if mode == "adaptive" and not np.array_equal(fractions, DEFAULT_NORMALIZED_DISPLACEMENTS):
            raise ValueError("adaptive clay sampling requires the default fractions")
    if "case_id" in spec and not isinstance(spec["case_id"], str):
        raise TypeError(f"case_id must be a string, got {spec['case_id']!r}")
    checked |= {"geometry": geometry, "load_case": load, "soil": soil, "numerics": numerics}
    return checked, numerics


def run_lateral_pile_case(spec: Mapping[str, Any]) -> dict[str, Any]:
    """Solve one case spec; return head response, peak moment and equilibrium.

    For every method the result carries the head rotation and the displacement
    and bending-moment profiles at the solver nodes (``depths_m``,
    ``displacement_profile_m``, ``moment_profile_kn_m``).

    Positive finite ``geometry.shear_rigidity_kn`` (kappa*G*A) selects Timoshenko.
    Then ``element_rotation_rad`` gives independent midpoint section rotations,
    head rotation extrapolates them and moments use EI times their gradient.
    Otherwise the following Euler-Bernoulli conventions apply.

    Sign convention: z is downward from the mudline and y is positive in the
    direction of positive head shear. The profile moment is EI y'' (central
    difference at interior nodes).
    A positive ``head_moment_kn_m`` is conjugate to +dy/dz and gives a negative
    head moment in the profile. Under a couple alone the Winkler head moves
    in the negative y direction. Shear can reverse that displacement.
    An eccentric load H at height e above the mudline is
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
    finite (0 when absent); ``cyclic`` a boolean; ``cycles`` (when given)
    finite and positive; ``modulus_kn_m2`` finite and positive; every numeric layer field finite (each method checks its own range);
    ``nodes`` a whole number >= 5, ``max_iterations`` and ``grid_points`` whole
    numbers >= 1, tolerances and ``grid_first_m`` positive, ``grid_ratio`` > 1,
    ``relaxation`` in (0, 1], PISA fractions finite and increasing in (0, 1].
    An explicit ``pisa_normalized_displacements`` grid fixes the knots. With
    no grid, clay p-y curves refine the default fractions. Generated cases
    record ``pisa_clay_grid="adaptive"`` for replay when the grid is omitted.
    A fixed grid accepts the recorded fractions without refinement.
    """
    spec, numerics = _checked_case(spec)
    geometry, load = spec["geometry"], spec["load_case"]
    length, ei = geometry["embedded_length_m"], geometry["ei_kn_m2"]
    shear, head_moment = load["head_shear_kn"], load["head_moment_kn_m"]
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
    if "shear_rigidity_kn" in geometry:
        extra["shear_rigidity_kn"] = geometry["shear_rigidity_kn"]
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
    # Second-order one-sided difference at the head (positive y in the load
    # direction, z downward): rotation dy/dz in rad.
    head_rotation = (-3.0 * y[0] + 4.0 * y[1] - y[2]) / (2.0 * h)
    rotations = list(result.element_rotation_rad)
    if rotations:
        moments[1:-1] = [ei * (b - a) / h for a, b in zip(rotations, rotations[1:])]
        head_rotation = (3 * rotations[0] - rotations[1]) / 2
    peak = max(range(nodes), key=lambda i: abs(moments[i]))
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
    if rotations:
        output["element_rotation_rad"] = rotations
    if pisa:
        rotations = rotations or [(b - a) / h for a, b in zip(y, y[1:])]
        output |= {
            "pisa_components": components,
            "toe_displacement_m": y[-1],
            "toe_rotation_rad": rotations[-1],
            "base_shear_kn": result.base_shear_kn,
            "base_moment_kn_m": result.base_moment_kn_m,
            "soil_reaction_kn_m": list(result.soil_reaction_kn_m),
            "element_rotation_rad": rotations,
            "distributed_moment_kn_m_per_m": list(result.distributed_moment_kn_m_per_m),
            "not_established": (PISA_ALL_NOT_ESTABLISHED[method] if components == "all"
                                else PISA_NOT_ESTABLISHED),
        }
    return output
