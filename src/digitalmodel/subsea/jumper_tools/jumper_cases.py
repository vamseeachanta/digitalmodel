# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Rigid jumper and spool families into solver-neutral case specs (#7301).

``data/rigid_jumpers`` holds one centreline vertex template per family, in a
local frame: x from the first hub towards the second, y sideways, z up, the
first hub at the origin. Each coordinate is a linear combination of named
dimensions (``span_m``, ``leg_height_m``, ``horizontal_m``, ``dip_m``,
``offset_m``):

- ``inverted_u``: vertical legs up from both hubs joined by one horizontal run
- ``m``: as ``inverted_u`` with a central dip of depth ``dip_m`` between two
  horizontal runs of ``horizontal_m``
- ``u``: seabed U in plan, legs offset sideways by ``offset_m``
- ``z_spool``: seabed Z spool in plan, a dogleg of ``offset_m`` after ``horizontal_m``

These templates are the repository's geometric convention, not published
dimensions. Every dimension, pipe section and material value is a caller input.
Corners are sharp (``mesh_polyline``); bend radii are not modelled.

One public example spool (Orcina F06: leg lengths, 3D bends, pipe section) is
read by :mod:`.f06_example_spool`; its ``f06_section`` gives a ``section``
mapping for :func:`expand_cases`.

Not established in this slice (see #7301): published jumper dimensions beyond
the F06 example, end connections (hub and connector types and loads), insulation and
contents data, bend radii, a modular-generator or solver writer, and a row in
the input-database register (#3954).
"""

from __future__ import annotations

import itertools
import math
from pathlib import Path
from typing import Any, Mapping, Sequence

from digitalmodel.data_systems.engineering_databases import load_rigid_jumpers

from .jumper_fe_model import mesh_polyline
from .jumper_section_properties import SectionInputs, calculate_section_properties

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[4] / "data" / "rigid_jumpers"
NOT_ESTABLISHED = "not established"
CASE_SCHEMA = (
    "case_id", "status", "geometry", "material", "environment", "end_connections",
    "load_case", "method",
)
_SECTION_KEYS = (
    "coating_thickness_m", "pipe_density_kg_m3", "coating_density_kg_m3",
    "contents_density_kg_m3", "water_density_kg_m3", "youngs_modulus_pa", "gravity_m_s2",
)
_GAPS = {
    "section": f"{NOT_ESTABLISHED}: no section inputs with a named source were given",
    "end_connections": f"{NOT_ESTABLISHED}: hub and connector types, stiffness and "
                       "capacity are not in data/rigid_jumpers",
}


def load_families(directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, dict[str, Any]]:
    """Return the validated family rows keyed by family name."""
    return {row["family"]: row for row in load_rigid_jumpers(directory)}


def _number(name: str, value: Any, *, positive: bool) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be {'positive' if positive else 'non-negative'}")
    return float(value)


def family_vertices(
    family: Mapping[str, Any], dimensions: Mapping[str, float]
) -> list[tuple[float, float, float]]:
    """Evaluate a family template; every parameter it names must be given."""
    values = {}
    for name in family["parameters"]:
        if name not in dimensions:
            raise ValueError(f"family {family['family']!r} needs {name!r}")
        values[name] = _number(name, dimensions[name], positive=True)
    if family["family"] == "m" and values["dip_m"] >= values["leg_height_m"]:
        raise ValueError("dip_m must be less than leg_height_m (the dip stays above the hubs)")
    if "horizontal_m" in values and 2 * values["horizontal_m"] >= values["span_m"] \
            and family["family"] == "m":
        raise ValueError("two horizontal runs of horizontal_m must be shorter than span_m")
    if family["family"] == "z_spool" and values["horizontal_m"] >= values["span_m"]:
        raise ValueError("horizontal_m must be shorter than span_m")
    return [
        tuple(float(sum(c * values[n] for n, c in axis.items())) for axis in vertex)
        for vertex in family["vertices"]
    ]


def _positive_list(name: str, values: Any) -> list[float]:
    values = list(values)
    if not values:
        raise ValueError(f"{name} must not be empty")
    return [_number(name, v, positive=True) for v in values]


def _section(pipe: Mapping[str, Any], section: Mapping[str, Any] | None) -> Any:
    if section is None:
        return _GAPS["section"]
    source = section.get("source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("section inputs need a 'source' naming where the values come from")
    missing = [key for key in _SECTION_KEYS if key not in section]
    if missing:
        raise ValueError(f"section inputs need {', '.join(missing)}")
    props = calculate_section_properties(SectionInputs(
        outer_diameter_m=pipe["od_m"], wall_thickness_m=pipe["wt_m"],
        **{key: section[key] for key in _SECTION_KEYS},
    ))
    return {
        "source": source,
        **{key: float(section[key]) for key in _SECTION_KEYS},
        "submerged_weight_n_m": props.submerged_weight_n_m,
        "filled_mass_kg_m": props.filled_mass_kg_m,
        "bending_stiffness_n_m2": props.bending_stiffness_n_m2,
        "axial_stiffness_n": props.axial_stiffness_n,
    }


def expand_cases(
    *,
    families: Sequence[str],
    pipes: Sequence[Mapping[str, Any]],
    spans_m: Any,
    leg_heights_m: Any,
    fixed: Mapping[str, float] | None = None,
    section: Mapping[str, Any] | None = None,
    water_depth_m: float | None = None,
    elements_per_segment: int = 1,
    catalogue: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Expand families x pipes x spans x leg heights into neutral case specs.

    ``fixed`` gives the other dimensions a family needs (``horizontal_m``,
    ``dip_m``, ``offset_m``). A family without ``leg_height_m`` (the seabed
    families) is not repeated over leg heights. Returns one dict per
    combination, in the order family, pipe, span, leg height.
    """
    catalogue_rows = load_families(catalogue)
    for name in families:
        if name not in catalogue_rows:
            raise ValueError(f"unknown family {name!r}; known: {sorted(catalogue_rows)}")
    if not pipes:
        raise ValueError("pipes must not be empty")
    for pipe in pipes:
        for key in ("name", "od_m", "wt_m"):
            if key not in pipe:
                raise ValueError(f"pipe needs {key!r}")
        if 2 * _number("wt_m", pipe["wt_m"], positive=True) >= _number(
                "od_m", pipe["od_m"], positive=True):
            raise ValueError(f"pipe {pipe['name']!r}: wall must be less than half the OD")
    spans = _positive_list("spans_m", spans_m)
    heights = _positive_list("leg_heights_m", leg_heights_m)
    if water_depth_m is not None:
        _number("water_depth_m", water_depth_m, positive=True)
    fixed = dict(fixed or {})

    cases = []
    combos = [
        (name, pipe, span, height)
        for name in families
        for pipe, span in itertools.product(pipes, spans)
        for height in (heights if "leg_height_m" in catalogue_rows[name]["parameters"]
                       else [None])
    ]
    for name, pipe, span, height in combos:
        family = catalogue_rows[name]
        dims = {**fixed, "span_m": span}
        if height is not None:
            dims["leg_height_m"] = height
        vertices = family_vertices(family, dims)
        mesh = mesh_polyline(vertices, [elements_per_segment] * (len(vertices) - 1))
        segments = [math.dist(p, q) for p, q in zip(vertices, vertices[1:])]
        cases.append({
            "case_id": f"{name}-{pipe['name']}-s{span:g}"
                       + ("" if height is None else f"-h{height:g}"),
            "status": "incomplete",
            "geometry": {
                "family": name,
                "plane": family["plane"],
                "dimensions_m": {k: dims[k] for k in family["parameters"]},
                "vertices_m": [list(v) for v in vertices],
                "length_m": sum(segments),
                "bend_count": len(vertices) - 2,
                "mesh_node_count": len(mesh.nodes_m),
                "pipe": {"name": pipe["name"], "od_m": float(pipe["od_m"]),
                         "wt_m": float(pipe["wt_m"])},
            },
            "material": {"section": _section(pipe, section)},
            "environment": {"water_depth_m": water_depth_m},
            "end_connections": _GAPS["end_connections"],
            "load_case": {"type": "jumper_geometry"},
            "method": "data/rigid_jumpers family template; mesh_polyline (sharp corners)",
        })
    return cases
