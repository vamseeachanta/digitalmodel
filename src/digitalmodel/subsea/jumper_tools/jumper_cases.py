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

The templates use the repository's geometric convention. The caller supplies
dimensions, pipe section and material values to :func:`expand_cases`.
By default the mesh keeps sharp corners (``mesh_polyline``). :func:`bend_geometry` fits
tangent arcs of one caller-given bend radius at the interior vertices: a bend
through deflection angle theta trims ``R tan(theta / 2)`` from each adjacent
leg and adds an arc of ``R theta``. It reports the bent centreline length and
the straight length left on each leg, and refuses bends that overlap.
:func:`mesh_bent_centreline` meshes that bent centreline: equal elements on
each straight and equal chords on each arc, with every arc node on the circle.

One public example spool (Orcina F06: leg lengths, 3D bends, pipe section) is
read by :mod:`.f06_example_spool`; its ``f06_section`` gives a ``section``
mapping for :func:`expand_cases`.

:func:`mj02_case` uses the public M-jumper example in the catalogue. Its
central dip extends below the hub elevation. Seabed clearance, end connections,
insulation, contents and a solver writer are not established.
"""

from __future__ import annotations

import itertools
import math
import sys
from pathlib import Path
from typing import Any, Mapping, Sequence

from digitalmodel.common import validate
from digitalmodel.data_systems.engineering_databases import load_rigid_jumpers

from ._validation import element_count
from .jumper_fe_model import JumperMesh, _mesh, mesh_polyline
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
_SECTION_POSITIVE = {"pipe_density_kg_m3", "youngs_modulus_pa", "gravity_m_s2"}
_GAPS = {
    "section": f"{NOT_ESTABLISHED}: no section inputs with a named source were given",
    "end_connections": f"{NOT_ESTABLISHED}: hub and connector types, stiffness and "
                       "capacity are not in data/rigid_jumpers",
}


def load_families(directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, dict[str, Any]]:
    """Return the validated family rows keyed by family name."""
    return {row["family"]: row for row in load_rigid_jumpers(directory)}


def family_vertices(
    family: Mapping[str, Any], dimensions: Mapping[str, float], *,
    m_dip_position: str = "above_hubs",
) -> list[tuple[float, float, float]]:
    """Evaluate the template, measuring the M dip down from the shoulders.

    Accepted inputs (any other value raises ``ValueError``):

    - ``family``: a row from :func:`load_families` (a validated catalogue).
    - ``dimensions``: every name in ``family["parameters"]`` mapped to a
      finite real above zero (``validate.positive``; Python and NumPy integer
      and float scalars accepted). Booleans, NaN, infinities, None, timedelta,
      datetime, complex values and text are refused.
    - ``m_dip_position``: ``"above_hubs"`` or ``"below_hubs"``.

    For the M family the dip is checked against ``leg_height_m``, and when the
    template declares ``horizontal_m`` the two shoulders must be shorter than
    ``span_m`` together. A template that places its shoulders as fractions of
    ``span_m`` has no ``horizontal_m`` to check.
    """
    if not isinstance(m_dip_position, str) or m_dip_position not in ("above_hubs", "below_hubs"):
        raise ValueError("m_dip_position must be above_hubs or below_hubs")
    values = {}
    for name in family["parameters"]:
        if name not in dimensions:
            raise ValueError(f"family {family['family']!r} needs {name!r}")
        try:
            values[name] = validate.positive(name, dimensions[name])
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    if family["family"] == "m":
        if m_dip_position == "above_hubs" and values["dip_m"] >= values["leg_height_m"]:
            raise ValueError("dip_m must be less than leg_height_m for above_hubs")
        if m_dip_position == "below_hubs" and values["dip_m"] <= values["leg_height_m"]:
            raise ValueError("dip_m must exceed leg_height_m for below_hubs")
        if "horizontal_m" in values and 2 * values["horizontal_m"] >= values["span_m"]:
            raise ValueError("two horizontal runs of horizontal_m must be shorter than span_m")
    if family["family"] == "z_spool" and values["horizontal_m"] >= values["span_m"]:
        raise ValueError("horizontal_m must be shorter than span_m")
    return [
        tuple(float(sum(c * values[n] for n, c in axis.items())) for axis in vertex)
        for vertex in family["vertices"]
    ]


def bend_geometry(
    vertices: Sequence[Sequence[float]], bend_radius_m: float
) -> dict[str, Any]:
    """Tangent-arc bends of radius ``bend_radius_m`` at every interior vertex.

    Returns ``bends`` (vertex index, deflection angle, tangent length, arc
    length), ``straight_lengths_m`` per leg after the tangents are trimmed,
    ``minimum_straight_m`` and the bent centreline ``length_m``. Raises
    ``ValueError`` when the tangents of two bends overlap on a leg (beyond a
    1e-9 relative rounding tolerance; an overlap within it is clamped to a
    straight of 0) or a vertex reverses the line.

    Accepted inputs (checked with :mod:`digitalmodel.common.validate`; any
    other value raises ``ValueError``):

    - ``vertices``: at least two points of 2 or 3 coordinates each, as a
      sequence of sequences or a 2-D array (``validate.finite_values``: every
      coordinate a finite real; NumPy integer and float types accepted),
      consecutive points distinct. Leg lengths, the product of two adjacent
      leg lengths and the bent length must fit in a float (coordinates up to
      about 1e154 m always do).
    - ``bend_radius_m``: a finite real above zero (``validate.positive``;
      NumPy scalars and a 0-d numeric array accepted).

    Booleans (Python and NumPy), masked entries, NaN, infinities, None,
    timedelta and datetime values, complex values and text are refused for
    both inputs.
    """
    try:
        radius = validate.positive("bend_radius_m", bend_radius_m)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    # Stacking typed rows can discard masks or turn durations into tick counts.
    if isinstance(vertices, Sequence):
        for row in vertices:
            if hasattr(row, "dtype"):
                validate.finite_values("vertices", row)
    array = validate.finite_values("vertices", vertices)
    if array.size == 0 or (array.ndim == 2 and len(array) < 2):
        raise ValueError("a centreline needs at least two vertices")
    if array.ndim != 2 or array.shape[1] not in (2, 3):
        raise ValueError("vertices must be points of 2 or 3 coordinates each")
    points = [tuple(row) for row in array.tolist()]
    legs = [math.dist(p, q) for p, q in zip(points, points[1:])]
    if min(legs) <= 0:
        raise ValueError("consecutive vertices must not coincide")
    if not all(math.isfinite(leg) for leg in legs):
        raise ValueError("vertices: a leg length does not fit in a float")
    bends = []
    for i in range(1, len(points) - 1):
        a = [q - p for p, q in zip(points[i - 1], points[i])]
        b = [q - p for p, q in zip(points[i], points[i + 1])]
        product = legs[i - 1] * legs[i]
        if not math.isfinite(product) or product < sys.float_info.min:
            raise ValueError(
                f"vertices: legs {i - 1} and {i} are too long or too short for the "
                f"bend angle at vertex {i} to fit in a float")
        cos_theta = sum(x * y for x, y in zip(a, b)) / product
        if not math.isfinite(cos_theta):
            raise ValueError(f"vertices: the bend angle at vertex {i} does not fit in a float")
        theta = math.acos(max(-1.0, min(1.0, cos_theta)))
        if math.isclose(theta, math.pi, abs_tol=1e-9):
            raise ValueError(f"vertex {i} reverses the line; no bend fits")
        bends.append({
            "vertex_index": i,
            "deflection_deg": math.degrees(theta),
            "tangent_length_m": radius * math.tan(theta / 2.0),
            "arc_length_m": radius * theta,
        })
    tangent = [0.0] + [b["tangent_length_m"] for b in bends] + [0.0]
    straights = []
    for j, leg in enumerate(legs):
        left = leg - tangent[j] - tangent[j + 1]
        if left < -1e-9 * leg:
            raise ValueError(
                f"bends of radius {radius} m overlap on leg {j} ({leg:.6g} m long, "
                f"{tangent[j] + tangent[j + 1]:.6g} m of tangent)")
        straights.append(max(left, 0.0))
    length = sum(straights) + sum(b["arc_length_m"] for b in bends)
    if not math.isfinite(length):
        raise ValueError("the bent centreline length does not fit in a float")
    return {
        "bend_radius_m": radius,
        "bends": bends,
        "straight_lengths_m": straights,
        "minimum_straight_m": min(straights),
        "length_m": length,
    }


def mesh_bent_centreline(
    vertices: Sequence[Sequence[float]],
    bend_radius_m: float,
    *,
    elements_per_straight: int,
    elements_per_bend: int,
) -> JumperMesh:
    """Mesh the bent centreline of :func:`bend_geometry`: straights and tangent arcs.

    At an interior vertex V with incoming unit direction a and outgoing b, the
    arc starts at S = V - T a and ends at V + T b, with T = R tan(theta / 2).
    Its centre is S + R n, where n is the unit part of b normal to a, and its
    nodes are C - R cos(phi) n + R sin(phi) a for phi = k theta / elements_per_bend.
    A straight left at zero length (two tangents meeting, within 1e-9 of its
    leg length, or within 1e-9 of it plus 4 units in the last place of the
    largest coordinate when the analytic straight is too) gets no element.
    A collinear vertex gets no arc. A normal component of at most 1e-9 or
    a forward turn within the coordinate rounding error of the adjacent
    leg directions fixes no bend plane and also gets no arc. The model
    covers geometry only and omits ovalisation, wall thinning and bend
    flexibility factors.

    Raises:
        ValueError: as :func:`bend_geometry` (overlapping bends, reversed line,
            invalid vertices or radius), or an element count below 1.
    """
    element_count(elements_per_straight)
    element_count(elements_per_bend)
    geometry = bend_geometry(vertices, bend_radius_m)
    radius = geometry["bend_radius_m"]
    points = [tuple(float(v) for v in p) + (0.0,) * (3 - len(p)) for p in vertices]

    def unit(p, q):
        d = [b - a for a, b in zip(p, q)]
        norm = math.sqrt(sum(x * x for x in d))
        return [x / norm for x in d]

    nodes: list[tuple[float, float, float]] = [points[0]]

    legs = [math.dist(p, q) for p, q in zip(points, points[1:])]
    straights = geometry["straight_lengths_m"]

    def straight_to(target, leg_index):
        start = nodes[-1]
        gap = math.dist(start, target)
        if gap <= 1e-9 * legs[leg_index]:
            return
        # Two tangent arcs that touch far from the origin: rounding of the
        # coordinates alone can exceed 1e-9 of the leg (#8331 review). Allow
        # 4 units in the last place of the largest coordinate, and only where
        # the analytic straight is itself within that allowance, so a
        # straight longer than it is kept (#8382 review).
        allowance = 1e-9 * legs[leg_index] + 4 * math.ulp(
            max(abs(v) for v in (*start, *target)))
        if straights[leg_index] <= allowance and gap <= allowance:
            return
        for k in range(1, elements_per_straight + 1):
            t = k / elements_per_straight
            nodes.append(tuple((1 - t) * a + t * b for a, b in zip(start, target)))

    for bend in geometry["bends"]:
        i = bend["vertex_index"]
        theta = math.radians(bend["deflection_deg"])
        vertex = points[i]
        a = unit(points[i - 1], vertex)
        b = unit(vertex, points[i + 1])
        along = sum(x * y for x, y in zip(a, b))
        normal = [y - along * x for x, y in zip(a, b)]
        norm = math.sqrt(sum(x * x for x in normal))
        # Each leg can lose one coordinate ulp when subtracting rounded
        # survey points. Divide by leg length to bound the direction error.
        resolution = math.hypot(*(
            max(map(math.ulp, axis)) for axis in zip(*points[i - 1:i + 2])
            if min(axis) != max(axis)
        ))
        angle_error = resolution / legs[i - 1] + resolution / legs[i]
        if theta == 0.0 or norm <= 1e-9 or (along > 0 and norm <= angle_error):
            straight_to(vertex, i - 1)
            continue
        normal = [x / norm for x in normal]
        tangent = bend["tangent_length_m"]
        start = tuple(v - tangent * x for v, x in zip(vertex, a))
        centre = [v + radius * x for v, x in zip(start, normal)]
        straight_to(start, i - 1)
        for k in range(1, elements_per_bend + 1):
            phi = k * theta / elements_per_bend
            nodes.append(tuple(
                c - radius * math.cos(phi) * n + radius * math.sin(phi) * x
                for c, n, x in zip(centre, normal, a)))
    straight_to(points[-1], len(legs) - 1)
    if len(nodes) < 2:
        raise ValueError("the bent centreline has no element")
    return _mesh(nodes)


def _positive_list(name: str, values: Any) -> list[float]:
    """A non-empty 1-D array of distinct finite values above zero, as Python floats."""
    if isinstance(values, (str, bytes)):
        raise ValueError(f"{name} must be a sequence of numbers, got {values!r}")
    array = validate.non_negative_values(name, values)
    if array.ndim != 1:
        raise ValueError(f"{name} must be a one-dimensional sequence of numbers")
    if array.size == 0:
        raise ValueError(f"{name} must not be empty")
    if (array == 0).any():
        raise ValueError(f"{name} must be positive")
    numbers = [float(v) for v in array]
    _distinct(name, numbers)
    return numbers


def _distinct(name: str, values: Sequence[Any]) -> None:
    seen: set[Any] = set()
    for value in values:
        if value in seen:
            raise ValueError(f"{name} repeats {value!r}; each case needs its own case_id")
        seen.add(value)


def _text(name: str, value: Any) -> str:
    """A non-blank ``str`` (``np.str_`` included) returned as a plain ``str``."""
    if not isinstance(value, str) or not value.strip() or value != value.strip():
        raise ValueError(f"{name} must be non-blank text without outer spaces, got {value!r}")
    return str(value)


def _tag(value: float) -> str:
    """Shortest ``:g`` text when it reads back exactly, else the exact ``repr``."""
    text = f"{value:g}"
    return text if float(text) == value else repr(value)


def _section(pipe: Mapping[str, Any], section: Mapping[str, Any] | None) -> Any:
    if section is None:
        return _GAPS["section"]
    source = section.get("source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("section inputs need a 'source' naming where the values come from")
    missing = [key for key in _SECTION_KEYS if key not in section]
    if missing:
        raise ValueError(f"section inputs need {', '.join(missing)}")
    values = {
        key: (validate.positive if key in _SECTION_POSITIVE else validate.non_negative)(
            key, section[key])
        for key in _SECTION_KEYS
    }
    props = calculate_section_properties(SectionInputs(
        outer_diameter_m=pipe["od_m"], wall_thickness_m=pipe["wt_m"], **values,
    ))
    return {
        "source": str(source),
        **values,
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
    bend_radius_m: float | None = None,
    elements_per_bend: int | None = None,
    m_dip_position: str = "above_hubs",
) -> list[dict[str, Any]]:
    """Expand families x pipes x spans x leg heights into neutral case specs.

    ``fixed`` gives the other dimensions a family needs (``horizontal_m``,
    ``dip_m``, ``offset_m``). A family without ``leg_height_m`` (the seabed
    families) is not repeated over leg heights. Returns one dict per
    combination, in the order family, pipe, span, leg height. With
    ``bend_radius_m`` each case also records :func:`bend_geometry` (bend list,
    ``bent_length_m``, ``minimum_straight_m``); ``length_m`` stays the
    sharp-corner length. With ``elements_per_bend`` as well, the mesh is
    :func:`mesh_bent_centreline` (``elements_per_segment`` elements on each
    straight, ``elements_per_bend`` chords on each arc) and ``mesh_node_count``
    counts its nodes; ``elements_per_bend`` without ``bend_radius_m`` is refused.

    Accepted inputs (each checked with :mod:`digitalmodel.common.validate`
    before any case is built, so a refused value never reaches a case):

    - ``families``: a sequence (not a string) of distinct catalogue family names.
    - ``pipes``: a non-empty sequence of mappings, each with a distinct,
      non-blank text ``name`` (``np.str_`` allowed) and finite positive
      ``od_m`` and ``wt_m`` (``validate.positive``), with ``2 wt_m < od_m``.
    - ``spans_m``, ``leg_heights_m``: non-empty 1-D sequences or arrays of
      distinct finite values above zero (``validate.non_negative_values``, then
      zero refused). NumPy integer and float arrays are accepted.
    - ``fixed`` (mapping of text names to ``validate.positive`` values),
      ``water_depth_m`` and ``bend_radius_m``: ``validate.positive``, or None.
    - ``section``: None or a mapping with a non-blank text ``source``; its
      density, modulus and gravity keys are ``validate.positive`` and the
      coating thickness, coating, contents and water densities are
      ``validate.non_negative``.
    - ``m_dip_position``: ``above_hubs`` (default) or ``below_hubs``. A bottom
      run at the hub elevation is refused in either mode. No seabed check.
    - ``elements_per_segment``: a Python ``int`` of at least 1.

    Booleans (Python and NumPy), masked entries, NaN, infinities, None,
    timedelta and datetime values, complex values and text where a number is
    expected are refused. Every stored number is a Python ``float`` and every
    stored name a Python ``str``, so each case dumps with ``yaml.safe_dump``.

    ``case_id`` is ``family-pipe-s<span>[-h<leg height>]``; a number is written
    with ``:g`` when that text reads back to the same float and with ``repr``
    otherwise, so distinct values give distinct IDs. A matrix whose case IDs
    repeat is refused.
    """
    element_count(elements_per_segment)
    if elements_per_bend is not None:
        if bend_radius_m is None:
            raise ValueError("elements_per_bend needs bend_radius_m")
        element_count(elements_per_bend)
    if section is not None and not isinstance(section, Mapping):
        raise ValueError(f"section must be a mapping or None, got {section!r}")
    catalogue_rows = load_families(catalogue)
    if isinstance(families, (str, bytes)) or not isinstance(families, Sequence):
        raise ValueError(f"families must be a sequence of family names, got {families!r}")
    families = [_text("family", name) for name in families]
    for name in families:
        if name not in catalogue_rows:
            raise ValueError(f"unknown family {name!r}; known: {sorted(catalogue_rows)}")
    _distinct("families", families)
    if isinstance(pipes, (str, bytes, Mapping)) or not isinstance(pipes, Sequence) or not pipes:
        raise ValueError("pipes must be a non-empty sequence of pipe mappings")
    checked_pipes = []
    for pipe in pipes:
        if not isinstance(pipe, Mapping):
            raise ValueError(f"each pipe must be a mapping, got {pipe!r}")
        for key in ("name", "od_m", "wt_m"):
            if key not in pipe:
                raise ValueError(f"pipe needs {key!r}")
        pipe_name = _text("pipe name", pipe["name"])
        od = validate.positive("od_m", pipe["od_m"])
        wt = validate.positive("wt_m", pipe["wt_m"])
        if 2 * wt >= od:
            raise ValueError(f"pipe {pipe_name!r}: wall must be less than half the OD")
        checked_pipes.append({"name": pipe_name, "od_m": od, "wt_m": wt})
    _distinct("pipe names", [pipe["name"] for pipe in checked_pipes])
    spans = _positive_list("spans_m", spans_m)
    heights = _positive_list("leg_heights_m", leg_heights_m)
    if water_depth_m is not None:
        water_depth_m = validate.positive("water_depth_m", water_depth_m)
    if bend_radius_m is not None:
        bend_radius_m = validate.positive("bend_radius_m", bend_radius_m)
    if fixed is not None and not isinstance(fixed, Mapping):
        raise ValueError(f"fixed must be a mapping of dimension names to values, got {fixed!r}")
    fixed = {_text("fixed dimension name", key): validate.positive(key, value)
             for key, value in (fixed or {}).items()}

    cases = []
    combos = [
        (name, pipe, span, height)
        for name in families
        for pipe, span in itertools.product(checked_pipes, spans)
        for height in (heights if "leg_height_m" in catalogue_rows[name]["parameters"]
                       else [None])
    ]
    for name, pipe, span, height in combos:
        family = catalogue_rows[name]
        dims = {**fixed, "span_m": span}
        if height is not None:
            dims["leg_height_m"] = height
        vertices = family_vertices(family, dims, m_dip_position=m_dip_position)
        segments = [math.dist(p, q) for p, q in zip(vertices, vertices[1:])]
        method = "data/rigid_jumpers family template"
        if elements_per_bend is None:
            mesh = mesh_polyline(vertices, [elements_per_segment] * len(segments))
            method += "; mesh_polyline (sharp corners)"
        bent = {}
        if bend_radius_m is not None:
            bends = bend_geometry(vertices, bend_radius_m)
            bent = {"bend_radius_m": bends["bend_radius_m"], "bent_length_m": bends["length_m"],
                    "minimum_straight_m": bends["minimum_straight_m"], "bends": bends["bends"]}
            method += "; bends: tangent arcs of bend_radius_m (geometry only)"
            if elements_per_bend is not None:
                mesh = mesh_bent_centreline(
                    vertices, bend_radius_m, elements_per_straight=elements_per_segment,
                    elements_per_bend=elements_per_bend)
                method += f"; mesh: tangent arcs, {elements_per_bend} chords per bend"
        cases.append({
            "case_id": f"{name}-{pipe['name']}-s{_tag(span)}"
                       + ("" if height is None else f"-h{_tag(height)}"),
            "status": "incomplete",
            "geometry": {
                "family": name,
                "plane": family["plane"],
                "dimensions_m": {k: dims[k] for k in family["parameters"]},
                "vertices_m": [list(v) for v in vertices],
                "length_m": sum(segments),
                "bend_count": len(vertices) - 2,
                "mesh_node_count": len(mesh.nodes_m),
                "pipe": dict(pipe),
                **bent,
            },
            "material": {"section": _section(pipe, section)},
            "environment": {"water_depth_m": water_depth_m},
            "end_connections": _GAPS["end_connections"],
            "load_case": {"type": "jumper_geometry"},
            "method": method,
        })
    _distinct("case_id", [case["case_id"] for case in cases])
    return cases


def mj02_case(
    *,
    catalogue: str | Path = DEFAULT_CATALOGUE,
    elements_per_segment: int = 1,
    elements_per_bend: int = 4,
) -> dict[str, Any]:
    """Return the incomplete, solver-neutral MJ02 case with a bent mesh.

    The dimensions are Zhu et al. (2022), Processes 10(10), 2133, Table 1.
    Its Figure 1 dimensions L1-L4 between bend tangent points and names D
    the external diameter, so each Table 1 length is a straight tube. With
    R = (R/D) x OD the corner dimensions are leg L1 + R, shoulder L2 + 2R,
    dip L3 + 2R and span 2 (L2 + 2R) + L4 + 2R. The public MJ02 model at
    5d3f3c9f9 reads the lengths corner to corner and is 12 R shorter.
    Wall thickness is (OD - ID) / 2.
    Lengths are in metres. Mesh counts are integers in 1..10,000 per
    straight or bend to bound allocation for this example. Site, material,
    contents and restraints are not established.
    """
    for count in (elements_per_segment, elements_per_bend):
        element_count(count)
        if count > 10_000:
            raise ValueError("MJ02 element count cannot exceed 10000 per straight or bend")
    family = load_families(catalogue).get("m")
    if not family or "example" not in family:
        raise ValueError("catalogue needs the MJ02 M-jumper example")
    row = family["example"]
    radius = row["bend_radius_over_od"] * row["od_m"]
    run = row["horizontal_m"] + 2 * radius
    pipe = {"name": row["id"], "od_m": row["od_m"], "wt_m": (row["od_m"] - row["id_m"]) / 2}
    (case,) = expand_cases(
        families=["m"], pipes=[pipe], catalogue=catalogue,
        spans_m=[2 * run + row["bottom_run_m"] + 2 * radius],
        leg_heights_m=[row["leg_height_m"] + radius],
        fixed={"horizontal_m": run, "dip_m": row["dip_m"] + 2 * radius},
        m_dip_position="below_hubs",
        bend_radius_m=radius,
        elements_per_segment=elements_per_segment, elements_per_bend=elements_per_bend,
    )
    case["geometry"]["citation_id"] = family["citation_id"]
    case["geometry"]["citation"] = family["citation"]
    case["geometry"]["bend_radius_over_od"] = row["bend_radius_over_od"]
    return case
