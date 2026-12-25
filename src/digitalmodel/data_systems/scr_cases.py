# ABOUTME: Steel catenary riser rows from data/scr_configurations as solver-neutral case specs (#7289).
# ABOUTME: Line-type section properties by closed form; parametric matrices via parametrics.case_spec.
"""Steel catenary riser (SCR) case specs from the cited catalogue (#7289).

Rows come from ``data/scr_configurations`` only (the public Orcina A05 example
models, converted to SI; see the catalogue's ``sources.yml``).

``base_case_spec`` writes one row as a solver-neutral case spec with the eight
sections of ``digitalmodel.parametrics.case_spec.CASE_SPEC_SCHEMA``.
``line_type`` gives the riser pipe line type with closed-form steel section
properties:

- wall ``t = (OD - ID) / 2``;
- steel area ``A = pi/4 (OD^2 - ID^2)``, steel mass ``rho_s A``;
- ``EA = E A`` and ``EI = E pi/64 (OD^4 - ID^4)`` (steel only; coating
  stiffness neglected);
- coating mass ``rho_c pi/4 ((OD + 2 t_c)^2 - OD^2)``.

``expand_matrix`` varies dotted paths of a base spec with
``parametrics.case_spec.full_factorial``. A varied water depth or hang-off
angle changes the catenary, so the cited line length no longer applies: it is
set to ``None`` and the solver's static solution must supply it. This holds
for an axis on the geometry path itself and for an axis that replaces a
section holding it (``environment``, ``structure``). Every axis value is held
to the catalogue's domain for the paths it sets (``AXIS_DOMAINS``).

``modular_case`` writes a flex-joint row as a bare-pipe case spec that
``digitalmodel.parametrics.case_spec_orcaflex.to_modular_spec`` takes (OrcaFlex
units: m, te, kN, kPa): the row's End A flex-joint section
(``flex_joint_section``: length, target segment length, OD and bore; bare
steel, as the source ``Flexjoint`` line type has no coating), the row's
``straked_section`` (the source line's run of ``Straked`` sections after
End A, its length summed) at the caller's segment length, one section
of the riser pipe, steel section plus coating mass, the row's End B
``flowline_section`` (the source line's last run of ``Flowline`` sections,
its length summed, with the flowline bore and its own coating) at the caller's
segment length, the riser pipe taking the rest of the cited line length,
the row's seabed and regular wave,
the row's Reynolds-number normal drag table (``normal_drag``: the table, each
line type's source Cdn, the kinematic viscosity and the Reynolds-number basis),
each line type's source axial drag coefficient (``axial_drag``: Cdz 0 for the
flex-joint, riser pipe and flowline types of the A05 rows, so the generator
default of 0.008 never applies),
and the row's flex-joint moment-angle table at End A
(``structure.end_stiffness_tables``, moment N.m to kN.m; End A names it by
``bending_stiffness_table``, as the source line's End A names its
"Flexjoint Stiffness" table).
The layout (vessel and end positions, azimuths, End B declination, segment
length, added-mass coefficient, wave heading, time step) is caller input,
because the catalogue holds none of it. With the layout of example
``orcaflex_scr_a05_semisub_bare_pipe`` of ``data/case_spec_examples`` the
writer gives that example's riser pipe line type, End B and environment; the
example has no flex-joint, straked or flowline section.

The straked line type carries the steel section and both layers of the
source coating (``coating_layers``, inner layer first; the source gives the
strakes only through this coating and the Cdn, and strake geometry is not
held): mass per length is the steel plus
``sum rho_i pi/4 (D_i^2 - D_(i-1)^2)`` with ``D_0 = OD`` and
``D_i = D_(i-1) + 2 t_i``; the outer diameter is the coated diameter ``D_n``,
which the General line type uses for drag and buoyancy; ``EA`` and ``EI``
are the steel section, with the steel OD and bore as stress diameters; Cdn
and Cdz are the source values (1.6 and 0.25).

Not covered (see #7289): published field configurations, TLP and FPSO hosts,
site soil, cited parametric ranges, and in the modular writer the source's
segment lengths along the straked, riser pipe and flowline runs,
current, vessel motions and the tapered stress-joint row (the source table
holds two points of the profile, and the shape between them is not
established).
"""

from __future__ import annotations

import copy
import math
from functools import partial
from pathlib import Path
from typing import Any

from digitalmodel.common import validate
from digitalmodel.data_systems.engineering_databases import load_scr_configurations
from digitalmodel.parametrics.case_spec import CaseSpecError, full_factorial, validate_case_spec

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "scr_configurations"

LAYOUT_KEYS = ("vessel_name", "vessel_type_name", "vessel_position_m", "end_a_position_m",
               "end_a_azimuth_deg", "end_b_position_m", "end_b_azimuth_deg",
               "end_b_declination_deg", "segment_length_m", "added_mass_coefficient",
               "wave_heading_deg", "time_step_s")

MODULAR_CASE_NOT_ESTABLISHED = (
    "current is not carried",
    "the source's segment lengths are not carried; the caller's segment length "
    "applies to every section after the End A section",
    "vessel motions and the source's vessel trim are not carried",
    "static equilibrium and dynamics are not run (no OrcaFlex licence)",
)

_GEOMETRY_PATHS = ("environment.water_depth_m", "structure.hang_off_angle_from_vertical_deg")
_LENGTH_PATH = "structure.line_length_m"
_LENGTH_NOTE = ("not established: water depth or hang-off angle is varied, so the solver's "
                "static catenary must set the length")


def _text(choices: tuple[str, ...] | None, name: str, value: Any) -> str:
    """A non-blank string, one of ``choices`` when given."""
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must be non-blank text, got {value!r}")
    if choices is not None and value not in choices:
        raise ValueError(f"{name} must be one of {list(choices)}, got {value!r}")
    return value


_POSITIVE = validate.positive
_NON_NEGATIVE = validate.non_negative
_FREE_TEXT = partial(_text, None)

#: Accepted domain of each spec path an ``expand_matrix`` axis may set, the
#: catalogue schema's domain for the same quantity (``data/scr_configurations/
#: schema.json``). ``*`` is any list index. Numbers: a real, finite scalar
#: (Python or NumPy integer or float, Fraction, Decimal); booleans, NumPy
#: booleans, masked values, NaN, infinity, None, time and complex values and
#: text are refused. Text: a non-blank string, from the listed set where given.
AXIS_DOMAINS: dict[str, Any] = {
    "structure.riser_type": partial(_text, ("SCR",)),
    "structure.host_type": partial(_text, ("semisubmersible", "spar", "tlp", "fpso")),
    "structure.top_termination": partial(_text, ("flex_joint", "tapered_stress_joint")),
    "structure.hang_off_angle_from_vertical_deg": partial(
        validate.in_range, low=0.0, high=90.0, high_inclusive=False),
    "structure.hang_off_angle_axes": _FREE_TEXT,
    "structure.line_length_m": _POSITIVE,
    "structure.contents_density_kg_per_m3": _POSITIVE,
    "structure.contents_pressure_pa": _POSITIVE,
    **{f"line_types.*.{key}": _POSITIVE for key in (
        "outer_diameter_m", "inner_diameter_m", "wall_thickness_m", "coating_thickness_m",
        "coating_density_kg_per_m3", "steel_density_kg_per_m3", "youngs_modulus_pa", "smys_pa",
        "steel_mass_kg_per_m", "coating_mass_kg_per_m", "axial_stiffness_n",
        "bending_stiffness_n_m2", "flowline_inner_diameter_m")},
    "line_types.*.name": _FREE_TEXT,
    "line_types.*.poisson_ratio": partial(validate.in_range, low=0.0, high=0.5, low_inclusive=False),
    "environment.water_depth_m": _POSITIVE,
    "environment.seawater_density_kg_per_m3": _POSITIVE,
    "environment.wave.type": partial(_text, ("dean_stream", "airy", "stokes_5th")),
    "environment.wave.height_m": _POSITIVE,
    "environment.wave.period_s": _POSITIVE,
    "environment.current.reference_speed_m_per_s": _POSITIVE,
    "environment.current.profile": _FREE_TEXT,
    "soil.model": _FREE_TEXT,
    "soil.normal_stiffness_n_per_m_per_m2": _POSITIVE,
    "soil.shear_stiffness_n_per_m_per_m2": _POSITIVE,
    "soil.lateral_friction": _NON_NEGATIVE,
    "soil.axial_friction": _NON_NEGATIVE,
}


def _domain_tree() -> dict[str, Any]:
    tree: dict[str, Any] = {}
    for path, check in AXIS_DOMAINS.items():
        node = tree
        *parents, leaf = path.split(".")
        for part in parents:
            node = node.setdefault(part, {})
        node[leaf] = check
    return tree


_DOMAIN_TREE = _domain_tree()


def _clean(node: Any, name: str, value: Any) -> Any:
    """Check ``value`` against the domain ``node``; numbers come back as float.

    A Python ``int`` or ``float`` is kept as given, so the case id (a digest
    of the parameters) is unchanged; other accepted numbers (NumPy, Fraction,
    Decimal) become ``float``, which JSON can write.
    """
    if callable(node):
        checked = node(name, value)
        return value if type(value) in (int, float) else checked
    if "*" in node:
        if not isinstance(value, (list, tuple)) or not value:
            raise ValueError(f"{name} must be a non-empty list, got {value!r}")
        return [_clean(node["*"], f"{name}.{i}", item) for i, item in enumerate(value)]
    if not isinstance(value, dict):
        raise ValueError(f"{name} must be an object, got {value!r}")
    out = dict(value)
    for key, sub in node.items():
        if key not in value:
            raise ValueError(f"{name}: no {key!r}")
        out[key] = _clean(sub, f"{name}.{key}", value[key])
    return out


def _clean_axis(path: Any, values: Any) -> list[Any]:
    if not isinstance(values, (list, tuple)) or not values:
        raise CaseSpecError(f"axis {path!r} needs at least one value")
    if not isinstance(path, str):
        return list(values)  # full_factorial refuses the path
    node: Any = _DOMAIN_TREE
    for part in path.split("."):
        if callable(node):
            return list(values)  # a path below a value: full_factorial refuses it
        key = part if part in node else "*" if "*" in node and part.isdigit() else None
        if key is None:
            return list(values)  # a path with no domain (a note), or one full_factorial refuses
        node = node[key]
    return [_clean(node, path, value) for value in values]


def _diameters(case: dict[str, Any]) -> None:
    for index, lt in enumerate(case["line_types"]):
        for key in ("inner_diameter_m", "flowline_inner_diameter_m"):
            if not lt[key] < lt["outer_diameter_m"]:
                raise ValueError(f"line_types.{index}.{key} {lt[key]!r} must be below "
                                 f"the outer diameter {lt['outer_diameter_m']!r}")


def scr_row(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Return one validated catalogue row with its citation."""
    rows = {row["id"]: row for row in load_scr_configurations(directory)}
    if row_id not in rows:
        raise ValueError(f"no SCR row {row_id!r}; known: {sorted(rows)}")
    return rows[row_id]


def line_type(row: dict[str, Any]) -> dict[str, Any]:
    """Riser pipe line type of a row, with closed-form steel section properties."""
    od, bore = row["od_m"], row["riser_pipe_id_m"]
    area = math.pi / 4.0 * (od**2 - bore**2)
    coated = od + 2.0 * row["coating_thickness_m"]
    coating_area = math.pi / 4.0 * (coated**2 - od**2)
    e = row["youngs_modulus_pa"]
    return {
        "name": f"{row['id']}-riser-pipe",
        "outer_diameter_m": od,
        "inner_diameter_m": bore,
        "wall_thickness_m": (od - bore) / 2.0,
        "coating_thickness_m": row["coating_thickness_m"],
        "coating_density_kg_per_m3": row["coating_density_kg_per_m3"],
        "steel_density_kg_per_m3": row["steel_density_kg_per_m3"],
        "youngs_modulus_pa": e,
        "poisson_ratio": row["poisson_ratio"],
        "smys_pa": row["smys_pa"],
        "steel_mass_kg_per_m": row["steel_density_kg_per_m3"] * area,
        "coating_mass_kg_per_m": row["coating_density_kg_per_m3"] * coating_area,
        "axial_stiffness_n": e * area,
        "bending_stiffness_n_m2": e * math.pi / 64.0 * (od**4 - bore**4),
        "flowline_inner_diameter_m": row["flowline_id_m"],
    }


def _source(row: dict[str, Any]) -> str:
    citation = row["citation"]
    return f"{citation['publisher']}, {citation['title']}; {citation['page']}"


def base_case_spec(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Write one catalogue row as a solver-neutral case spec."""
    row = scr_row(row_id, directory)
    spec = {
        "case_id": f"scr-{row['id']}",
        "basis": {"status": "cited", "statement": f"data/scr_configurations row {row['id']}: {_source(row)}"},
        "structure": {
            "riser_type": "SCR",
            "host_type": row["host_type"],
            "top_termination": row["top_termination"],
            "hang_off_angle_from_vertical_deg": row["hang_off_angle_from_vertical_deg"],
            "hang_off_angle_axes": "vessel axes; host trim not applied",
            "line_length_m": row["line_length_m"],
            "contents_density_kg_per_m3": row["contents_density_kg_per_m3"],
            "contents_pressure_pa": row["contents_pressure_pa"],
        },
        "line_types": [line_type(row)],
        "environment": {
            "water_depth_m": row["water_depth_m"],
            "seawater_density_kg_per_m3": row["seawater_density_kg_per_m3"],
            "wave": {"type": row["wave_type"], "height_m": row["wave_height_m"],
                     "period_s": row["wave_period_s"]},
            "current": {"reference_speed_m_per_s": row["current_reference_speed_m_per_s"],
                        "profile": row["current_profile"]},
        },
        "soil": {
            "model": "linear elastic seabed",
            "normal_stiffness_n_per_m_per_m2": row["seabed_normal_stiffness_pa_per_m"],
            "shear_stiffness_n_per_m_per_m2": row["seabed_shear_stiffness_pa_per_m"],
            "lateral_friction": row["seabed_lateral_friction"],
            "axial_friction": row["seabed_axial_friction"],
        },
        "load_case": {"type": "regular_wave_and_current",
                      "note": "wave and current as given in environment"},
        "analysis": {"note": "solver-neutral; statics and dynamics settings are the solver writer's"},
    }
    validate_case_spec(spec)
    return spec


def expand_matrix(
    row_id: str, axes: dict[str, list[Any]], directory: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Full-factorial matrix of one row's case spec over the caller's axes.

    Axis values are study inputs, not catalogue values: each case keeps them in
    ``parameters`` and its basis status is ``synthetic``. Pass ``line_types.0``
    with values from ``line_type`` to vary the pipe size.

    Accepted domain: ``axes`` is a non-empty dict of dotted paths, each to a
    non-empty list of values. A value on a path of ``AXIS_DOMAINS``, or a
    section or list holding such paths, must meet the domain of every path
    it sets (the catalogue's): water depth, wave height and period, current
    speed, line length, densities, contents pressure, seabed stiffness and
    the pipe's diameters, wall, masses and moduli finite and above zero;
    hang-off angle 0 <= angle < 90 deg; friction finite and at least 0;
    Poisson's ratio in (0, 0.5]; each line type's bore and flowline bore
    below its OD. A section value must hold every such path. Booleans,
    NumPy booleans, masked values, NaN, infinity, None, time and complex
    values and malformed text are refused.

    An axis on the water depth or hang-off angle, or on a section holding
    one, sets each case's line length to ``None`` with a
    ``line_length_note``, unless ``structure.line_length_m`` is itself an
    axis.

    Raises:
        ValueError: An axis value is outside its domain.
        CaseSpecError: The axes are empty or malformed, or give duplicate cases.
    """
    base = base_case_spec(row_id, directory)
    if not isinstance(axes, dict):
        raise CaseSpecError(f"axes must be a dict of paths to value lists, got {axes!r}")
    axes = {path: _clean_axis(path, values) for path, values in axes.items()}
    base["basis"] = {
        "status": "synthetic",
        "statement": (f"parametric variation of cited row {row_id}; the values in parameters "
                      "are study axes chosen by the caller, not cited values"),
    }
    cases = full_factorial(base, axes)
    geometry = any(g == p or g.startswith(p + ".") for g in _GEOMETRY_PATHS for p in axes)
    for case in cases:
        _diameters(case)
        if geometry and _LENGTH_PATH not in axes:
            # Copy first: a section axis puts the caller's object in the case and in parameters.
            case["structure"] = copy.deepcopy(case["structure"])
            case["structure"]["line_length_m"] = None
            case["structure"]["line_length_note"] = _LENGTH_NOTE
    return cases


def _positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be a positive finite number, got {value!r}")
    return float(value)


def modular_case(row_id: str, *, layout: dict[str, Any],
                 directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Write one flex-joint catalogue row as a bare-pipe OrcaFlex case spec.

    The result goes to ``case_spec_orcaflex.to_modular_spec``. Row values
    convert by unit only: kg/m3 to te/m3, Pa to kPa, N to kN, N/m/m2 to
    kN/m/m2; mass per length is the steel plus coating mass of
    :func:`line_type`, ``EA`` and ``EI`` the steel section.

    Args:
        row_id: A row of ``data/scr_configurations`` with a flex-joint top.
        layout: Every key of ``LAYOUT_KEYS`` and no other; positions in m
            (three values), angles in degrees, time step in s. No value is
            defaulted.

    Raises:
        ValueError: The row has a tapered stress joint, or a layout key is
            missing or unknown, or the segment length or time step is not
            positive.
    """
    row = scr_row(row_id, directory)
    if row["top_termination"] != "flex_joint":
        raise ValueError(
            f"row {row_id!r} has a {row['top_termination']} top: the source holds two points of the "
            "stress-joint profile and the shape between them is not established")
    keys = set(layout)
    missing, unknown = set(LAYOUT_KEYS) - keys, keys - set(LAYOUT_KEYS)
    if missing or unknown:
        raise ValueError(f"layout keys missing {sorted(missing)}, unknown {sorted(unknown)}")
    segment = _positive("segment_length_m", layout["segment_length_m"])
    _positive("time_step_s", layout["time_step_s"])
    lt = line_type(row)
    name = "riser_pipe"
    flowline = row["flowline_section"]
    fl_od, fl_bore = flowline["od_m"], flowline["id_m"]
    fl_area = math.pi / 4.0 * (fl_od**2 - fl_bore**2)
    fl_coating = math.pi / 4.0 * ((fl_od + 2.0 * flowline["coating_thickness_m"])**2 - fl_od**2)
    straked = row["straked_section"]
    st_od, st_bore = straked["od_m"], straked["id_m"]
    st_area = math.pi / 4.0 * (st_od**2 - st_bore**2)
    st_coated, st_coating = st_od, 0.0
    for layer in straked["coating_layers"]:
        outer = st_coated + 2.0 * layer["thickness_m"]
        st_coating += layer["density_kg_per_m3"] * math.pi / 4.0 * (outer**2 - st_coated**2)
        st_coated = outer
    section = row["flex_joint_section"]
    if section["coating_thickness_m"] != 0:
        raise ValueError(f"row {row_id!r} has a coated flex-joint section: its coating density is not held")
    flex_od, flex_bore = section["od_m"], section["id_m"]
    flex_area = math.pi / 4.0 * (flex_od**2 - flex_bore**2)
    e = row["youngs_modulus_pa"]
    flex = row["flex_joint_stiffness"]
    if flex["end"] != "A":
        raise ValueError(f"row {row_id!r} holds its flex-joint table at End {flex['end']}, not End A")
    table = {"name": flex["source_name"], "angle_deg": list(flex["angle_deg"]),
             "moment_kn_m": [m / 1000.0 for m in flex["moment_n_m"]]}
    drag = row["normal_drag"]
    cdn = {item["line_type"]: item["cdn"] for item in drag["line_type_cdn"]}
    sources = {"flex_joint": section["line_type"], "straked": straked["line_type"],
               name: "Riser Pipe", "flowline": flowline["line_type"]}
    # The loader holds axial_drag to the line types of normal_drag, so every
    # source line type with a Cdn also has a Cdz.
    cdz = {item["line_type"]: item["cdz"] for item in row["axial_drag"]["line_type_cdz"]}
    missing_cdn = sorted(src for src in sources.values() if src not in cdn)
    if missing_cdn:
        raise ValueError(f"row {row_id!r} holds no Cdn for source line types {missing_cdn}")
    if cdn[sources["straked"]] != straked["cdn"]:
        raise ValueError(f"row {row_id!r}: straked Cdn {straked['cdn']} differs from normal_drag")
    drag_table = {"name": drag["reynolds_table"]["source_name"],
                  "reynolds_number": list(drag["reynolds_table"]["reynolds_number"]),
                  "drag_coefficient": list(drag["reynolds_table"]["cdn"])}
    return {
        "case_id": f"orcaflex-scr-{row['id']}-bare-pipe",
        "basis": {
            "status": "synthetic",
            "statement": (f"bare-pipe simplification of data/scr_configurations row {row['id']} "
                          f"({_source(row)}): the row's End A flex-joint section and flex-joint table, "
                          "the straked section with its coating and strake layers, then "
                          "one section of the riser pipe and the End B flowline section over the rest "
                          "of the cited line length, "
                          "with the row's Reynolds-number drag table, "
                          "without current or vessel motions; "
                          "the layout is caller input, not a design"),
        },
        "structure": {
            "type": "riser",
            "vessel": {"name": layout["vessel_name"], "type_name": layout["vessel_type_name"],
                       "position_m": list(layout["vessel_position_m"]),
                       "orientation_deg": [0, 0, 0], "primary_motion": "None",
                       "superimposed_motion": "None", "included_in_statics": "None"},
            "end_stiffness_tables": [table],
            "drag_tables": [drag_table],
            "lines": [{
                "name": "SCR",
                "configuration": "catenary",
                "end_a": {"type": "vessel", "name": layout["vessel_name"],
                          "position_m": list(layout["end_a_position_m"]),
                          "azimuth_deg": layout["end_a_azimuth_deg"],
                          "declination_deg": row["hang_off_declination_deg"],
                          "bending_stiffness_table": table["name"]},
                "end_b": {"type": "anchor", "position_m": list(layout["end_b_position_m"]),
                          "azimuth_deg": layout["end_b_azimuth_deg"],
                          "declination_deg": layout["end_b_declination_deg"]},
                "sections": [
                    {"line_type": "flex_joint", "length_m": section["length_m"],
                     "segment_length_m": section["target_segment_length_m"]},
                    {"line_type": "straked", "length_m": straked["length_m"],
                     "segment_length_m": segment},
                    {"line_type": name,
                     "length_m": (row["line_length_m"] - section["length_m"] - straked["length_m"]
                                  - flowline["length_m"]),
                     "segment_length_m": segment},
                    {"line_type": "flowline", "length_m": flowline["length_m"],
                     "segment_length_m": segment},
                ],
                "contents": {"density_te_m3": row["contents_density_kg_per_m3"] / 1000.0,
                             "pressure_kpa": row["contents_pressure_pa"] / 1000.0},
                "statics_method": "Catenary",
            }],
        },
        "line_types": [{
            "name": "flex_joint",
            "description": (f"{row['id']} flex-joint section ({section['line_type']}), bare steel"),
            "outer_diameter_m": flex_od,
            "inner_diameter_m": flex_bore,
            "mass_per_length_te_m": row["steel_density_kg_per_m3"] * flex_area / 1000.0,
            "bending_stiffness_kn_m2": e * math.pi / 64.0 * (flex_od**4 - flex_bore**4) / 1000.0,
            "axial_stiffness_kn": e * flex_area / 1000.0,
            "poisson_ratio": row["poisson_ratio"],
            "added_mass_coefficient": layout["added_mass_coefficient"],
            "drag_coefficient": cdn[sources["flex_joint"]],
            "axial_drag_coefficient": float(cdz[sources["flex_joint"]]),
            "seabed_lateral_friction": row["seabed_lateral_friction"],
            "seabed_axial_friction": row["seabed_axial_friction"],
        }, {
            "name": "straked",
            "description": (f"{row['id']} straked section ({straked['line_type']}), steel section "
                            f"plus the {straked['coating_name']} layers; OD over the layers"),
            "outer_diameter_m": st_coated,
            "inner_diameter_m": st_bore,
            "stress_od_m": st_od,
            "stress_id_m": st_bore,
            "mass_per_length_te_m": (row["steel_density_kg_per_m3"] * st_area + st_coating) / 1000.0,
            "bending_stiffness_kn_m2": e * math.pi / 64.0 * (st_od**4 - st_bore**4) / 1000.0,
            "axial_stiffness_kn": e * st_area / 1000.0,
            "poisson_ratio": row["poisson_ratio"],
            "added_mass_coefficient": layout["added_mass_coefficient"],
            "drag_coefficient": cdn[sources["straked"]],
            "axial_drag_coefficient": float(cdz[sources["straked"]]),
            "seabed_lateral_friction": row["seabed_lateral_friction"],
            "seabed_axial_friction": row["seabed_axial_friction"],
        }, {
            "name": name,
            "description": f"{row['id']} riser pipe, steel section plus coating mass",
            "outer_diameter_m": lt["outer_diameter_m"],
            "inner_diameter_m": lt["inner_diameter_m"],
            "mass_per_length_te_m": (lt["steel_mass_kg_per_m"] + lt["coating_mass_kg_per_m"]) / 1000.0,
            "bending_stiffness_kn_m2": lt["bending_stiffness_n_m2"] / 1000.0,
            "axial_stiffness_kn": lt["axial_stiffness_n"] / 1000.0,
            "poisson_ratio": row["poisson_ratio"],
            "added_mass_coefficient": layout["added_mass_coefficient"],
            "drag_coefficient": cdn[sources[name]],
            "axial_drag_coefficient": float(cdz[sources[name]]),
            "seabed_lateral_friction": row["seabed_lateral_friction"],
            "seabed_axial_friction": row["seabed_axial_friction"],
        }, {
            "name": "flowline",
            "description": (f"{row['id']} flowline section ({flowline['line_type']}), "
                            "steel section plus coating mass"),
            "outer_diameter_m": fl_od,
            "inner_diameter_m": fl_bore,
            "mass_per_length_te_m": (row["steel_density_kg_per_m3"] * fl_area
                                     + flowline["coating_density_kg_per_m3"] * fl_coating) / 1000.0,
            "bending_stiffness_kn_m2": e * math.pi / 64.0 * (fl_od**4 - fl_bore**4) / 1000.0,
            "axial_stiffness_kn": e * fl_area / 1000.0,
            "poisson_ratio": row["poisson_ratio"],
            "added_mass_coefficient": layout["added_mass_coefficient"],
            "drag_coefficient": cdn[sources["flowline"]],
            "axial_drag_coefficient": float(cdz[sources["flowline"]]),
            "seabed_lateral_friction": row["seabed_lateral_friction"],
            "seabed_axial_friction": row["seabed_axial_friction"],
        }],
        "environment": {
            "water_depth_m": row["water_depth_m"],
            "water_density_te_m3": row["seawater_density_kg_per_m3"] / 1000.0,
            "kinematic_viscosity_m2_s": drag["kinematic_viscosity_m2_per_s"],
            "reynolds_number_calculation": drag["reynolds_number_calculation"],
            "seabed": {"normal_stiffness_kn_m_m2": row["seabed_normal_stiffness_pa_per_m"] / 1000.0,
                       "shear_stiffness_kn_m_m2": row["seabed_shear_stiffness_pa_per_m"] / 1000.0},
            "wave": {"theory": row["wave_type"], "height_m": row["wave_height_m"],
                     "period_s": row["wave_period_s"], "heading_deg": layout["wave_heading_deg"]},
        },
        "soil": {"type": "not established",
                 "status": f"linear seabed stiffness only, from row {row['id']}"},
        "load_case": {"name": "regular_wave", "type": "dynamic"},
        "analysis": {"solver": "orcaflex", "time_step_s": layout["time_step_s"]},
        "not_established": list(MODULAR_CASE_NOT_ESTABLISHED),
    }
