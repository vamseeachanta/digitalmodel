# ABOUTME: Bridge from a solver-neutral case spec to an OrcaFlex modular_generator ProjectInputSpec.
# ABOUTME: Riser and mooring structures; every neutral key names its unit and unknown keys are refused (#7287).
"""Solver-neutral case spec to ``modular_generator`` ``ProjectInputSpec``.

A neutral key is the modular-generator field name plus a unit suffix, for
example ``outer_diameter_m`` for ``outer_diameter`` (m) and
``mass_per_length_te_m`` for ``mass_per_length`` (te/m). The bridge checks the
suffix against the unit the generator expects and refuses any other key, so a
value given in another unit (``mass_per_length_kg_m``) or an unknown key is
never dropped or passed through unconverted. No value is defaulted here: what
the neutral spec does not give is left to the generator's own defaults, and the
water depth is required.

Covered structures (``structure.type``): ``riser`` (``Riser``: vessel, line
types, lines, with per-line ``buoyancy_zone`` and ``clump_attachments`` and
structure-level ``clump_types``, ``buoys``, ``links``, ``tensioners``,
``end_stiffness_tables`` and ``drag_tables``) and ``mooring`` (``MooringSystem`` plus the host vessel under
``generic``). ``analysis.solver`` must be ``orcaflex``. Wave and current
headings are passed unchanged as the generator's ``direction`` (degrees).
``environment.kinematic_viscosity_m2_s`` and
``environment.reynolds_number_calculation`` go to the generator's
``Environment.raw_properties`` overlay as ``KinematicViscosity`` and
``ReynoldsNumberCalculation``. ``environment.wave.stream_order`` (Dean stream
only) goes to ``raw_properties.WaveTrains[0].WaveStreamFunctionOrder``, because
``WaveTrain`` has no stream-order field.
"""

from __future__ import annotations

from typing import Any

from pydantic import ValidationError

from digitalmodel.common.validate import finite, finite_values, positive
from digitalmodel.parametrics.case_spec import CaseSpecError, validate_case_spec

# Field -> unit suffix of the neutral key; None means the key carries no unit.
_LINE_TYPE = {
    "name": None, "description": None, "outer_diameter": "m", "inner_diameter": "m",
    "contact_diameter": "m", "mass_per_length": "te_m", "bending_stiffness": "kn_m2",
    "axial_stiffness": "kn", "torsional_stiffness": "kn_m2", "poisson_ratio": None,
    "compression_is_limited": None, "allowable_tension": "kn", "min_bend_radius": "m",
    "drag_coefficient": None, "added_mass_coefficient": None, "axial_drag_coefficient": None,
    "seabed_lateral_friction": None, "seabed_axial_friction": None, "stress_od": "m",
    "stress_id": "m",
}
_VESSEL = {
    "name": None, "type_name": None, "length": "m", "position": "m", "orientation": "deg",
    "primary_motion": None, "superimposed_motion": None, "included_in_statics": None,
}
_END = {
    "type": None, "name": None, "position": "m", "azimuth": "deg", "declination": "deg",
    "gamma": "deg", "bending_stiffness": "kn_m_rad", "bending_stiffness_table": None,
}
_END_STIFFNESS_TABLE = {"name": None, "angle": "deg", "moment": "kn_m"}
_DRAG_TABLE = {"name": None, "reynolds_number": None, "drag_coefficient": None}
_SECTION = {"line_type": None, "length": "m", "segment_length": "m"}
_CONTENTS = {"density": "te_m3", "pressure": "kpa"}
_RISER_LINE = {
    "name": None, "configuration": None, "end_a": None, "end_b": None, "sections": None,
    "contents": None, "lay_azimuth": "deg", "statics_method": None, "include_torsion": None,
    "buoyancy_zone": None, "clump_attachments": None,
}
_BUOYANCY_ZONE = {"start_arc_length": "m", "end_arc_length": "m", "line_type": None}
_CLUMP_ATTACHMENTS = {"clump_type": None, "start_arc_length": "m", "end_arc_length": "m",
                      "spacing": "m"}
_CLUMP_TYPE = {
    "name": None, "mass": "te", "volume": "m3", "height": "m", "drag_area": "m2",
    "drag_coefficient": None, "added_mass_coefficient": None,
}
_BUOY = {
    "name": None, "connection": None, "position": "m", "attitude": "deg", "mass": "te",
    "moments_of_inertia": "te_m2", "centre_of_mass": "m", "volume": "m3", "height": "m",
    "centre_of_volume": "m", "drag_area": "m2", "drag_coefficient": None,
    "added_mass_coefficient": None,
}
_LINK_CONNECTION = {"object_name": None, "x": "m", "y": "m", "z": "m", "z_relative_to": None}
# Link stiffness unit depends on the link type (RiserLink.stiffness): tether EA in kN,
# spring/damper stiffness in kN/m.
_LINK_STIFFNESS = {"tether": "kn", "spring_damper": "kn_m"}
_LINK = {"name": None, "link_type": None, "connections": None, "unstretched_length": "m",
         "release_stage": None}
_TENSIONER = {
    "name": None, "line": None, "count": None, "total_tension": "kn", "stiffness": "kn_m",
    "damping": "kn_s_m", "radius": "m", "vessel_z": "m", "start_angle": "deg",
    "arc_length": "m",
}
_SEGMENT = {
    "type": None, "diameter": "m", "length": "m", "grade": None, "breaking_load": "kn",
    "axial_stiffness": "kn", "segment_length": "m", "mass_per_length": "te_m",
    "drag_coefficient": None, "added_mass_coefficient": None,
    "seabed_lateral_friction": None, "property_basis": None,
}
_MOORING_END = {"type": None, "position": "m", "vessel": None}
_MOORING_LINE = {
    "name": None, "segments": None, "anchor": None, "fairlead": None, "pretension": "kn",
    "lay_azimuth": "deg",
}
# Neutral environment keys -> (modular field, unit suffix).
_WAVE = {
    "theory": ("type", None), "height_m": ("height", "m"), "hs_m": ("height", "m"),
    "period_s": ("period", "s"), "tp_s": ("tp", "s"), "tz_s": ("tz", "s"),
    "heading_deg": ("direction", "deg"), "gamma": ("gamma", None),
}
# WaveTrain has no stream-order field (pydantic would drop it): the order goes
# to raw_properties.WaveTrains[0].WaveStreamFunctionOrder, which the builder reads.
_WAVE_RAW = {"stream_order": "WaveStreamFunctionOrder"}
_CURRENT = {"surface_speed_m_s": "speed", "heading_deg": "direction", "profile": "profile"}
_WIND = {"speed_m_s": "speed", "heading_deg": "direction"}
_SEABED = {"slope_deg": "slope", "normal_stiffness_kn_m_m2": "normal",
           "shear_stiffness_kn_m_m2": "shear"}
# Neutral environment keys written to Environment.raw_properties, which the
# generator overlays from a whitelist of mode-independent OrcaFlex properties.
_ENV_RAW = {"kinematic_viscosity_m2_s": "KinematicViscosity",
            "reynolds_number_calculation": "ReynoldsNumberCalculation"}
_SPECTRAL = {"jonswap", "pierson_moskowitz", "pierson-moskowitz", "torsethaugen", "ochi-hubble"}


def _keys(table: dict[str, str | None]) -> dict[str, str]:
    return {(field if unit is None else f"{field}_{unit}"): field for field, unit in table.items()}


def _map(obj: Any, table: dict[str, str | None], where: str, *,
         scalars: tuple[str, ...] = (), vectors: tuple[str, ...] = ()) -> dict[str, Any]:
    """Map a dictionary of known unit-suffixed keys to generator fields.

    Supplied scalar fields must be finite reals and vector fields must be
    one-dimensional sequences of finite reals. Omit optional numeric fields
    to use defaults. The generator schema checks lengths and physical limits.
    """
    if not isinstance(obj, dict):
        raise CaseSpecError(f"{where}: expected a mapping")
    names = _keys(table)
    out = {}
    for key, value in obj.items():
        if key not in names:
            raise CaseSpecError(
                f"{where}.{key}: unknown key or unit; expected one of {sorted(names)}")
        field = names[key]
        if field in scalars:
            _number(f"{where}.{key}", value)
        elif field in vectors:
            if _number(f"{where}.{key}", value, finite_values).ndim != 1:
                raise CaseSpecError(f"{where}.{key} must be a vector")
        out[field] = value
    return out


def _rename(obj: Any, table: dict[str, str], where: str) -> dict[str, Any]:
    if not isinstance(obj, dict):
        raise CaseSpecError(f"{where}: expected a mapping")
    unknown = sorted(set(obj) - set(table))
    if unknown:
        raise CaseSpecError(f"{where}.{unknown[0]}: unknown key; expected one of {sorted(table)}")
    return {table[key]: value for key, value in obj.items()}


def _items(obj: Any, where: str) -> list[Any]:
    if not isinstance(obj, list) or not obj:
        raise CaseSpecError(f"{where}: expected a non-empty list")
    return obj


def _stream_order_trains(wave: dict[str, Any]) -> list[dict[str, Any]]:
    """Raw ``WaveTrains`` base layer carrying ``wave['stream_order']`` (follow-up to #7379).

    Accepted domain: a finite whole number >= 1 (Python or NumPy integer, or a
    whole float) on a Dean stream wave. ``positive`` refuses Booleans, NumPy
    Booleans, masked entries, NaN, inf, None, timedelta, datetime, complex and
    text; a fraction or an order on another theory is refused here.
    """
    try:
        order = positive("environment.wave.stream_order", wave["stream_order"])
    except (TypeError, ValueError) as exc:
        raise CaseSpecError(str(exc)) from None
    if not order.is_integer():
        raise CaseSpecError(f"environment.wave.stream_order must be a whole number, "
                            f"got {wave['stream_order']!r}")
    from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import (
        native_wave_type,
    )

    theory = wave.get("theory")
    if not isinstance(theory, str) or native_wave_type(theory) != "Dean stream":
        raise CaseSpecError(f"environment.wave.stream_order applies to a dean_stream wave "
                            f"only, not theory {theory!r}")
    # The generator's own defaults for a train without a raw layer, plus the order.
    return [{"Name": "Wave 1", "WaveOrigin": [0, 0], "WaveTimeOrigin": 0,
             _WAVE_RAW["stream_order"]: int(order)}]


def _number(name, value, check=finite):
    try:
        return check(name, value)
    except (ValueError, TypeError) as exc:
        raise CaseSpecError(str(exc)) from None


def _environment(env: dict[str, Any], soil: dict[str, Any]) -> dict[str, Any]:
    known = {"water_depth_m", "water_density_te_m3", "seabed", "wave", "current", "wind",
             *_ENV_RAW}
    unknown = sorted(set(env) - known)
    if unknown:
        raise CaseSpecError(f"environment.{unknown[0]}: unknown key; expected one of {sorted(known)}")
    if "water_depth_m" not in env:
        raise CaseSpecError("environment.water_depth_m is required (no default depth)")
    water = {"depth": _number("water_depth_m", env["water_depth_m"])}
    if "water_density_te_m3" in env:
        water["density"] = _number("water_density_te_m3", env["water_density_te_m3"])
    seabed = _rename(env.get("seabed", {}), _SEABED, "environment.seabed")
    seabed = {key: _number(f"seabed.{key}", value) for key, value in seabed.items()}
    if "seabed_stiffness_pa_m" in soil:
        if "normal" in seabed:
            raise CaseSpecError("specify seabed normal stiffness only once")
        seabed["normal"] = _number("soil.seabed_stiffness_pa_m", soil["seabed_stiffness_pa_m"]) / 1000
    out: dict[str, Any] = {
        "water": water,
        "seabed": {"stiffness": {k: seabed.pop(k) for k in ("normal", "shear") if k in seabed},
                   **seabed},
    }
    if "wave" in env:
        wave = env["wave"]
        if not isinstance(wave, dict):
            raise CaseSpecError("environment.wave: expected a mapping")
        theory = str(wave.get("theory", "")).strip().casefold()
        spectral = theory in _SPECTRAL
        height_key = "hs_m" if spectral else "height_m"
        wrong = "height_m" if spectral else "hs_m"
        if wrong in wave:
            raise CaseSpecError(
                f"environment.wave.{wrong}: a {'spectral' if spectral else 'regular'} wave "
                f"({theory or 'no theory'}) takes {height_key}")
        out["waves"] = {
            field: wave[key] if key == "theory" else _number(f"wave.{key}", wave[key])
            for key, (field, _unit) in _WAVE.items() if key in wave
        }
        unknown = sorted(set(wave) - set(_WAVE) - set(_WAVE_RAW))
        if unknown:
            raise CaseSpecError(f"environment.wave.{unknown[0]}: unknown key or unit; "
                                f"expected one of {sorted({*_WAVE, *_WAVE_RAW})}")
    if "current" in env:
        current = _rename(env["current"], _CURRENT, "environment.current")
        if "profile" in current:
            rows = _items(current["profile"], "current.profile")
            if any(not isinstance(row, (tuple, list)) or len(row) != 2 for row in rows):
                raise CaseSpecError("current.profile requires depth and factor pairs")
            current["profile"] = [[_number("current.profile", v) for v in row] for row in rows]
            if current["profile"][0] != [0, 1]:
                raise CaseSpecError("current.profile must start at [0, 1]")
        out["current"] = {k: v if k == "profile" else _number(f"current.{k}", v)
                          for k, v in current.items()}
    if "wind" in env:
        out["wind"] = _rename(env["wind"], _WIND, "environment.wind")
    raw: dict[str, Any] = {native: env[key] for key, native in _ENV_RAW.items() if key in env}
    if "KinematicViscosity" in raw:
        raw["KinematicViscosity"] = _number(
            "environment.kinematic_viscosity_m2_s", raw["KinematicViscosity"], positive)
    if "ReynoldsNumberCalculation" in raw:
        mode = raw["ReynoldsNumberCalculation"]
        if not isinstance(mode, str) or mode not in ("Flow direction", "Cross flow"):
            raise CaseSpecError(
                "environment.reynolds_number_calculation: expected 'Flow direction' or 'Cross flow'")
    if "stream_order" in env.get("wave", {}):
        raw["WaveTrains"] = _stream_order_trains(env["wave"])
    if raw:
        out["raw_properties"] = raw
    return out


def _link(link: Any, where: str) -> dict[str, Any]:
    """Map a tether or spring_damper with finite length, stiffness and optional release stage."""
    if not isinstance(link, dict):
        raise CaseSpecError(f"{where}: expected a mapping")
    if "link_type" not in link:
        raise CaseSpecError(f"{where}.link_type is required (it sets the stiffness unit); "
                            f"one of {sorted(_LINK_STIFFNESS)}")
    if not isinstance(link["link_type"], str):
        raise CaseSpecError(f"{where}.link_type must be text")
    unit = _LINK_STIFFNESS.get(link["link_type"])
    if unit is None:
        raise CaseSpecError(f"{where}.link_type {link['link_type']!r}: expected one of "
                            f"{sorted(_LINK_STIFFNESS)}")
    mapped = _map(link, {**_LINK, "stiffness": unit}, where,
                  scalars=("unstretched_length", "stiffness", "release_stage"))
    mapped["connections"] = [_map(c, _LINK_CONNECTION, f"{where}.connections.{j}")
                             for j, c in enumerate(_items(mapped.get("connections"),
                                                          f"{where}.connections"))]
    return mapped


def _riser(structure: dict[str, Any], line_types: list[Any]) -> dict[str, Any]:
    """Map riser data with finite zone limits, attachment geometry, clump data and buoy vectors."""
    lines = []
    for i, line in enumerate(_items(structure.get("lines"), "structure.lines")):
        where = f"structure.lines.{i}"
        mapped = _map(line, _RISER_LINE, where)
        for end in ("end_a", "end_b"):
            if end in mapped:
                mapped[end] = _map(mapped[end], _END, f"{where}.{end}")
        mapped["sections"] = [_map(s, _SECTION, f"{where}.sections.{j}")
                              for j, s in enumerate(_items(mapped.get("sections"),
                                                           f"{where}.sections"))]
        if "contents" in mapped:
            mapped["contents"] = _map(mapped["contents"], _CONTENTS, f"{where}.contents")
        if "buoyancy_zone" in mapped:
            mapped["buoyancy_zone"] = _map(mapped["buoyancy_zone"], _BUOYANCY_ZONE,
                                           f"{where}.buoyancy_zone",
                                           scalars=("start_arc_length", "end_arc_length"))
        if "clump_attachments" in mapped:
            mapped["clump_attachments"] = _map(
                mapped["clump_attachments"], _CLUMP_ATTACHMENTS, f"{where}.clump_attachments",
                scalars=("start_arc_length", "end_arc_length", "spacing"))
        lines.append(mapped)
    riser = {
        "vessel": _map(structure.get("vessel"), _VESSEL, "structure.vessel"),
        "line_types": [_map(lt, _LINE_TYPE, f"line_types.{i}")
                       for i, lt in enumerate(_items(line_types, "line_types"))],
        "lines": lines,
    }
    for key, table, scalars, vectors in (
        ("clump_types", _CLUMP_TYPE, ("mass", "volume", "height"),
         ("drag_area", "drag_coefficient", "added_mass_coefficient")),
        ("buoys", _BUOY, (), ("position", "attitude", "moments_of_inertia", "centre_of_mass",
                              "centre_of_volume", "drag_area", "drag_coefficient",
                              "added_mass_coefficient")),
        ("tensioners", _TENSIONER, (), ()),
    ):
        if key in structure:
            riser[key] = [_map(item, table, f"structure.{key}.{i}", scalars=scalars, vectors=vectors)
                          for i, item in enumerate(_items(structure[key], f"structure.{key}"))]
    if "end_stiffness_tables" in structure:
        riser["end_stiffness_tables"] = [
            _map(t, _END_STIFFNESS_TABLE, f"structure.end_stiffness_tables.{i}")
            for i, t in enumerate(_items(structure["end_stiffness_tables"],
                                         "structure.end_stiffness_tables"))]
    if "drag_tables" in structure:
        riser["drag_tables"] = [
            _map(t, _DRAG_TABLE, f"structure.drag_tables.{i}")
            for i, t in enumerate(_items(structure["drag_tables"], "structure.drag_tables"))]
    if "links" in structure:
        riser["links"] = [_link(link, f"structure.links.{i}")
                          for i, link in enumerate(_items(structure["links"], "structure.links"))]
    return riser


def _mooring(structure: dict[str, Any]) -> tuple[dict[str, Any], dict[str, Any] | None]:
    lines = []
    for i, line in enumerate(_items(structure.get("lines"), "structure.lines")):
        where = f"structure.lines.{i}"
        mapped = _map(line, _MOORING_LINE, where)
        mapped["segments"] = [_map(s, _SEGMENT, f"{where}.segments.{j}")
                              for j, s in enumerate(_items(mapped.get("segments"),
                                                           f"{where}.segments"))]
        for end in ("anchor", "fairlead"):
            if end in mapped:
                mapped[end] = _map(mapped[end], _MOORING_END, f"{where}.{end}")
        lines.append(mapped)
    generic = None
    if "vessel" in structure:
        v = _map(structure["vessel"], _VESSEL, "structure.vessel")
        if "name" not in v or "type_name" not in v:
            raise CaseSpecError("structure.vessel needs name and type_name")
        vessel_type = {"name": v["type_name"]}
        if "length" in v:
            vessel_type["length"] = v["length"]
        properties = {native: v[field] for field, native in (
            ("orientation", "Orientation"), ("included_in_statics", "IncludedInStatics"),
            ("primary_motion", "PrimaryMotion"), ("superimposed_motion", "SuperimposedMotion"),
        ) if field in v}
        vessel = {"name": v["name"], "vessel_type": v["type_name"], "connection": "Free"}
        if "position" in v:
            vessel["initial_position"] = v["position"]
        if properties:
            vessel["properties"] = properties
        generic = {"vessel_types": [vessel_type], "vessels": [vessel]}
    return {"lines": lines}, generic


def to_modular_dict(case: dict[str, Any]) -> dict[str, Any]:
    """The ``ProjectInputSpec`` data for one neutral case, before validation."""
    validate_case_spec(case)
    solver = case["analysis"].get("solver")
    if solver != "orcaflex":
        raise CaseSpecError(f"analysis.solver must be 'orcaflex' for this bridge, got {solver!r}")
    kind = case["structure"].get("type")
    if kind not in ("riser", "mooring"):
        raise CaseSpecError(f"structure.type {kind!r} has no modular_generator bridge yet; "
                            "covered: riser, mooring")
    riser_keys = {"clump_types", "buoys", "links", "tensioners", "end_stiffness_tables",
                  "drag_tables"}
    allowed = {"type", "vessel", "lines"} | (riser_keys if kind == "riser" else set())
    extra = sorted(set(case["structure"]) - allowed)
    if extra:
        raise CaseSpecError(f"structure.{extra[0]}: unknown key for a {kind} bridge")
    meta = dict(case.get("metadata", {}))
    if "parameters" in case or "name" not in meta:
        meta["name"] = case["case_id"]
    meta.setdefault("description", case["basis"]["statement"])
    meta.setdefault("operation", case["load_case"].get("name", "not established"))
    meta.setdefault("project", "not established")
    meta["structure"] = kind
    data: dict[str, Any] = {"metadata": meta, "environment": _environment(case["environment"], case["soil"])}
    if kind == "riser":
        data["riser"] = _riser(case["structure"], case["line_types"])
    else:
        if case["line_types"]:
            raise CaseSpecError("line_types: a mooring bridge reads segment properties from "
                                "structure.lines; line_types must be empty")
        data["mooring"], generic = _mooring(case["structure"])
        if generic is not None:
            data["generic"] = generic
    settings = {k: v for k, v in case["analysis"].items() if k != "solver"}
    if "duration_s" in settings:
        raise CaseSpecError("analysis.duration_s: modular_generator Simulation has no total "
                            "duration field (it would be ignored); give stages_s")
    analysis = _rename(settings, {"time_step_s": "time_step", "stages_s": "stages"}, "analysis")
    if "stages" in analysis:
        analysis["stages"] = [_number("analysis.stages_s", v)
                              for v in _items(analysis["stages"], "analysis.stages_s")]
    if "time_step" in analysis:
        analysis["time_step"] = _number("analysis.time_step_s", analysis["time_step"])
    if analysis:
        data["simulation"] = analysis
    return data


def to_modular_spec(case: dict[str, Any]):
    """Validated ``ProjectInputSpec`` for one neutral case; a refused value raises CaseSpecError."""
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    data = to_modular_dict(case)
    try:
        return ProjectInputSpec(**data)
    except ValidationError as exc:
        raise CaseSpecError(f"modular_generator refused the case {case['case_id']}: {exc}") from None
