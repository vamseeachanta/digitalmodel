"""Digest-bound, solver-free riser model snapshot tables (SI units).

This module consumes explicit snapshots; it does not extract or authenticate
solved-model data. One continuous, top-to-bottom line is supported. Properties
are retained as supplied, rather than reconstructed from design-basis geometry.
Missing properties remain None and NOT_EVALUATED. No design defaults are used.

Loading source: Orcina online help, "Morison's equation", retrieved 2026-10-19,
reproducing Morison et al. (1950): added mass = Ca * displaced-fluid mass;
drag factor = rho * Cd * projected width / 2. The circular area pi*D^2/4
is the elementary disk-area identity. These are normal-direction factors for
a submerged circular line, not a general OrcaFlex hydrodynamic-load evaluator.
"""

from __future__ import annotations

import hashlib
import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from fractions import Fraction

from digitalmodel.common import validate
from digitalmodel.drilling_riser.model_appendix_lumped import (
    LumpedBodySnapshot, lumped_body_table)
from digitalmodel.drilling_riser.model_appendix_refinement import refinement_screen


MORISON_SOURCE = (
    "https://www.orcina.com/webhelp/OrcaFlex/Content/html/Morison%27sequation.htm"
)

# SI unit declarations; all engineering coefficients and screening limits are
# required snapshot/caller inputs, never inferred from a design standard.
PROPERTY_UNITS = {
    "stress_od_m": "m", "stress_id_m": "m", "section_modulus_m3": "m^3",
    "hydrodynamic_diameter_m": "m", "added_mass_diameter_m": "m",
    "buoyancy_od_m": "m", "dry_mass_kg_m": "kg/m", "wet_mass_kg_m": "kg/m",
    "contents_mass_kg_m": "kg/m", "ea_n": "N", "ei_n_m2": "N m^2",
    "gj_n_m2": "N m^2", "cd_normal": "1", "ca_normal": "1",
    "cd_axial": "1", "ca_axial": "1", "internal_fluid_density_kg_m3": "kg/m^3",
    "marine_growth_thickness_m": "m", "segment_length_m": "m", "length_m": "m",
}
DERIVED_UNITS = {
    "added_mass_kg_m": "kg/m", "total_inertial_mass_kg_m": "kg/m",
    "normal_drag_factor_kg_m2": "kg/m^2", "ca_d2_m2": "m^2",
}
# Figure C-1 series: hydrodynamic D, EI, mass/m (dry, as in C.2), added mass/m.
PROFILE_FIELDS = (
    "hydrodynamic_diameter_m", "ei_n_m2", "dry_mass_kg_m", "added_mass_kg_m",
)
TRANSITION_FIELDS = (
    "stress_od_m", "stress_id_m", "section_modulus_m3", "ei_n_m2", "ea_n",
    "hydrodynamic_diameter_m", "dry_mass_kg_m", "added_mass_kg_m", "ca_d2_m2",
)
# Software budget, not an engineering limit: node lists longer than this are
# NOT_EVALUATED (counts are still reported) so a tiny segment cannot exhaust
# memory or bloat the JSON.
MAX_LISTED_NODES = 100_000


@dataclass(frozen=True)
class ComponentSnapshot:
    """Explicit SI model properties with per-field source references.

    The digest must match the bytes supplied to build_appendix. This establishes
    binding, not proof that the snapshot was extracted from those bytes.
    Wet mass means buoyancy-adjusted mass per length and can be negative;
    contents mass is separate from dry structural mass. Diameters and Ca must
    include the intended growth/buoyancy effects already: no correction is made.
    """

    component_id: str
    top_elevation_m: float
    bottom_elevation_m: float
    model_sha256: str
    source: str
    properties: Mapping[str, float | None]
    sources: Mapping[str, str]


def _text(value: str, name: str) -> None:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} requires a non-empty source or identifier")


def _number(value: float, name: str, *, signed: bool = False) -> None:
    try:
        finite = isinstance(value, (int, float)) and math.isfinite(value)
    except OverflowError:
        finite = False
    if (isinstance(value, bool) or not finite or (not signed and value < 0)):
        raise ValueError(f"{name} must be finite and have a valid sign")


def _section_row(item: ComponentSnapshot, digest: str) -> dict:
    _text(item.component_id, "component_id")
    _text(item.source, "elevation source")
    if item.model_sha256 != digest:
        raise ValueError("component model digest differs from supplied model bytes")
    for value in (item.top_elevation_m, item.bottom_elevation_m):
        _number(value, "elevation", signed=True)
    if item.top_elevation_m <= item.bottom_elevation_m:
        raise ValueError("top elevation must exceed bottom elevation")
    if set(item.properties) - PROPERTY_UNITS.keys():
        raise ValueError("unknown property name")
    if set(item.sources) - item.properties.keys():
        raise ValueError("source references an absent property")
    for name, source in item.sources.items():
        _text(source, f"{name} source")
    properties = {name: item.properties.get(name) for name in PROPERTY_UNITS}
    for name, value in properties.items():
        if value is not None:
            _number(value, name, signed=name == "wet_mass_kg_m")
            _text(item.sources.get(name), f"{name} source")
    od, inner = properties["stress_od_m"], properties["stress_id_m"]
    if od is not None and inner is not None and inner >= od:
        raise ValueError("stress_id_m must be less than stress_od_m")
    return {
        "component_id": item.component_id,
        "top_elevation_m": item.top_elevation_m,
        "bottom_elevation_m": item.bottom_elevation_m,
        "source": item.source, "sources": dict(item.sources),
        "properties": properties,
        "status": {name: "SUPPLIED" if value is not None else "NOT_EVALUATED"
                   for name, value in properties.items()},
    }


def _loading_row(section: dict, density: float) -> dict:
    props = section["properties"]
    dependencies = {
        "ca_d2_m2": ("ca_normal", "added_mass_diameter_m"),
        "added_mass_kg_m": ("ca_normal", "added_mass_diameter_m"),
        "normal_drag_factor_kg_m2": ("cd_normal", "hydrodynamic_diameter_m"),
        "total_inertial_mass_kg_m": (
            "ca_normal", "added_mass_diameter_m", "dry_mass_kg_m",
            "contents_mass_kg_m",
        ),
    }
    # Orcina, Morison's equation (online, retrieved 2026-10-19), extended form
    # and accelerating-body equation: Ca*Delta, (m+Ca*Delta), rho*Cd*A/2.
    # pi/4 is disk geometry, not an empirical added-mass coefficient.
    formulas = {
        "ca_d2_m2": lambda: props["ca_normal"] * props["added_mass_diameter_m"]**2,
        "added_mass_kg_m": lambda: (
            props["ca_normal"] * density * math.pi
            * props["added_mass_diameter_m"]**2 / 4
        ),
        "normal_drag_factor_kg_m2": lambda: (
            density * props["cd_normal"] * props["hydrodynamic_diameter_m"] / 2
        ),
        "total_inertial_mass_kg_m": lambda: (
            row["added_mass_kg_m"] + props["dry_mass_kg_m"]
            + props["contents_mass_kg_m"]
        ),
    }
    row = {"component_id": section["component_id"], "status": {},
           "missing_inputs": {}}
    for name, needed in dependencies.items():
        missing = [field for field in needed if props[field] is None]
        try:
            value = None if missing else formulas[name]()
        except OverflowError as exc:
            raise ValueError(f"{name} must be finite") from exc
        if value is not None:
            _number(value, name)
        row[name] = value
        row["status"][name] = "NOT_EVALUATED" if missing else "CALCULATED"
        row["missing_inputs"][name] = missing
    return row


def _transition(upper: dict, lower: dict, limits: Mapping[str, float]) -> dict:
    """Compare adjacent rows with finite nonnegative metrics and limits above one.

    Missing or zero properties leave the ratio unevaluated. An omitted limit
    leaves the flag unset. The caller checks the row identities and continuity.
    """
    metrics = {}
    for name in TRANSITION_FIELDS:
        a = None if upper[name] is None else validate.non_negative(name, upper[name])
        b = None if lower[name] is None else validate.non_negative(name, lower[name])
        # Issue 2153 (2026), C.2: adjacent ratios. Direction is lower/upper;
        # max(b/a,a/b) is an explicitly symmetric screen, not a code criterion.
        valid = a is not None and b is not None and a > 0 and b > 0
        ratio, factor = (b / a, max(b / a, a / b)) if valid else (None, None)
        if valid:
            _number(ratio, "transition ratio")
            _number(factor, "step factor")
        limit = validate.positive(name, limits[name]) if name in limits else None
        screened = valid and limit is not None
        metrics[name] = {
            "ratio_lower_over_upper": ratio, "step_factor": factor,
            "ratio_status": "CALCULATED" if valid else "NOT_EVALUATED",
            "limit": limit, "flag": bool(factor > limit) if screened else None,
            "screening_status": "EVALUATED" if screened else "NOT_EVALUATED",
        }
    return {"upper_component_id": upper["component_id"],
            "lower_component_id": lower["component_id"],
            "elevation_m": validate.finite("bottom_elevation_m", upper["bottom_elevation_m"]),
            "metrics": metrics}


def _segment_row(section: dict) -> dict:
    """C.5 arithmetic: segment_length_m is the as-analysed segment length.

    count = length_m / segment_length_m, taken exactly on the decimal text of
    each value; a non-integer quotient is NOT_EVALUATED, never rounded. Nodes
    per component = count + 1 (end nodes shared with neighbours).

    Domain: length_m and segment_length_m are each None (or absent) or a
    finite real >= 0, checked with validate.non_negative, so a boolean, NaN,
    complex, timedelta, datetime, masked or text value is refused. None or
    zero is reported as missing.
    """
    length = section["properties"].get("length_m")
    segment = section["properties"].get("segment_length_m")
    missing = [name for name, value in (("length_m", length),
                                        ("segment_length_m", segment))
               if value is None or validate.non_negative(name, value) == 0]
    count, reason = None, None
    if not missing:
        quotient = (Fraction(str(validate.positive("length_m", length)))
                    / Fraction(str(validate.positive("segment_length_m", segment))))
        if quotient.denominator == 1:
            count = int(quotient)
        else:
            reason = "length_m is not a whole number of segments"
    else:
        reason = "missing or zero " + ", ".join(missing)
    return {"component_id": section["component_id"],
            "length_m": length, "segment_length_m": segment,
            "segment_count": count,
            "node_count": None if count is None else count + 1,
            "status": "CALCULATED" if count is not None else "NOT_EVALUATED",
            "reason": reason}


def _discretisation_table(sections, digest):
    """C.5 table for sections from _section_row, ordered top to bottom.

    Domain: each length_m and segment_length_m is None (or absent) or a finite
    real >= 0 (validate.non_negative in _segment_row); None or zero leaves its
    interfaces NOT_EVALUATED. For two positive lengths both quotients, b/a and
    a/b, must be finite and positive, as in C.2 (_transition) and the
    refinement step factor. This refuses overflow (inf), full underflow (0.0)
    and the partial underflow that would report a rounded subnormal ratio
    (3e-24 / 1e300 = 3e-324 exactly, returned as 4.94e-324): any ratio below
    1 / 1.797e308 (about 5.6e-309) has an overflowing reciprocal. A kept
    subnormal ratio is at least 5.6e-309, where the float spacing of
    4.94e-324 bounds the relative rounding error by about 4.4e-16.
    """
    rows = [_segment_row(section) for section in sections]
    interfaces = []
    for upper, lower in zip(rows, rows[1:]):
        a, b = upper["segment_length_m"], lower["segment_length_m"]
        ratio = None
        if a and b:
            a = validate.positive("upper segment_length_m", a)
            b = validate.positive("lower segment_length_m", b)
            ratio = validate.positive("segment length ratio", b / a)
            validate.positive("segment length ratio upper over lower", a / b)
        interfaces.append({
            "upper_component_id": upper["component_id"],
            "lower_component_id": lower["component_id"],
            "segment_length_ratio_lower_over_upper": ratio,
            "status": "CALCULATED" if ratio is not None else "NOT_EVALUATED"})
    counts = [row["segment_count"] for row in rows]
    total = None if None in counts else sum(counts) + 1
    line = _node_positions(rows, total)
    return {"caption": f"Discretisation; model SHA-256 {digest}",
            "units": {"length_m": "m", "segment_length_m": "m",
                      "segment_count": "1", "node_count": "1", "ratio": "1",
                      "node_arc_length_from_line_top_m": "m"},
            "rows": rows, "interfaces": interfaces,
            "line_node_count": total,
            "line_node_status": "NOT_EVALUATED" if total is None else "CALCULATED",
            "line_node_arc_length_from_line_top_m": line,
            "line_node_position_status":
                "NOT_EVALUATED" if line is None else "CALCULATED"}


def _node_positions(rows, total):
    """C.5 node positions as arc length from the line top (m), in place.

    s = (sum of length_m above) + k * segment_length_m, k = 0..segment_count,
    worked exactly on each value's decimal text, then rounded once to float.
    A component is NOT_EVALUATED if its count is unresolved, any length above
    is missing, or the line exceeds MAX_LISTED_NODES. Shared nodes appear once
    in the returned line list, which is None unless every component resolves.
    """
    start, line = Fraction(0), [] if total is not None else None
    for row in rows:
        count, reason = row["segment_count"], None
        if start is None:
            reason = "a length_m above this component is missing"
        elif count is None:
            reason = "segment count is NOT_EVALUATED"
        elif count + 1 > MAX_LISTED_NODES or (
                total is not None and total > MAX_LISTED_NODES):
            reason = f"node list exceeds the {MAX_LISTED_NODES}-node budget"
        positions = None
        if reason is None:
            step = Fraction(str(row["segment_length_m"]))
            positions = [float(start + k * step) for k in range(count + 1)]
            if line is not None:
                line.extend(positions[1:] if line else positions)
        row["node_arc_length_from_line_top_m"] = positions
        row["node_position_reason"] = reason
        length = row["length_m"]
        start = None if start is None or length in (None, 0) else start + Fraction(str(length))
    return line if line is not None and len(line) == total else None


def _step_profile(merged, transitions, digest):
    """Figure C-1 data: one constant step per component, top to bottom.

    Elevations are the snapshot elevations (the stack-up drawing axis). A
    flagged interface lists each C.2 metric whose screen flag is True.
    Rendering is not performed; the data are for the report builder.
    """
    units = {**PROPERTY_UNITS, **DERIVED_UNITS}
    series = {}
    for name in PROFILE_FIELDS:
        steps = [{"component_id": row["component_id"],
                  "top_elevation_m": row["top_elevation_m"],
                  "bottom_elevation_m": row["bottom_elevation_m"],
                  "value": row[name],
                  "status": "NOT_EVALUATED" if row[name] is None else "SUPPLIED"
                  if name in PROPERTY_UNITS else "CALCULATED"}
                 for row in merged]
        series[name] = {"units": units[name], "steps": steps}
    flagged = []
    for item in transitions:
        names = [name for name, metric in item["metrics"].items()
                 if metric["flag"] is True]
        if names:
            flagged.append({"elevation_m": item["elevation_m"],
                            "upper_component_id": item["upper_component_id"],
                            "lower_component_id": item["lower_component_id"],
                            "metrics": names})
    return {"caption": f"Step profiles against elevation; model SHA-256 {digest}",
            "elevation_axis": "snapshot elevation_m, top to bottom",
            "series": series, "flagged_interfaces": flagged,
            "render_status": "NOT_EVALUATED"}


def _validate_inputs(model_bytes, density, density_source, limits):
    if not isinstance(model_bytes, bytes) or not model_bytes:
        raise ValueError("non-empty model bytes are required")
    _number(density, "water density")
    if density == 0:
        raise ValueError("water density must be positive")
    _text(density_source, "water density source")
    for name, limit in limits.items():
        if name not in TRANSITION_FIELDS:
            raise ValueError("unknown screening metric")
        _number(limit, "screening limit")
        if limit <= 1:  # A symmetric step factor has its mathematical minimum at 1.
            raise ValueError("screening limits must exceed unity")


def _ordered_sections(components, digest):
    sections = [_section_row(item, digest) for item in components]
    sections.sort(key=lambda row: row["top_elevation_m"], reverse=True)
    if not sections or len({row["component_id"] for row in sections}) != len(sections):
        raise ValueError("a non-empty set of unique component_id values is required")
    for upper, lower in zip(sections, sections[1:]):
        if upper["bottom_elevation_m"] != lower["top_elevation_m"]:
            raise ValueError("component elevations must be continuous without overlap")
    return sections


def _tables(sections, transitions, loading, digest):
    return {
        "C.1": {"caption": f"Section property snapshot; model SHA-256 {digest}",
                "units": {**PROPERTY_UNITS, "top_elevation_m": "m",
                          "bottom_elevation_m": "m"}, "rows": sections},
        "C.2": {"caption": f"Adjacent component screens; model SHA-256 {digest}",
                "units": {"elevation_m": "m", "ratio": "1"},
                "rows": transitions},
        "C.3": {"caption": f"Circular line normal loading; model SHA-256 {digest}",
                "units": DERIVED_UNITS.copy(), "rows": loading},
    }


def _validated_basis(design_basis):
    if not isinstance(design_basis, Mapping):
        raise ValueError("design basis must be a component/property mapping")
    basis = {}
    for component_id, properties in design_basis.items():
        _text(component_id, "basis component_id")
        if not isinstance(properties, Mapping):
            raise ValueError("basis properties must be a mapping")
        basis[component_id] = {}
        for name, entry in properties.items():
            if name not in PROPERTY_UNITS:
                raise ValueError("unknown basis property identity")
            if (not isinstance(entry, Mapping)
                    or set(entry) != {"value", "units", "source"}):
                raise ValueError("basis entry requires value, units and source")
            if entry["units"] != PROPERTY_UNITS[name]:
                raise ValueError(f"basis units differ for {name}; no conversion is applied")
            _text(entry["source"], f"basis {name} source")
            value = entry["value"]
            if value is not None:
                _number(value, f"basis {name}", signed=name == "wet_mass_kg_m")
            basis[component_id][name] = dict(entry)
    return basis


def _reconciliation_table(sections, design_basis, digest):
    basis = _validated_basis(design_basis)
    model = {section["component_id"]: section for section in sections}
    identities = list(model) + sorted(basis.keys() - model.keys())
    rows = []
    for component_id in identities:
        section = model.get(component_id)
        properties = basis.get(component_id, {})
        for name, units in PROPERTY_UNITS.items():
            # Model components expose all snapshot properties, including unknowns;
            # basis-only components expose only the explicitly supplied identities.
            if section is None and name not in properties:
                continue
            entry = properties.get(name)
            model_value = section["properties"][name] if section else None
            basis_value = entry["value"] if entry else None
            missing = []
            if section is None:
                missing.append("model_component")
            elif model_value is None:
                missing.append("model_value")
            if component_id not in basis:
                missing.append("basis_component")
            elif entry is None:
                missing.append("basis_property")
            elif basis_value is None:
                missing.append("basis_value")
            # C.6 subtraction convention: model minus basis; absolute difference
            # is its magnitude. No division, tolerance or design limit is used.
            difference = None if missing else model_value - basis_value
            if difference is not None:
                _number(difference, "reconciliation difference", signed=True)
            rows.append({
                "component_id": component_id, "property_id": name,
                "model_value": model_value, "basis_value": basis_value,
                "units": units,
                "model_source": section["sources"].get(name) if section else None,
                "basis_source": entry["source"] if entry else None,
                "signed_difference": difference,
                "absolute_difference": abs(difference) if difference is not None else None,
                "status": "NOT_EVALUATED" if missing else "CALCULATED",
                "missing_evidence": missing,
            })
    return {
        "caption": f"Model-to-basis reconciliation; model SHA-256 {digest}",
        "difference_convention": "model minus basis",
        "rows": rows,
    }


def build_appendix(
    model_bytes: bytes,
    components: Sequence[ComponentSnapshot],
    *,
    water_density_kg_m3: float,
    water_density_source: str,
    screening_limits: Mapping[str, float] | None = None,
    design_basis: Mapping[str, Mapping[str, Mapping[str, float | str | None]]] | None = None,
    lumped_bodies: Sequence[LumpedBodySnapshot] | None = None,
    discretisation_rules: Mapping[str, object] | None = None,
) -> dict:
    """Return C.1-C.3, C.5, optional C.6 and Figure C-1 data as strict JSON.

    Screening limits apply to max(lower/upper, upper/lower), flagging strict
    exceedance only. Both properties must be positive for a ratio. No limit
    means no screening verdict. Missing properties mean NOT_EVALUATED.
    Continuity uses exact snapshot elevations; no hidden tolerance is applied.

    Optional design_basis maps component_id to property_id to an entry containing
    value (finite SI number or None), units and source (non-empty label). Units
    must exactly match PROPERTY_UNITS; no relabelling or conversion is performed.
    C.6 joins exact identities only, retaining unmatched evidence with None
    differences and NOT_EVALUATED status. Signed difference is model minus basis;
    absolute difference is its magnitude, including when the basis is zero.
    Passing None omits C.6; an empty mapping reports missing basis evidence.
    This comparison does not establish extraction authenticity or acceptability.

    Optional lumped_bodies adds C.3 "lumped_bodies" rows (see
    model_appendix_lumped.LumpedBodySnapshot); None omits them.

    Optional discretisation_rules adds C.5 "refinement": caller-stated target
    segment lengths per component_id and a maximum adjacent segment-length
    step factor, with their source (see model_appendix_refinement); None
    omits them.
    """
    limits = dict(screening_limits or {})
    _validate_inputs(model_bytes, water_density_kg_m3, water_density_source, limits)
    digest = hashlib.sha256(model_bytes).hexdigest()
    sections = _ordered_sections(components, digest)
    loading = [_loading_row(row, water_density_kg_m3) for row in sections]
    merged = [{**section, **section["properties"], **loads}
              for section, loads in zip(sections, loading)]
    transitions = [_transition(a, b, limits) for a, b in zip(merged, merged[1:])]
    tables = _tables(sections, transitions, loading, digest)
    tables["C.5"] = _discretisation_table(sections, digest)
    if discretisation_rules is not None:
        tables["C.5"]["refinement"] = refinement_screen(
            tables["C.5"]["rows"], discretisation_rules, digest)
    if lumped_bodies is not None:
        tables["C.3"]["lumped_bodies"] = lumped_body_table(
            lumped_bodies, digest, water_density_kg_m3,
            sections[0]["top_elevation_m"], sections[-1]["bottom_elevation_m"])
    if design_basis is not None:
        tables["C.6"] = _reconciliation_table(sections, design_basis, digest)
    figures = {"C-1": _step_profile(merged, transitions, digest)}
    return {
        "model_sha256": digest, "model_extraction_status": "NOT_EVALUATED",
        "screening_is_code_criterion": False,
        "water_density_kg_m3": water_density_kg_m3,
        "water_density_source": water_density_source,
        "equation_sources": [MORISON_SOURCE],
        "tables": tables, "figures": figures,
        "not_evaluated": [
            "Solved-model extraction and snapshot authenticity",
            "Axial loading, non-circular or partially submerged components",
            *(["Lumped bodies (C.3)"] if lumped_bodies is None else []),
            "Special components (C.4)",
            *(["Target-segment rules (C.5 uses supplied segment lengths)"]
              if discretisation_rules is None else []),
            *(["Shared model-to-basis reconciliation (C.6)"]
              if design_basis is None else []),
            "Step-profile figure rendering (Figure C-1 data are returned)",
        ],
    }
