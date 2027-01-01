# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Load explicit-unit engineering catalogues with mandatory row citations.

Catalogue directories are supplied by the caller; data is not bundled in the
wheel. Validation establishes structural consistency, not source authenticity,
redistribution permission or fitness for engineering use.
"""

from __future__ import annotations

import json
import math
import re
import sys
from ipaddress import IPv6Address
from itertools import groupby
from pathlib import Path
from typing import Any
from urllib.parse import urlsplit

import yaml
from jsonschema import Draft202012Validator, FormatChecker
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.common import validate as _v

DATABASES = frozenset(
    {
        "lateral_buckling",
        "line_pipe", "flexible_pipe", "structure_properties", "soil_stiffness", "rigid_jumpers",
        "riser_buoyancy", "riser_coatings", "riser_joints", "riser_tensioners",
        "pile_axial_capacity", "mooring_chain", "scr_configurations", "free_span",
        "on_bottom_stability", "scr_design_bases", "scr_field_installations", "scr_touchdown_soil",
        "seabed_roughness", "seawater_properties", "marine_growth", "f110_friction_bounds",
        "f109_peak_load_coefficients", "f109_soil_friction", "pipeline_weight_coats",
        "slwr_design_bases", "ttr_design_bases", "pipe_soil_dynamic_stiffness",
        "slor_bsr_configurations",
    }
)
# Catalogue precision policy: seven significant digits in a derived value allow
# at most 5e-7 relative decimal rounding; 1e-6 leaves the same margin again.
# Derived values use stored operands; this is not a design tolerance.
# Basis: docs/plans/engineering-databases-plan-lite.md, Numerical validation basis;
# PEP 485 (2015), "Proposed Implementation", https://peps.python.org/pep-0485/.
CONSISTENCY_REL_TOL = 1e-6
# ITTC 7.5-02-01-03 (2011) tables held in data/seawater_properties (#7314).
SEAWATER_TABLES = ("Table 3", "Table 4", "Appendix B")
SEAWATER_TEMPERATURE_GRIDS = {"Table 3": range(1, 31), "Appendix B": range(31, 51)}
# DNV-RP-F109 (2010) Sec. 3.6: the table that holds each peak load coefficient.
F109_PEAK_COEFFICIENT_TABLES = {"C_Y": "Table 3-9", "C_Z": "Table 3-10"}
# Locator of the DNV-RP-F109 (2010) friction coefficients (#7297, after-merge read of #8423);
# stability_cases.friction_coefficient_from_catalogue names it in its source.
F109_FRICTION_LOCATOR = "Page 14, Sec. 3.4.6"
# M* row heads of Tables 3-9 and 3-10 (page 18), smallest first.
F109_PEAK_COEFFICIENT_M_ROWS = (0.0, 0.1, 0.2, 0.3, 0.4, 0.6, 0.8, 1.0, 2.0, 5.0, 10.0)
# Mooring chain coefficient forms (#7303): breaking and proof loads are
# c d^2 (44 - 0.08 d); mass in air and axial stiffness are c d^2 (d in mm).
MOORING_CHAIN_FORMULAS = {
    "breaking_load": "c_d2_44_minus_0p08d",
    "proof_load": "c_d2_44_minus_0p08d",
    "mass_in_air": "c_d2",
    "axial_stiffness": "c_d2",
}


# Plausibility bounds for printed component data (catalogue policy, not design values).
# Line pipe: printed plain-end mass over the steel ring pi (D - t) t must give a
# density within 1.3 % of 7850 kg/m3, the carbon-steel density behind mill mass
# tables; a unit slip (lb/ft against kg/m) or a mistyped wall falls outside.
LINE_PIPE_DENSITY_BOUNDS_KG_M3 = (7750.0, 7950.0)
# Flexible pipe: dry mass over the wall annulus. Steel (about 7850 kg/m3) is the
# densest common layer; 500 kg/m3 is a floor below any solid polymer layer, so
# a value outside points to a unit or ID/OD error, not to a real pipe.
FLEXIBLE_WALL_DENSITY_BOUNDS_KG_M3 = (500.0, 8000.0)
# Buoyancy: no ocean water reaches 1100 kg/m3 (surface seawater is about
# 1025 kg/m3; pressure at full ocean depth adds about 5 %), so a buoyancy
# element at or above it cannot float.
BUOYANCY_WATER_DENSITY_CEILING_KG_M3 = 1100.0


class CatalogueValidationError(ValueError):
    """Indicate invalid catalogue data, units, provenance or relationships."""


def _unique_pairs(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    result: dict[str, Any] = {}
    for key, value in pairs:
        if key in result:
            raise CatalogueValidationError("duplicate mapping key")
        result[key] = value
    return result


class _UniqueSafeLoader(yaml.SafeLoader):
    """Reject duplicate keys before YAML parsing discards their evidence."""


def _yaml_mapping(loader: _UniqueSafeLoader, node: Any) -> dict[str, Any]:
    loader.flatten_mapping(node)
    return _unique_pairs(
        [(loader.construct_object(key), loader.construct_object(value))
         for key, value in node.value]
    )


_UniqueSafeLoader.add_constructor(
    yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, _yaml_mapping
)


def _finite(value: Any) -> None:
    # JSON integers can exceed the range of the floating-point engineering inputs.
    if isinstance(value, int) and abs(value) > sys.float_info.max:
        raise CatalogueValidationError("engineering numeric values exceed supported arithmetic")
    if isinstance(value, float) and not math.isfinite(value):
        raise CatalogueValidationError("numeric values must be finite")
    if isinstance(value, dict):
        for item in value.values():
            _finite(item)
    elif isinstance(value, list):
        for item in value:
            _finite(item)


def _catalogue_number(check: Any, name: str, value: object) -> float:
    """Apply a digitalmodel.common.validate check; report a catalogue error.

    The error names the field and the check, not the value (as load_database).
    """
    try:
        return check(name, value)
    except (TypeError, ValueError):
        raise CatalogueValidationError(f"{name}: {check.__name__} check failed") from None


def _engineering(database: str, row: dict[str, Any], citation: dict[str, Any]) -> None:
    if database == "line_pipe":
        if 2 * row["wt_m"] >= row["od_m"]:
            raise CatalogueValidationError("wall must be less than half the OD")
        if (row["smts_mpa"] is not None and row["smys_mpa"] is not None
                and row["smts_mpa"] < row["smys_mpa"]):
            raise CatalogueValidationError("SMTS must be at least SMYS")
        _check_line_pipe_mass(row)
    elif database == "flexible_pipe":
        if row["id_m"] >= row["od_m"]:
            raise CatalogueValidationError("ID must be less than OD")
        _check_flexible_pipe_mass(row)
    elif database == "structure_properties":
        if not math.isclose(
            row["dry_mass_kg_per_m"],
            row["area_m2"] * row["density_kg_per_m3"],
            rel_tol=CONSISTENCY_REL_TOL,
            abs_tol=0.0,
        ):
            raise CatalogueValidationError("dry mass must equal area times density")
    elif database == "riser_buoyancy":
        if row["module_id_m"] is not None and row["module_id_m"] >= row["module_od_m"]:
            raise CatalogueValidationError("ID must be less than OD")
        if row["net_buoyancy_n"] is not None:
            _check_buoyancy_rating(row, citation)
        _check_buoyancy_volume(row)
    elif database == "riser_coatings":
        if row["drag_coefficient"] is not None or row["added_mass_coefficient"] is not None:
            _require_reynolds_range(citation)
    elif database == "riser_joints":
        ends = [row[k] for k in ("od_top_m", "od_base_m") if row[k] is not None]
        if row["wall_m"] is not None and ends and 2 * row["wall_m"] >= min(ends):
            raise CatalogueValidationError("wall must be less than half the OD at both ends")
        if row["rotational_stiffness_nm_per_deg"] is not None:
            _require_joint_stiffness_conditions(citation)
    elif database == "rigid_jumpers":
        _jumper_template(row)
    elif database == "riser_tensioners":
        pass  # Scalar constraints are enforced by the schema; no cross-field equation.
    elif database == "soil_stiffness":
        _soil_relationships(row)
    elif database == "pile_axial_capacity":
        pass  # Each value is a positive table entry; the schema enforces it.
    elif database == "mooring_chain":
        expected = MOORING_CHAIN_FORMULAS[row["property"]]
        if row["formula"] != expected:
            raise CatalogueValidationError(
                f"{row['property']} rows use formula {expected}, not {row['formula']}"
            )
    elif database == "lateral_buckling":
        pass  # Each value is a positive mode coefficient; the schema enforces it.
    elif database == "free_span":
        pass  # eta in (0, 1], other factors at least 1.0, span_type on gamma_f only: schema.
    elif database == "on_bottom_stability":
        if citation["table"] != f"Table {row['table']}":
            raise CatalogueValidationError("row table and citation table disagree")
        # Domain of gamma_SC: a finite real number > 0; >= 1.0 for safety classes
        # normal and high (Tables 3-5 to 3-8 hold 1.32 to 2.54 there). The schema
        # states the same floor; this check holds if a schema copy is relaxed.
        value = _catalogue_number(_v.positive, f"gamma_SC {row['id']}", row["value"])
        if row["safety_class"] in ("normal", "high") and value < 1.0:
            raise CatalogueValidationError(
                f"gamma_SC {row['id']}: safety class {row['safety_class']} needs at least 1.0"
            )
    elif database == "f110_friction_bounds":
        if citation["table"] != "Table 4-1":
            raise CatalogueValidationError("F110 friction bound citation table must be Table 4-1")
        if (citation["catalogue_number"] != "DNV-RP-F110"
                or not citation["date"].startswith("2007-10-")
                or not citation["revision"].startswith("October 2007")
                or citation["source_class"] != "standard_values"):
            raise CatalogueValidationError("expected DNV-RP-F110, October 2007")
    elif database == "f109_peak_load_coefficients":
        expected = F109_PEAK_COEFFICIENT_TABLES[row["coefficient"]]
        if citation["table"] != expected:
            raise CatalogueValidationError(
                f"{row['coefficient']} citation table must be {expected}"
            )
    elif database == "pipeline_weight_coats":
        if (row["corrosion_coating_m"] == 0) != (row["corrosion_coating_density_kg_m3"] == 0):
            raise CatalogueValidationError("corrosion coating thickness and density must agree on absence")
    elif database == "f109_soil_friction":
        # Sec. 3.4.6 states the values in text, not a table; the schema bounds them.
        # friction_coefficient_from_catalogue reports this locator, so a citation
        # naming another page, clause or a table is refused here.
        _catalogue_number(_v.positive, f"friction coefficient {row['id']}",
                          row["friction_coefficient"])
        page = citation["page"]
        if not isinstance(page, str) or not re.fullmatch(
            re.escape(F109_FRICTION_LOCATOR) + r"(?: \([^()]+\))?", page
        ):
            raise CatalogueValidationError(
                f"F109 soil friction citation page must identify {F109_FRICTION_LOCATOR!r}"
            )
        if citation["table"] is not None:
            raise CatalogueValidationError(
                "F109 soil friction citation names no table (Sec. 3.4.6 text)"
            )
    elif database == "seabed_roughness":
        if citation["table"] != "Table 3-1":
            raise CatalogueValidationError("seabed roughness citation table must be Table 3-1")
    elif database == "pipe_soil_dynamic_stiffness":
        _check_pipe_soil_stiffness_row(row, citation)
    elif database == "seawater_properties":
        _check_seawater_row(row, citation)
    elif database == "marine_growth":
        if not row["latitude_min_deg"] < row["latitude_max_deg"]:
            raise CatalogueValidationError("latitude band must have min below max")
        bottom = row["bottom_elevation_m"]
        if bottom is not None and not bottom < row["top_elevation_m"]:
            raise CatalogueValidationError("elevation band must have bottom below top")
    elif database == "scr_configurations":
        for bore in ("riser_pipe_id_m", "flowline_id_m"):
            if row[bore] >= row["od_m"]:
                raise CatalogueValidationError("ID must be less than OD")
        if not math.isclose(
            row["hang_off_angle_from_vertical_deg"],
            180.0 - row["hang_off_declination_deg"],
            rel_tol=0.0,
            abs_tol=1e-9,
        ):
            raise CatalogueValidationError("hang-off angle must equal 180 minus declination")
        if "flex_joint_stiffness" in row:
            _check_end_stiffness_table(row["flex_joint_stiffness"])
        if "normal_drag" in row:
            _check_normal_drag(row["normal_drag"])
        has_joint = "stress_joint" in row
        if (row["top_termination"] == "tapered_stress_joint") != has_joint:
            raise CatalogueValidationError(
                "a tapered-stress-joint row, and only such a row, carries stress_joint"
            )
        if has_joint:
            _check_stress_joint(row["stress_joint"], row)
        has_flex_section = "flex_joint_section" in row
        if (row["top_termination"] == "flex_joint") != has_flex_section:
            raise CatalogueValidationError(
                "a flex-joint row, and only such a row, carries flex_joint_section"
            )
        if has_flex_section:
            _check_flex_joint_section(row["flex_joint_section"], row)
        _check_flowline_section(row["flowline_section"], row)
        _check_straked_section(row["straked_section"], row)
        _check_scr_source_sections(row)
        _check_axial_drag(row["axial_drag"], row)
    elif database == "scr_design_bases":
        _check_scr_design_basis(row)
    elif database == "scr_field_installations":
        _check_scr_field_installation(row)
    elif database == "scr_touchdown_soil":
        _check_scr_touchdown_soil(row)
    elif database == "slwr_design_bases":
        _check_slwr_design_basis(row)
    elif database == "slor_bsr_configurations":
        _check_slor_bsr(row)
    elif database == "ttr_design_bases":
        _check_ttr_design_basis(row)
    else:
        raise CatalogueValidationError("no engineering checks for database")


_SOIL_STRENGTH = {
    "sand": ("friction_angle_min_deg", "friction_angle_max_deg"),
    "clay": ("undrained_shear_strength_min_kpa", "undrained_shear_strength_max_kpa"),
}
_F105_CLASSES = {
    "sand": ("loose", "medium", "dense"),
    "clay": ("very_soft", "soft", "firm", "stiff", "very_stiff", "hard"),
}


def _check_pipe_soil_stiffness_row(row: dict[str, Any], citation: dict[str, Any]) -> None:
    """DNV-RP-F105 (2006) Tables 7-1/7-2 and 7-5/7-6: one strength measure per soil."""
    tables = "Table 7-1 and Table 7-5" if row["soil"] == "sand" else "Table 7-2 and Table 7-6"
    if row["status"] == "cited" and citation["table"] != tables:
        raise CatalogueValidationError("pipe-soil citation tables do not match soil")
    if not all(math.isfinite(v) for v in row.values() if isinstance(v, (int, float))):
        raise CatalogueValidationError("pipe-soil values must be finite")
    for soil, keys in _SOIL_STRENGTH.items():
        values = [row[k] for k in keys]
        if soil != row["soil"] and any(v is not None for v in values):
            raise CatalogueValidationError(f"a {row['soil']} row carries no {soil} strength")
    low, high = (row[k] for k in _SOIL_STRENGTH[row["soil"]])
    if (low is None) != (row["soil_class"] == "very_soft") or (
        (high is None) != (row["soil_class"] == "hard")
    ):
        raise CatalogueValidationError("open strength bound does not match soil class")
    if low is not None and high is not None and not low < high:
        raise CatalogueValidationError("strength range must have min below max")
    for base in ("submerged_unit_weight", "void_ratio", "static_vertical_stiffness"):
        unit = {"submerged_unit_weight": "_kn_m3", "void_ratio": "",
                "static_vertical_stiffness": "_kn_m_m"}[base]
        if row[f"{base}_min{unit}"] > row[f"{base}_max{unit}"]:
            raise CatalogueValidationError(f"{base} range must have min at or below max")
    if not row["cl_kn_m2_5"] < row["cv_kn_m2_5"]:
        raise CatalogueValidationError("CL must be below CV, as in Tables 7-5 and 7-6")


def _half_last_digit(value: float, significant: int) -> float:
    """Half a unit in the last place of ``value`` printed to ``significant`` figures."""
    return 0.5 * 10.0 ** (math.floor(math.log10(abs(value))) - significant + 1)


def _check_seawater_row(row: dict[str, Any], citation: dict[str, Any]) -> None:
    """ITTC 7.5-02-01-03 (2011) Tables 3, 4 and Appendix B: nu = mu / rho to the printed rounding.

    All three print mu to 1e-6 Pa s and nu to five significant figures, so
    |nu rho - mu| may reach 0.5e-6 Pa s plus half a last digit of nu times rho.
    """
    if citation["table"] not in SEAWATER_TABLES:
        raise CatalogueValidationError(
            "seawater properties citation table must be Table 3, Table 4 or Appendix B")
    table = citation["table"]
    if table in SEAWATER_TEMPERATURE_GRIDS:
        if row["temperature_c"] not in SEAWATER_TEMPERATURE_GRIDS[table]:
            raise CatalogueValidationError(f"temperature_c outside the held {table} grid")
        if row["absolute_salinity_g_kg"] != 35.16504:
            raise CatalogueValidationError(f"{table} requires absolute salinity 35.16504 g/kg")
    if table == "Table 4" and row["status"] == "cited":
        if row["temperature_c"] != 15:
            raise CatalogueValidationError("Table 4 rows share one temperature of 15 degC")
        if row["absolute_salinity_g_kg"] not in range(10, 41):
            raise CatalogueValidationError("Table 4 requires integer salinity from 10 to 40 g/kg")
    nu, rho, mu = (row[k] for k in (
        "kinematic_viscosity_m2_s", "density_kg_m3", "dynamic_viscosity_pa_s"))
    bound = 0.5e-6 + _half_last_digit(nu, 5) * rho
    if abs(nu * rho - mu) > bound:
        raise CatalogueValidationError("kinematic viscosity must equal mu / rho to print rounding")


def _check_end_stiffness_table(table: dict[str, Any]) -> None:
    """Moment-angle table: equal lengths, angles increasing from (0 deg, 0 N.m)."""
    angles, moments = table["angle_deg"], table["moment_n_m"]
    if len(angles) != len(moments):
        raise CatalogueValidationError("flex-joint stiffness: angle and moment counts differ")
    if not all(math.isfinite(v) for v in (*angles, *moments)):
        raise CatalogueValidationError("flex-joint stiffness: values must be finite")
    if angles[0] != 0 or moments[0] != 0:
        raise CatalogueValidationError("flex-joint stiffness: table must start at (0 deg, 0 N.m)")
    if any(b <= a for a, b in zip(angles, angles[1:])):
        raise CatalogueValidationError("flex-joint stiffness: angles must increase")
    if any(m < 0 for m in moments):
        raise CatalogueValidationError("flex-joint stiffness: moments must be >= 0")


def _check_stress_joint(joint: dict[str, Any], row: dict[str, Any]) -> None:
    """OD profile over the section: arc length 0 to the section length, OD > bore, meets the pipe."""
    arcs, ods = joint["arc_length_m"], joint["od_m"]
    if len(arcs) != len(ods):
        raise CatalogueValidationError("stress joint: arc length and OD counts differ")
    if not all(math.isfinite(v) for v in (*arcs, *ods, joint["length_m"], joint["id_m"])):
        raise CatalogueValidationError("stress joint: values must be finite")
    if arcs[0] != 0 or any(b <= a for a, b in zip(arcs, arcs[1:])):
        raise CatalogueValidationError("stress joint: arc lengths must start at 0 and increase")
    if not math.isclose(arcs[-1], joint["length_m"], rel_tol=1e-12, abs_tol=1e-12):
        raise CatalogueValidationError("stress joint: profile must end at the section length")
    if min(ods) <= joint["id_m"]:
        raise CatalogueValidationError("stress joint: OD must exceed the bore along the profile")
    if not math.isclose(ods[-1], row["od_m"], rel_tol=1e-12, abs_tol=1e-12):
        raise CatalogueValidationError("stress joint: profile must end at the riser pipe OD")


def _check_flex_joint_section(section: dict[str, Any], row: dict[str, Any]) -> None:
    """End A flex-joint section: finite, bore under OD, OD the riser pipe OD, shorter than the line."""
    values = [section[k] for k in ("length_m", "target_segment_length_m", "od_m", "id_m",
                                   "coating_thickness_m")]
    if not all(math.isfinite(v) for v in values):
        raise CatalogueValidationError("flex-joint section: values must be finite")
    if section["id_m"] >= section["od_m"]:
        raise CatalogueValidationError("flex-joint section: ID must be less than OD")
    if not math.isclose(section["od_m"], row["od_m"], rel_tol=1e-12, abs_tol=1e-12):
        raise CatalogueValidationError("flex-joint section: OD must equal the riser pipe OD")
    if section["length_m"] >= row["line_length_m"]:
        raise CatalogueValidationError("flex-joint section: must be shorter than the line")


def _check_flowline_section(section: dict[str, Any], row: dict[str, Any]) -> None:
    """End B flowline section: finite, OD the riser pipe OD, bore the flowline ID, room for the rest."""
    values = [section[k] for k in ("length_m", "od_m", "id_m", "coating_thickness_m",
                                   "coating_density_kg_per_m3")]
    if not all(math.isfinite(v) for v in values):
        raise CatalogueValidationError("flowline section: values must be finite")
    if not math.isclose(section["od_m"], row["od_m"], rel_tol=1e-12, abs_tol=1e-12):
        raise CatalogueValidationError("flowline section: OD must equal the riser pipe OD")
    if not math.isclose(section["id_m"], row["flowline_id_m"], rel_tol=1e-12, abs_tol=1e-12):
        raise CatalogueValidationError("flowline section: ID must equal flowline_id_m")
    if section["id_m"] >= section["od_m"]:
        raise CatalogueValidationError("flowline section: ID must be less than OD")
    top = row.get("flex_joint_section") or row.get("stress_joint") or {"length_m": 0.0}
    if section["length_m"] + top["length_m"] >= row["line_length_m"]:
        raise CatalogueValidationError("flowline section: End A section and flowline must leave riser pipe")


def _check_straked_section(section: dict[str, Any], row: dict[str, Any]) -> None:
    """Straked run after End A: riser pipe OD and bore, starts at the End A section, room for the rest."""
    layers = section["coating_layers"]
    values = [section[k] for k in ("start_arc_length_m", "length_m", "od_m", "id_m", "cdn", "cdz")]
    values += [layer[k] for layer in layers for k in ("thickness_m", "density_kg_per_m3")]
    if not layers:
        raise CatalogueValidationError("straked section: at least one coating layer is required")
    if not all(math.isfinite(v) for v in values):
        raise CatalogueValidationError("straked section: values must be finite")
    if not math.isclose(section["od_m"], row["od_m"], rel_tol=1e-12, abs_tol=1e-12):
        raise CatalogueValidationError("straked section: OD must equal the riser pipe OD")
    if not math.isclose(section["id_m"], row["riser_pipe_id_m"], rel_tol=1e-12, abs_tol=1e-12):
        raise CatalogueValidationError("straked section: ID must equal riser_pipe_id_m")
    top = row.get("flex_joint_section") or row.get("stress_joint") or {"length_m": 0.0}
    if not math.isclose(section["start_arc_length_m"], top["length_m"], rel_tol=1e-12, abs_tol=1e-12):
        raise CatalogueValidationError("straked section: must start at the end of the End A section")
    if top["length_m"] + section["length_m"] + row["flowline_section"]["length_m"] >= row["line_length_m"]:
        raise CatalogueValidationError("straked section: End A, straked and flowline must leave riser pipe")
    cdn = {item["line_type"]: item["cdn"] for item in row.get("normal_drag", {}).get("line_type_cdn", [])}
    if section["line_type"] in cdn and cdn[section["line_type"]] != section["cdn"]:
        raise CatalogueValidationError("straked section: Cdn differs from normal_drag for its line type")


def _check_scr_source_sections(row: dict[str, Any]) -> None:
    """Reconcile the A05 section schedule with the four runs from End A to End B.

    The four runs need distinct source line types, so a section maps to one role.
    """
    sections = row.get("source_sections")
    if not sections:
        raise CatalogueValidationError("SCR source_sections are required")
    top = row.get("flex_joint_section") or row["stress_joint"]
    straked, flowline = row["straked_section"], row["flowline_section"]
    roles = [top["line_type"], straked["line_type"], "Riser Pipe", flowline["line_type"]]
    if len(set(roles)) != len(roles):
        raise CatalogueValidationError(
            f"SCR End A, straked, pipe and flowline line types must differ, got {roles}")
    first = sections[0]
    if any(first[key] != top[key] for key in ("line_type", "length_m", "target_segment_length_m")):
        raise CatalogueValidationError("source_sections must start with the End A section and target")
    for section in sections:
        if section["target_segment_length_m"] > section["length_m"]:
            raise CatalogueValidationError("source_sections target exceeds section length")

    runs = [(name, sum(s["length_m"] for s in run))
            for name, run in groupby(sections[1:], key=lambda s: s["line_type"])]
    if [name for name, _ in runs] != [straked["line_type"], "Riser Pipe", flowline["line_type"]]:
        raise CatalogueValidationError("source_sections must follow End A in straked, pipe, flowline order")
    for actual, expected in (
        (runs[0][1], straked["length_m"]),
        (runs[2][1], flowline["length_m"]),
        (sum(s["length_m"] for s in sections), row["line_length_m"]),
    ):
        if not math.isclose(actual, expected, rel_tol=1e-12):
            raise CatalogueValidationError("source_sections disagree with the run or total line length")


def _check_axial_drag(drag: dict[str, Any], row: dict[str, Any]) -> None:
    """Check an SCR row with a validated section schedule and its axial drag table.

    The required axial table and optional normal table must each list every
    source line type once, in first-use order. Each dimensionless Cdz is a
    finite non-negative real scalar. The straked values must match exactly.
    """
    expected = list(dict.fromkeys(section["line_type"] for section in row["source_sections"]))
    entries = drag["line_type_cdz"]
    names = [item["line_type"] for item in entries]
    straked = row["straked_section"]
    if names != expected or straked["line_type"] not in names:
        raise CatalogueValidationError("axial drag: line types must match source_sections in first-use order")
    if "normal_drag" in row:
        normal = row["normal_drag"]["line_type_cdn"]
        if [item["line_type"] for item in normal] != expected:
            raise CatalogueValidationError("normal drag: line types must match source_sections in first-use order")

    _catalogue_number(_v.non_negative, "straked_section.cdz", straked["cdz"])
    for index, item in enumerate(entries):
        _catalogue_number(_v.non_negative, f"axial_drag.line_type_cdz[{index}].cdz", item["cdz"])
        if item["line_type"] == straked["line_type"] and item["cdz"] != straked["cdz"]:
            raise CatalogueValidationError("axial drag: Cdz differs from the straked section for its line type")


def _check_normal_drag(drag: dict[str, Any]) -> None:
    """Reynolds-number Cdn table: equal lengths, Re increasing; line types name it or a constant."""
    table = drag["reynolds_table"]
    reynolds, cdn = table["reynolds_number"], table["cdn"]
    if len(reynolds) != len(cdn):
        raise CatalogueValidationError("normal drag: Reynolds number and Cdn counts differ")
    if not all(math.isfinite(v) and v > 0 for v in (*reynolds, *cdn)):
        raise CatalogueValidationError("normal drag: Reynolds numbers and Cdn must be finite and > 0")
    if any(b <= a for a, b in zip(reynolds, reynolds[1:])):
        raise CatalogueValidationError("normal drag: Reynolds numbers must increase")
    seen = set()
    for entry in drag["line_type_cdn"]:
        if entry["line_type"] in seen:
            raise CatalogueValidationError(f"normal drag: duplicate line type {entry['line_type']!r}")
        seen.add(entry["line_type"])
        value = entry["cdn"]
        if isinstance(value, str):
            if value != table["source_name"]:
                raise CatalogueValidationError(
                    f"normal drag: line type {entry['line_type']!r} names an uncatalogued table {value!r}"
                )
        elif not (math.isfinite(value) and value > 0):
            raise CatalogueValidationError("normal drag: constant Cdn must be finite and > 0")


def _require_reynolds_range(citation: dict[str, Any]) -> None:
    """Check the range in a single locator, without treating page numbers as bounds."""
    number = r"\d+(?:\.\d+)?(?:e[+-]?\d+)?"
    pattern = (
        rf"\bRe(?:ynolds)?(?:\s+range)?(?:\s*[:=])?\s*"
        rf"({number})\s*(?:[-–]|to)\s*({number})(?![\w.-])"
    )
    for locator in (citation["page"], citation["table"]):
        match = re.search(pattern, locator or "", re.IGNORECASE)
        if match:
            lower, upper = map(float, match.groups())
            if 0 < lower < upper and math.isfinite(upper):
                return
    raise CatalogueValidationError("coefficients require a Reynolds range in page or table")


def _annulus_area(outer: float, inner: float) -> float:
    return math.pi * (outer**2 - inner**2) / 4


def _check_line_pipe_mass(row: dict[str, Any]) -> None:
    """Printed mass per metre against the steel ring pi (D - t) t."""
    if row["mass_kg_per_m"] is None:
        return
    density = row["mass_kg_per_m"] / (math.pi * (row["od_m"] - row["wt_m"]) * row["wt_m"])
    low, high = LINE_PIPE_DENSITY_BOUNDS_KG_M3
    if not low <= density <= high:
        raise CatalogueValidationError("line pipe mass disagrees with OD and wall for steel")


def _check_flexible_pipe_mass(row: dict[str, Any]) -> None:
    """Dry mass per metre against the wall annulus between ID and OD."""
    if row["dry_mass_kg_per_m"] is None:
        return
    density = row["dry_mass_kg_per_m"] / _annulus_area(row["od_m"], row["id_m"])
    low, high = FLEXIBLE_WALL_DENSITY_BOUNDS_KG_M3
    if not low <= density <= high:
        raise CatalogueValidationError("flexible pipe dry mass disagrees with its wall annulus")


def _check_buoyancy_volume(row: dict[str, Any]) -> None:
    """Check a schema-validated row with positive OD and ID below OD.

    Supplied values must be finite reals. Length and densities are positive,
    bore and mass nonnegative. Only OD is mandatory for this calculation.
    The outer or annular volume gives a lower bound on mean density.
    """
    ceiling = BUOYANCY_WATER_DENSITY_CEILING_KG_M3
    for part in ("foam", "module"):
        field = f"{part}_density_kg_m3"
        if row[field] is not None and _catalogue_number(_v.positive, field, row[field]) >= ceiling:
            raise CatalogueValidationError(f"buoyancy {part} must be lighter than water")

    outer = _catalogue_number(_v.positive, "module_od_m", row["module_od_m"])
    bore = row["module_id_m"]
    inner = 0.0 if bore is None else _catalogue_number(_v.non_negative, "module_id_m", bore)
    mass = row["mass_in_air_kg"]
    length = row["length_m"]
    if mass is not None:
        mass = _catalogue_number(_v.non_negative, "mass_in_air_kg", mass)
    if length is not None:
        length = _catalogue_number(_v.positive, "length_m", length)
    if mass is None or length is None:
        return
    volume = _annulus_area(outer, inner) * length
    if volume <= 0 or mass / volume >= ceiling:
        raise CatalogueValidationError("buoyancy element mass exceeds its displaced water")


def _check_buoyancy_rating(row: dict[str, Any], citation: dict[str, Any]) -> None:
    """Use explicit water_density_kg_m3 and gravity_m_s2 in the rating locator."""
    locator = " ".join(filter(None, (citation["page"], citation["table"])))
    fields = ("water_density_kg_m3", "gravity_m_s2")
    conditions = []
    for field in fields:
        values = re.findall(rf"\b{field}\s*=\s*([^\s,;]+)", locator)
        if len(values) != 1:
            raise CatalogueValidationError(f"buoyancy rating requires one {field}")
        conditions.append(_catalogue_number(_v.positive, field, float(values[0])))
    density, gravity = conditions
    if row["length_m"] is None:
        raise CatalogueValidationError("net buoyancy requires the module length")
    # Archimedes' principle. Even a sealed bore displaces at most the outer cylinder.
    # An unprinted mass in air is bounded below by zero.
    volume = math.pi * row["module_od_m"] ** 2 * row["length_m"] / 4
    mass = row["mass_in_air_kg"] or 0.0
    if row["net_buoyancy_n"] > (density * volume - mass) * gravity:
        raise CatalogueValidationError("net buoyancy exceeds the external displacement bound")


def _require_joint_stiffness_conditions(citation: dict[str, Any]) -> None:
    """Require one finite angle, temperature and tension in a single locator."""
    number = r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:e[+-]?\d+)?"
    fields = ("angle_deg", "temperature_deg_c", "tension_n")
    for locator in (citation["page"], citation["table"]):
        conditions = {}
        for field in fields:
            matches = re.findall(
                rf"\b{field}\s*=\s*({number})(?=$|[\s,;])",
                locator or "", re.IGNORECASE,
            )
            if len(matches) == 1:
                value = float(matches[0])
                if math.isfinite(value):
                    conditions[field] = value
        if (len(conditions) == len(fields)
                and conditions["angle_deg"] > 0 and conditions["tension_n"] >= 0):
            return
    raise CatalogueValidationError(
        "secant stiffness requires angle_deg, temperature_deg_c and tension_n "
        "conditions in page or table"
    )


def _soil_relationships(row: dict[str, Any]) -> None:
    displacement = row["displacement_m"]
    resistance = row["resistance_n_per_m"]
    if row["depth_top_m"] > row["depth_bottom_m"]:
        raise CatalogueValidationError("soil depth bounds must be ordered")
    if len(displacement) != len(resistance):
        raise CatalogueValidationError("soil curve arrays must have equal length")
    if displacement[0] != 0 or resistance[0] != 0:
        raise CatalogueValidationError("soil curve must start at the origin")
    if any(right <= left for left, right in zip(displacement, displacement[1:])):
        raise CatalogueValidationError("soil displacement must strictly increase")
    if not math.isclose(
        row["initial_secant_stiffness_n_per_m2"],
        resistance[1] / displacement[1],
        rel_tol=CONSISTENCY_REL_TOL,
        abs_tol=0.0,
    ):
        raise CatalogueValidationError("soil stiffness must match the first segment")


def _jumper_template(row: dict[str, Any]) -> None:
    used = {name for vertex in row["vertices"] for axis in vertex for name in axis}
    if used != set(row["parameters"]):
        raise CatalogueValidationError("vertex template and parameter list disagree")
    if any(axis for axis in row["vertices"][0]):
        raise CatalogueValidationError("the first vertex is the first hub, at the origin")


# Exact unit definitions: 1 in = 0.0254 m and 1 ft = 0.3048 m (NIST SP 811,
# 2008 edition, Appendix B.9, "Length").
INCH_M = 0.0254
FOOT_M = 0.3048
# NIST SP 811 Appendix B.9, pressure (1 ksi = 1000 psi).
KSI_MPA = 6.894757293168
# The design-basis report prints SI values rounded beside its imperial primary
# values (4,000 ft as 1,220 m; 24 inch as 609 mm). 0.5 % bounds that printed
# rounding for every row; it is a transcription check, not a design tolerance.
PRINTED_SI_REL_TOL = 5e-3


def _check_scr_design_basis(row: dict[str, Any]) -> None:
    """Checks for a published SCR design-basis row (#7289).

    Report rows (no ``kind``): the SI values equal the imperial primary
    values times the exact unit definitions; the wall is less than half the
    OD; the SI values printed in the source agree with them within
    ``PRINTED_SI_REL_TOL``. Paper rows (``kind`` ``si_paper_design_basis``)
    hold SI values as printed and a nominal size, not an OD: the wall in m
    equals the printed wall in mm times 0.001.
    """
    if row.get("kind") == "si_paper_design_basis":
        if not math.isclose(row["wall_thickness_m"], row["wall_thickness_mm"] * 1e-3,
                            rel_tol=CONSISTENCY_REL_TOL, abs_tol=0.0):
            raise CatalogueValidationError("wall_thickness_m must equal wall_thickness_mm x 0.001")
        return
    pairs = (
        ("od_m", "od_in", INCH_M, "inch"),
        ("wall_thickness_m", "wall_thickness_in", INCH_M, "inch"),
        ("water_depth_m", "water_depth_ft", FOOT_M, "foot"),
    )
    for si, imperial, factor, unit in pairs:
        if not math.isclose(row[si], row[imperial] * factor, rel_tol=CONSISTENCY_REL_TOL,
                            abs_tol=0.0):
            raise CatalogueValidationError(f"{si} must equal {imperial} times the {unit}")
    if 2 * row["wall_thickness_m"] >= row["od_m"]:
        raise CatalogueValidationError("wall must be less than half the OD")
    printed = row["printed_si"]
    for value, key, scale in (
        (row["water_depth_m"], "water_depth_m", 1.0),
        (row["od_m"], "od_mm", 1e-3),
        (row["wall_thickness_m"], "wall_thickness_mm", 1e-3),
    ):
        if not math.isclose(value, printed[key] * scale, rel_tol=PRINTED_SI_REL_TOL,
                            abs_tol=0.0):
            raise CatalogueValidationError(f"printed {key} disagrees with the imperial value")


# 1 lbf/ft2 in Pa: 4.4482216152605 N over 0.09290304 m2 (NIST SP 811, 2008
# edition, Appendix B.9, "Force" and "Area"; both exact definitions).
PSF_PA = 4.4482216152605 / 0.09290304
# The touchdown-soil report prints its coefficients to two decimals. The
# linear trench-width cap and its plateau meet at the w/D limit within the
# rounding of three printed numbers (rough: 7.74 - 1.22 x 1.75 = 5.605 against
# 5.60). 0.01 bounds that; it is a transcription check, not a design tolerance.
PRINTED_COEFFICIENT_ABS_TOL = 0.01


def _check_slwr_design_basis(row: dict[str, Any]) -> None:
    """Checks for a published SLWR design-basis row (#7290).

    Every ID is less than its OD (pipe and buoys), and each studied range is
    given low to high. Values are held as printed; a printed value the row
    cannot confirm is ``null`` with a ``gaps`` entry, not corrected.
    """
    parts = [row["pipe"], *(row["buoys"] or [])]
    if any(part["id_m"] is not None and part["od_m"] is not None
           and part["id_m"] >= part["od_m"] for part in parts):
        raise CatalogueValidationError("ID must be less than OD")
    for key in ("current_speed_range_m_s", "current_direction_range_deg"):
        if row[key] is None:  # not studied; the row's gaps say so
            continue
        low, high = row[key]
        if low > high:
            raise CatalogueValidationError(f"{key} range must be given low to high")
    if "internal_design_pressure_printed" in row or "internal_design_pressure_mpa" in row:
        printed = row.get("internal_design_pressure_printed", "")
        match = re.fullmatch(r"(\d+(?:\.\d+)?)\s*ksi", printed.strip(), re.IGNORECASE)
        if not match or not math.isclose(
            float(match[1]) * KSI_MPA, row.get("internal_design_pressure_mpa", 0),
            rel_tol=CONSISTENCY_REL_TOL,
        ):
            raise CatalogueValidationError("internal design pressure must agree in ksi and MPa")
    wave = row.get("lazy_wave")
    if wave is not None:
        if wave["buoyant_section_length_m"] >= row["line_length_m"]:
            raise CatalogueValidationError("buoyant section must be shorter than the line length")
        # The hog bend (sag elevation plus arch height) must lie below the sea surface.
        if wave["sag_bend_elevation_m"] + wave["arch_height_m"] >= row["water_depth_m"]:
            raise CatalogueValidationError("hog bend elevation must be below the water depth")
        # A lazy wave needs a net-buoyant section: negative apparent mass ratio.
        if wave["apparent_mass_ratio"] >= 0:
            raise CatalogueValidationError("apparent mass ratio must be negative for a lazy wave")
    for key, values in (row.get("design_space") or {}).items():
        if any(b <= a for a, b in zip(values, values[1:])) and \
                any(b >= a for a, b in zip(values, values[1:])):
            raise CatalogueValidationError(f"design_space {key} must be strictly monotonic")


def _check_slor_bsr(row: dict[str, Any]) -> None:
    """Check the upright geometry before any static offset or flooding."""
    inputs = row["inputs"]
    if row["citation_id"] == "slor":
        depth = inputs["water_depth_m"]
        underside = depth - inputs["tower_length_m"]
        if underside < inputs["can_height_m"]:
            raise CatalogueValidationError("can_height_m requires full submergence")
        rise = underside - inputs["hang_off_depth_m"]
        span = inputs["jumper_span_m"]
        prefix = "hybrid-slor"
        counts = [inputs["compartments"], *row["flooded_compartments"]]
    else:
        depth = inputs["depth_m"]
        rise = inputs["buoy_depth_m"]
        if rise >= depth:
            raise CatalogueValidationError("buoy_depth_m must leave positive tether length")
        span = inputs["host_x_m"]
        prefix = "bsr"
        counts = [inputs["jumper_count"]]
    if row["id"] != f"{prefix}-{int(depth)}m" or depth != int(depth):
        raise CatalogueValidationError("configuration id must identify its water depth")
    if any(type(count) is not int for count in [inputs["riser_count"], *counts]):
        raise CatalogueValidationError("component counts must be integers")
    if rise < 0 or inputs["jumper_length_m"] <= math.hypot(span, rise):
        raise CatalogueValidationError("jumper requires non-negative rise and length above chord")


def _check_ttr_design_basis(row: dict[str, Any]) -> None:
    """Checks for a published TTR design-basis row (#7292).

    The wall is less than half the OD, the yield strength is below the
    tensile strength, the riser is at least as long as the water depth, and
    each studied range is given low to high. Values are held as printed.
    """
    pipe = row["pipe"]
    if pipe["wall_thickness_m"] >= pipe["od_m"] / 2:
        raise CatalogueValidationError("wall thickness must be less than half the OD")
    if pipe["yield_strength_mpa"] >= pipe["ultimate_tensile_strength_mpa"]:
        raise CatalogueValidationError("yield strength must be below the tensile strength")
    if row["riser_length_m"] < row["water_depth_m"]:
        raise CatalogueValidationError("riser length must not be less than the water depth")
    for key in ("current_speed_range_m_s", "internal_pressure_range_mpa"):
        if row[key] is not None and row[key][0] > row[key][1]:
            raise CatalogueValidationError(f"{key} range must be given low to high")


def _check_scr_touchdown_soil(row: dict[str, Any]) -> None:
    """Checks for a published SCR touchdown seafloor-riser row (#7289).

    Theoretical rows: the Eq. 5 or 7 line meets its Eq. 6 or 8 plateau at the
    w/D limit within ``PRINTED_COEFFICIENT_ABS_TOL``. Measured rows: the
    Table 2 exponent and the one in the text agree within the same rounding.
    Field-test rows: the SI values equal the imperial report values times the
    exact unit definitions.
    """
    kind = row["kind"]
    if kind == "theoretical_backbone":
        cap = row["np_max_cap"]
        at_limit = cap["intercept"] - cap["slope"] * (cap["w_over_d_limit"] - cap["w_over_d_ref"])
        if abs(at_limit - cap["plateau"]) > PRINTED_COEFFICIENT_ABS_TOL:
            raise CatalogueValidationError("trench-width cap must be continuous at its limit")
    elif kind == "measured_py":
        if abs(row["backbone"]["b"] - row["backbone_b_in_text"]) > PRINTED_COEFFICIENT_ABS_TOL / 5:
            raise CatalogueValidationError("backbone exponent disagrees with the text value")
    elif kind == "field_test_seabed":
        pairs = (
            ("undrained_shear_strength_kpa", "undrained_shear_strength_psf", PSF_PA / 1e3, "psf"),
            ("riser_od_m", "riser_od_in", INCH_M, "inch"),
            ("riser_length_m", "riser_length_ft", FOOT_M, "foot"),
        )
        for si, imperial, factor, unit in pairs:
            if not math.isclose(row[si], row[imperial] * factor,
                                rel_tol=CONSISTENCY_REL_TOL, abs_tol=0.0):
                raise CatalogueValidationError(f"{si} must equal {imperial} times the {unit}")
    else:  # the schema admits no other kind
        raise CatalogueValidationError("unknown touchdown-soil row kind")


def _check_scr_field_installation(row: dict[str, Any]) -> None:
    """Checks for a named-field SCR installation row (#7289).

    The water depth in metres equals the report's primary value in feet times
    the exact foot (``FOOT_M``).
    """
    if not math.isclose(row["water_depth_m"], row["water_depth_ft"] * FOOT_M,
                        rel_tol=CONSISTENCY_REL_TOL, abs_tol=0.0):
        raise CatalogueValidationError("water_depth_m must equal water_depth_ft times the foot")
    for field, gap in (
        ("service_fluid", "export_product"), ("nominal_size_in", "nominal_size"),
        ("riser_count", "riser_count"), ("top_termination", "top_termination"),
        ("first_installed_year", "installation_year"),
    ):
        if row[field] is None and gap not in row["gaps"]:
            raise CatalogueValidationError(f"null {field} requires a {gap} gap")


def _validate(schema: dict[str, Any], document: Any) -> None:
    Draft202012Validator(schema, format_checker=FormatChecker()).validate(document)


def _citation_address(url: str | None) -> None:
    """Check citation URI syntax without optional jsonschema format packages."""
    if url is None:
        return
    # RFC 3986 (2005), sections 2 and 3: escaped characters and URI components.
    # Citation policy excludes user information and scoped/future IP literals.
    reg_name = r"(?:[A-Za-z0-9._~!$&'()*+,;=-]|%[0-9A-Fa-f]{2})"
    authority = rf"(?:\[[0-9A-Fa-f:.]+\]|{reg_name}+)(?::[0-9]+)?"
    pchar = rf"(?:{reg_name}|[:@])"
    suffix = rf"(?:/{pchar}*)*(?:\?(?:{pchar}|[/?])*)?(?:#(?:{pchar}|[/?])*)?"
    try:
        parsed = urlsplit(url)
        valid = (
            bool(parsed.hostname)
            and re.fullmatch(rf"https?://{authority}{suffix}", url) is not None
        )
        # Explicit IP validation also covers older supported parser versions.
        if valid and parsed.netloc.startswith("["):
            IPv6Address(parsed.hostname or "")
        # Access validates numeric range.
        _ = parsed.port
    except ValueError:
        valid = False
    if not valid:
        raise CatalogueValidationError("citation URL must have valid HTTP(S) syntax and authority")


def load_database(
    database: str, directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation`` mapping.

    Args:
        database: One of the identifiers in ``DATABASES``.
        directory: String or Path to schema.json, data.json and sources.yml.
            Row measurements must be finite JSON numbers in the declared
            units. Only explicitly nullable fields admit null.
        allow_synthetic: Boolean opt-in for marked test fixtures.

    Returns:
        New row dictionaries, in file order, without unit conversion or defaults.

    Raises:
        CatalogueValidationError: Files, schema, units, citations or values fail
            validation. Source rights and authenticity need independent review.
    """
    if not isinstance(database, str) or database not in DATABASES:
        raise CatalogueValidationError("unknown database")
    if not isinstance(directory, (str, Path)) or not str(directory).strip():
        raise CatalogueValidationError("directory must be a nonblank path")
    if not isinstance(allow_synthetic, bool):
        raise CatalogueValidationError("allow_synthetic must be a boolean")
    directory = Path(directory)
    try:
        schema = json.loads(
            (directory / "schema.json").read_text(encoding="utf-8"),
            object_pairs_hook=_unique_pairs,
        )
        Draft202012Validator.check_schema(schema)
        if schema["properties"]["database"]["const"] != database:
            raise CatalogueValidationError("schema database does not match request")
        data = json.loads(
            (directory / "data.json").read_text(encoding="utf-8"),
            object_pairs_hook=_unique_pairs,
        )
        sources = yaml.load(
            (directory / "sources.yml").read_text(encoding="utf-8"),
            Loader=_UniqueSafeLoader,
        )
        _finite(data)
        _validate(schema, data)
        if database == "line_pipe" and data["units"] != {
            "od_m": "m", "wt_m": "m", "smys_mpa": "MPa", "smts_mpa": "MPa",
            "mass_kg_per_m": "kg/m",
        }:
            raise CatalogueValidationError("line pipe units must be m, MPa and kg/m")
        _validate({"$ref": "#/$defs/sources", "$defs": schema["$defs"]}, sources)
        return _join_rows(database, data["records"], sources["citations"], allow_synthetic)
    except CatalogueValidationError:
        raise
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "document"
        # Values and file-system locations are deliberately omitted from errors.
        raise CatalogueValidationError(f"{location}: {exc.validator} validation failed") from None
    except (
        OSError, ValueError, TypeError, KeyError, OverflowError, RecursionError,
        yaml.YAMLError, SchemaError,
    ):
        raise CatalogueValidationError("cannot read catalogue files or schema") from None


def _join_rows(
    database: str,
    rows: list[dict[str, Any]],
    citations: dict[str, Any],
    allow_synthetic: bool,
) -> list[dict[str, Any]]:
    seen: set[str] = set()
    used: set[str] = set()
    result: list[dict[str, Any]] = []
    for row in rows:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        citation_id = row["citation_id"]
        if citation_id not in citations:
            raise CatalogueValidationError("unresolved row citation")
        used.add(citation_id)
        citation = citations[citation_id]
        _citation_address(citation["url"])
        synthetic = citation["source_class"] == "synthetic_fixture"
        if synthetic != (row["status"] == "synthetic"):
            raise CatalogueValidationError("synthetic row and citation status disagree")
        if synthetic and allow_synthetic is not True:
            raise CatalogueValidationError("synthetic rows require explicit opt-in")
        try:
            _engineering(database, row, citation)
        except OverflowError:
            raise CatalogueValidationError(
                "engineering numeric values exceed supported arithmetic"
            ) from None
        result.append({**row, "citation": citation})
    if database == "on_bottom_stability":
        _check_safety_classes(result)
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    if database == "f110_friction_bounds":
        pairs = {(r["design_scenario"], r["axial_bound"], r["lateral_bound"]) for r in rows}
        if len(pairs) != len(rows):
            raise CatalogueValidationError("duplicate design scenario bound pair")
        if pairs != {
            ("no_global_buckling", "BE", "LB"),
            ("maybe_global_buckling", "LB", "LB"),
            ("maybe_global_buckling", "LB", "BE"),
            ("global_buckling", "LB", "LB"),
            ("global_buckling", "BE", "BE"),
            ("global_buckling", "UB", "UB"),
        }:
            raise CatalogueValidationError("expected all six F110 Table 4-1 scenario pairs")
    return result


def load_line_pipe(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the line-pipe catalogue using its explicit directory."""
    return load_database("line_pipe", directory, allow_synthetic=allow_synthetic)


def load_lateral_buckling(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the validated Hobbs (1984) lateral buckling mode catalogue (#7299)."""
    return load_database("lateral_buckling", directory, allow_synthetic=allow_synthetic)


def load_rigid_jumpers(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the validated rigid jumper and spool family catalogue (#7301)."""
    return load_database("rigid_jumpers", directory, allow_synthetic=allow_synthetic)


def load_flexible_pipe(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the flexible-pipe catalogue using its explicit directory."""
    return load_database("flexible_pipe", directory, allow_synthetic=allow_synthetic)


def load_structure_properties(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load structural cross-section properties using their explicit directory."""
    return load_database("structure_properties", directory, allow_synthetic=allow_synthetic)


def load_soil_stiffness(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load pipe-soil stiffness curves using their explicit directory."""
    return load_database("soil_stiffness", directory, allow_synthetic=allow_synthetic)


def load_free_span(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the validated free-span screening factor catalogue (#7298)."""
    return load_database("free_span", directory, allow_synthetic=allow_synthetic)


def load_on_bottom_stability(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the validated on-bottom stability safety factor catalogue (#7297).

    Each (table, soil, safety class) cell appears once, and within each table
    and soil the factors present must increase strictly from safety class low
    to normal to high, as in DNV-RP-F109 (2010) Tables 3-5 to 3-8.
    """
    return load_database("on_bottom_stability", directory, allow_synthetic=allow_synthetic)


def _check_safety_classes(rows: list[dict[str, Any]]) -> None:
    cells: dict[tuple[str, str], dict[str, float]] = {}
    for row in rows:
        by_class = cells.setdefault((row["table"], row["soil"]), {})
        if row["safety_class"] in by_class:
            raise CatalogueValidationError(
                f"duplicate gamma_SC cell: Table {row['table']}, {row['soil']}, "
                f"safety class {row['safety_class']}"
            )
        by_class[row["safety_class"]] = row["value"]
    for (table, soil), by_class in cells.items():
        values = [by_class[c] for c in ("low", "normal", "high") if c in by_class]
        if any(b <= a for a, b in zip(values, values[1:])):
            raise CatalogueValidationError(
                f"gamma_SC for Table {table}, {soil} must increase low < normal < high"
            )


def load_seabed_roughness(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the seabed roughness catalogue, DNV-RP-F109 Table 3-1 (#7297).

    Rows run from the finest to the coarsest seabed; grain size d50 and
    roughness z0 must both increase strictly from row to row, as in the table.
    """
    rows = load_database("seabed_roughness", directory, allow_synthetic=allow_synthetic)
    for key in ("grain_size_d50_mm", "roughness_z0_m"):
        values = [row[key] for row in rows]
        if any(b <= a for a, b in zip(values, values[1:])):
            raise CatalogueValidationError(f"{key} must increase from row to row")
    seabeds = [row["seabed"] for row in rows]
    if len(set(seabeds)) != len(seabeds):
        raise CatalogueValidationError("duplicate seabed class")
    return rows


def load_pipe_soil_dynamic_stiffness(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the DNV-RP-F105 (2006) Sec. 7 pipe-soil stiffness catalogue (#7315).

    Each soil needs all its classes in order so shared edges stay ambiguous.
    Strength ranges must join end to end, and CV, CL and the static stiffness
    must rise from class to class, as in Tables 7-1, 7-2, 7-5 and 7-6.
    """
    if not isinstance(directory, (str, Path)) or not directory:
        raise CatalogueValidationError("directory must be a catalogue path")
    if not isinstance(allow_synthetic, bool):
        raise CatalogueValidationError("allow_synthetic must be a boolean")
    rows = load_database("pipe_soil_dynamic_stiffness", directory, allow_synthetic=allow_synthetic)
    for soil, (low_key, high_key) in _SOIL_STRENGTH.items():
        group = [row for row in rows if row["soil"] == soil]
        if tuple(row["soil_class"] for row in group) != _F105_CLASSES[soil]:
            raise CatalogueValidationError(f"{soil} classes must follow F105 table order")
        for weaker, stronger in zip(group, group[1:]):
            if weaker[high_key] is None or weaker[high_key] != stronger[low_key]:
                raise CatalogueValidationError(f"{soil} strength ranges must join end to end")
            for key in ("cv_kn_m2_5", "cl_kn_m2_5", "static_vertical_stiffness_min_kn_m_m",
                        "static_vertical_stiffness_max_kn_m_m"):
                if not stronger[key] > weaker[key]:
                    raise CatalogueValidationError(f"{soil} {key} must rise with strength")
    return rows


def load_pipeline_weight_coats(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Concrete and optional corrosion layers from assumed submerged-weight examples."""
    return load_database("pipeline_weight_coats", directory, allow_synthetic=allow_synthetic)


def load_f109_soil_friction(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the DNV-RP-F109 (2010) Sec. 3.4.6 soil friction catalogue (#7297).

    One row per soil and pipe coating; a duplicate is refused.
    """
    rows = load_database("f109_soil_friction", directory, allow_synthetic=allow_synthetic)
    keys = [(row["soil"], row["pipe_coating"]) for row in rows]
    if len(set(keys)) != len(keys):
        raise CatalogueValidationError("duplicate soil and pipe coating")
    return rows


def load_f110_friction_bounds(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load DNV-RP-F110 (2007) Table 4-1 friction bound pairs (#7299).

    Each row is one axial and lateral bound pair (LB, BE or UB) to analyse for
    a design scenario of a pipeline left exposed on the seabed. A scenario may
    not list the same pair twice.
    """
    return load_database("f110_friction_bounds", directory, allow_synthetic=allow_synthetic)


def load_seawater_properties(
    directory: str | Path, *, allow_synthetic: bool = False, table: str = "Table 3"
) -> list[dict[str, Any]]:
    """Load the rows of one table of the seawater catalogue, ITTC 7.5-02-01-03 (2011) (#7314).

    ``table`` is ``"Table 3"`` (the default: standard salinity, 1 to 30 degC),
    ``"Table 4"`` (15 degC, absolute salinity 10 to 40 g/kg) or
    ``"Appendix B"`` (standard salinity, the whole-degree rows 31 to 50 degC).
    Table 3 and Appendix B rows
    run from the coldest to the warmest temperature at one salinity; density,
    dynamic and kinematic viscosity must fall from row to row. Table 4 rows
    run from the lowest to the highest salinity at one temperature; density,
    dynamic and kinematic viscosity must rise and vapour pressure must fall,
    as in the printed table.
    """
    if table not in SEAWATER_TABLES:
        raise ValueError(f"table must be one of {', '.join(SEAWATER_TABLES)}, not {table!r}")
    every = load_database("seawater_properties", directory, allow_synthetic=allow_synthetic)
    rows = [row for row in every if row["citation"]["table"] == table]
    if not rows:
        raise CatalogueValidationError(f"the catalogue holds no {table} rows")
    axis, fixed, label = (
        ("temperature_c", "absolute_salinity_g_kg", "one absolute salinity")
        if table != "Table 4"
        else ("absolute_salinity_g_kg", "temperature_c", "one temperature")
    )
    steps = [row[axis] for row in rows]
    if any(b <= a for a, b in zip(steps, steps[1:])):
        raise CatalogueValidationError(f"{axis} must increase from row to row")
    rising = table == "Table 4"
    for key in ("density_kg_m3", "dynamic_viscosity_pa_s", "kinematic_viscosity_m2_s"):
        values = [row[key] for row in rows]
        if any((b <= a) if rising else (b >= a) for a, b in zip(values, values[1:])):
            trend = "rise as salinity rises" if rising else "fall as temperature rises"
            raise CatalogueValidationError(f"{key} must {trend}")
    pressures = [row["vapour_pressure_mpa"] for row in rows]
    if any((b >= a) if rising else (b <= a) for a, b in zip(pressures, pressures[1:])):
        trend = "fall as salinity rises" if rising else "rise as temperature rises"
        raise CatalogueValidationError(f"vapour_pressure_mpa must {trend}")
    if len({row[fixed] for row in rows}) != 1:
        raise CatalogueValidationError(f"{table} rows share {label}")
    return rows


def load_marine_growth(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the marine growth catalogue, DNV-RP-C205 (2010) Sec. 6.7.4.2 (#7314).

    Within each latitude band the elevation zones must be contiguous from the
    top down, the last reaching the seabed (``bottom_elevation_m`` null), and
    each lower zone must be thinner than the one above it, as in the clause.
    """
    rows = load_database("marine_growth", directory, allow_synthetic=allow_synthetic)
    bands: dict[tuple[float, float], list[dict[str, Any]]] = {}
    for row in rows:
        bands.setdefault((row["latitude_min_deg"], row["latitude_max_deg"]), []).append(row)
    edges = sorted(bands)
    if any(b[0] < a[1] for a, b in zip(edges, edges[1:])):
        raise CatalogueValidationError("latitude bands must not overlap")
    for zones in bands.values():
        if zones[-1]["bottom_elevation_m"] is not None:
            raise CatalogueValidationError("the deepest zone must reach the seabed")
        for upper, lower in zip(zones, zones[1:]):
            if lower["top_elevation_m"] != upper["bottom_elevation_m"]:
                raise CatalogueValidationError("elevation zones must be contiguous")
            if not lower["thickness_mm"] < upper["thickness_mm"]:
                raise CatalogueValidationError("a lower zone must be thinner than the one above")
    return rows


def load_f109_peak_load_coefficients(
    directory: str | Path, *, allow_synthetic: bool = False
) -> dict[str, dict[str, Any]]:
    """Load DNV-RP-F109 (2010) Tables 3-9 (C_Y*) and 3-10 (C_Z*) (#7297).

    Returns one grid per coefficient: ``{"C_Y": {"table", "citation", "k_star",
    "m_star", "values"}, "C_Z": {...}}``, where ``values[i][j]`` belongs to
    ``m_star[i]`` and ``k_star[j]``. Each table must hold every M* row of the
    standard once, in order. The first K* column is K* = 2.5 in Table 3-9 and
    K* <= 2.5 in Table 3-10; the last column is K* >= 140 in both.
    """
    rows = load_database(
        "f109_peak_load_coefficients", directory, allow_synthetic=allow_synthetic
    )
    k_star = json.loads((Path(directory) / "data.json").read_text(encoding="utf-8"))[
        "k_star_columns"
    ]
    tables: dict[str, dict[str, Any]] = {}
    for coefficient, table in F109_PEAK_COEFFICIENT_TABLES.items():
        own = [row for row in rows if row["coefficient"] == coefficient]
        m_star = [row["m_star"] for row in own]
        if m_star != list(F109_PEAK_COEFFICIENT_M_ROWS):
            raise CatalogueValidationError(
                f"{table} must hold the M* rows {list(F109_PEAK_COEFFICIENT_M_ROWS)} once, in order"
            )
        if len({row["citation_id"] for row in own}) != 1:
            raise CatalogueValidationError(f"{table} requires one citation per coefficient grid")
        tables[coefficient] = {
            "table": table,
            "citation": own[0]["citation"],
            "k_star": list(k_star),
            "m_star": m_star,
            "values": [list(row["values"]) for row in own],
        }
    return tables


def load_riser_buoyancy(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load buoyancy modules with explicit rating conditions.

    Record water_density_kg_m3 and gravity_m_s2 as key=value pairs in the
    citation page or table. No seawater density or gravity is assumed.
    """
    return load_database("riser_buoyancy", directory, allow_synthetic=allow_synthetic)


def load_riser_coatings(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load coatings, insulation and VIV suppression from a catalogue directory."""
    return load_database("riser_coatings", directory, allow_synthetic=allow_synthetic)


def load_riser_joints(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load flex, tapered stress and keel joints from a catalogue directory."""
    return load_database("riser_joints", directory, allow_synthetic=allow_synthetic)


def load_riser_tensioners(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load tensioners using their explicit catalogue directory."""
    return load_database("riser_tensioners", directory, allow_synthetic=allow_synthetic)


def load_pile_axial_capacity(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load pile axial capacity method parameters from a catalogue directory."""
    return load_database("pile_axial_capacity", directory, allow_synthetic=allow_synthetic)


def load_mooring_chain(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load mooring chain property coefficients from a catalogue directory (#7303)."""
    return load_database("mooring_chain", directory, allow_synthetic=allow_synthetic)


def load_scr_design_bases(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load published SCR case-study design bases from a catalogue directory (#7289).

    Each report row holds the host, region, riser type, service, water depth,
    OD and wall of one published case study, imperial primary values with
    their SI equivalents, and the SI values as the source printed them. Each
    paper row (``kind`` ``si_paper_design_basis``) holds SI values as printed,
    a nominal size and no OD;
    ``_check_scr_design_basis`` gives the checks applied. The rows are not
    full model inputs: :func:`digitalmodel.data_systems.scr_cases.cited_design_basis_ranges`
    reads cited parametric ranges from them.
    """
    return load_database("scr_design_bases", directory, allow_synthetic=allow_synthetic)


def load_slwr_design_bases(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load published steel lazy-wave riser design bases (#7290).

    Each row holds one published SLWR configuration as printed: host, water
    depth, hang-off angle, line length, pipe, buoys, flex joint and the
    current ranges studied, with ``gaps`` naming what the source does not
    establish. ``_check_slwr_design_basis`` gives the checks applied. The rows
    are not full model inputs.
    """
    return load_database("slwr_design_bases", directory, allow_synthetic=allow_synthetic)


def load_ttr_design_bases(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load published top-tensioned riser design bases (#7292).

    Each row holds one published TTR case as printed: host, field, water
    depth, riser length, pipe, environment, external pressure, the ranges
    studied and the top tension (``null`` where not printed), with ``gaps``
    naming what the source does not establish. ``_check_ttr_design_basis``
    gives the checks applied. The rows are not full model inputs:
    :mod:`digitalmodel.subsea.riser.ttr_cases` takes every property from the
    caller.
    """
    return load_database("ttr_design_bases", directory, allow_synthetic=allow_synthetic)


def load_scr_touchdown_soil(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load published SCR touchdown seafloor-riser parameters (#7289).

    Rows are the smooth and rough backbone fits and trench-width caps
    (``theoretical_backbone``), the P-y parameters interpreted from a basin
    test (``measured_py``) and the seabed of a field test
    (``field_test_seabed``); ``_check_scr_touchdown_soil`` gives the checks
    applied. :func:`digitalmodel.data_systems.scr_cases.touchdown_bearing_factor`
    evaluates the backbone bearing factor from them.
    """
    return load_database("scr_touchdown_soil", directory, allow_synthetic=allow_synthetic)


def load_scr_field_installations(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load named-field SCR installations from a catalogue directory (#7289).

    Each row holds the field, host type, protraction-area block, water depth
    (feet as reported, with metres), riser type and the size, count, fluid,
    top termination and first-installed year where the source states them,
    else ``null`` with a ``gaps`` entry. The rows are not model inputs: the
    source gives no wall thickness, hang-off angle or line length.
    """
    return load_database("scr_field_installations", directory, allow_synthetic=allow_synthetic)


def load_scr_configurations(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load steel catenary riser configuration rows from a catalogue directory (#7289).

    A ``tapered_stress_joint`` row carries ``stress_joint``, its End A section
    and OD profile; ``_check_stress_joint`` gives the checks applied. A
    ``flex_joint`` row carries ``flex_joint_section``, its first section at
    End A; ``_check_flex_joint_section`` gives the checks applied. Every row
    carries ``flowline_section``, its last run of sections at End B;
    ``_check_flowline_section`` gives the checks applied. Every row also
    carries ``straked_section``, the run of straked sections after End A with
    its coating layers; ``_check_straked_section`` gives the checks applied.
    Every row carries ``axial_drag``, the source Cdz of each line type on the
    line; ``_check_axial_drag`` gives the checks applied. The ordered
    ``source_sections`` retain each length and target segment length in m.
    """
    return load_database("scr_configurations", directory, allow_synthetic=allow_synthetic)
