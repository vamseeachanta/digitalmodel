"""Opt-in pipe estimates for the four Ogbeifun et al. (2021) SLWRs.

Section 3.1 and Table 4 give the "12-inch" size, grade, wall and densities.
Reading the size as an outside diameter of 12.000 in and X70 as API 5L L485
is assumed. Table 11 Vol_b with equation (16) supports the 12.000 in reading
and rules out NPS 12 (OD 12.750 in). The public grade matrix supplies SMYS.
See data/slwr_design_bases/README.md for the independent buoyancy checks and
the unresolved Table 11 tension unit.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any

from digitalmodel.data_systems.engineering_databases import (
    INCH_M,
    CatalogueValidationError,
    load_slwr_design_bases,
)
from digitalmodel.common import validate
from digitalmodel.materials.line_pipe import line_pipe

_WATER_KG_M3 = 1025.0  # assumed seawater
_OD_IN = 12.0  # assumed: the printed "12-inch" read as the outside diameter
# Table 10 optimum family: AMR. Table 11: t_b (to 0.01 m), s_b (m), Vol_b (m3).
_FAMILY = {
    f"ogbeifun-2021-fpso-1500m-{key}": values
    for key, values in (
        ("92a", (-1.5, 0.34, 665.87, 452.76)),
        ("92b", (-1.5, 0.34, 627.47, 426.66)),
        ("107a", (-1.75, 0.36, 640.42, 479.01)),
        ("107b", (-1.75, 0.36, 607.04, 454.04)),
    )
}
# Vol_b / s_b is printed to about 3e-5 relative. At OD 12.000 in the assumed
# densities leave -0.08 %; NPS 12 (12.750 in) gives +5.48 % on every row.
_AREA_TOLERANCE = 0.005
# Section 3.1 and Table 4, checked here so an older or edited schema cannot
# admit another grade, size, wall or density.
_TABLE_4 = {
    ("pipe", "nominal_size_in"): 12.0,
    ("pipe", "wall_thickness_m"): 0.0275,
    ("contents_density_kg_m3",): 600.0,
    ("buoyancy_material_density_kg_m3",): 500.0,
}
_NULL_PIPE = ("od_m", "id_m", "smys_mpa")  # assumed values stay out of the cited row


def _field(row: Any, key: str, path: tuple[str, ...]) -> Any:
    value = row
    for part in path:
        if not isinstance(value, dict) or part not in value:
            raise CatalogueValidationError(f"{key}: missing {'.'.join(path)}")
        value = value[part]
    return value


def _number(row: Any, key: str, path: tuple[str, ...]) -> float:
    name = f"{key}: {'.'.join(path)}"
    try:
        return validate.finite(name, _field(row, key, path))
    except (TypeError, ValueError) as exc:
        raise CatalogueValidationError(str(exc)) from exc


def _check_table_4(row: Any, key: str) -> None:
    for path, published in _TABLE_4.items():
        if _number(row, key, path) != published:
            raise CatalogueValidationError(f"{key}: {'.'.join(path)} disagrees with Table 4")
    grade = _field(row, key, ("pipe", "grade_printed"))
    if not isinstance(grade, str) or grade != "X70":
        raise CatalogueValidationError(f"{key}: pipe.grade_printed disagrees with section 3.1")
    for name in _NULL_PIPE:
        if _field(row, key, ("pipe", name)) is not None:
            raise CatalogueValidationError(f"{key}: pipe.{name} must stay null (not printed)")


def ogbeifun_pipe_estimates(directory: str | Path) -> dict[str, dict[str, Any]]:
    """Return assumed SI properties keyed by design-basis ID, outside the cited rows.

    Accepted input: a catalogue directory whose four Ogbeifun rows hold the
    Table 4 values (12 in, X70, wall 0.0275 m, contents 600 and buoyancy
    500 kg/m3, OD, ID and SMYS null) and the Table 10 and 11 ratio,
    thickness and buoyant length. These are checked here, whatever schema
    the directory holds; a missing, non-finite, boolean or differing value
    raises CatalogueValidationError. The assumed pipe must reproduce the
    published smeared thickness to within half a printed step (0.005 m) and
    the annulus area Vol_b / s_b of Table 11 to within 0.5 %.
    Gross area times SMYS is a dimensional check only. No design resistance
    or top tension is established.
    """
    rows = {
        r.get("id"): r for r in load_slwr_design_bases(directory)
        if isinstance(r, dict) and r.get("citation_id") == "ogbeifun-et-al-2021"
    }
    if rows.keys() != _FAMILY.keys():
        raise CatalogueValidationError("expected Ogbeifun configurations 92a, 92b, 107a and 107b")

    estimates = {}
    for key, row in rows.items():
        _check_table_4(row, key)
        amr = _number(row, key, ("lazy_wave", "apparent_mass_ratio"))
        printed = _number(row, key, ("lazy_wave", "smeared_buoyancy_thickness_m"))
        length = _number(row, key, ("lazy_wave", "buoyant_section_length_m"))
        expected_amr, expected_thickness, expected_length, volume = _FAMILY[key]
        if amr != expected_amr:
            raise CatalogueValidationError(f"{key}: apparent_mass_ratio disagrees with Table 10")
        if length != expected_length:
            raise CatalogueValidationError(f"{key}: buoyant_section_length_m disagrees with Table 11")

        pipe = row["pipe"]
        section = line_pipe(
            pipe["grade_printed"], od_in=_OD_IN,
            wt_in=pipe["wall_thickness_m"] / INCH_M,
        )
        od = section.od_in * INCH_M
        bore = section.id_in * INCH_M
        area = section.metal_area_in2 * INCH_M**2
        # Per metre, gravity cancels in the apparent mass ratio. Assume
        # uncoated pipe and a continuous concentric buoyancy annulus.
        bare = (
            section.grade.rho_kg_m3 * area
            + row["contents_density_kg_m3"] * math.pi * bore**2 / 4
            - _WATER_KG_M3 * math.pi * od**2 / 4
        )
        uplift = _WATER_KG_M3 - row["buoyancy_material_density_kg_m3"]
        if bare <= 0 or uplift <= 0:
            raise CatalogueValidationError("expected positive submerged mass and net buoyancy")
        buoy_area = (1 - amr) * bare / uplift
        thickness = (math.sqrt(od**2 + 4 * buoy_area / math.pi) - od) / 2
        if printed != expected_thickness:
            raise CatalogueValidationError(f"{key}: printed thickness disagrees with Table 11")
        if not math.isfinite(thickness) or abs(thickness - printed) >= 0.005:
            raise CatalogueValidationError(
                f"{key}: assumed pipe does not reproduce the Table 11 thickness"
            )
        # Equation (16): Vol_b = pi t_b s_b (OD + t_b), so Vol_b / s_b is the annulus area.
        published_area = volume / expected_length
        if abs(buoy_area / published_area - 1) >= _AREA_TOLERANCE:
            raise CatalogueValidationError(
                f"{key}: assumed pipe does not reproduce the Table 11 Vol_b / s_b"
            )

        estimates[key] = {
            "status": "assumed",
            "citation_id": row["citation_id"],
            "od_basis": "12.000 in, the printed 12-inch read as OD (assumed; Table 11 Vol_b)",
            "smys_basis": section.grade.source,
            "od_m": od,
            "id_m": bore,
            "smys_mpa": section.grade.smys_mpa,
            "steel_density_kg_m3": section.grade.rho_kg_m3,
            "seawater_density_kg_m3": _WATER_KG_M3,
            "bare_submerged_mass_kg_m": bare,
            "buoyancy_area_m2": buoy_area,
            "published_buoyancy_area_m2": published_area,
            "smeared_buoyancy_thickness_m": thickness,
            "published_thickness_m": printed,
            "gross_yield_force_mn": area * section.grade.smys_mpa,
            "top_tension_unit": "not established",
            "design_check": "not evaluated",
        }
    return estimates
