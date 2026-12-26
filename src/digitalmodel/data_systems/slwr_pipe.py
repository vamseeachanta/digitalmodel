"""Opt-in pipe estimates for the four Ogbeifun et al. (2021) SLWRs.

Section 3.1 and Table 4 give the nominal size, grade, wall and densities.
Interpreting the size as NPS and X70 as API 5L L485 is assumed. The public
materials catalogues supply OD and SMYS. See data/slwr_design_bases/README.md
for the independent buoyancy check and the unresolved Table 11 tension unit.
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
from digitalmodel.materials.line_pipe import line_pipe

_WATER_KG_M3 = 1025.0  # assumed seawater
# Table 10 optimum family. Table 11 reports smeared thickness to 0.01 m.
_FAMILY = {
    f"ogbeifun-2021-fpso-1500m-{number}{suffix}": (amr, thickness)
    for number, amr, thickness in ((92, -1.5, 0.34), (107, -1.75, 0.36))
    for suffix in ("a", "b")
}


def ogbeifun_pipe_estimates(directory: str | Path) -> dict[str, dict[str, Any]]:
    """Return assumed SI properties keyed by design-basis ID, outside the cited rows.

    Reproduce the published smeared thickness to within half a printed step
    for every configuration. Refuse incomplete or inconsistent families.
    Gross area times SMYS is a dimensional check only. No design resistance
    or top tension is established.
    """
    rows = {
        r["id"]: r for r in load_slwr_design_bases(directory)
        if r["citation_id"] == "ogbeifun-et-al-2021"
    }
    if rows.keys() != _FAMILY.keys():
        raise CatalogueValidationError("expected Ogbeifun configurations 92a, 92b, 107a and 107b")

    estimates = {}
    for key, row in rows.items():
        wave = row["lazy_wave"]
        amr = wave["apparent_mass_ratio"]
        expected_amr, expected_thickness = _FAMILY[key]
        if amr != expected_amr:
            raise CatalogueValidationError(f"{key}: apparent_mass_ratio disagrees with Table 10")

        pipe = row["pipe"]
        section = line_pipe(
            pipe["grade_printed"], nps=pipe["nominal_size_in"],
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
        printed = wave["smeared_buoyancy_thickness_m"]
        if printed != expected_thickness:
            raise CatalogueValidationError(f"{key}: printed thickness disagrees with Table 11")
        if not math.isfinite(thickness) or abs(thickness - printed) >= 0.005:
            raise CatalogueValidationError(
                f"{key}: assumed pipe does not reproduce the Table 11 thickness"
            )

        estimates[key] = {
            "status": "assumed",
            "citation_id": row["citation_id"],
            "od_basis": "ASME B36.10M-2004 Table 1, NPS 12 (assumed)",
            "smys_basis": section.grade.source,
            "od_m": od,
            "id_m": bore,
            "smys_mpa": section.grade.smys_mpa,
            "steel_density_kg_m3": section.grade.rho_kg_m3,
            "seawater_density_kg_m3": _WATER_KG_M3,
            "bare_submerged_mass_kg_m": bare,
            "smeared_buoyancy_thickness_m": thickness,
            "published_thickness_m": printed,
            "gross_yield_force_mn": area * section.grade.smys_mpa,
            "top_tension_unit": "not established",
            "design_check": "not evaluated",
        }
    return estimates
