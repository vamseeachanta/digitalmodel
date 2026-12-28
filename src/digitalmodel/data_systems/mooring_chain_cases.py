# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Mooring chain properties and solver-neutral line case specs (#7303).

Properties come from the cited catalogue ``data/mooring_chain`` only:

- breaking load, R3, R3S, R4, R4S and R5, and proof load, R3 to R5 by
  construction: DNV-OS-E302 (Oct 2008, amended Oct 2009) Ch.2 Sec.2 Table C1,
  p. 22; ORQ breaking load: API Spec 2F (6th ed., 1997) p. 6;
- mass in air and axial stiffness by construction: Orcina OrcaFlex help "Chain".

A property with no catalogue row is returned as ``None`` with
``not established`` and the gap named; no uncited coefficient is substituted.
R6 is not established here.

Accepted diameters: 74 to 210 mm, the nominal sizes DNV-OS-E302 (Oct 2008)
Ch.2 Sec.2 Table C2, p. 22 tabulates. A row's own ``diameter_range_mm``, where
given, narrows this further. Above 366.7 mm (2 * 44 / (3 * 0.08)) the form
c d^2 (44 - 0.08 d) falls, and at 550 mm it is zero, so it cannot be
extrapolated. A diameter in metres (0.084) is refused, not read as 0.084 mm.

``expand_cases`` builds solver-neutral case specs (geometry, materials,
environment, soil, load case). ``to_modular_segment`` writes one case as a
``MooringSegment`` mapping of the OrcaFlex modular generator, with the
breaking load and stiffness given explicitly; it refuses a case whose breaking
load is not established, because the router would otherwise use its own
uncited coefficient, and a grade the segment schema does not list (ORQ). Mass
is not passed: the segment schema refuses ``mass_per_length`` for chain. The
case's construction is passed, so the router applies the Orcina studless or
studlink mass, 0.0199 or 0.0219 d^2 kg/m, with its displacement and drag.

Not covered here (see #7303): wire rope, polyester and other fibre ropes,
connectors, spread, turret and CALM layouts.
"""

from __future__ import annotations

import itertools
from pathlib import Path
from typing import Any

from digitalmodel.common import validate
from digitalmodel.data_systems.engineering_databases import load_mooring_chain

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "mooring_chain"

CASE_SCHEMA = ("case_id", "geometry", "materials", "environment", "soil", "load_case", "method")
CONSTRUCTIONS = ("studless", "studlink")
_PROPERTIES = {
    "breaking_load": "breaking_load_kn",
    "proof_load": "proof_load_kn",
    "mass_in_air": "mass_in_air_kg_per_m",
    "axial_stiffness": "axial_stiffness_kn",
}


# DNV-OS-E302 (Oct 2008) Ch.2 Sec.2 Table C2, p. 22: nominal diameters 74 to 210 mm.
DIAMETER_RANGE_MM = (74.0, 210.0)
# Grades the OrcaFlex modular generator's ChainGrade lists.
SEGMENT_GRADES = ("R3", "R3S", "R4", "R4S", "R5")


def _diameter(value: Any) -> float:
    return validate.in_range("diameter_mm", value, *DIAMETER_RANGE_MM)


def _positive_list(name: str, values: Any) -> list[float]:
    numbers = validate.finite_values(name, values)
    if numbers.ndim != 1 or numbers.size == 0:
        raise ValueError(f"{name} must be a non-empty one-dimensional list")
    return [validate.positive(name, value) for value in numbers]


def _label_list(name: str, values: Any) -> list[Any]:
    if isinstance(values, (str, bytes)):
        raise TypeError(f"{name} must be a list of labels, not one string {values!r}")
    values = list(values)
    if not values:
        raise ValueError(f"{name} must not be empty")
    return values


def _source(citation: dict[str, Any]) -> str:
    parts = [citation["catalogue_number"] or citation["title"], citation["revision"].split(" (")[0]]
    locator = ", ".join(x for x in (citation["page"], citation["table"]) if x)
    return f"{parts[0]} ({parts[1]}) {locator}"


def _match(row: dict[str, Any], grade: str, construction: str) -> bool:
    return (row["grade"] in (None, grade)) and row["construction"] in ("any", construction)


def chain_properties(
    grade: str, diameter_mm: float, construction: str,
    directory: str | Path = DEFAULT_CATALOGUE,
) -> dict[str, Any]:
    """Return the catalogue properties of one chain size.

    Args:
        grade: Chain grade label, for example ``"R4"`` or ``"ORQ"``.
        diameter_mm: Nominal diameter d (mm), a real number in
            ``DIAMETER_RANGE_MM`` = [74, 210] and in the row's own
            ``diameter_range_mm`` where one is given.
        construction: ``"studless"`` or ``"studlink"``.

    Returns:
        ``breaking_load_kn``, ``proof_load_kn``, ``mass_in_air_kg_per_m`` and
        ``axial_stiffness_kn`` (``None`` where not established) and ``sources``,
        one locator or ``not established`` note per property.
    """
    d = _diameter(diameter_mm)
    if construction not in CONSTRUCTIONS:
        raise ValueError(f"construction must be one of {CONSTRUCTIONS}, got {construction!r}")
    rows = load_mooring_chain(directory)
    grades = {row["grade"] for row in rows if row["grade"] is not None}
    if grade not in grades:
        raise ValueError(f"no catalogue row for chain grade {grade!r}; known: {sorted(grades)}")
    result: dict[str, Any] = {"grade": grade, "nominal_diameter_mm": d, "construction": construction}
    sources: dict[str, str] = {}
    for prop, key in _PROPERTIES.items():
        found = [row for row in rows if row["property"] == prop and _match(row, grade, construction)]
        if len(found) > 1:
            raise ValueError(f"catalogue holds {len(found)} rows for {prop} {grade} {construction}")
        if not found:
            result[key] = None
            sources[key] = (f"not established: data/mooring_chain has no cited {prop} "
                            f"coefficient for {grade} {construction} chain")
            continue
        (row,) = found
        if row["diameter_range_mm"] is not None:
            validate.in_range(f"diameter_mm for {row['id']}", d, *row["diameter_range_mm"])
        c = row["coefficient"]
        result[key] = c * d**2 * (44 - 0.08 * d) if row["formula"] == "c_d2_44_minus_0p08d" else c * d**2
        sources[key] = _source(row["citation"])
    result["sources"] = sources
    return result


def expand_cases(
    *,
    water_depths_m: Any,
    diameters_mm: Any,
    grades: Any,
    constructions: Any,
    line_length_m: Any,
    directory: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Expand ranges into solver-neutral single-segment chain line case specs.

    Returns:
        One dict per combination, in the order water depth, grade,
        construction, diameter, line length; keys as in ``CASE_SCHEMA``.
        ``soil`` is ``None``: seabed interaction is not part of this slice.
    """
    depths = _positive_list("water_depths_m", water_depths_m)
    diameters = _positive_list("diameters_mm", diameters_mm)
    lengths = _positive_list("line_length_m", line_length_m)
    grades = _label_list("grades", grades)
    constructions = _label_list("constructions", constructions)
    cases = []
    for depth, grade, construction, diameter, length in itertools.product(
            depths, grades, constructions, diameters, lengths):
        props = chain_properties(grade, diameter, construction, directory)
        cases.append({
            "case_id": (f"wd{depth:.12g}-{grade.lower()}-{construction}"
                        f"-d{diameter:.12g}-l{length:.12g}"),
            "geometry": {"nominal_diameter_mm": diameter, "line_length_m": length},
            "materials": {"component": "chain", **props},
            "environment": {"water_depth_m": depth},
            "soil": None,
            "load_case": {"type": "line_properties", "note": "no environmental load applied"},
            "method": "data/mooring_chain coefficients (#7303)",
        })
    ids = [case["case_id"] for case in cases]
    repeated = sorted({i for i in ids if ids.count(i) > 1})
    if repeated:
        raise ValueError(f"duplicate case_id {repeated[0]!r}: repeated or too-close input values")
    return cases


def to_modular_segment(case: dict[str, Any], segment_length_m: float = 5.0) -> dict[str, Any]:
    """Write one case as a modular-generator ``MooringSegment`` mapping.

    Args:
        case: One case from ``expand_cases`` with matching 74–210 mm diameters,
            a supported segment grade, studless or studlink construction,
            and positive finite line length, breaking load and stiffness.
        segment_length_m: Target FE segment length (m), finite and positive;
            ``MooringSegment`` caps it at 50 m.
    """
    segment_length = validate.positive("segment_length_m", segment_length_m)
    materials = case["materials"]
    if materials["breaking_load_kn"] is None:
        raise ValueError(materials["sources"]["breaking_load_kn"])
    if materials["grade"] not in SEGMENT_GRADES:
        raise ValueError(f"grade {materials['grade']!r} is not one of the MooringSegment "
                         f"grades {SEGMENT_GRADES}")
    diameter = _diameter(case["geometry"]["nominal_diameter_mm"])
    construction = materials["construction"]
    if construction not in CONSTRUCTIONS:
        raise ValueError(f"construction must be one of {CONSTRUCTIONS}, got {construction!r}")
    if diameter != _diameter(materials["nominal_diameter_mm"]):
        raise ValueError("chain diameter differs from the material property diameter")
    return {
        "type": "chain",
        "diameter": diameter / 1000.0,
        "length": validate.positive("line_length_m", case["geometry"]["line_length_m"]),
        "grade": materials["grade"],
        "construction": construction,
        "breaking_load": validate.positive("breaking_load_kn", materials["breaking_load_kn"]),
        "axial_stiffness": validate.positive("axial_stiffness_kn",
                                             materials["axial_stiffness_kn"]),
        "segment_length": segment_length,
    }
