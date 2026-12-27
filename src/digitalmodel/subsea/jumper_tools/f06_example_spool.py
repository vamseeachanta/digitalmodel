# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Spool dimensions from the public Orcina F06 example model (#7301).

The model library holds the F06 "Spool piece manoeuvring" model in modular YAML
under ``docs/domains/orcaflex/examples/modular/F06/``. Its ``Spool`` line is a
0.273 m OD steel spool made of seven straight legs joined by six 90 deg
pre-bent sections. :func:`read_f06_spool` reads the pipe, material and leg
sequence and converts the OrcaFlex SI units (te/m^3, kPa) to kg/m^3 and Pa.
:func:`f06_section` returns the ``section`` mapping of
:func:`jumper_cases.expand_cases`.

Method notes:

- Bend radius = section arc length / pre-bend angle in radians.
- The model uses free flooding, so the bore is taken as filled with seawater
  of the model's density.
- The files state no gravity; the caller gives it.
- The pre-bend axis direction is reported as the model gives it. Turning the
  leg sequence into centreline coordinates needs OrcaFlex's pre-bend axis
  convention, which this module does not reproduce. Centreline vertices are
  therefore not established here.

This is one public example spool, not a field jumper design. End connections
(the model hangs the spool from running tools) and insulation are not
established.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import validate

EXAMPLE = (Path(__file__).resolve().parents[4] / "docs" / "domains" / "orcaflex"
           / "examples" / "modular" / "F06" / "F06 Spool piece manoeuvring")
SOURCE = ("Orcina example F06, Spool piece manoeuvring (modular YAML in the model library: "
          "05_line_types.yml, 07_lines.yml Spool, 03_environment.yml)")
_TE = 1000.0  # te/m^3 to kg/m^3
_KPA = 1000.0  # kPa to Pa
_SECTIONS_KEY = "LineType, Length, TargetSegmentLength, PreBendBendAngle, PreBendBendAxisDirection"


class _F06Loader(yaml.SafeLoader):
    def resolve(self, kind, value, implicit):
        # YAML 1.1 would convert a time like 12:30 to the integer 750.
        if kind is yaml.ScalarNode and ":" in value:
            return self.DEFAULT_SCALAR_TAG
        return super().resolve(kind, value, implicit)


def _part(folder: Path, name: str) -> dict[str, Any]:
    return yaml.load((folder / "includes" / name).read_text(encoding="utf-8"), Loader=_F06Loader)


def _named(items: list[dict[str, Any]], name: str) -> dict[str, Any]:
    matches = [item for item in items if item.get("Name") == name]
    if len(matches) != 1:
        raise ValueError(f"expected one object named {name!r}, found {len(matches)}")
    return matches[0]


def read_f06_spool(example: str | Path = EXAMPLE) -> dict[str, Any]:
    """Return the cited pipe, material, environment and leg sequence of the F06 spool."""
    folder = Path(example)
    if _part(folder, "01_general.yml")["General"]["UnitsSystem"] != "SI":
        raise ValueError("F06 reader expects the OrcaFlex SI unit system")
    env = _part(folder, "03_environment.yml")["Environment"]
    line = _named(_part(folder, "07_lines.yml")["Lines"], "Spool")
    types = _part(folder, "05_line_types.yml")["LineTypes"]
    rows = line[_SECTIONS_KEY]
    if not rows or any(not isinstance(row, list) or len(row) < 4 for row in rows):
        raise ValueError("each spool section requires a length and a pre-bend angle")
    names = {row[0] for row in rows}
    pipe_types = [_named(types, name) for name in sorted(names)]
    keys = ("OD", "ID", "MaterialDensity", "E", "PoissonRatio", "CoatingThickness",
            "APIRP2RDSMYS")
    if any(t[k] != pipe_types[0][k] for t in pipe_types for k in keys):
        raise ValueError("spool line types differ in section or material")
    pipe_type = pipe_types[0]
    thickness = validate.non_negative("CoatingThickness", pipe_type["CoatingThickness"])
    coating_density = 0.0
    if thickness:
        try:
            densities = {validate.positive("CoatingMaterialDensity", t.get("CoatingMaterialDensity"))
                         for t in pipe_types}
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if len(densities) != 1:
            raise ValueError("spool line types differ in coating density")
        coating_density = densities.pop() * _TE
    legs = []
    for row in rows:
        try:
            length = validate.positive("section length", row[1])
            angle = validate.finite("pre-bend angle", row[3])
            if angle:
                axis = validate.finite("pre-bend axis", row[4] if len(row) > 4 else None)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if angle == 0.0:
            legs.append({"kind": "straight", "length_m": length})
        else:
            legs.append({"kind": "bend", "length_m": length, "bend_angle_deg": angle,
                         "bend_axis_direction_deg": axis,
                         "bend_radius_m": length / math.radians(angle)})
    od, id_ = float(pipe_type["OD"]), float(pipe_type["ID"])
    radii = {round(leg["bend_radius_m"], 9) for leg in legs if leg["kind"] == "bend"}
    if line["ContentsMethod"] != "Free flooding":
        raise ValueError("F06 reader expects free-flooding contents")
    return {
        "source": SOURCE,
        "pipe": {"od_m": od, "id_m": id_, "wt_m": (od - id_) / 2.0,
                 "coating_thickness_m": thickness},
        "material": {
            "coating_density_kg_m3": coating_density,
            "steel_density_kg_m3": float(pipe_type["MaterialDensity"]) * _TE,
            "youngs_modulus_pa": float(pipe_type["E"]) * _KPA,
            "poisson_ratio": float(pipe_type["PoissonRatio"]),
            "smys_pa": float(pipe_type["APIRP2RDSMYS"]) * _KPA,
        },
        "water_depth_m": float(env["WaterDepth"]),
        "seawater_density_kg_m3": float(env["Density"]) * _TE,
        "contents": "free flooding",
        "legs": legs,
        "totals": {
            "developed_length_m": sum(leg["length_m"] for leg in legs),
            "bend_count": sum(leg["kind"] == "bend" for leg in legs),
            "bend_radius_over_od": (min(radii) / od) if len(radii) == 1 else None,
        },
        "centreline_vertices": "not established",
        "end_connections": "not established",
    }


def f06_section(row: dict[str, Any], *, gravity_m_s2: float) -> dict[str, Any]:
    """``section`` mapping for ``jumper_cases.expand_cases`` (bore flooded with seawater)."""
    if isinstance(gravity_m_s2, bool) or not isinstance(gravity_m_s2, (int, float)) \
            or not math.isfinite(gravity_m_s2) or gravity_m_s2 <= 0:
        raise ValueError("gravity_m_s2 must be a positive finite number")
    water = row["seawater_density_kg_m3"]
    return {
        "source": row["source"],
        "coating_thickness_m": row["pipe"]["coating_thickness_m"],
        "pipe_density_kg_m3": row["material"]["steel_density_kg_m3"],
        "coating_density_kg_m3": (row["material"]["coating_density_kg_m3"]
                                  if row["pipe"]["coating_thickness_m"] else 0.0),
        "contents_density_kg_m3": water,
        "water_density_kg_m3": water,
        "youngs_modulus_pa": row["material"]["youngs_modulus_pa"],
        "gravity_m_s2": float(gravity_m_s2),
    }
