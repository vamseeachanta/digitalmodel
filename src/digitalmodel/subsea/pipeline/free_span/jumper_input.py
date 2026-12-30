# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Build a ``PipeSpanInput`` from a stored OrcaFlex text model (YAML), solver-free.

Geometry only: annulus area A = pi/4 (OD^2 - ID^2), mass per length = rho A,
second moment I = pi/64 (OD^4 - ID^4) when the line type gives EIx instead of E.
No OrcaFlex is imported or run; stress from OrcaFlex results stays on #1733.
"""
from __future__ import annotations

import dataclasses
import math
import os
import re
from collections.abc import Mapping
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import validate

from .models import BoundaryConditionF105, EnvironmentType, PipeSpanInput

__all__ = ["build_jumper_span_input", "REQUIRED_ENVIRONMENT"]

_TE_TO_KG = 1000.0   # OrcaFlex SI mass unit te -> kg
_KPA_TO_PA = 1000.0  # OrcaFlex SI stress unit kPa (kN/m^2) -> Pa
_KN_TO_N = 1000.0    # OrcaFlex SI force unit kN -> N

# Fields the model holds; the environment may not override them.
_FROM_MODEL = frozenset({"od_m", "wt_m", "span_length_m", "steel_density_kgm3", "e_modulus_pa"})
REQUIRED_ENVIRONMENT = ("current_velocity_ms", "seabed_gap_m", "water_density_kgm3",
                        "structural_damping", "hydrodynamic_damping", "sn_curve_class")
_POSITIVE = frozenset({"water_density_kgm3"})
_NON_NEGATIVE = frozenset({"current_velocity_ms", "seabed_gap_m", "structural_damping",
                           "hydrodynamic_damping", "content_density_kgm3"})
_OPTIONAL_NONE = frozenset({"wave_velocity_ms", "Hs_m", "Tp_s", "water_depth_m",
                            "sn_detail_thickness_mm", "sn_thickness_exponent",
                            "hydrodynamic_od_m"})
_ENUMS = {"bc": BoundaryConditionF105, "environment": EnvironmentType}


def _load(model_yaml: Any) -> Mapping[str, Any]:
    if isinstance(model_yaml, Mapping):
        return model_yaml
    if isinstance(model_yaml, (str, os.PathLike)):
        model = yaml.safe_load(Path(model_yaml).read_text(encoding="utf-8"))
        if isinstance(model, Mapping):
            return model
        raise ValueError("model YAML must hold a mapping at the top level")
    raise TypeError(f"model_yaml must be a path or a mapping, got {type(model_yaml).__name__}")


def _named(items: Any, name: str, kind: str) -> Mapping[str, Any]:
    if not isinstance(name, str) or not name.strip():
        raise ValueError(f"{kind} lookup needs a non-empty name")
    if not isinstance(items, list):
        raise ValueError(f"model has no {kind} list")
    found = [i for i in items if isinstance(i, Mapping) and i.get("Name") == name]
    if len(found) != 1:
        raise ValueError(f"expected one {kind[:-1].lower()} named {name!r}, found {len(found)}")
    return found[0]


def _section_key(key: Any) -> bool:
    return [c.strip() for c in str(key).split(",")[:2]] == ["LineType", "Length"]


def _sections(line: Mapping[str, Any]) -> list[Any]:
    # Check the whole line before returning the table. Edits can follow it.
    # OrcaFlex data names are case-insensitive, so length[2] is an edit too.
    for key in line:
        if re.match(r"\s*Length\s*\[", str(key), re.IGNORECASE):
            raise ValueError(f"apply {key} to the section table before screening")
    for key, rows in line.items():
        if _section_key(key) and isinstance(rows, list) and rows:
            if any(other != key and _section_key(other) for other in line):
                raise ValueError("line has multiple section tables")
            return rows
    raise ValueError("line has no 'LineType, Length, ...' section table")


def _column(line_type: Mapping[str, Any], key: str) -> Any:
    if key not in line_type:
        raise ValueError(f"line type has no {key}")
    return line_type[key]


def _environment_value(name: str, value: Any) -> Any:
    if name in _ENUMS:
        if not isinstance(value, _ENUMS[name]):
            raise TypeError(f"{name} must be a {_ENUMS[name].__name__}, got {value!r}")
        return value
    if name == "sn_curve_class":
        if not isinstance(value, str) or not value.strip():
            raise TypeError(f"sn_curve_class must be a non-empty string, got {value!r}")
        return value
    if value is None and name in _OPTIONAL_NONE:
        return None
    if name in _POSITIVE:
        return validate.positive(name, value)
    if name in _NON_NEGATIVE:
        return validate.non_negative(name, value)
    return validate.finite(name, value)


def build_jumper_span_input(
    model_yaml: str | os.PathLike | Mapping[str, Any],
    line_name: str,
    environment: Mapping[str, Any],
) -> PipeSpanInput:
    """Return a ``PipeSpanInput`` for the named line of a stored OrcaFlex model.

    Parameters
    ----------
    model_yaml   path to an OrcaFlex text model (YAML), or the loaded mapping.
                 ``General.UnitsSystem`` must be ``SI`` (m, te, kN, kPa); any
                 other system is refused. The line's section table
                 (``LineType, Length, ...``) must use one line type, which
                 gives ``OD`` [m] and ``ID`` [m] (0 <= ID < OD),
                 ``MassPerUnitLength`` [te/m] > 0, and ``E`` [kPa] > 0 or,
                 without ``E``, ``EIx`` [kN m^2] > 0 (a list takes its first
                 value). Each section length [m] must be finite and > 0.
                 Indexed length edits such as ``Length[2]`` are refused in
                 any letter case; other indexed edits are not checked.
    line_name    ``Name`` of exactly one entry of ``Lines``.
    environment  ``PipeSpanInput`` fields the model does not hold. Required:
                 current_velocity_ms [m/s] >= 0, seabed_gap_m [m] >= 0,
                 water_density_kgm3 [kg/m^3] > 0, structural_damping and
                 hydrodynamic_damping [-] >= 0, sn_curve_class (non-empty
                 text). Any other field is optional: content_density_kgm3
                 >= 0, bc and environment as their enums, the sea-state and
                 S-N thickness fields finite or None, the rest finite. The
                 model fields (od_m, wt_m, span_length_m, steel_density_kgm3,
                 e_modulus_pa) and unknown names are refused. Values pass
                 through as given, numbers as float; further range checks
                 are made by ``FreespanVIVFatigue``.

    Returns ``PipeSpanInput`` with od_m = OD, wt_m = (OD - ID)/2,
    steel_density_kgm3 = 1000 MassPerUnitLength / (pi/4 (OD^2 - ID^2)),
    span_length_m = sum of the section lengths and e_modulus_pa = 1000 E
    (or 1000 EIx / (pi/64 (OD^4 - ID^4))). Booleans, NaN, infinities, None,
    masked, complex, date, time and text values are refused (TypeError or
    ValueError) for every numeric input.
    """
    model = _load(model_yaml)
    general = model.get("General")
    units = general.get("UnitsSystem") if isinstance(general, Mapping) else None
    if units != "SI":
        raise ValueError(f"General.UnitsSystem must be 'SI', got {units!r}")
    line = _named(model.get("Lines"), line_name, "Lines")
    rows = _sections(line)
    type_names = {row[0] if isinstance(row, list) and row else None for row in rows}
    if len(type_names) != 1 or None in type_names:
        raise ValueError(f"line {line_name!r} must use one line type, got {sorted(map(str, type_names))}")
    line_type = _named(model.get("LineTypes"), type_names.pop(), "LineTypes")
    span = 0.0
    for i, row in enumerate(rows):
        if len(row) < 2:
            raise ValueError(f"section {i} has no Length")
        span += validate.positive(f"section {i} Length", row[1])

    od = validate.positive("OD", _column(line_type, "OD"))
    id_ = validate.non_negative("ID", _column(line_type, "ID"))
    if id_ >= od:
        raise ValueError(f"ID must be below OD, got ID {id_} m, OD {od} m")
    mass = validate.positive("MassPerUnitLength", _column(line_type, "MassPerUnitLength"))
    area = math.pi / 4.0 * (od**2 - id_**2)
    if "E" in line_type:
        e_pa = validate.positive("E", line_type["E"]) * _KPA_TO_PA
    else:
        eix = line_type.get("EIx", line_type.get("EIx, EIy"))
        if eix is None:
            raise ValueError("line type has no E or EIx")
        if isinstance(eix, list):
            eix = eix[0] if eix else None
        i_m4 = math.pi / 64.0 * (od**4 - id_**4)
        e_pa = validate.positive("EIx", eix) * _KN_TO_N / i_m4

    if not isinstance(environment, Mapping):
        raise TypeError("environment must be a mapping")
    fields = {f.name for f in dataclasses.fields(PipeSpanInput)}
    for name in environment:
        if name in _FROM_MODEL or name not in fields:
            raise ValueError(f"environment field {name!r} is not accepted")
    for name in REQUIRED_ENVIRONMENT:
        if name not in environment:
            raise ValueError(f"environment needs {name}")
    env = {name: _environment_value(name, value) for name, value in environment.items()}
    return PipeSpanInput(
        od_m=od,
        wt_m=(od - id_) / 2.0,
        span_length_m=span,
        steel_density_kgm3=mass * _TE_TO_KG / area,
        e_modulus_pa=e_pa,
        **env,
    )
