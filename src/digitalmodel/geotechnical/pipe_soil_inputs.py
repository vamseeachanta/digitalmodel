"""Pipe-soil interaction inputs, a solver-neutral case matrix and an OrcaFlex seabed (#7322).

Seabed profiles in ``data/pipe_soil/data.json`` name rows of the geotechnical
database (``data/geotechnical/geotech_database.yaml``). Each value is resolved
from its row, with source, locator, depth range and confidence grade kept.
A value the database refuses to convert (qualified, ranged or compound text)
is ``not established`` and keeps its printed text.

The pipe-soil methods (embedment, axial and lateral friction) are registered
with their references and are ``not established``: no clause locator was read,
and the friction equations were not read either (the embedment equations are
in ``pipe_embedment``). Every case the matrix generates is therefore
``incomplete`` and lists its gaps. The SCR touchdown stiffness row names the
per-mode equations in ``seabed_nonlinear_soil`` (Randolph and Quiggin 2009)
and stays ``not established`` for uncalibrated profiles. A pipe can supply
a ``touchdown`` history and model parameters for a separate vertical response
and :func:`nonlinear_seabed_spec_from_case`. Neither is a design check.

``case_embedment`` computes the static as-laid embedment of a case
(``pipe_embedment.static_embedment``) from the case's own soil values and a
caller-given seawater unit weight with its source; the matrix adds it to each
case when the water unit weight is given. A soil input that is missing or not
established leaves the embedment ``not established`` with the input named.
``method='touchdown'`` adds the touchdown lay factor
(``pipe_embedment.touchdown_embedment``) from the pipe's bending stiffness and
lay tension, and ``method='method1'`` uses undrained method 1
(``pipe_embedment.static_embedment_method1``); the matrix adds them as
``embedment_touchdown`` and ``embedment_method1`` when asked.
"""

from __future__ import annotations

import json
import math
import os
from dataclasses import dataclass, field
from itertools import product
from pathlib import Path
from typing import Any, Iterable, Mapping, Sequence

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError
from pydantic import BaseModel, ConfigDict, Field, field_validator, model_validator

from digitalmodel.common import validate
from digitalmodel.units import ureg

from .database import Database, load_database

DATA_DIR = Path(__file__).resolve().parents[3] / "data" / "pipe_soil"
NOT_ESTABLISHED = "not established"

# Parameter-key suffix -> unit of the value returned.
_UNIT_BY_SUFFIX = (
    ("_pa_per_m", "Pa/m"),
    ("_n_per_m3", "N/m**3"),
    ("_pa", "Pa"),
    ("_deg", "degree"),
)


class PipeSoilInputError(ValueError):
    """Invalid pipe-soil dataset or case-matrix input."""


@dataclass(frozen=True)
class TracedValue:
    """One seabed value and where it comes from; ``value`` is None if not established."""

    value: float | None
    unit: str
    printed: str
    row_id: str
    source_id: str
    locator: str
    depth_range: str
    confidence_grade: str
    reason: str = ""

    def as_dict(self) -> dict[str, Any]:
        return {
            "value": self.value if self.value is not None else NOT_ESTABLISHED,
            "unit": self.unit, "printed": self.printed, "row_id": self.row_id,
            "source_id": self.source_id, "locator": self.locator,
            "depth_range": self.depth_range,
            "confidence_grade": self.confidence_grade,
            **({"reason": self.reason} if self.reason else {}),
        }


@dataclass(frozen=True)
class Seabed:
    id: str
    soil_type: str
    description: str
    values: Mapping[str, TracedValue]
    gaps: Mapping[str, str] = field(default_factory=dict)


@dataclass(frozen=True)
class PipeSoilInputs:
    seabeds: Mapping[str, Seabed]
    methods: Mapping[str, Mapping[str, str]]


def _unit_for(key: str) -> str:
    for suffix, unit in _UNIT_BY_SUFFIX:
        if key.endswith(suffix):
            return unit
    return "dimensionless"


def _resolve(db: Database, key: str, row_id: str) -> TracedValue:
    if row_id not in db.rows:
        raise PipeSoilInputError(f"{key}: row {row_id} is not in the geotechnical database")
    row = db.rows[row_id]
    quantities = db.quantities_for(row_id)
    if len(quantities) != 1:
        raise PipeSoilInputError(f"{key}: row {row_id} does not hold exactly one quantity")
    q = quantities[0]
    unit = _unit_for(key)
    common = dict(
        unit=unit, printed=f"{row.value_or_range} {row.units_as_printed}".strip(),
        row_id=row_id, source_id=row.source_id, locator=row.locator,
        depth_range=row.depth_range, confidence_grade=row.confidence_grade,
    )
    base = q.si if q.si is not None else (q.printed if q.unavailable_reason == "" else None)
    if base is None or base.value is None:
        return TracedValue(value=None, reason=q.unavailable_reason or NOT_ESTABLISHED, **common)
    try:
        value = ureg.Quantity(base.value, base.unit).to(unit).magnitude
    except Exception:  # pint raises several error types for incompatible units
        raise PipeSoilInputError(f"{key}: row {row_id} unit {base.unit} is not {unit}") from None
    return TracedValue(value=float(value), **common)


def load_pipe_soil_inputs(
    directory: str | Path = DATA_DIR, database: Database | None = None
) -> PipeSoilInputs:
    """Validate the pipe-soil dataset and resolve every seabed value from its row."""
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
        sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
        Draft202012Validator(schema).validate(data)
    except ValidationError as exc:
        where = ".".join(str(p) for p in exc.absolute_path) or "document"
        raise PipeSoilInputError(f"{where}: {exc.validator} validation failed") from None
    except (OSError, ValueError, yaml.YAMLError):
        raise PipeSoilInputError("cannot read the pipe-soil dataset files") from None
    db = database or load_database()
    known_sources = set((sources or {}).get("sources", {}))
    seabeds: dict[str, Seabed] = {}
    for entry in data["seabeds"]:
        if entry["id"] in seabeds:
            raise PipeSoilInputError(f"duplicate seabed id {entry['id']}")
        values = {k: _resolve(db, k, r) for k, r in entry["parameters"].items()}
        for k, v in values.items():
            if v.source_id not in known_sources:
                raise PipeSoilInputError(f"{entry['id']}.{k}: source {v.source_id} not in sources.yml")
        gaps = dict(entry["not_established"])
        gaps.update({k: v.reason for k, v in values.items() if v.value is None})
        seabeds[entry["id"]] = Seabed(entry["id"], entry["soil_type"], entry["description"],
                                      values, gaps)
    methods = {m["id"]: {k: v for k, v in m.items() if k != "id"} for m in data["methods"]}
    return PipeSoilInputs(seabeds=seabeds, methods=methods)


def _positive_finite(name: str, value: Any) -> float:
    try:
        return validate.positive(name, value)
    except (TypeError, ValueError) as exc:
        raise PipeSoilInputError(str(exc)) from None


# Characters Windows refuses in a file name, besides the path separators.
_WINDOWS_RESERVED_CHARS = frozenset('<>:"|?*')
# Windows device names; one stays a device when an extension follows it
# ("NUL.txt"). Microsoft, "Naming Files, Paths, and Namespaces"; the set matches
# Python 3.12 ``PureWindowsPath.is_reserved`` (superscript digits included).
_WINDOWS_DEVICE_NAMES = frozenset(
    {"CON", "PRN", "AUX", "NUL", "CONIN$", "CONOUT$"}
    | {f"{p}{d}" for p in ("COM", "LPT") for d in "123456789\u00b9\u00b2\u00b3"})


def _plain_name(what: str, value: Any) -> str:
    """Return ``value`` when it can be one part of a ``<case_id>.yml`` file name.

    Accepted domain: a ``str`` that is non-empty and printable, with no
    surrounding space, no ``/`` or ``\\``, no ``..``, and none of the Windows
    reserved characters ``< > : " | ? *``. Anything else (None, bytes, numbers,
    booleans) raises ``PipeSoilInputError``.
    """
    if not isinstance(value, str):
        raise PipeSoilInputError(f"{what} must be text, got {value!r}")
    if (not value or value != value.strip() or not value.isprintable()
            or "/" in value or "\\" in value or ".." in value or value == "."
            or _WINDOWS_RESERVED_CHARS.intersection(value)):
        raise PipeSoilInputError(
            f"{what} {value!r} must be a plain file name: non-empty printable text "
            "with no surrounding space, no path separator, no '..' and none of "
            "the characters < > : \" | ? *")
    return value


def _case_file_name(case_id: Any) -> str:
    """Return ``<case_id>.yml`` when Windows would keep it as an ordinary file.

    Accepted domain: a ``case_id`` that ``_plain_name`` accepts and whose
    complete file name does not start with a Windows device name (the part
    before the first dot, without trailing spaces, in any letter case, e.g.
    ``NUL.pipe-...yml`` or ``com1.yml``). Anything else raises
    ``PipeSoilInputError``.
    """
    file_name = f"{_plain_name('case id', case_id)}.yml"
    stem = file_name.partition(".")[0].rstrip(" ").upper()
    if stem in _WINDOWS_DEVICE_NAMES:
        raise PipeSoilInputError(
            f"case id {case_id!r} gives the file name {file_name!r}, which Windows "
            f"opens as the {stem} device (a Windows device name stays reserved "
            "when an extension follows it)")
    return file_name


def _names(what: str, values: Any) -> list[str]:
    """Return unique plain names from a sequence that is not one string."""
    if isinstance(values, (str, bytes, Mapping)) or not isinstance(values, Iterable):
        raise PipeSoilInputError(
            f"{what}s must be a sequence of names, got {type(values).__name__}")
    names = [_plain_name(what, v) for v in values]
    seen: set[str] = set()
    for name in names:
        if name in seen:
            raise PipeSoilInputError(f"duplicate {what} {name!r}")
        seen.add(name)
    return names


def pipe_soil_case_matrix(
    pipes: Sequence[Mapping[str, Any]],
    seabed_ids: Iterable[str] | None = None,
    load_cases: Sequence[str] = ("empty", "flooded", "operation"),
    inputs: PipeSoilInputs | None = None,
    water_unit_weight_kn_m3: float | None = None,
    water_unit_weight_source: str | None = None,
    embedment_methods: Sequence[str] = ("static",),
) -> list[dict[str, Any]]:
    """Expand pipes x seabeds x load cases into solver-neutral case specs.

    Each pipe gives ``id``, ``outer_diameter_m`` and ``submerged_weight_n_per_m``
    with one positive value per load case; the weights are the caller's inputs.
    Order: pipe, then seabed, then load case. Given a seawater unit weight and
    its source, each case's ``pipe_soil`` also carries ``embedment`` from
    ``case_embedment``, plus ``embedment_touchdown`` and ``embedment_method1``
    when ``embedment_methods`` names them. A pipe may give
    ``bending_stiffness_n_m2`` and ``lay_tension_n`` (caller inputs, kept in the
    case geometry) for the touchdown method.
    Optional ``touchdown`` on a pipe is a :class:`TouchdownHistory` mapping.
    The same prescribed displacement applies to every load case for that pipe.
    Outer diameter is assumed to be the contact diameter. The response is
    independent of lay embedment and is not a weight-equilibrium solution.

    Accepted domain. ``pipes``: a sequence (not text, not a mapping) of
    mappings. A pipe id, a seabed id and a load-case name: text usable as part
    of a file name (non-empty, printable, no surrounding space, no ``/``,
    ``\\``, ``..`` or any of ``< > : " | ? *``), unique within its list. Every
    resulting ``case_id`` is unique too, ignoring letter case, and its file
    name ``<case_id>.yml`` does not start with a Windows device name (``CON``,
    ``PRN``, ``AUX``, ``NUL``, ``COM1``-``COM9``, ``LPT1``-``LPT9``, ``CONIN$``,
    ``CONOUT$``, in any letter case, before the first dot). ``outer_diameter_m``, each weight, ``bending_stiffness_n_m2``,
    ``lay_tension_n`` and ``water_unit_weight_kn_m3``: a real, finite scalar
    greater than zero (``digitalmodel.common.validate.positive``: Python or
    NumPy integers and floats; booleans, NaN, None, complex, text, time and
    masked values are refused). ``submerged_weight_n_per_m``: a mapping with
    one value per load case. ``inputs``: None or ``PipeSoilInputs``.
    ``embedment_methods``: a sequence of method names including ``static``.
    Anything else raises ``PipeSoilInputError``.
    """
    wire = water_unit_weight_kn_m3 is not None or water_unit_weight_source is not None
    if wire and water_unit_weight_kn_m3 is not None:
        water_unit_weight_kn_m3 = _positive_finite("water_unit_weight_kn_m3",
                                                   water_unit_weight_kn_m3)
    if isinstance(embedment_methods, (str, bytes, Mapping)) or not isinstance(
            embedment_methods, Iterable):
        raise PipeSoilInputError(
            f"embedment_methods must be a sequence of names, got {embedment_methods!r}")
    methods_asked = tuple(embedment_methods)
    bad = [m for m in methods_asked
           if not isinstance(m, str) or m not in _CASE_EMBEDMENT_METHODS]
    if bad or "static" not in methods_asked:
        raise PipeSoilInputError(
            f"embedment_methods must include 'static' and name only "
            f"{sorted(_CASE_EMBEDMENT_METHODS)}, got {list(methods_asked)!r}")
    if wire:
        _water_unit_weight(water_unit_weight_kn_m3, water_unit_weight_source)
    if inputs is not None and not isinstance(inputs, PipeSoilInputs):
        raise PipeSoilInputError(f"inputs must be PipeSoilInputs or None, got {inputs!r}")
    inputs = inputs or load_pipe_soil_inputs()
    ids = (_names("seabed id", seabed_ids) if seabed_ids is not None
           else _names("seabed id", list(inputs.seabeds)))
    for sid in ids:
        if sid not in inputs.seabeds:
            raise PipeSoilInputError(f"unknown seabed {sid!r}")
    if isinstance(load_cases, str):
        raise PipeSoilInputError(
            f"load_cases must be a sequence of names, not one string {load_cases!r}")
    load_cases = _names("load case", load_cases)
    if not load_cases:
        raise PipeSoilInputError("at least one load case is required")
    if isinstance(pipes, (str, bytes, Mapping)) or not isinstance(pipes, Iterable):
        raise PipeSoilInputError(f"pipes must be a sequence of pipe mappings, got {pipes!r}")
    pipes = list(pipes)
    for pipe in pipes:
        if not isinstance(pipe, Mapping):
            raise PipeSoilInputError(f"each pipe must be a mapping, got {pipe!r}")
    if any(pipe.get("id") is None for pipe in pipes):
        raise PipeSoilInputError("each pipe needs a non-empty pipe id")
    _names("pipe id", [pipe["id"] for pipe in pipes])
    histories: dict[str, TouchdownHistory] = {}
    checked = []
    for pipe in pipes:
        pid = pipe["id"]
        od = _positive_finite(f"{pid}.outer_diameter_m", pipe.get("outer_diameter_m"))
        weights = pipe.get("submerged_weight_n_per_m")
        if not isinstance(weights, Mapping):
            raise PipeSoilInputError(
                f"{pid}.submerged_weight_n_per_m must map each load case to a weight, "
                f"got {weights!r}")
        w = {lc: _positive_finite(f"{pid}.submerged_weight_n_per_m.{lc}", weights.get(lc))
             for lc in load_cases}
        lay = {k: _positive_finite(f"{pid}.{k}", pipe[k])
               for k in _LAY_KEYS if pipe.get(k) is not None}
        if "touchdown" in pipe:
            try:
                histories[pid] = TouchdownHistory.model_validate(pipe["touchdown"])
            except ValueError as exc:
                raise PipeSoilInputError(f"{pid}.touchdown: {exc}") from exc
        checked.append((pid, od, w, lay))
    case_ids = [f"{pid}-{sid}-{lc}" for (pid, *_), sid, lc in product(checked, ids, load_cases)]
    for cid in case_ids:
        _case_file_name(cid)
    _unique_case_ids(case_ids)
    cases = []
    for (pid, od, w, lay), sid, lc in product(checked, ids, load_cases):
        seabed = inputs.seabeds[sid]
        methods = {mid: dict(m) for mid, m in inputs.methods.items()}
        gaps = sorted(set(seabed.gaps) | {mid for mid, m in methods.items()
                                          if m["status"] == NOT_ESTABLISHED})
        case = {
            "case_id": f"{pid}-{sid}-{lc}",
            "geometry": {"pipe_id": pid, "outer_diameter_m": od, **lay},
            "materials": {},
            "environment": {},
            "soil": {
                "seabed_id": sid, "soil_type": seabed.soil_type,
                "description": seabed.description,
                "values": {k: v.as_dict() for k, v in seabed.values.items()},
                "not_established": dict(seabed.gaps),
            },
            "load_case": {"name": lc, "submerged_weight_n_per_m": w[lc]},
            "pipe_soil": methods,
            "status": "incomplete" if gaps else "complete",
            "gaps": gaps,
        }
        if pid in histories:
            response = _touchdown_response(case, histories[pid])
            methods["touchdown_response"] = response
            if response["status"] == NOT_ESTABLISHED and "touchdown_stiffness" not in gaps:
                gaps.append("touchdown_stiffness")
                case["status"] = "incomplete"
        cases.append(case)
    if wire:
        for case in cases:
            for m in methods_asked:
                key = "embedment" if m == "static" else f"embedment_{m}"
                case["pipe_soil"][key] = case_embedment(
                    case, water_unit_weight_kn_m3=water_unit_weight_kn_m3,
                    water_unit_weight_source=water_unit_weight_source, method=m)
    return cases


def _water_unit_weight(value: Any, source: Any) -> tuple[float, str]:
    """Require a positive finite real weight and a nonblank text source."""
    value = _positive_finite("water_unit_weight_kn_m3", value)
    if not isinstance(source, str) or not source.strip():
        raise PipeSoilInputError("water_unit_weight_source must name where the value comes from")
    return value, source.strip()


# Soil inputs of static_embedment by drainage, with the factor from the case's SI unit.
_EMBEDMENT_INPUTS = {
    "undrained": (("su_mudline_pa", 1e-3), ("su_gradient_pa_per_m", 1e-3),
                  ("total_unit_weight_n_per_m3", 1e-3)),
    "drained": (("total_unit_weight_n_per_m3", 1e-3),
                ("critical_state_friction_angle_deg", 1.0)),
}
_DRAINAGE_BY_SOIL = {"clay": "undrained", "sand": "drained"}
# Pipe keys (SI) for the touchdown method, and the factor to kN m2 / kN.
_LAY_KEYS = ("bending_stiffness_n_m2", "lay_tension_n")
_LAY_FACTOR = {"bending_stiffness_n_m2": ("bending_stiffness_knm2", 1e-3),
               "lay_tension_n": ("lay_tension_kn", 1e-3)}
_CASE_EMBEDMENT_METHODS = {"static": "static_embedment",
                           "touchdown": "touchdown_embedment",
                           "method1": "static_embedment_method1"}


def case_embedment(
    case: Mapping[str, Any],
    *,
    water_unit_weight_kn_m3: float,
    water_unit_weight_source: str,
    method: str = "static",
    roughness: float | None = None,
    bearing_capacity_factor: float | None = None,
) -> dict[str, Any]:
    """As-laid embedment of a case of ``pipe_soil_case_matrix``.

    ``method`` is ``static`` (``static_embedment``, the default), ``touchdown``
    (``touchdown_embedment``: needs the case geometry's
    ``bending_stiffness_n_m2`` and ``lay_tension_n``, else ``not established``
    naming them) or ``method1`` (``static_embedment_method1``: undrained only;
    ``roughness`` and ``bearing_capacity_factor`` pass through, the function
    defaults apply when omitted).

    Clay is undrained (su at the mudline, su gradient, total unit weight);
    sand is drained (total unit weight, critical-state friction angle). The
    submerged unit weight is the soil total unit weight less the caller's
    seawater unit weight. Values come from the case's soil record only; a
    missing or not-established input gives ``status`` ``not established`` and
    ``missing`` names each input with its reason. A weight beyond the method
    limit is also ``not established``.

    Numeric inputs must be finite Python or NumPy real scalars in the
    declared SI units. Diameter, weights, lay stiffness and tension are
    positive. Strength and friction use the selected method's limits,
    with nonnegative strength gradient. Method 1 takes roughness in
    [0, 1] and a positive bearing factor. Explicit gaps take precedence.

    Only ``touchdown`` includes touchdown load concentration through the lay
    factor. Both ``static`` and ``method1`` exclude it. All three methods
    exclude dynamic lay effects (see ``pipe_embedment``).
    """
    from .pipe_embedment import (
        PipeEmbedmentError,
        static_embedment,
        static_embedment_method1,
        touchdown_embedment,
    )

    if method not in _CASE_EMBEDMENT_METHODS:
        raise PipeSoilInputError(
            f"method must be one of {sorted(_CASE_EMBEDMENT_METHODS)}, got {method!r}")
    if (not isinstance(case, Mapping) or not isinstance(case.get("soil"), Mapping)
            or not isinstance(case.get("geometry"), Mapping)
            or not isinstance(case.get("load_case"), Mapping)):
        raise PipeSoilInputError("case is not a case from pipe_soil_case_matrix")
    gamma_w, gamma_w_source = _water_unit_weight(water_unit_weight_kn_m3,
                                                 water_unit_weight_source)
    soil = case["soil"]
    drainage = _DRAINAGE_BY_SOIL.get(soil.get("soil_type"))
    out: dict[str, Any] = {"method": _CASE_EMBEDMENT_METHODS[method],
                           "drainage": drainage or NOT_ESTABLISHED}
    if drainage is None:
        return {**out, "status": NOT_ESTABLISHED,
                "reason": f"no embedment form for soil type {soil.get('soil_type')!r}"}
    if method == "method1" and drainage != "undrained":
        return {**out, "status": NOT_ESTABLISHED,
                "reason": f"method 1 is an undrained form; soil type {soil.get('soil_type')!r} "
                          "is drained"}
    values = soil.get("values") or {}
    gaps = soil.get("not_established") or {}
    got: dict[str, float] = {}
    missing: dict[str, str] = {}
    for key, factor in _EMBEDMENT_INPUTS[drainage]:
        if key in gaps:
            missing[key] = gaps[key] or NOT_ESTABLISHED
            continue
        record = values.get(key) or {}
        v = record.get("value")
        if "unit" in record and record["unit"] != _unit_for(key):
            raise PipeSoilInputError(f"{key} requires {_unit_for(key)}, got {record['unit']!r}")
        if v is None:
            missing[key] = record.get("reason") or "no row in the seabed record"
            continue
        try:
            got[key] = validate.non_negative(key, v) * factor
        except (TypeError, ValueError) as exc:
            raise PipeSoilInputError(str(exc)) from None
    lay: dict[str, float] = {}
    if method == "touchdown":
        geometry = case["geometry"]
        for key, (kw_name, factor) in _LAY_FACTOR.items():
            v = geometry.get(key)
            if v is not None:
                lay[kw_name] = _positive_finite(key, v) * factor
            else:
                missing[key] = "not given for the pipe (caller input)"
    if missing:
        return {**out, "status": NOT_ESTABLISHED, "missing": missing}
    gamma_sub = got["total_unit_weight_n_per_m3"] - gamma_w
    if gamma_sub <= 0:
        raise PipeSoilInputError(
            "water_unit_weight_kn_m3 must be below the soil total unit weight "
            f"({got['total_unit_weight_n_per_m3']:g} kN/m3)")
    kw: dict[str, float] = {"gamma_submerged_kn_per_m3": gamma_sub}
    if drainage == "undrained":
        kw.update(su_mudline_kpa=got["su_mudline_pa"],
                  su_gradient_kpa_per_m=got["su_gradient_pa_per_m"])
    else:
        kw["friction_angle_deg"] = got["critical_state_friction_angle_deg"]
    inputs = {"diameter_m": _positive_finite("outer_diameter_m", case["geometry"]["outer_diameter_m"]),
              "submerged_weight_kn_per_m": _positive_finite(
                  "submerged_weight_n_per_m", case["load_case"]["submerged_weight_n_per_m"]) * 1e-3,
              **kw, **lay, "water_unit_weight_kn_m3": gamma_w,
              "water_unit_weight_source": gamma_w_source}
    base = {"diameter_m": inputs["diameter_m"],
            "submerged_weight_kn_per_m": inputs["submerged_weight_kn_per_m"]}
    extra: dict[str, Any] = {}
    try:
        if method == "static":
            res = static_embedment(**base, drainage=drainage, **kw)
        elif method == "touchdown":
            res = touchdown_embedment(**base, drainage=drainage, **kw, **lay)
            extra = {"lay_factor": res.lay_factor,
                     "static_penetration_m": res.static_penetration_m,
                     "minimum_lay_tension_kn": res.minimum_lay_tension_kn}
        else:
            m1 = {k: v for k, v in (("roughness", roughness),
                                    ("bearing_capacity_factor", bearing_capacity_factor))
                  if v is not None}
            inputs.update(m1)
            res = static_embedment_method1(**base, **kw, **m1)
    except PipeEmbedmentError as exc:
        return {**out, "status": NOT_ESTABLISHED, "reason": str(exc), "inputs": inputs}
    return {**out, "status": "computed", "penetration_m": res.penetration_m,
            "z_over_d": res.z_over_d, "resistance_kn_per_m": res.resistance_kn_per_m,
            **extra, "reference": res.reference, "clause_locator": res.clause_locator,
            "note": res.note, "inputs": inputs}


def _unique_case_ids(case_ids: Sequence[str]) -> None:
    """Refuse case ids that would name the same file, also on a case-insensitive disk."""
    seen: dict[str, str] = {}
    for cid in case_ids:
        key = cid.casefold()
        if key in seen:
            raise PipeSoilInputError(
                f"duplicate case id {cid!r} (same file name as {seen[key]!r})")
        seen[key] = cid


def write_case_specs(cases: Sequence[Mapping[str, Any]], directory: str | Path) -> list[Path]:
    """Write one ``<case_id>.yml`` per case and return the paths in order.

    Accepted domain: ``directory`` is a non-empty ``str`` or ``os.PathLike``;
    ``cases`` is a sequence of mappings, each with a ``case_id`` that is a
    plain file name (as in ``pipe_soil_case_matrix``), unique ignoring
    letter case, and whose ``<case_id>.yml`` does not start with a Windows
    device name (such as ``NUL.pipe-...yml``), and every case can be written
    as plain YAML (``yaml.safe_dump``). Every case is checked before any file
    is written; anything
    else raises ``PipeSoilInputError``.
    """
    if isinstance(directory, bool) or not isinstance(directory, (str, os.PathLike)) or (
            isinstance(directory, str) and not directory.strip()):
        raise PipeSoilInputError(f"directory must be a non-empty path, got {directory!r}")
    if isinstance(cases, (str, bytes, Mapping)) or not isinstance(cases, Iterable):
        raise PipeSoilInputError(f"cases must be a sequence of case mappings, got {cases!r}")
    cases = list(cases)
    for case in cases:
        if not isinstance(case, Mapping) or "case_id" not in case:
            raise PipeSoilInputError(f"each case must be a mapping with a case id, got {case!r}")
        _case_file_name(case["case_id"])
    _unique_case_ids([case["case_id"] for case in cases])
    texts = []
    for case in cases:
        try:
            texts.append(yaml.safe_dump(dict(case), sort_keys=False, allow_unicode=True))
        except yaml.YAMLError as exc:
            raise PipeSoilInputError(
                f"case {case['case_id']!r} cannot be written as YAML: {exc}") from None
    directory = Path(directory)
    directory.mkdir(parents=True, exist_ok=True)
    paths = []
    for case, text in zip(cases, texts):
        path = directory / _case_file_name(case["case_id"])
        path.write_text(text, encoding="utf-8")
        paths.append(path)
    return paths


def _source(name: str, value: Any) -> str:
    if not isinstance(value, str) or not value.strip():
        raise PipeSoilInputError(f"{name} must name where the value comes from")
    return value.strip()


def _seabed_gaps(case: Mapping[str, Any]) -> set[str]:
    """Recover unresolved inputs from a matrix case, including a stale gap list.

    Soil values are finite reals or the explicit missing-value marker.
    Method records may be implemented, computed or not established.
    """
    if (not isinstance(case, Mapping) or not isinstance(case.get("soil"), Mapping)
            or not isinstance(case.get("pipe_soil"), Mapping) or not case["pipe_soil"]):
        raise PipeSoilInputError("case is not a case from pipe_soil_case_matrix")
    _case_file_name(case.get("case_id"))
    soil = case["soil"]
    _plain_name("seabed_id", soil.get("seabed_id"))
    values = soil.get("values")
    if (not isinstance(values, Mapping) or not values
            or not isinstance(soil.get("not_established"), Mapping)):
        raise PipeSoilInputError("soil needs values and a not_established mapping")
    gaps = set(_names("gap", case.get("gaps")))
    gaps.update(_names("soil gap", soil["not_established"].keys()))
    for name, record in values.items():
        if not isinstance(record, Mapping) or record.get("value") is None:
            raise PipeSoilInputError(f"missing soil value for {name}")
        value = record["value"]
        if isinstance(value, str) and value == NOT_ESTABLISHED:
            gaps.add(_plain_name("soil value", name))
        else:
            try:
                validate.finite(f"soil value {name}", value)
            except (TypeError, ValueError) as exc:
                raise PipeSoilInputError(str(exc)) from None
    for name, method in case["pipe_soil"].items():
        status = method.get("status") if isinstance(method, Mapping) else None
        if not isinstance(status, str) or status not in (NOT_ESTABLISHED, "implemented", "computed"):
            raise PipeSoilInputError(f"invalid pipe_soil status for {name}")
        if status == NOT_ESTABLISHED:
            gaps.add(_plain_name("method", name))
    return gaps


def seabed_spec_from_case(
    case: Mapping[str, Any],
    *,
    normal_stiffness_kn_per_m_per_m2: float,
    shear_stiffness_kn_per_m_per_m2: float,
    stiffness_source: str,
    slope_deg: float = 0.0,
    friction_coefficient: float | None = None,
    friction_source: str | None = None,
) -> dict[str, Any]:
    """Modular-generator ``environment.seabed`` for a case of ``pipe_soil_case_matrix``.

    The generator writes an elastic OrcaFlex seabed: normal and shear stiffness
    (kN/m/m2) and an optional pipeline lateral friction coefficient (``None``
    keeps the line-type default). The case carries soil strength and weight;
    the methods that turn them into stiffness and friction are ``not
    established`` here, so the caller gives both with a named source. The
    result is validated with the generator schema (``Seabed``) and keeps the
    case's soil values, their sources and its gaps.

    Supply finite real values. Normal stiffness must be positive, shear
    nonnegative, slope within ±45 degrees and friction in [0, 1.5] when
    supplied. Positive friction requires positive shear stiffness.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import Seabed

    gaps = _seabed_gaps(case)
    # OrcaFlex help, Environment, Seabed data (flat, elastic).
    try:
        normal = validate.positive(
            "normal_stiffness_kn_per_m_per_m2", normal_stiffness_kn_per_m_per_m2)
        shear = validate.non_negative(
            "shear_stiffness_kn_per_m_per_m2", shear_stiffness_kn_per_m_per_m2)
        slope = validate.in_range("slope_deg", slope_deg, -45.0, 45.0)
        mu = None
        if friction_coefficient is not None:
            mu = validate.in_range("friction_coefficient", friction_coefficient, 0.0, 1.5)
    except (TypeError, ValueError) as exc:
        raise PipeSoilInputError(str(exc)) from None
    stiffness_from = _source("stiffness_source", stiffness_source)
    if mu is None:
        friction = {"value": NOT_ESTABLISHED,
                    "source": "not given: the generator keeps the line-type default"}
    else:
        if shear == 0 and mu > 0:
            raise PipeSoilInputError("positive friction requires positive shear stiffness")
        friction = {"value": mu, "source": _source("friction_source", friction_source)}
        gaps.discard("lateral_friction")
    seabed = Seabed(slope=slope, stiffness={"normal": normal, "shear": shear},
                    friction_coefficient=mu)
    return {
        "case_id": case["case_id"],
        "seabed": seabed.model_dump(),
        "provenance": {
            "soil": dict(case["soil"]),
            "stiffness": {"normal_kn_per_m_per_m2": normal, "shear_kn_per_m_per_m2": shear,
                          "source": stiffness_from},
            "friction_coefficient": friction,
        },
        "status": "incomplete" if gaps else "complete",
        "gaps": sorted(gaps),
    }


class TouchdownHistory(BaseModel):
    """Caller inputs for Randolph and Quiggin (2009), OMAE2009-79259, Eqs (1)-(15).

    Supply a source for the entire set, marking assumed values. Positive
    penetration is down. Resolve reversals with steps small against D/Kmax.
    The model coefficients are dimensionless. No calibration defaults apply.
    """

    model_config = ConfigDict(extra="forbid", strict=True, allow_inf_nan=False,
                              str_strip_whitespace=True, frozen=True)
    source: str = Field(min_length=1)
    penetrations_m: tuple[float, ...] = Field(min_length=1)
    a: float = Field(gt=0)
    b: float = Field(gt=0)
    k_max: float = Field(gt=0)
    f_suc: float = Field(ge=0, le=1)
    lambda_suc: float = Field(gt=0)
    lambda_rep: float = Field(ge=0)
    f_b: float = Field(ge=1)
    soil_saturated_density_kg_m3: float = Field(gt=0)
    seawater_density_kg_m3: float = Field(gt=0)

    @field_validator("a", "b", "k_max", "f_suc", "lambda_suc", "lambda_rep", "f_b",
                     "soil_saturated_density_kg_m3", "seawater_density_kg_m3", mode="before")
    @classmethod
    def _scalar(cls, value: Any) -> float:
        try:
            return validate.finite("touchdown parameter", value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @field_validator("penetrations_m", mode="before")
    @classmethod
    def _history(cls, value: Any) -> tuple[float, ...]:
        try:
            z = validate.finite_values("penetrations_m", value)
        except (TypeError, ValueError, OverflowError) as exc:
            raise ValueError("penetrations_m requires finite real values") from exc
        if z.ndim != 1:
            raise ValueError("penetrations_m must be one ordered history")
        return tuple(z.tolist())

    @model_validator(mode="after")
    def _density(self) -> TouchdownHistory:
        if self.soil_saturated_density_kg_m3 <= self.seawater_density_kg_m3:
            raise ValueError("soil_saturated_density_kg_m3 must exceed seawater_density_kg_m3")
        return self


def _touchdown_response(case: Mapping[str, Any], history: TouchdownHistory) -> dict[str, Any]:
    from . import seabed_nonlinear_soil as model

    soil = case["soil"]
    result: dict[str, Any] = {
        "reference": model.HISTORY_REFERENCE + ", Eq (15) for extra buoyancy, pp. 4-5",
        "inputs": history.model_dump(mode="json"),
        "assumption": "Contact diameter assumed equal to outer diameter",
        "status": NOT_ESTABLISHED,
    }
    if soil["soil_type"] != "clay":
        return {**result, "reason": "requires undrained clay"}
    strength: dict[str, float] = {}
    missing = []
    for key, unit in (("su_mudline_pa", "Pa"), ("su_gradient_pa_per_m", "Pa/m")):
        row = soil["values"].get(key)
        if row is None or row.get("value") == NOT_ESTABLISHED or key in soil["not_established"]:
            missing.append(key)
            continue
        if row.get("unit") != unit:
            raise PipeSoilInputError(f"{key} requires {unit}")
        try:
            strength[key.replace("_pa", "_kpa")] = validate.non_negative(key, row["value"]) / 1000
        except (KeyError, TypeError, ValueError) as exc:
            raise PipeSoilInputError(f"invalid {key}") from exc
    if missing:
        return {**result, "missing": missing}
    diameter = _positive_finite("outer_diameter_m", case["geometry"]["outer_diameter_m"])
    parameters = history.model_dump(include={"a", "b", "k_max", "f_suc", "lambda_suc", "lambda_rep"})
    try:
        response = model.penetration_history_response(
            penetrations_m=history.penetrations_m, contact_diameter_m=diameter,
            **strength, **parameters)
        buoyancy = [model.soil_extra_buoyancy_kn_per_m(
            penetration_m=max(z, 0.0), contact_diameter_m=diameter,
            soil_saturated_density_kg_m3=history.soil_saturated_density_kg_m3,
            seawater_density_kg_m3=history.seawater_density_kg_m3, f_b=history.f_b)
            for z in history.penetrations_m]
    except (ArithmeticError, model.SeabedSoilModelError) as exc:
        raise PipeSoilInputError(f"touchdown response cannot be evaluated: {exc}") from exc
    # zP=0 has no value before suction. Never write the engine's NaN sentinel to YAML.
    onset = [NOT_ESTABLISHED if math.isnan(z) else validate.finite("suction start", z)
             for z in response["suction_start_penetration_m"]]
    return {
        **result, "status": "computed", "contact_diameter_m": diameter, **strength,
        "mode": response["mode"],
        "resistance_kn_per_m": validate.finite_values(
            "resistance_kn_per_m", response["resistance_kn_per_m"]).tolist(),
        "extra_buoyancy_kn_per_m": validate.finite_values("extra_buoyancy_kn_per_m", buoyancy).tolist(),
        "max_penetration_m": response["max_penetration_m"].tolist(),
        "suction_start_penetration_m": onset,
        "note": "Resistance excludes extra buoyancy. Both are positive upwards.",
    }


def nonlinear_seabed_spec_from_case(
    case: Mapping[str, Any], *, shear_stiffness_kn_per_m_per_m2: float, shear_source: str,
) -> dict[str, Any]:
    """Map a computed clay history to the OrcaFlex 11.6b SI seabed, flat bed assumed.

    Pass the result to ``soil_seabed_writer.apply_seabed_to_spec``. The history
    is a reference calculation only. The solver supplies its own displacements.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import Seabed

    shear_from = _source("shear_source", shear_source)
    try:
        shear = validate.non_negative("shear_stiffness_kn_per_m_per_m2", shear_stiffness_kn_per_m_per_m2)
    except (TypeError, ValueError) as exc:
        raise PipeSoilInputError(str(exc)) from exc
    try:
        response = case["pipe_soil"]["touchdown_response"]
        if response["status"] != "computed":
            raise PipeSoilInputError("touchdown response is not established")
        history = TouchdownHistory.model_validate(response["inputs"])
        checked = _touchdown_response(case, history)
        if checked != response or checked["status"] != "computed":
            raise PipeSoilInputError("touchdown response does not match the case")
    except (KeyError, TypeError, AttributeError) as exc:
        raise PipeSoilInputError("requires a pipe-soil case with a touchdown response") from exc
    soil = history.model_dump(exclude={"source", "penetrations_m", "soil_saturated_density_kg_m3",
                                       "seawater_density_kg_m3"})
    soil.update(su_mudline_kpa=checked["su_mudline_kpa"],
                su_gradient_kpa_per_m=checked["su_gradient_kpa_per_m"],
                density_te_m3=history.soil_saturated_density_kg_m3 / 1000)
    seabed = Seabed(stiffness={"shear": shear}, nonlinear_soil=soil)
    return {
        "case_id": case["case_id"], "case_kind": "pipe_soil",
        "seabed": seabed.model_dump(exclude_unset=True),
        "water_density_te_m3": history.seawater_density_kg_m3 / 1000,
        "provenance": {
            "soil": case["soil"], "source": history.source, "shear_source": shear_from,
            "reference": checked["reference"],
            "mapping": "OrcaFlex 11.6b SI, scr.yml Environment lines 156-167. "
                       "Flat bed and parameter correspondence assumed.",
        },
        "status": "incomplete", "gaps": sorted(set(case["gaps"]) | {"solver_validation"}),
    }
