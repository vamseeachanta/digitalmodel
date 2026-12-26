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
and stays ``not established`` until the case matrix and the OrcaFlex seabed
use them.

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
from dataclasses import dataclass, field
from itertools import product
from pathlib import Path
from typing import Any, Iterable, Mapping, Sequence

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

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
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise PipeSoilInputError(f"{name} must be a number")
    value = float(value)
    if not math.isfinite(value) or value <= 0:
        raise PipeSoilInputError(f"{name} must be finite and positive")
    return value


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
    """
    wire = water_unit_weight_kn_m3 is not None or water_unit_weight_source is not None
    methods_asked = tuple(embedment_methods)
    bad = [m for m in methods_asked if m not in _CASE_EMBEDMENT_METHODS]
    if bad or "static" not in methods_asked:
        raise PipeSoilInputError(
            f"embedment_methods must include 'static' and name only "
            f"{sorted(_CASE_EMBEDMENT_METHODS)}, got {list(methods_asked)!r}")
    if wire:
        _water_unit_weight(water_unit_weight_kn_m3, water_unit_weight_source)
    inputs = inputs or load_pipe_soil_inputs()
    ids = list(seabed_ids) if seabed_ids is not None else list(inputs.seabeds)
    for sid in ids:
        if sid not in inputs.seabeds:
            raise PipeSoilInputError(f"unknown seabed {sid!r}")
    if not load_cases:
        raise PipeSoilInputError("at least one load case is required")
    checked = []
    for pipe in pipes:
        pid = pipe.get("id")
        if not isinstance(pid, str) or not pid:
            raise PipeSoilInputError("each pipe needs a non-empty id")
        od = _positive_finite(f"{pid}.outer_diameter_m", pipe.get("outer_diameter_m"))
        weights = pipe.get("submerged_weight_n_per_m") or {}
        w = {lc: _positive_finite(f"{pid}.submerged_weight_n_per_m.{lc}", weights.get(lc))
             for lc in load_cases}
        lay = {k: _positive_finite(f"{pid}.{k}", pipe[k])
               for k in _LAY_KEYS if pipe.get(k) is not None}
        checked.append((pid, od, w, lay))
    cases = []
    for (pid, od, w, lay), sid, lc in product(checked, ids, load_cases):
        seabed = inputs.seabeds[sid]
        methods = {mid: dict(m) for mid, m in inputs.methods.items()}
        gaps = sorted(set(seabed.gaps) | {mid for mid, m in methods.items()
                                          if m["status"] == NOT_ESTABLISHED})
        cases.append({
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
        })
    if wire:
        for case in cases:
            for m in methods_asked:
                key = "embedment" if m == "static" else f"embedment_{m}"
                case["pipe_soil"][key] = case_embedment(
                    case, water_unit_weight_kn_m3=water_unit_weight_kn_m3,
                    water_unit_weight_source=water_unit_weight_source, method=m)
    return cases


def _water_unit_weight(value: Any, source: Any) -> tuple[float, str]:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value <= 0):
        raise PipeSoilInputError("water_unit_weight_kn_m3 must be a finite positive number")
    if not isinstance(source, str) or not source.strip():
        raise PipeSoilInputError("water_unit_weight_source must name where the value comes from")
    return float(value), source.strip()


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
    limit is also ``not established``. Touchdown load concentration and
    dynamic lay effects are excluded (see ``pipe_embedment``).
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
        v = (values.get(key) or {}).get("value")
        if isinstance(v, (int, float)) and not isinstance(v, bool):
            got[key] = float(v) * factor
        else:
            missing[key] = ((values.get(key) or {}).get("reason") or gaps.get(key)
                            or "no row in the seabed record")
    lay: dict[str, float] = {}
    if method == "touchdown":
        geometry = case["geometry"]
        for key, (kw_name, factor) in _LAY_FACTOR.items():
            v = geometry.get(key)
            if isinstance(v, (int, float)) and not isinstance(v, bool):
                lay[kw_name] = float(v) * factor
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
    inputs = {"diameter_m": float(case["geometry"]["outer_diameter_m"]),
              "submerged_weight_kn_per_m":
                  float(case["load_case"]["submerged_weight_n_per_m"]) * 1e-3,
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


def write_case_specs(cases: Sequence[Mapping[str, Any]], directory: str | Path) -> list[Path]:
    """Write one ``<case_id>.yml`` per case and return the paths in order."""
    directory = Path(directory)
    directory.mkdir(parents=True, exist_ok=True)
    paths = []
    for case in cases:
        path = directory / f"{case['case_id']}.yml"
        path.write_text(yaml.safe_dump(dict(case), sort_keys=False, allow_unicode=True),
                        encoding="utf-8")
        paths.append(path)
    return paths


def _bounded(name: str, value: Any, low: float, high: float, *, open_low: bool = False) -> float:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value > high
            or (value <= low if open_low else value < low)):
        lo = "(" if open_low else "["
        raise PipeSoilInputError(f"{name} must be a finite number in {lo}{low:g}, {high:g}]")
    return float(value)


def _source(name: str, value: Any) -> str:
    if not isinstance(value, str) or not value.strip():
        raise PipeSoilInputError(f"{name} must name where the value comes from")
    return value.strip()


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
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import Seabed

    if (not isinstance(case, Mapping) or not isinstance(case.get("soil"), Mapping)
            or not isinstance(case.get("pipe_soil"), Mapping) or "gaps" not in case):
        raise PipeSoilInputError("case is not a case from pipe_soil_case_matrix")
    normal = _bounded("normal_stiffness_kn_per_m_per_m2", normal_stiffness_kn_per_m_per_m2,
                      0.0, math.inf, open_low=True)
    shear = _bounded("shear_stiffness_kn_per_m_per_m2", shear_stiffness_kn_per_m_per_m2,
                     0.0, math.inf)
    stiffness_from = _source("stiffness_source", stiffness_source)
    slope = _bounded("slope_deg", slope_deg, -90.0, 90.0)
    if friction_coefficient is None:
        friction = {"value": NOT_ESTABLISHED,
                    "source": "not given: the generator keeps the line-type default"}
    else:
        mu = _bounded("friction_coefficient", friction_coefficient, 0.0, 1.5)
        friction = {"value": mu, "source": _source("friction_source", friction_source)}
    seabed = Seabed(slope=slope, stiffness={"normal": normal, "shear": shear},
                    friction_coefficient=None if friction_coefficient is None else mu)
    gaps = set(case["gaps"])
    if friction_coefficient is not None:
        gaps.discard("lateral_friction")
    return {
        "case_id": case.get("case_id"),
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
