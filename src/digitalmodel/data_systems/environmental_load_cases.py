# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Environmental load-case matrix: cited return-period and combination rules.

Rules come from ``data/environmental_load_cases`` (``data.json``, ``schema.json``
and ``sources.yml``); every row names a citation with its clause locator. The
first source is ISO/DIS 19901-7 (ISO TC 67/SC 7, draft dated 2004-02-13):

* return periods for the ULS design event: permanent mooring 100 years
  (6.4.2.2.1); mobile mooring at least 5 years away from other installations
  (6.4.2.3.1) and at least 10 years within their mooring footprint (6.4.2.3.2);
* three event types for a return period (A.6.4.2.2): governing waves with
  associated wind and current, governing wind with associated waves and
  current, governing current with associated waves and wind.

The generator expands caller-supplied metocean magnitudes over headings and
relative-direction alignments into solver-neutral case specs (plain mappings,
written as YAML). It does not derive metocean values, associated conditions or
direction offsets: those are caller inputs and are reported as such.

Conventions: directions in degrees, wrapped to [0, 360); the heading is the
wave direction for every event type, and the wind and current directions are
the heading plus their alignment offsets. The direction convention (coming
from or going to) is the caller's and is carried unchanged.

:func:`to_case_specs` puts each load case into a solver-neutral case spec of
``digitalmodel.parametrics.case_spec`` (#7287), whose OrcaFlex bridge then
builds a modular-generator spec. The wave goes in as ``hs_m``, ``tp_s`` and
``heading_deg``; the wind as ``speed_m_s`` and ``heading_deg``; the current
speed as ``surface_speed_m_s`` (the load case gives one current speed, the
surface speed of the caller's profile, so a base profile must start at depth 0
with factor 1) and ``heading_deg``. The base's ``parameters`` record is kept
and the load-case id is added to it.

:func:`regional_events` takes the governing extremes from a region of
``data/regional_metocean`` (first regions: API Bulletin 2INT-MET (2007)
Western and West-Central Gulf of Mexico, Tables 4.5.1-1A and 4.5.2-1A): Hs
and Tp, the 1-hour mean wind at 10 m and the surface current. The associated
(non-governing) values stay caller inputs: those tables list independent
extremes only. A water depth outside a table's listed range is refused as
``not established``; the refusal gives the region's ``applicability_status``,
or states the depth limit as assumed (not re-read from the source). Its
``metocean`` block carries the region, citation, locator, status and the
extreme of each component; :func:`generate_cases` records the extremes as
cited only when the events' extremes equal the block's.

:func:`generate_operational_case_specs` pairs hourly NDBC Gulf observations
with assumed wind and current at the buoy depth. These cases have no design
return period. Their headings are directions of travel measured counterclockwise
from east.

A second source is DNV-OS-E301 (Det Norske Veritas, October 2010), Ch.2 Sec.1:

* A205: wind and waves with 100-year return periods together with current
  with a 10-year return period (Norwegian waters and some other
  extra-tropical locations), read by :func:`combination_return_periods`;
* B507: without site-specific direction data, collinear (wind, waves and
  current in one direction, 15 deg relative to the bow) and non-collinear
  (waves towards the bow, wind 30 deg and current 45 deg relative to the
  waves, wind and current from the same side), read by
  :func:`cited_alignments`. Its output passed to :func:`generate_cases`
  records each such alignment as cited.
"""

from __future__ import annotations

import copy
import json
import math
from datetime import datetime, timedelta
from hashlib import sha256
from pathlib import Path
from typing import Any, Mapping, Sequence

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

from digitalmodel.common import validate
from digitalmodel.data_systems.regional_metocean import (
    DATA_DIR as REGIONAL_DIR,
    NOT_ESTABLISHED,
    RegionalMetocean,
    _hourly_wind,
    extreme_values,
    load_regional_metocean,
)
from digitalmodel.parametrics.case_spec import CaseSpecError, validate_case_spec

# Depth-limit status when the region states none: the limits were taken from
# the transcription, not re-read from the source table (#7494 after-merge read).
ASSUMED_APPLICABILITY = "assumed: depth limit not re-read from the source"

DEFAULT_DIRECTORY = (
    Path(__file__).resolve().parents[3] / "data" / "environmental_load_cases"
)
COMPONENTS = ("wave", "wind", "current")
MAGNITUDES = {"wave": ("hs_m", "tp_s"), "wind": ("speed_m_s",),
              "current": ("speed_m_s",)}


# Every rule table of data.json; each row has a unique id and a citation_id.
RULE_TABLES = ("return_period_rules", "combination_rules", "direction_count_rules",
               "associated_return_period_rules", "alignment_rules",
               "dominant_effect_candidate_rules")


class RuleValidationError(ValueError):
    """Indicate invalid rule data, schema or citation references."""


def load_rules(directory: str | Path | None = None) -> dict[str, Any]:
    """Load and validate the rule dataset; return rows plus their citations.

    Raises:
        RuleValidationError: schema violation, unknown citation, duplicate id
            or a direction-count row with minimum above maximum.
    """
    root = Path(directory) if directory is not None else DEFAULT_DIRECTORY
    document = json.loads((root / "data.json").read_text(encoding="utf-8"))
    schema = json.loads((root / "schema.json").read_text(encoding="utf-8"))
    sources = yaml.safe_load((root / "sources.yml").read_text(encoding="utf-8"))
    try:
        Draft202012Validator(schema).validate(document)
        citation_schema = {"$defs": schema["$defs"], "$ref": "#/$defs/citation"}
        citations = sources["citations"]
        for key, citation in citations.items():
            Draft202012Validator(citation_schema).validate(citation)
    except (ValidationError, KeyError, TypeError) as exc:
        raise RuleValidationError(f"rule data invalid: {exc}") from exc
    ids: set[str] = set()
    for table in RULE_TABLES:
        for row in document[table]:
            if row["id"] in ids:
                raise RuleValidationError(f"duplicate rule id {row['id']}")
            ids.add(row["id"])
            if row["citation_id"] not in citations:
                raise RuleValidationError(
                    f"{row['id']}: unknown citation {row['citation_id']}")
    for row in document["direction_count_rules"]:
        if row["minimum"] > row["maximum"]:
            raise RuleValidationError(f"{row['id']}: minimum above maximum")
    for row in document["combination_rules"]:
        if row["governing"] in row["associated"]:
            raise RuleValidationError(f"{row['id']}: governing is also associated")
    for row in document["dominant_effect_candidate_rules"]:
        other = row["other_effects"]
        if other["basis"] == "exceedance_probability" and not 0 < other["probability"] < 1:
            raise RuleValidationError(
                f"rule data invalid: {row['id']} requires 0 < exceedance probability < 1")
    return {**document, "citations": citations}


def check_return_period(rule_id: str, years: int, rules: Mapping[str, Any]) -> dict:
    """Compare a design-event return period with one cited rule.

    Status is ``meets`` or, by comparator, ``below_limit`` (at_least),
    ``differs`` (equal) or ``not_above`` (above).
    """
    rows = {row["id"]: row for row in rules["return_period_rules"]}
    if rule_id not in rows:
        raise ValueError(f"unknown return-period rule {rule_id}")
    years = _years(years, "return_period_years")
    row = rows[rule_id]
    limit, comparator = row["return_period_years"], row["comparator"]
    if comparator == "at_least":
        status = "meets" if years >= limit else "below_limit"
    elif comparator == "equal":
        status = "meets" if years == limit else "differs"
    else:
        status = "meets" if years > limit else "not_above"
    return {"rule": rule_id, "status": status, "return_period_years": years,
            "limit_years": limit, "comparator": comparator,
            "clause": rules["citations"][row["citation_id"]]["clause"]}


def combination_return_periods(rules: Mapping[str, Any], rule_id: str) -> dict:
    """Return periods of wave, wind and current in one cited combination.

    Returns the ``return_periods_years`` per component with the rule's
    application, clause, designation and date.
    """
    rows = {row["id"]: row for row in rules["associated_return_period_rules"]}
    if rule_id not in rows:
        raise ValueError(f"unknown associated return-period rule {rule_id}")
    row = rows[rule_id]
    if row["status"] != "cited":
        raise ValueError(f"{rule_id}: synthetic return periods cannot be cited")
    citation = rules["citations"][row["citation_id"]]
    return {"rule": rule_id, "return_periods_years": dict(row["return_periods_years"]),
            "application": row["application"], "clause": citation["clause"],
            "designation": citation["designation"], "date": citation["date"]}


def dominant_effect_candidates(rules: Mapping[str, Any]) -> dict[str, Any]:
    """Cited dominant-effect candidates (DNV-OS-E301, October 2010, Ch.2 Sec.1 A206).

    Each candidate gives the dominant effect (``squall_wind`` or ``current``)
    its return period and states the level of the other effects that act with
    it: a return period, absent, or a probability of exceedance. The clause
    gives no magnitudes; the caller supplies the site values at those levels.

    Returns:
        ``candidates`` (``{rule id: {"dominant", "dominant_return_period_years",
        "wave_basis", "other_effects", "application"}}``, ``wave_basis`` None
        where the row states none) with the ``clause``, ``designation`` and
        ``date`` of the citation.
    """
    rows = rules["dominant_effect_candidate_rules"]
    if not rows:
        raise ValueError("no dominant-effect candidate rules in the dataset")
    citations = {row["citation_id"] for row in rows}
    if len(citations) != 1:
        raise ValueError(f"candidate rules cite more than one clause: {sorted(citations)}")
    citation = rules["citations"][citations.pop()]
    candidates = {row["id"]: {"dominant": row["dominant"],
                              "dominant_return_period_years": row["dominant_return_period_years"],
                              "wave_basis": row.get("wave_basis"),
                              "other_effects": dict(row["other_effects"]),
                              "application": row["application"]} for row in rows}
    return {"candidates": candidates, "clause": citation["clause"],
            "designation": citation["designation"], "date": citation["date"]}


def cited_alignments(rules: Mapping[str, Any], *, side: int = 1) -> dict[str, Any]:
    """Cited wind and current offsets from the wave, for :func:`generate_cases`.

    Args:
        rules: Output of :func:`load_rules`.
        side: ``1`` or ``-1``; ``-1`` mirrors every offset and the wave angle
            to the bow, so that wind and current come from the other side.

    Returns:
        ``alignments`` (``{rule id: {"wind_deg", "current_deg"}}``, offsets
        wrapped to [0, 360)), ``wave_relative_to_bow_deg``, ``clauses``,
        ``bases`` (designation, date and clause) and ``side``. The bow angle
        is for the caller's headings; it is not applied here.
    """
    if isinstance(side, bool) or not isinstance(side, int) or side not in (1, -1):
        raise ValueError("side: expected 1 or -1")
    out: dict[str, Any] = {"alignments": {}, "wave_relative_to_bow_deg": {},
                           "clauses": {}, "bases": {}, "side": side}
    for row in rules["alignment_rules"]:
        if row["status"] != "cited":
            raise ValueError(f"{row['id']}: synthetic alignment cannot be cited")
        citation = rules["citations"][row["citation_id"]]
        out["alignments"][row["id"]] = {
            "wind_deg": _direction(side * row["wind_relative_to_wave_deg"], row["id"]),
            "current_deg": _direction(side * row["current_relative_to_wave_deg"], row["id"]),
        }
        out["wave_relative_to_bow_deg"][row["id"]] = _direction(
            side * row["wave_relative_to_bow_deg"], row["id"])
        out["clauses"][row["id"]] = citation["clause"]
        out["bases"][row["id"]] = (f"{citation['designation']} ({citation['date']}) "
                                   f"{citation['clause']}")
    return out


def _years(value: Any, name: str) -> int:
    """A whole positive number of years (``validate.positive``) as an int."""
    try:
        number = validate.positive(name, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(str(exc)) from None
    if not number.is_integer():
        raise ValueError(f"{name} must be a whole number of years, got {value!r}")
    return int(number)


def _magnitude(value: Any, name: str) -> float:
    """A finite non-negative real (``validate.non_negative``) as a float."""
    try:
        return validate.non_negative(name, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(str(exc)) from None


def _direction(value: Any, name: str) -> float:
    """A finite real (``validate.finite``) in degrees, wrapped to [0, 360).

    Booleans, NaN, infinities, None, complex, masked, time and text values are
    refused. ``fmod`` is exact, but adding 360 to a negative remainder above
    -2.842e-14 (half the spacing of floats at 360) rounds to exactly 360.0,
    which is the direction 0 and is returned as 0.0.
    """
    try:
        value = validate.finite(name, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(str(exc)) from None
    wrapped = math.fmod(value, 360.0)
    wrapped = wrapped + 360.0 if wrapped < 0.0 else wrapped
    return 0.0 if wrapped == 0.0 or wrapped >= 360.0 else wrapped


def _component(events: Mapping[str, Any], name: str, level: str) -> dict[str, float]:
    if (not isinstance(events, Mapping) or not isinstance(events.get(name), Mapping)
            or not isinstance(events[name].get(level), Mapping)):
        raise ValueError(f"events: missing {name} {level} values")
    data = events[name][level]
    values = {key: _magnitude(data.get(key), f"{name}.{level}.{key}")
              for key in MAGNITUDES[name]}
    if values.get("tp_s") == 0:
        raise ValueError(f"{name}.{level}.tp_s must be positive")
    return values


# Load-case magnitude <- regional_metocean extreme key, per component.
_REGIONAL_KEYS = {
    "wave": {"hs_m": "hs_m", "tp_s": "tp_s"},
    "wind": {"speed_m_s": "wind_1h_10m_m_s"},
    "current": {"speed_m_s": "surface_current_m_s"},
}


def regional_events(
    region_id: str,
    return_period_years: int,
    *,
    water_depth_m: float,
    associated: Mapping[str, Mapping[str, float]],
    catalogue: RegionalMetocean | None = None,
) -> dict[str, Any]:
    """Events for :func:`generate_cases` with extremes from a cited region.

    Args:
        region_id: Region id in ``data/regional_metocean/data.json``.
        return_period_years: A listed return period (no interpolation).
        water_depth_m: Site water depth (m), caller input; refused where a
            component's table does not apply.
        associated: Caller's associated values, ``{"wave": {"hs_m", "tp_s"},
            "wind": {"speed_m_s"}, "current": {"speed_m_s"}}``.
        catalogue: From ``load_regional_metocean`` (loaded if omitted).

    Returns:
        ``events`` (extreme and associated per component) and ``metocean``,
        the provenance block for :func:`generate_cases`, which carries the
        extreme of each component and the region's status
        (``extreme_status``: ``cited`` or the region's ``basis_status``).

    Accepted domain: ``region_id`` is text; ``return_period_years`` is a
    whole positive real (``validate.positive``; Python or NumPy integers or
    a whole float); ``water_depth_m`` and each associated value are finite
    non-negative reals (``validate.non_negative``). Booleans, NumPy
    booleans, masked values, NaN, infinity, None, timedelta, datetime,
    complex values and text are refused.
    """
    catalogue = catalogue if catalogue is not None else load_regional_metocean()
    depth = _magnitude(water_depth_m, "water_depth_m")
    values = extreme_values(catalogue, region_id, return_period_years)
    region = catalogue.regions[region_id]
    for name in COMPONENTS:
        minimum = region["applicability"][f"{name}_min_water_depth_m"]
        if depth < minimum:
            status = region.get("applicability_status", ASSUMED_APPLICABILITY)
            raise ValueError(
                f"{NOT_ESTABLISHED}: {name} values of {region['locator']} for water depth "
                f"{depth:g} m; depth limit >= {minimum:g} m, {status}")
    maximum = region["applicability"].get("max_water_depth_m")
    if maximum is not None and depth > maximum:
        raise ValueError(f"{NOT_ESTABLISHED}: water depth {depth:g} m exceeds {maximum:g} m")
    missing = [key for keys in _REGIONAL_KEYS.values() for key in keys.values()
               if values.get(key, {}).get("value") in (None, NOT_ESTABLISHED)]
    if missing:
        raise ValueError(f"{NOT_ESTABLISHED}: missing regional extremes {', '.join(missing)}")
    if not isinstance(associated, Mapping):
        raise ValueError("associated: expected a mapping of wave, wind and current")
    events = {}
    for name, keys in _REGIONAL_KEYS.items():
        if not isinstance(associated.get(name), Mapping):
            raise ValueError(f"associated: missing {name} values")
        events[name] = {
            "extreme": {key: float(values[source]["value"]) for key, source in keys.items()},
            "associated": _component({name: {"associated": associated[name]}}, name,
                                     "associated"),
        }
    first = next(iter(values.values()))
    metocean = {
        "region": region_id,
        "return_period_years": first["return_period_years"],
        "water_depth_m": depth,
        "citation": first["citation"],
        "locator": first["locator"],
        "basis": region["basis"],
        "wind_averaging": "1-hour mean at 10 m (wind_1h_10m_m_s)",
        "extreme_status": first["basis_status"],
        "associated_status": "caller-supplied",
        "extremes": {name: dict(events[name]["extreme"]) for name in COMPONENTS},
    }
    return {"events": events, "metocean": metocean}


def _check_metocean(metocean: Any, return_period_years: int,
                    extreme: Mapping[str, Mapping[str, float]]) -> None:
    """Refuse a block that does not name its source or hold these extremes."""
    if not isinstance(metocean, Mapping):
        raise ValueError("metocean: expected the regional_events block")
    if _years(metocean.get("return_period_years"),
              "metocean.return_period_years") != return_period_years:
        raise ValueError(f"metocean.return_period_years: "
                         f"{metocean['return_period_years']!r} is not "
                         f"{return_period_years} years")
    status = metocean.get("extreme_status")
    if not isinstance(status, str) or status != "cited":
        raise ValueError(f"metocean.extreme_status: expected 'cited', got {status!r}")
    for key in ("region", "citation", "locator"):
        if not isinstance(metocean.get(key), str) or not metocean[key].strip():
            raise ValueError(f"metocean.{key}: expected nonempty text")
    _magnitude(metocean.get("water_depth_m"), "metocean.water_depth_m")
    blocks = metocean.get("extremes")
    for name in COMPONENTS:
        try:
            cited = _component({name: {"extreme": (blocks or {}).get(name)}}
                               if isinstance(blocks, Mapping) else {}, name, "extreme")
        except ValueError as exc:
            raise ValueError(f"metocean.extremes: {exc}") from None
        if cited != extreme[name]:
            raise ValueError(
                f"metocean: {name} extremes {extreme[name]} differ from the block's "
                f"{cited} ({metocean['region']}, {metocean['locator']})")


def _alignment_offsets(alignments: Mapping[str, Mapping[str, float]], *,
                       single_turn: bool = False,
                       keys: tuple[str, ...] = ("wind_deg", "current_deg"),
                       ) -> dict[str, dict[str, float]]:
    if not isinstance(alignments, Mapping) or not alignments:
        raise ValueError("alignments: expected a nonempty mapping")
    offsets = {}
    for label, offset in alignments.items():
        if not isinstance(label, str) or not label.strip():
            raise ValueError("alignments: labels must be nonempty strings")
        if not isinstance(offset, Mapping) or set(offset) != set(keys):
            raise ValueError(f"alignments.{label}: expected {' and '.join(keys)}")
        offsets[label] = {}
        for key, value in offset.items():
            name = f"alignments.{label}.{key}"
            if single_turn:
                try:
                    value = validate.in_range(name, value, -360, 360)
                except TypeError as exc:
                    raise ValueError(str(exc)) from None
            offsets[label][key] = _direction(value, name)
    return offsets


def _load_case(basis_id: str, load_case: dict, environment: dict, provenance: dict) -> dict:
    identity = [basis_id, load_case, environment]
    if "metocean" in provenance:
        regional = provenance["metocean"]
        identity.extend([regional["region"], regional["water_depth_m"]])
    if "wave_relative_to_bow_deg" in provenance:
        identity.append(provenance["wave_relative_to_bow_deg"])
    payload = json.dumps(identity, sort_keys=True, separators=(",", ":"))
    return {
        "case_id": "elc-" + sha256(payload.encode("utf-8")).hexdigest()[:16],
        "basis_id": basis_id,
        "load_case": load_case,
        "environment": environment,
        "provenance": provenance,
    }


def generate_cases(
    *,
    rules: Mapping[str, Any],
    rule_id: str,
    return_period_years: int,
    events: Mapping[str, Any],
    headings: Sequence[float],
    alignments: Mapping[str, Mapping[str, float]],
    basis_id: str,
    metocean: Mapping[str, Any] | None = None,
    alignment_rules: Mapping[str, Any] | None = None,
) -> list[dict[str, Any]]:
    """Expand cited combination rules into solver-neutral case specs.

    Order: combination rule (data order), then heading, then alignment.

    Args:
        rules: Output of :func:`load_rules`.
        rule_id: Return-period rule the design event is checked against; a
            period that does not meet it is refused, naming the clause.
        return_period_years: Return period of the governing component.
        events: ``{component: {"extreme": {...}, "associated": {...}}}`` for
            wave (``hs_m``, ``tp_s``), wind and current (``speed_m_s``).
        headings: Wave directions in degrees; duplicates after wrapping refused.
        alignments: ``{label: {"wind_deg": offset, "current_deg": offset}}``
            relative to the heading; caller inputs, not cited values.
        basis_id: Caller's basis label carried into every case.
        metocean: The ``metocean`` block of :func:`regional_events` when the
            extremes come from a cited region. Its return period must match,
            its ``extreme_status`` must be ``cited``, its ``region``,
            ``citation`` and ``locator`` must be nonempty text, and the
            events' extremes must equal its ``extremes``.
        alignment_rules: Output of :func:`cited_alignments`. An alignment whose
            label is one of its rule ids must equal the cited offsets and is
            recorded as cited, with its basis and wave angle to the bow; other
            labels stay caller-supplied.

    Accepted domain: ``rule_id`` and ``basis_id`` are text;
    ``return_period_years`` is a whole positive real (``validate.positive``);
    event magnitudes are finite non-negative reals with positive tp_s
    (``validate.non_negative``); headings and offsets are finite reals
    (``validate.finite_values`` and ``validate.finite``), wrapped to
    [0, 360). Booleans, NumPy booleans, masked values, NaN, infinity, None,
    timedelta, datetime, complex values and text are refused.
    """
    check = check_return_period(rule_id, return_period_years, rules)
    if check["status"] != "meets":
        raise ValueError(
            f"return period {return_period_years} years does not meet rule "
            f"{rule_id} ({check['comparator']} {check['limit_years']} years, "
            f"clause {check['clause']})")
    if not isinstance(basis_id, str) or not basis_id.strip():
        raise ValueError("basis_id: expected a nonempty label")
    return_period_years = check["return_period_years"]
    extreme = {name: _component(events, name, "extreme") for name in COMPONENTS}
    associated = {name: _component(events, name, "associated") for name in COMPONENTS}
    if metocean is not None:
        _check_metocean(metocean, return_period_years, extreme)
    if isinstance(headings, (str, bytes)):
        raise ValueError("headings: expected a nonempty sequence")
    try:
        values = validate.finite_values("headings", headings)
    except (TypeError, ValueError) as exc:
        raise ValueError(str(exc)) from None
    if values.ndim != 1 or values.size == 0:
        raise ValueError("headings: expected a nonempty sequence")
    directions = [_direction(h, "headings") for h in values.tolist()]
    if len(set(directions)) != len(directions):
        raise ValueError("headings: duplicate values after wrapping")
    offsets = _alignment_offsets(alignments)
    cited = {}
    if alignment_rules is not None:
        try:
            expected = cited_alignments(rules, side=alignment_rules["side"])
            for label in offsets:
                if label not in expected["alignments"]:
                    continue
                basis = expected["bases"][label]
                bow = expected["wave_relative_to_bow_deg"][label]
                supplied_bow = validate.finite(
                    "alignment_rules.bow", alignment_rules["wave_relative_to_bow_deg"][label])
                if (supplied_bow != bow or alignment_rules["bases"][label] != basis
                        or alignment_rules["alignments"][label] != expected["alignments"][label]
                        or offsets[label] != expected["alignments"][label]):
                    raise ValueError(f"alignments.{label}: differs from {basis}")
                cited[label] = {"basis": basis, "bow": bow}
        except (KeyError, TypeError) as exc:
            raise ValueError("alignment_rules: expected the cited_alignments output") from exc

    def provenance(citation: Mapping[str, Any], label: str) -> dict[str, Any]:
        block = {
            "combination_basis": (f"{citation['designation']} "
                                  f"({citation['date']}) {citation['clause']}"),
            "return_period_check": check,
            "metocean_status": ("extremes cited; associated caller-supplied"
                                if metocean is not None else "caller-supplied"),
            "alignment_status": "cited" if label in cited else "caller-supplied",
        }
        if label in cited:
            block["alignment_basis"] = cited[label]["basis"]
            block["wave_relative_to_bow_deg"] = cited[label]["bow"]
        if metocean is not None:
            block["metocean"] = copy.deepcopy(dict(metocean))
        return block

    cases = []
    for rule in rules["combination_rules"]:
        citation = rules["citations"][rule["citation_id"]]
        for heading in directions:
            for label, offset in offsets.items():
                environment = {}
                for name in COMPONENTS:
                    values = extreme[name] if name == rule["governing"] else associated[name]
                    shift = 0.0 if name == "wave" else offset[f"{name}_deg"]
                    environment[name] = {**values,
                                         "direction_deg": _direction(heading + shift, name)}
                load_case = {"return_period_years": return_period_years,
                             "governing": rule["governing"], "heading_deg": heading,
                             "alignment": label, "combination_rule": rule["id"]}
                cases.append(_load_case(basis_id, load_case, environment,
                                        provenance(citation, label)))
    return cases


def write_case_specs(cases: Sequence[Mapping[str, Any]], directory: str | Path) -> list[Path]:
    """Write new YAML files by case id.

    Duplicate paths in the batch raise ValueError before any writes.
    Existing files raise FileExistsError and are never overwritten.
    """
    root = Path(directory)
    paths = [root / f"{case['case_id']}.yml" for case in cases]
    if len(set(paths)) != len(paths):
        raise ValueError("duplicate case output path")
    root.mkdir(parents=True, exist_ok=True)
    for path, case in zip(paths, cases):
        content = yaml.safe_dump(json.loads(json.dumps(case)), sort_keys=False)
        with path.open("x", encoding="utf-8") as stream:
            stream.write(content)
    return paths


# Neutral case-spec keys each component fills, from the load case's keys.
_SPEC_KEYS = {
    "wave": {"hs_m": "hs_m", "tp_s": "tp_s", "heading_deg": "direction_deg"},
    "wind": {"speed_m_s": "speed_m_s", "heading_deg": "direction_deg"},
    "current": {"surface_speed_m_s": "speed_m_s", "heading_deg": "direction_deg"},
}
# Domain of each load-case value (digitalmodel.common.validate); a direction is
# then wrapped to [0, 360). A spectral peak period of zero has no spectrum.
_CASE_DOMAIN = {"hs_m": validate.non_negative, "tp_s": validate.positive,
                "speed_m_s": validate.non_negative, "direction_deg": validate.finite}
# Keys of a base wave that would give a second height or period.
_WAVE_CLASH = ("height_m", "period_s", "tz_s")
_LOAD_CASE_PARAMETER = "environmental_load_case"


def _case_value(case: Mapping[str, Any], name: str, key: str, where: str) -> float:
    """One load-case value, checked against its domain, as a Python float."""
    path = f"{where}.environment.{name}.{key}"
    environment = case.get("environment")
    if not isinstance(environment, Mapping) or name not in environment:
        raise CaseSpecError(f"{path}: missing")
    component = environment[name]
    if not isinstance(component, Mapping) or key not in component:
        raise CaseSpecError(f"{path}: missing")
    value = component[key]
    try:
        number = _CASE_DOMAIN[key](path, value)
    except (TypeError, ValueError) as exc:
        raise CaseSpecError(str(exc)) from None
    return _direction(number, path) if key == "direction_deg" else number


def _check_profile(environment: Mapping[str, Any]) -> None:
    """Refuse a base current profile whose first point is not depth 0, factor 1.

    The profile is ``[[depth_m, factor], ...]`` with the factor a fraction of the
    surface speed; the load case's one current speed is that surface speed, so
    the profile must give it at depth 0. Without a profile the generator's
    default ``[[0, 1.0]]`` applies.
    """
    current = environment.get("current", {})
    if "profile" not in current:
        return
    where = "environment.current.profile"
    profile = current["profile"]
    if isinstance(profile, (str, bytes)) or profile is None:
        raise CaseSpecError(f"{where}: expected [[depth_m, factor], ...]")
    try:
        rows = validate.non_negative_values(where, profile)
    except ValueError as exc:
        raise CaseSpecError(f"{where}: expected finite non-negative "
                            f"[[depth_m, factor], ...] ({exc})") from None
    if rows.ndim != 2 or rows.shape[0] < 1 or rows.shape[1] != 2:
        raise CaseSpecError(f"{where}: expected [[depth_m, factor], ...]")
    if rows[0, 0] != 0.0 or rows[0, 1] != 1.0:
        raise CaseSpecError(
            f"{where}: the first point must be depth 0 with factor 1 (the load case's "
            f"current speed is the surface speed), got {rows[0].tolist()}")


def to_case_specs(
    load_cases: Sequence[Mapping[str, Any]], base: Mapping[str, Any]
) -> list[dict[str, Any]]:
    """Put each load case into a copy of a solver-neutral base case spec.

    The base gives the structure, line types, soil, analysis and the parts of
    the environment the load case does not: water depth, seabed, the wave
    ``theory`` (required, a nonempty name; Hs and Tp suit a spectral theory)
    and its other parameters, and the current ``profile``. A base value the
    load case would set (the keys of ``_SPEC_KEYS``, a second wave height or
    period, a ``load_case`` key or ``parameters.environmental_load_case``) is
    refused, not overwritten.

    Accepted domain, each value checked with ``digitalmodel.common.validate``
    (booleans, NaN, infinities, None, complex, masked, time and text values
    are refused; NumPy integers and floats are taken as Python floats):

    * ``load_cases``: a nonempty sequence (not a mapping or text) of mappings,
      each with ``case_id`` (a nonempty string, unique in the list),
      ``load_case`` (a mapping), ``provenance`` and ``environment`` with
      ``wave`` (``hs_m`` >= 0, ``tp_s`` > 0), ``wind`` and ``current``
      (``speed_m_s`` >= 0), each with a finite ``direction_deg``, wrapped to
      [0, 360);
    * ``base``: a valid case spec; a current ``profile``, when given, is a
      list of finite non-negative ``[depth_m, factor]`` rows whose first row
      is ``[0, 1]``, so the load case's current speed is the surface speed.

    Each spec gets ``case_id`` = base id + load-case id, ``parameters`` = the
    base's ``parameters`` (a ``full_factorial`` record, for example) plus
    ``environmental_load_case``, and the load case's keys and provenance
    under ``load_case``.

    Raises:
        CaseSpecError: invalid base or load case, a value outside its domain,
            a duplicate load case or a base value the load case would set.
        ValueError: no load cases.
    """
    validate_case_spec(base)
    if load_cases is None or (isinstance(load_cases, Sequence) and not
                              isinstance(load_cases, (str, bytes)) and not load_cases):
        raise ValueError("load_cases: expected a nonempty sequence")
    if isinstance(load_cases, (str, bytes, Mapping)) or not isinstance(load_cases, Sequence):
        raise CaseSpecError("load_cases: expected a sequence of load-case mappings")
    environment = base["environment"]
    wave = environment.get("wave", {})
    if (not isinstance(wave, Mapping) or not isinstance(wave.get("theory"), str)
            or not wave["theory"].strip()):
        raise CaseSpecError("environment.wave.theory: the base must name the wave theory")
    for name, keys in _SPEC_KEYS.items():
        section = environment.get(name, {})
        if not isinstance(section, Mapping):
            raise CaseSpecError(f"environment.{name}: expected a mapping")
        clash = [k for k in (*keys, *(_WAVE_CLASH if name == "wave" else ())) if k in section]
        if clash:
            raise CaseSpecError(f"environment.{name}.{clash[0]}: set by the load case; "
                                "remove it from the base")
    _check_profile(environment)
    parameters = base.get("parameters", {})
    if _LOAD_CASE_PARAMETER in parameters:
        raise CaseSpecError(f"parameters.{_LOAD_CASE_PARAMETER}: set by the load case; "
                            "remove it from the base")
    specs = []
    seen: set[str] = set()
    for index, case in enumerate(load_cases):
        where = f"load_cases.{index}"
        if not isinstance(case, Mapping):
            raise CaseSpecError(f"{where}: expected a load-case mapping")
        for key in ("case_id", "load_case", "environment", "provenance"):
            if key not in case:
                raise CaseSpecError(f"{where}.{key}: missing")
        if not isinstance(case["case_id"], str) or not case["case_id"].strip():
            raise CaseSpecError(f"{where}.case_id: expected a nonempty string")
        if case["case_id"] in seen:
            raise CaseSpecError(f"{where}.case_id: duplicate load case {case['case_id']}")
        seen.add(case["case_id"])
        if not isinstance(case["load_case"], Mapping):
            raise CaseSpecError(f"{where}.load_case: expected a mapping")
        values = {name: {key: _case_value(case, name, source, where)
                         for key, source in keys.items()}
                  for name, keys in _SPEC_KEYS.items()}
        clash = sorted(set(case["load_case"]) & set(base["load_case"]))
        if clash or "provenance" in base["load_case"]:
            key = clash[0] if clash else "provenance"
            raise CaseSpecError(f"load_case.{key}: set by the load case; remove it from the base")
        provenance = case["provenance"]
        if isinstance(provenance, Mapping) and "metocean" in provenance:
            regional = provenance["metocean"]
            if (not isinstance(regional, Mapping)
                    or regional.get("water_depth_m") != environment.get("water_depth_m")):
                raise CaseSpecError(f"{where}: regional water_depth_m differs from base")
        spec = copy.deepcopy(dict(base))
        for name in _SPEC_KEYS:
            spec["environment"][name] = {**spec["environment"].get(name, {}), **values[name]}
        spec["load_case"].update(copy.deepcopy(dict(case["load_case"])))
        spec["load_case"]["provenance"] = copy.deepcopy(case["provenance"])
        spec["case_id"] = f"{base['case_id']}-{case['case_id']}"
        spec["parameters"] = {**copy.deepcopy(dict(parameters)),
                              _LOAD_CASE_PARAMETER: case["case_id"]}
        validate_case_spec(spec)
        specs.append(spec)
    return specs


def _gulf_observations(region_id: str, hours: Sequence[datetime], depth: float) -> tuple:
    """Resolve the station and keep WVHT, DPD and MWD from the same hourly record."""
    from digitalmodel.data_systems import wave_scatter as ws

    series = {
        "ndbc-42040-2019-2023": (ws.NDBC_42040_2019_2023, ws.NDBC_42040_2019_2023_MWD),
        "ndbc-42001-2019-2023": (ws.NDBC_42001_2019_2023, ws.NDBC_42001_2019_2023_MWD),
        "ndbc-42002-2019-2023": (ws.NDBC_42002_2019_2023, ws.NDBC_42002_2019_2023_MWD),
    }
    if not isinstance(region_id, str):
        raise ValueError("region_id: expected a Gulf buoy region")
    region = load_regional_metocean().regions.get(region_id)
    refs = region["scatter_diagrams"] if region else []
    if len(refs) != 1 or refs[0]["record_id"] not in series:
        raise ValueError(f"region_id: {region_id!r} Gulf hourly observations not established")
    row = ws.scatter_row(refs[0]["record_id"])
    if depth != row["station"]["water_depth_m"]:
        raise ValueError(f"water_depth_m: transfer from {row['station']['water_depth_m']} m "
                         f"to {depth} m not established")
    waves, directions = series[row["id"]]
    requested = set(hours)
    found = {}
    for wave, direction in zip(ws.read_hourly(waves), ws.read_hourly_direction(directions),
                               strict=True):
        hour = wave["time_utc"]
        if hour != direction["time_utc"]:
            raise ValueError("MWD and WVHT observation hours differ")
        if hour not in requested:
            continue
        if hour in found:
            raise ValueError(f"duplicate observation at {hour}")
        # NDBC stdmet uses 99 for missing WVHT and DPD. See
        # scripts/data/ndbc_stdmet_wave_hourly.py, read_records.
        try:
            hs = validate.in_range("WVHT", wave["hs_m"], 0, 99, high_inclusive=False)
            period = validate.in_range("DPD", wave["tp_s"], 0, 99, low_inclusive=False,
                                       high_inclusive=False)
            mwd = validate.in_range("MWD", direction["mwd_deg"], 0, 360)
        except (TypeError, ValueError) as exc:
            raise ValueError(f"{row['id']} at {hour} not established: {exc}") from None
        found[hour] = (hs, period, mwd)
    if missing := requested.difference(found):
        raise ValueError(f"{row['id']} at {min(missing)} not established")
    return row, found


# Hourly WSPD and WDIR of the same yearly files, built by
# scripts/data/ndbc_stdmet_wind_hourly.py (data/regional_metocean/sources.yml).
_GULF_WIND = {"ndbc-42040-2019-2023": ("ndbc_42040_2019_2023_wind_hourly.csv.gz",
                                       "ndbc_42040_stdmet_2019_2023_wind")}


def _gulf_wind(record_id: str, hours: Sequence[datetime]) -> tuple[str, dict]:
    """Observed (WSPD m/s, WDIR deg from true north) of each requested hour.

    An hour with no speed, or with no WDIR (calm or missing), is refused.
    """
    if record_id not in _GULF_WIND:
        raise ValueError(f"observed_wind: {record_id} hourly wind not established")
    name, citation_id = _GULF_WIND[record_id]
    requested = set(hours)
    found = {stamp: (speed, bearing) for stamp, speed, bearing in
             _hourly_wind(REGIONAL_DIR / name) if stamp in requested}
    for hour in sorted(requested):
        if found.get(hour, (None, None))[1] is None:
            raise ValueError(f"{record_id} WSPD and WDIR at {hour} not established")
    return citation_id, found


_GULF_FIRST_YEAR = 2019  # first yearly stdmet file read by the Gulf hourly extracts


def _source_files(station: str, hour: datetime) -> str:
    """Yearly NDBC stdmet file(s) that may hold the record of an extract hour.

    ``hour`` is a whole UTC hour already checked by
    :func:`generate_operational_case_specs`. The extract keeps the record nearest
    the hour within 30 minutes (scripts/data/ndbc_stdmet_wave_hourly.py) but not
    the record time. Only at 00 UTC on 1 January can that record lie in the
    previous year's file (for example 42001 at 2020-01-01 00Z is the 2019-12-31
    23:40 record of 42001h2019), so both files are named there, except in the
    first year, whose previous file was not read.
    """
    years = [hour.year]
    if (hour.month, hour.day, hour.hour) == (1, 1, 0) and hour.year > _GULF_FIRST_YEAR:
        years.insert(0, hour.year - 1)
    return " or ".join(f"{station}h{year}" for year in years)


def generate_operational_case_specs(
    region_id: str,
    base: Mapping[str, Any],
    *,
    hours_utc: Sequence[datetime],
    wind_speed_m_s: float | None = None,
    surface_current_m_s: float,
    alignments: Mapping[str, Mapping[str, float]],
    observed_wind: bool = False,
) -> list[dict[str, Any]]:
    """Generate one operational spec per requested Gulf buoy hour and alignment.

    Use the NDBC 42040, 42001 or 42002 point region and a :func:`to_case_specs`
    base at the station depth. Each UTC datetime must be a distinct whole hour
    in January-March 2019-2023. This assumed non-hurricane window has no tracks
    in the filtered NOAA HURDAT2 series (dplyr v1.2.0, data-raw/storms.csv).
    Storm classification at the station and operating limits are not established.

    Wind and surface current speeds are finite non-negative m/s. Alignment
    offsets (wind_deg, current_deg) are signed degrees in [-360, 360] measured
    counterclockwise from wave travel. All three headings are
    directions of travel counterclockwise from east. NDBC MWD is a bearing
    *from* true north clockwise, so travel is (90 - MWD + 180) modulo 360.
    With ``observed_wind=True`` (NDBC 42040 only) the wind is the buoy's WSPD
    and WDIR at the same extract hour instead: ``wind_speed_m_s`` must be None
    and each alignment holds only ``current_deg``. That wind is the record
    nearest the hour within 30 minutes, possibly a different 10-minute record
    from the wave's; an 8-minute mean at the 4.1 m anemometer, not converted to
    another height or averaging period. An hour without WSPD or WDIR is refused.
    The DPD to spectral Tp mapping is assumed. No gaps are filled. The
    provenance locator names the yearly NDBC file of the hour, and at 00 UTC on
    1 January both that file and the previous year's, because the nearest
    record within 30 minutes may be at 23:30-23:59 the evening before.
    """
    if not isinstance(hours_utc, Sequence) or isinstance(hours_utc, (str, bytes)) or not hours_utc:
        raise ValueError("hours_utc: expected a nonempty sequence of UTC hours")
    for hour in hours_utc:
        try:
            offset = hour.utcoffset() if isinstance(hour, datetime) else None
        except ValueError:  # pandas NaT is a datetime without an offset
            offset = None
        if (offset != timedelta(0)
                or hour.minute or hour.second or hour.microsecond
                or not 2019 <= hour.year <= 2023 or hour.month > 3):
            raise ValueError("hours_utc: expected whole UTC hours in January-March 2019-2023")
    if len(set(hours_utc)) != len(hours_utc):
        raise ValueError("hours_utc: duplicate hour")
    if type(observed_wind) is not bool:
        raise ValueError("observed_wind: expected True or False")
    if observed_wind and wind_speed_m_s is not None:
        raise ValueError("wind_speed_m_s: must be None with observed_wind")
    wind = None if observed_wind else _magnitude(wind_speed_m_s, "wind_speed_m_s")
    current = _magnitude(surface_current_m_s, "surface_current_m_s")
    offsets = _alignment_offsets(alignments, single_turn=True, keys=(
        ("current_deg",) if observed_wind else ("wind_deg", "current_deg")))
    validate_case_spec(base)
    for key in ("return_period_years", "return_period_check", "governing",
                "combination_rule", "status", "passed"):
        if key in base["load_case"]:
            raise CaseSpecError(f"load_case.{key}: remove from operational base")
    depth = _magnitude(base["environment"].get("water_depth_m"), "water_depth_m")
    row, observations = _gulf_observations(region_id, hours_utc, depth)
    if observed_wind:
        wind_citation, winds = _gulf_wind(row["id"], hours_utc)
    cases = []
    for hour in hours_utc:
        hs, period, mwd = observations[hour]
        heading = _direction(270 - mwd, "wave")
        stamp = hour.strftime("%Y-%m-%dT%H:00:00Z")
        if observed_wind:
            speed, wdir = winds[hour]
        for label, offset in offsets.items():
            load_case = {"regime": "operational", "region": region_id, "hour_utc": stamp,
                         "heading_deg": heading, "alignment": label}
            environment = {
                "wave": {"hs_m": hs, "tp_s": period, "direction_deg": heading},
                "wind": {"speed_m_s": speed, "direction_deg": _direction(270 - wdir, "wind")}
                if observed_wind else
                {"speed_m_s": wind,
                 "direction_deg": _direction(heading + offset["wind_deg"], "wind")},
                "current": {"speed_m_s": current,
                            "direction_deg": _direction(heading + offset["current_deg"], "current")},
            }
            provenance = {
                "citation_id": row["citation_id"],
                "citation": f"{row['citation']['publisher']}, {row['citation']['revision']}",
                "locator": f"{_source_files(row['station']['publisher_id'], hour)} WVHT, DPD, MWD "
                           f"at hourly extract {stamp}",
                "station_depth_m": depth, "mwd_from_true_north_deg": mwd,
                "headings": "travel counterclockwise from east",
                "wave_period": "assumed Tp = DPD",
                "combination_basis": "assumed wind, current and offsets from caller",
                "storm_status": "assumed non-hurricane (Jan-Mar, dplyr v1.2.0 storms.csv)",
                "return_period_check": "not evaluated",
            }
            if observed_wind:
                provenance["combination_basis"] = (
                    "observed wind; assumed current and current offsets from caller")
                provenance["wind"] = {
                    "citation_id": wind_citation,
                    "locator": f"{_source_files(row['station']['publisher_id'], hour)} "
                               f"WSPD, WDIR at hourly wind extract {stamp}",
                    "wdir_from_true_north_deg": wdir,
                    "basis": "8-minute mean at 4.1 m anemometer height, not converted",
                }
            cases.append(_load_case(row["id"], load_case, environment, provenance))
    basis = {**base["basis"], "status": "synthetic", "statement": (
        f"{row['id']} hourly waves with "
        f"{'observed wind and assumed current' if observed_wind else 'assumed wind and current'}. "
        f"Base: {base['basis']['statement']}")}
    environment = {**base["environment"], "water_depth_m": depth}
    return to_case_specs(cases, {**base, "basis": basis, "environment": environment})
