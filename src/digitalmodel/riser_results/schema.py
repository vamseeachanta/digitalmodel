# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Shared structural and semantic checks for strength and fatigue exchange files."""

from __future__ import annotations

import json
import math
import re
from datetime import datetime
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common.validate import finite, finite_values, in_range, non_negative, positive

Document = dict[str, Any]

FAT80_HOST, FAT80_RECORD = "strathprints.strath.ac.uk", "52862"
_FAT80_DOI = "10.1016/j.matdes.2015.04.046"
_FAT80_CLASS = re.compile(r"FAT[\W_]*(?:class[\W_]*)?80(?!\d)", re.IGNORECASE)
_FAT80_PAPER = re.compile(
    rf"(?:{re.escape(FAT80_HOST)}/(?:id/eprint/)?{FAT80_RECORD}"
    rf"|(?<!\d){re.escape(_FAT80_DOI)})(?!\d)",
    re.IGNORECASE,
)
SN_SOURCE = f"https://{FAT80_HOST}/{FAT80_RECORD}/ section 3.2.1 / Figure 16"
FAT80_NAME = "FAT80 single-slope screening benchmark"
FAT80_SLOPE = 3.0
FAT80_INTERCEPT = 2_000_000 * 80.0**FAT80_SLOPE


def number(value: Any, label: str, minimum: float | None = None) -> float:
    """Accept a finite real scalar with an optional finite inclusive minimum."""
    try:
        result = finite(label, value)
        if minimum is not None and result < finite("minimum", minimum):
            raise ValueError
    except TypeError:
        raise ValueError(f"{label}: expected a number") from None
    except ValueError:
        raise ValueError(f"{label}: invalid numeric value") from None
    return result


def text(value: Any, label: str) -> str:
    """Require nonempty text."""
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{label}: expected nonempty text")
    return value


def vector(value: Any, label: str, size: int | None = None) -> list[float]:
    """Accept a nonempty 1-D sequence of finite reals and optional positive integer size."""
    if not isinstance(value, (list, tuple, np.ndarray)):
        raise ValueError(f"{label}: expected a nonempty array")
    try:
        values = finite_values(label, value)
    except (ValueError, np.ma.MaskError) as error:
        raise ValueError(f"{label}: expected a number at each array position") from error
    if values.ndim != 1 or not values.size:
        raise ValueError(f"{label}: expected a nonempty array")
    if size is not None and len(values) != number(size, "size", 1):
        raise ValueError(f"{label}: array length mismatch")
    return values.tolist()


def _keys(value: Any, required: tuple[str, ...], label: str) -> None:
    if not isinstance(value, dict) or any(key not in value for key in required):
        raise ValueError(f"{label}: missing required fields")


def _finite_tree(value: Any) -> None:
    if isinstance(value, dict):
        for item in value.values():
            _finite_tree(item)
    elif isinstance(value, (list, tuple)):
        for item in value:
            _finite_tree(item)
    elif isinstance(value, float) and not math.isfinite(value):
        raise ValueError("nonfinite JSON number")


def _validate_run(run: Document) -> None:
    _keys(run, ("input_sha256", "result_file", "date"), "run")
    if not re.fullmatch(r"[a-f0-9]{64}", text(run["input_sha256"], "input_sha256")):
        raise ValueError("input_sha256: expected a SHA-256 digest")
    filename = text(run["result_file"], "result_file")
    if "/" in filename or "\\" in filename or filename in {".", ".."}:
        raise ValueError("result_file: expected a basename")
    date = text(run["date"], "date")
    if not re.fullmatch(r"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(?:\.\d+)?(?:Z|[+-]\d{2}:\d{2})", date):
        raise ValueError("date: expected an RFC3339 timestamp")
    datetime.fromisoformat(date.replace("Z", "+00:00"))


def _stress_zone(arcs: list[float], low: float, high: float) -> list[float]:
    """Include both bounding stress stations when contact is between stations."""
    if not arcs[0] <= low <= high <= arcs[-1]:
        raise ValueError("touchdown outside stress grid")
    left = max(s for s in arcs if s <= low)
    right = min(s for s in arcs if s >= high)
    return [s for s in arcs if left <= s <= right]


_CASE_FACTORS = {"functional": 1.0, "extreme": 1.2}


def _strength(doc: Document) -> None:
    """Check a static or dynamic strength record on increasing stations from zero."""
    _keys(doc, ("analysis_type", "software", "load_case", "arc_length_m", "effective_tension_kN",
                "bending_moment_kNm", "von_mises_stress_MPa", "envelopes",
                "von_mises_utilisation", "utilisation_method",
                "max_utilisation", "touchdown", "top_angle_deg", "hang_off_tension_kN"), "strength")
    _keys(doc["software"], ("name", "version"), "software")
    for key in ("name", "version"):
        text(doc["software"][key], f"software.{key}")
    _keys(doc["load_case"], ("id", "wave", "current", "offset"), "load_case")
    text(doc["load_case"]["id"], "load_case.id")
    number(doc["load_case"]["offset"], "offset")
    arcs = vector(doc["arc_length_m"], "arc_length_m")
    if arcs[0] != 0 or any(b <= a for a, b in zip(arcs, arcs[1:])):
        raise ValueError("arc_length_m: expected increasing stations from hang-off zero")
    for key in ("effective_tension_kN", "bending_moment_kNm"):
        vector(doc[key], key, len(arcs))
    util = vector(doc["von_mises_utilisation"], "von_mises_utilisation", len(arcs))
    for value in util:
        number(value, "utilisation", 0)
    method = doc["utilisation_method"]
    _keys(method, ("name", "source", "allowable_MPa"), "utilisation_method")
    text(method["name"], "method.name")
    text(method["source"], "method.source")
    allowable = number(method["allowable_MPa"], "allowable_MPa", 0)
    if allowable == 0:
        raise ValueError("allowable_MPa: must be positive")
    factor = _CASE_FACTORS.get(method["load_condition"])
    smys = number(method["smys_MPa"], "smys_MPa", 0)
    if (factor is None or number(method["design_case_factor"], "design_case_factor") != factor
            or number(method["basic_factor"], "basic_factor") != 2 / 3
            or not math.isclose(allowable, smys * (2 / 3) * factor)):
        raise ValueError("allowable_MPa: inconsistent screening factors or SMYS")
    stresses = vector(doc["von_mises_stress_MPa"], "von_mises_stress_MPa", len(arcs))
    for stress, utilisation in zip(stresses, util):
        number(stress, "equivalent stress", 0)
        if not math.isclose(utilisation, stress / allowable, rel_tol=1e-9, abs_tol=0):
            raise ValueError("utilisation: inconsistent equivalent stress / allowable")
    peak = doc["max_utilisation"]
    _keys(peak, ("value", "arc_length_m", "location"), "max_utilisation")
    arc = number(peak["arc_length_m"], "peak arc")
    text(peak["location"], "location")
    if arc not in arcs or not math.isclose(number(peak["value"], "peak value"), max(util)):
        raise ValueError("max_utilisation: inconsistent peak")
    if not math.isclose(peak["value"], util[arcs.index(arc)]):
        raise ValueError("max_utilisation: inconsistent station")
    touchdown = doc["touchdown"]
    # Pre-node exports used stress stations as contact bounds. They cannot
    # establish which stations to sample, even with matching input digests.
    _keys(touchdown, ("contact_arc_m", "dynamic_arc_min_m", "dynamic_arc_max_m",
                      "arc_length_m", "utilisation", "stress_range_arc_m",
                      "stress_range_MPa", "fibre_deg"), "touchdown")
    if doc["analysis_type"] not in {"static", "dynamic"}:
        raise ValueError("analysis_type must be static or dynamic")
    static = doc["analysis_type"] == "static"
    if static:
        low_arc = high_arc = number(touchdown["contact_arc_m"], "touchdown contact", 0)
        if any(touchdown[k] is not None for k in ("dynamic_arc_min_m", "dynamic_arc_max_m",
                                                  "stress_range_arc_m", "stress_range_MPa", "fibre_deg")):
            raise ValueError("static touchdown: dynamic quantities must be null")
    else:
        if touchdown["contact_arc_m"] is not None:
            raise ValueError("dynamic touchdown: static contact must be null")
        low_arc = number(touchdown["dynamic_arc_min_m"], "minimum touchdown", 0)
        high_arc = number(touchdown["dynamic_arc_max_m"], "maximum touchdown", 0)
    zone = _stress_zone(arcs, low_arc, high_arc)
    td_arc = number(touchdown["arc_length_m"], "touchdown arc")
    by_arc = dict(zip(arcs, util))
    if td_arc != max(zone, key=by_arc.__getitem__) or not math.isclose(
            number(touchdown["utilisation"], "touchdown utilisation", 0), by_arc[td_arc]):
        raise ValueError("touchdown: inconsistent governing station or utilisation")
    location = "hang_off" if arc == 0 else ("touchdown" if arc in zone else "span")
    if peak["location"] != location:
        raise ValueError("max_utilisation: inconsistent location relative to touchdown")
    if not static:
        if number(touchdown["stress_range_arc_m"], "touchdown range station") not in zone:
            raise ValueError("touchdown range station outside contact zone")
        if number(touchdown["fibre_deg"], "touchdown fibre", 0) >= 360:
            raise ValueError("touchdown fibre must be in [0,360)")
        if touchdown["stress_range_MPa"] is None:
            raise ValueError("touchdown range: missing dynamic value")
        number(touchdown["stress_range_MPa"], "touchdown range", 0)
    for field in ("effective_tension_kN", "bending_moment_kNm", "von_mises_stress_MPa"):
        envelope = doc["envelopes"][field]
        _keys(envelope, ("static", "min", "max"), "envelope")
        static_values = vector(envelope["static"], "static envelope", len(arcs))
        if static:
            if envelope["min"] is not None or envelope["max"] is not None:
                raise ValueError("static envelope: dynamic values must be null")
            governing = static_values
        else:
            low = vector(envelope["min"], "minimum envelope", len(arcs))
            high = vector(envelope["max"], "maximum envelope", len(arcs))
            if any(a > b for a, b in zip(low, high)):
                raise ValueError("envelope: inverted range")
            governing = [max(a, b) for a, b in zip(static_values, high)]
        if field != "von_mises_stress_MPa":
            summary = static_values if static else high
            if any(not math.isclose(a, b) for a, b in zip(doc[field], summary)):
                raise ValueError(f"{field}: inconsistent load envelope")
        else:
            for values in envelope.values():
                if values is not None:
                    for value in values:
                        number(value, "equivalent stress envelope", 0)
            if any(not math.isclose(a, b, rel_tol=1e-9, abs_tol=0)
                   for a, b in zip(stresses, governing)):
                raise ValueError("equivalent stress: inconsistent governing envelope")
    angles = doc["top_angle_deg"]
    _keys(angles, ("static", "dynamic_min", "dynamic_max"), "top_angle_deg")
    number(angles["static"], "static angle", 0)
    tension = doc["hang_off_tension_kN"]
    _keys(tension, ("static", "dynamic_max"), "hang_off_tension_kN")
    env = doc["envelopes"]["effective_tension_kN"]
    if not math.isclose(number(tension["static"], "static tension"), env["static"][0]):
        raise ValueError("hang-off tension differs from static envelope")
    if static:
        if any(v is not None for v in (angles["dynamic_min"], angles["dynamic_max"], tension["dynamic_max"])):
            raise ValueError("static result: dynamic quantities must be null")
    else:
        low = number(angles["dynamic_min"], "minimum angle", 0)
        high = number(angles["dynamic_max"], "maximum angle", 0)
        if high < low:
            raise ValueError("angle: inverted dynamic range")
        if not math.isclose(number(tension["dynamic_max"], "maximum tension"), env["max"][0]):
            raise ValueError("hang-off tension differs from maximum envelope")


def _fatigue(doc: Document) -> None:
    """Check a single-sea fatigue document with both hot-spot regions.

    Numeric fields must be finite real scalars. Durations, peak period and
    SCFs are positive. Direction is in [0, 360), occurrence in [0, 1].
    Heights, arc lengths, ranges, counts and damage are nonnegative.
    Life is reciprocal damage, or null for zero damage.
    S-N curves require a nonblank name and source, finite log10(a) and
    positive slope, intercept and thickness factor. FAT80 or FAT class 80
    in the name or source fixes the slope and intercept, as does the DOI
    or Strathprints record in the source. Longer numbers are distinct.
    """
    _keys(doc, ("sea_state", "hot_spots", "sn_curve", "damage_per_year", "life_years",
                "duration_s", "annual_hours_basis"), "fatigue")
    sea = doc["sea_state"]
    _keys(sea, ("id", "Hs_m", "Tp_s", "direction_deg", "occurrence"), "sea_state")
    if not re.fullmatch(r"[A-Za-z0-9_-]+", text(sea["id"], "sea_state.id")):
        raise ValueError("sea_state.id: invalid identifier")
    non_negative("Hs_m", sea["Hs_m"])
    positive("Tp_s", sea["Tp_s"])
    in_range("direction_deg", sea["direction_deg"], 0, 360, high_inclusive=False)
    occurrence = in_range("occurrence", sea["occurrence"], 0, 1)
    duration = positive("duration_s", doc["duration_s"])
    annual_hours = positive("annual_hours_basis", doc["annual_hours_basis"])
    year_multiplier = non_negative("annual multiplier", annual_hours * 3600 / duration * occurrence)
    curve = doc["sn_curve"]
    _keys(curve, ("name", "source", "m", "log_a", "thickness_correction"), "sn_curve")
    curve_name = text(curve["name"], "sn_curve.name")
    source = text(curve["source"], "sn_curve.source")
    slope = positive("slope", curve["m"])
    intercept = positive("S-N intercept", 10 ** finite("log_a", curve["log_a"]))
    is_fat80 = (
        _FAT80_CLASS.search(curve_name)
        or _FAT80_CLASS.search(source)
        or _FAT80_PAPER.search(source)
    )
    if is_fat80 and (slope != FAT80_SLOPE or not math.isclose(intercept, FAT80_INTERCEPT)):
        raise ValueError("FAT80: inconsistent slope or intercept")
    thickness = positive("thickness correction", curve["thickness_correction"])
    hot_spots = doc["hot_spots"]
    if not isinstance(hot_spots, list) or not hot_spots:
        raise ValueError("hot_spots: expected nonempty array")
    names = set()
    identities = set()
    damages = []
    for hot in hot_spots:
        _keys(hot, ("name", "arc_length_m", "cycles_per_year", "scf",
                    "range_histogram", "damage_per_year"), "hot_spot")
        name = hot["name"]
        if name not in {"touchdown", "hang_off"}:
            raise ValueError("hot_spot: unexpected name")
        names.add(name)
        arc = non_negative("hot_spot arc", hot["arc_length_m"])
        identity = (name, arc, finite("fibre", hot.get("fibre_deg", 0)))
        if identity in identities:
            raise ValueError("hot_spots: duplicate station/fibre")
        identities.add(identity)
        annual_cycles = non_negative("annual cycles", hot["cycles_per_year"])
        scf = positive("scf", hot["scf"])
        if not isinstance(hot["range_histogram"], list):
            raise ValueError("histogram: expected array")
        cycles = []
        contributions = []
        largest = 0.0
        for row in hot["range_histogram"]:
            _keys(row, ("stress_range_MPa", "cycles"), "histogram")
            stress_range = non_negative("stress range", row["stress_range_MPa"])
            count = non_negative("cycle count", row["cycles"])
            if count > 0:
                largest = max(largest, stress_range)
            cycles.append(count)
            contributions.append(count * (stress_range * scf * thickness) ** slope / intercept)
        expected_cycles = non_negative("derived annual cycles", math.fsum(cycles) * year_multiplier)
        expected_damage = non_negative("derived station damage", math.fsum(contributions) * year_multiplier)
        if not math.isclose(annual_cycles, expected_cycles, rel_tol=1e-9, abs_tol=0):
            raise ValueError("annual cycles: inconsistent histogram or annualisation")
        if not math.isclose(non_negative("stress range", hot["stress_range_MPa"]), largest):
            raise ValueError("histogram maximum differs from recorded stress range")
        station_damage = non_negative("station damage", hot["damage_per_year"])
        if not math.isclose(station_damage, expected_damage, rel_tol=1e-9, abs_tol=0):
            raise ValueError("station damage: inconsistent histogram or S-N curve")
        damages.append(expected_damage)
    if names != {"touchdown", "hang_off"}:
        raise ValueError("hot_spots: both regions are required")
    damage = non_negative("damage_per_year", doc["damage_per_year"])
    if not math.isclose(damage, max(damages), rel_tol=1e-9, abs_tol=0):
        raise ValueError("damage_per_year: inconsistent governing station")
    life = doc["life_years"]
    if damage == 0:
        if life is not None:
            raise ValueError("life_years: zero damage requires null")
    elif life is None or not math.isclose(positive("life_years", life) * damage, 1):
        raise ValueError("life_years: inconsistent reciprocal damage")


def validate_document(doc: Document, kind: str) -> None:
    """Validate a shared exchange document, raising ValueError on any defect."""
    try:
        _keys(doc, ("case_id", "run"), kind)
        text(doc["case_id"], "case_id")
        _finite_tree(doc)
        _validate_run(doc["run"])
        if kind == "strength":
            _strength(doc)
        elif kind == "fatigue":
            _fatigue(doc)
        else:
            raise ValueError("unknown document kind")
    except (TypeError, KeyError, IndexError, OverflowError) as error:
        raise ValueError(f"{kind}: invalid document structure") from error


def _unique_pairs(pairs: list[tuple[str, Any]]) -> Document:
    output: Document = {}
    for key, value in pairs:
        if key in output:
            raise ValueError("duplicate JSON key")
        output[key] = value
    return output


def _reject_constant(value: str) -> None:
    raise ValueError("nonfinite JSON constant")


def read_document(path: Path | str) -> Document:
    """Read JSON without accepting duplicate keys or nonfinite values."""
    doc = json.loads(Path(path).read_text(encoding="utf-8"),
                     object_pairs_hook=_unique_pairs, parse_constant=_reject_constant)
    if not isinstance(doc, dict):
        raise ValueError("expected a JSON object")
    _finite_tree(doc)
    return doc
