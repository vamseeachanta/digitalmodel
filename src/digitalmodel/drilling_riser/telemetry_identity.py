# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Offline offset-channel identity adapter for riser telemetry (#1621, slice 1).

Binds radial vessel-offset observations (metres) to one caller-supplied baseline
projection through an exact identity crosswalk: rig, host, loading condition,
configuration and case IDs with their hashes. Alias labels never substitute for
the exact tuple. Each observation becomes one diagnostic record:

* INVALID: malformed, unmatched or contradictory (all reason codes retained);
* STALE: valid but older than the explicit ``max_age_s`` (equal age is fresh);
* UNKNOWN: valid metadata but no offset measurement;
* MAPPED: matched and fresh; never a green, qualified or authenticated state.

Invalid takes precedence over stale, and stale over unknown. A duplicate
source/sequence key invalidates every record carrying it and the window. The
window digest covers the baseline, policy and sorted records, so it does not
depend on input order. No threshold, frame transform or unit conversion is
defaulted; the baseline and crosswalk are not authenticated here. The legacy
``parse_snapshots`` types each accepted offset and is not changed.
"""
from __future__ import annotations

import hashlib
import json
import math
import re
from datetime import datetime, timezone
from typing import Any

from .telemetry_inputs import parse_snapshots

_IDS = ("rig_id", "host_id", "loading_condition_id", "configuration_id", "case_id")
_HASHES = ("host_sha256", "loading_condition_sha256", "configuration_sha256", "case_sha256")
_TUPLE = _IDS + _HASHES
_META = ("source_id", "sequence", "event_time", "ingestion_time", "quality",
         "channel", "unit", "frame_contract_sha256")
_BASELINE = ("baseline_sha256", "operating_envelope_sha256", "operating_envelope_version")
_HEX = re.compile(r"[0-9a-f]{64}")


def _canonical(value: Any) -> bytes:
    return json.dumps(value, sort_keys=True, separators=(",", ":"),
                      ensure_ascii=False, allow_nan=False).encode("utf-8")


def _text(value: Any) -> bool:
    return isinstance(value, str) and bool(value.strip())


def _hex(value: Any) -> bool:
    return isinstance(value, str) and bool(_HEX.fullmatch(value))


def _time(value: Any) -> tuple[datetime | None, str | None]:
    if not isinstance(value, str):
        return None, "invalid_time"
    try:
        parsed = datetime.fromisoformat(value)
    except ValueError:
        return None, "invalid_time"
    if parsed.tzinfo is None:
        return None, "naive_time"
    return parsed.astimezone(timezone.utc), None


def _identity(entry: Any) -> tuple:
    if (not isinstance(entry, dict) or set(entry) != set(_TUPLE)
            or not all(_text(entry[k]) for k in _IDS) or not all(_hex(entry[k]) for k in _HASHES)):
        raise ValueError("crosswalk entries need exact non-blank IDs and lowercase SHA-256 hashes")
    return tuple(entry[k] for k in _TUPLE)


def _record(obs: Any, allowed: set, frame: str, now: datetime, max_age: float) -> dict:
    reasons: set[str] = set()
    raw = obs if isinstance(obs, dict) else {}
    if not isinstance(obs, dict):
        reasons.add("not_a_mapping")
    if set(raw) - set(_TUPLE + _META + ("vessel_offset_m",)):
        reasons.add("unknown_field")
    if any(k not in raw for k in _TUPLE + _META):
        reasons.add("missing_field")
    if tuple(raw.get(k) for k in _TUPLE) not in allowed:
        reasons.add("identity_not_in_crosswalk")
    if raw.get("channel") != "vessel_offset_m":
        reasons.add("unsupported_channel")
    if raw.get("unit") != "m":
        reasons.add("unsupported_unit")
    if raw.get("frame_contract_sha256") != frame:
        reasons.add("frame_mismatch")
    quality = raw.get("quality")
    if quality not in ("good", "bad"):
        reasons.add("invalid_quality")
    elif quality == "bad":
        reasons.add("bad_quality")
    sequence = raw.get("sequence")
    if type(sequence) is not int or sequence < 0:
        reasons.add("invalid_sequence")
    if not _text(raw.get("source_id")):
        reasons.add("invalid_source")
    event, event_error = _time(raw.get("event_time"))
    ingest, ingest_error = _time(raw.get("ingestion_time"))
    reasons.update(e for e in (event_error, ingest_error) if e)
    age = None
    if event and ingest:
        if event > ingest:
            reasons.add("event_after_ingestion")
        if ingest > now:
            reasons.add("ingestion_after_evaluation")
        age = (now - event).total_seconds()
        if age > max_age:
            reasons.add("stale")
    offset = raw.get("vessel_offset_m")
    if offset is None:
        reasons.add("missing_offset")
    elif (isinstance(offset, bool) or not isinstance(offset, (int, float))
          or not math.isfinite(offset) or offset < 0):
        reasons.add("invalid_offset")
        offset = None
    else:  # the one permitted record goes through the legacy parser unchanged
        offset = parse_snapshots([{"vessel_offset_m": offset}])[0].vessel_offset_m

    invalid = reasons - {"stale", "missing_offset"}
    status = ("INVALID" if invalid else "STALE" if "stale" in reasons
              else "UNKNOWN" if "missing_offset" in reasons else "MAPPED")
    input_digest = hashlib.sha256(json.dumps(
        obs, sort_keys=True, default=repr, allow_nan=True).encode("utf-8")).hexdigest()
    return {
        "status": status, "reasons": sorted(reasons),
        "identity": {k: raw[k] for k in _TUPLE} if "identity_not_in_crosswalk" not in reasons else None,
        "source_id": raw.get("source_id") if _text(raw.get("source_id")) else None,
        "sequence": sequence if "invalid_sequence" not in reasons else None,
        "event_time": event.isoformat() if event else None,
        "ingestion_time": ingest.isoformat() if ingest else None,
        "age_s": age, "vessel_offset_m": offset if status != "INVALID" else None,
        "input_sha256": input_digest,
    }


def map_offset_window(*, baseline: dict, crosswalk: list, frame_contract_sha256: str,
                      evaluation_time: str, max_age_s: float, observations: list) -> dict:
    """Map one window of offset observations; ValueError on an invalid policy."""
    if (not isinstance(baseline, dict) or set(baseline) != set(_BASELINE)
            or not _hex(baseline["baseline_sha256"]) or not _hex(baseline["operating_envelope_sha256"])
            or not _text(baseline["operating_envelope_version"])):
        raise ValueError("baseline needs two SHA-256 digests and an envelope version")
    if not _hex(frame_contract_sha256):
        raise ValueError("frame_contract_sha256 must be a lowercase SHA-256 digest")
    if (isinstance(max_age_s, bool) or not isinstance(max_age_s, (int, float))
            or not math.isfinite(max_age_s) or max_age_s < 0):
        raise ValueError("max_age_s must be a finite nonnegative number")
    now, error = _time(evaluation_time)
    if error:
        raise ValueError("evaluation_time must be a timezone-aware ISO time")
    if not isinstance(crosswalk, list) or not crosswalk:
        raise ValueError("crosswalk must be a nonempty list")
    allowed = [_identity(entry) for entry in crosswalk]
    if len(set(allowed)) != len(allowed):
        raise ValueError("crosswalk contains a duplicate identity tuple")

    records = [_record(o, set(allowed), frame_contract_sha256, now, max_age_s)
               for o in observations]
    keys = [(r["source_id"], r["sequence"]) for r in records if r["sequence"] is not None]
    duplicates = {k for k in keys if keys.count(k) > 1}
    for r in records:
        if (r["source_id"], r["sequence"]) in duplicates:
            r["reasons"] = sorted(set(r["reasons"]) | {"duplicate_sequence"})
            r["status"], r["vessel_offset_m"] = "INVALID", None
    records.sort(key=lambda r: (r["event_time"] or "", r["source_id"] or "",
                                -1 if r["sequence"] is None else r["sequence"], r["input_sha256"]))
    window = {
        "qualification": "synthetic_unverified", "baseline": dict(baseline),
        "policy": {"frame_contract_sha256": frame_contract_sha256,
                   "evaluation_time": now.isoformat(), "max_age_s": max_age_s,
                   "crosswalk": [dict(zip(_TUPLE, t)) for t in sorted(allowed)]},
        "window_status": "INVALID" if duplicates else "COMPLETE",
        "records": records,
    }
    window["window_sha256"] = hashlib.sha256(_canonical(window)).hexdigest()
    return window
