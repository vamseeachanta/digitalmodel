# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Interconnection queue screen from caller-supplied queue records.

The caller passes the queue entries it has read from a public ISO, RTO or FERC
queue export (one mapping per request). The screen selects the entries in the
same ``iso`` whose ``state`` or ``county`` equals ``state_or_county`` (case
ignored) and, by default, of the same ``resource_type``. Over that selection::

    active MW              = sum(mw) over status "active"
    withdrawal (exited)    = withdrawn / (withdrawn + operational)
    withdrawal (matched)   = withdrawn / matched entries
    study duration [days]  = agreement_date - queue_date, per entry with both
    median study duration  = median of those durations

With the caller's ``headroom_mw`` (hosting or transfer capacity at the point of
interconnection, from the caller's own study), include every active request
in the same ISO and state or county, regardless of resource type::

    remaining headroom = headroom_mw - active_mw_any_type
    flag               = "within headroom" if mw_requested <= remaining

These are this screen's definitions. They are not the definitions of any
published queue statistic, and the results are not comparable with a
published completion or withdrawal rate unless the caller's selection and
status mapping match that publication.

**No queue data is built in.** ``queue_basis`` (source file) and
``retrieval_date`` are returned as given and read ``not established`` when
the caller names none. Headroom requires a matching sample, complete active
capacities and a caller study. See ``read_lbnl_nyiso_queue`` for a public input.

Hand-check (the test pins it): two solar entries in one state reach an
agreement 366 and 730 days after entering the queue; the median is 548 days.
One of the two entries that have left the queue withdrew: 0.5.
"""

from __future__ import annotations

import hashlib
import re
from datetime import date
from io import BytesIO
from pathlib import Path
from statistics import median
from typing import Any, Mapping, Sequence

from digitalmodel.common import validate as _v

NOT_ESTABLISHED = "not established"

STATUSES = ("active", "withdrawn", "operational")

# LBNL, Interconnection Queue Dataset through 2025 (May 2026).
# Pin the inspected file so a partial export cannot understate active MW.
_LBNL_SHA256 = "794582d3281c6a305e9615fcfec3fae9dc85be2165216d33760b677e976a08b6"

SCREENING_NOTICE = (
    "Screening summary of the caller's own queue records. It is not a "
    "system impact study, a cost allocation or a queue position forecast."
)


def _text(name: str, value: object, *, optional: bool = False) -> str | None:
    if value is None and optional:
        return None
    if not isinstance(value, str) or not value.strip():
        raise TypeError(f"{name} must be non-empty text, got {value!r}")
    return value.strip()


def _iso_date(name: str, value: object) -> date:
    if not isinstance(value, str):
        raise TypeError(f"{name} must be an ISO date text YYYY-MM-DD, got {value!r}")
    value = value.strip()
    if not re.fullmatch(r"[0-9]{4}-[0-9]{2}-[0-9]{2}", value):
        raise ValueError(f"{name} must be an ISO date YYYY-MM-DD, got {value!r}")
    try:
        return date.fromisoformat(value)
    except ValueError as exc:
        raise ValueError(f"{name} must be an ISO date YYYY-MM-DD, got {value!r}") from exc


def read_lbnl_nyiso_queue(path: str | Path, *, retrieval_date: str) -> dict[str, Any]:
    """Read the NYISO region of LBNL_Ix_Queue_Data_File_thru2025.xlsx.

    Source: https://emp.lbl.gov/queues, May 2026, sheet 03 row 2 and
    sheet 04 rows 4–5, 9, 12–13, 16 and 24–30. NYISO includes requests
    outside NY. Keep each hybrid as one request under its combined type.
    In this region all secondary capacities are absent. Report only mw_1
    and withhold headroom for active hybrids. A blank ia_date contributes
    no duration. County selection uses the first listed county where known.

    Pass the returned mapping as **kwargs to interconnection_queue_screen.
    Use the caller's download date. The cover gives only the publication
    month, so 1 May is the assumed earliest retrieval date.
    """
    from openpyxl import load_workbook

    retrieved = _iso_date("retrieval_date", retrieval_date)
    if retrieved.isoformat() != retrieval_date or not date(2026, 5, 1) <= retrieved <= date.today():
        raise ValueError("retrieval_date must be YYYY-MM-DD from May 2026 through today")
    if not isinstance(path, (str, Path)) or not str(path).strip():
        raise ValueError("path must name the May 2026 LBNL workbook")
    source = Path(path)
    content = source.read_bytes()
    if hashlib.sha256(content).hexdigest() != _LBNL_SHA256:
        raise ValueError("SHA-256 mismatch for the May 2026 LBNL queue workbook")

    entries = []
    book = load_workbook(BytesIO(content), read_only=True, data_only=True)
    try:
        rows = book["03. Complete Queue Data"].iter_rows(min_row=2, values_only=True)
        columns = next(rows)
        region = columns.index("region")
        for row in rows:
            if row[region] != "NYISO":
                continue
            record = dict(zip(columns, row))
            signed = record["ia_date"]
            entries.append({
                "iso": "NYISO",
                "state": record["state"],
                "county": record["county"],
                "resource_type": record["type_clean"],
                "status": record["q_status"],
                "mw": _v.positive("mw_1", record["mw_1"]),
                "mw_complete": record["type_2"] is None,
                "queue_date": record["q_date"].date().isoformat(),
                "agreement_date": None if signed is None else signed.date().isoformat(),
            })
    finally:
        book.close()
    return {
        "queue_entries": entries,
        "queue_basis": (
            f"{source.name} (LBNL, May 2026, sheets 03 and 04, NYISO through 2025, "
            "reported primary MW only)"
        ),
        "retrieval_date": retrieved.isoformat(),
    }


def _entry(index: int, raw: object) -> dict[str, Any]:
    if not isinstance(raw, Mapping):
        raise TypeError(f"queue_entries[{index}] must be a mapping, got {type(raw).__name__}")
    where = f"queue_entries[{index}]"
    for key in ("iso", "state", "resource_type", "mw", "status", "queue_date"):
        if key not in raw:
            raise ValueError(f"{where} has no {key!r}")
    status = _text(f"{where}.status", raw["status"]).lower()
    if status not in STATUSES:
        raise ValueError(f"{where}.status must be one of {STATUSES}, got {raw['status']!r}")
    queued = _iso_date(f"{where}.queue_date", raw["queue_date"])
    agreement = None
    if raw.get("agreement_date") is not None:
        agreement = _iso_date(f"{where}.agreement_date", raw["agreement_date"])
        if agreement < queued:
            raise ValueError(f"{where}.agreement_date {agreement} is before its queue_date {queued}")
    county = _text(f"{where}.county", raw.get("county"), optional=True)
    complete = raw.get("mw_complete", True)
    if not isinstance(complete, bool):
        raise TypeError(f"{where}.mw_complete must be True or False")
    return {
        "iso": _text(f"{where}.iso", raw["iso"]).lower(),
        "state": _text(f"{where}.state", raw["state"]).lower(),
        "county": None if county is None else county.lower(),
        "resource_type": _text(f"{where}.resource_type", raw["resource_type"]).lower(),
        "mw": _v.non_negative(f"{where}.mw", raw["mw"]),
        "mw_complete": complete,
        "status": status,
        "queue_date": queued,
        "agreement_date": agreement,
    }


def interconnection_queue_screen(
    iso: str,
    state_or_county: str,
    mw_requested: float,
    resource_type: str,
    *,
    queue_entries: Sequence[Mapping[str, Any]],
    same_resource_type_only: bool = True,
    headroom_mw: float | None = None,
    queue_basis: str | None = None,
    retrieval_date: str | None = None,
) -> dict[str, Any]:
    """Nearby queue entries, median study duration, withdrawal share and headroom flag.

    Each entry needs ``iso``, ``state``, ``resource_type``, ``mw`` (>= 0),
    ``status`` (``active``, ``withdrawn`` or ``operational``) and ``queue_date``
    (YYYY-MM-DD); ``county`` and ``agreement_date`` are optional. Capacity is
    assumed complete unless the record sets ``mw_complete=False``.

    ``same_resource_type_only`` filters the sample for ``active_mw``, counts,
    withdrawal shares and study durations. Headroom requires a nonempty
    sample and uses ``active_mw_any_type``, the reported active MW across
    all resource types in the same ISO and place. Any incomplete active
    request there leaves headroom not established. For a county selection,
    an active request without a county in the same ISO and state also
    leaves headroom not established, and so does a county name found in more
    than one state of the ISO (add the state to the records' county to tell
    them apart). Only confirmed matches enter the totals.
    """
    region = _text("iso", iso).lower()
    place = _text("state_or_county", state_or_county).lower()
    kind = _text("resource_type", resource_type).lower()
    requested = _v.positive("mw_requested", mw_requested)
    if not isinstance(same_resource_type_only, bool):
        raise TypeError(f"same_resource_type_only must be True or False, got {same_resource_type_only!r}")
    headroom = None if headroom_mw is None else _v.non_negative("headroom_mw", headroom_mw)
    source = _text("queue_basis", queue_basis, optional=True) or NOT_ESTABLISHED
    retrieved = NOT_ESTABLISHED
    if retrieval_date is not None:
        retrieved = _iso_date("retrieval_date", retrieval_date).isoformat()
    if isinstance(queue_entries, (str, bytes)) or not isinstance(queue_entries, Sequence):
        raise TypeError("queue_entries must be a list of mappings")
    entries = [_entry(i, raw) for i, raw in enumerate(queue_entries)]

    nearby = [e for e in entries if e["iso"] == region and place in (e["state"], e["county"])]
    matched = [e for e in nearby if e["resource_type"] == kind] if same_resource_type_only else nearby
    withdrawn = sum(e["status"] == "withdrawn" for e in matched)
    exited = withdrawn + sum(e["status"] == "operational" for e in matched)
    active = [e for e in matched if e["status"] == "active"]
    active_mw = _v.finite("active_mw", sum(e["mw"] for e in active))
    durations = [
        (e["agreement_date"] - e["queue_date"]).days for e in matched if e["agreement_date"] is not None
    ]

    nearby_active = [e for e in nearby if e["status"] == "active"]
    active_mw_any_type = _v.finite("active_mw_any_type", sum(e["mw"] for e in nearby_active))
    incomplete = any(not e["mw_complete"] for e in nearby_active)

    # Count every county match, even when the state has the same name.
    county_states = {e["state"] for e in nearby if e["county"] == place}
    # A statewide selection already includes requests without a county.
    missing_county = bool(county_states) and any(
        e["iso"] == region and e["state"] in county_states and e["state"] != place
        and e["status"] == "active" and e["county"] is None
        for e in entries
    )

    warnings: list[str] = []
    if not matched:
        warnings.append("no queue entry matches the ISO, place and resource type given")
    elif not durations:
        warnings.append("no matched entry has an agreement_date: study duration is not established")
    if 0 < len(durations) < 5:
        warnings.append(f"median study duration rests on {len(durations)} entries")

    if incomplete:
        warnings.append("active MW across all resource types is incomplete because a component capacity is unknown")
    if missing_county:
        warnings.append("an active request in the same ISO and state has no county and may affect headroom")
    if len(county_states) > 1:
        warnings.append(
            f"the county name matches entries in {len(county_states)} states "
            f"({', '.join(sorted(county_states))}); the sample spans separate places"
        )
    if headroom is None:
        remaining = None
        flag = f"{NOT_ESTABLISHED}: no headroom_mw given"
    elif len(county_states) > 1:
        remaining = None
        flag = f"{NOT_ESTABLISHED}: county name in more than one state"
    elif missing_county and matched:
        remaining = None
        flag = f"{NOT_ESTABLISHED}: missing county for an active request"
    elif not matched or incomplete:
        remaining = None
        reason = "no matching entries" if not matched else "incomplete active MW"
        flag = f"{NOT_ESTABLISHED}: {reason}"
    else:
        remaining = headroom - active_mw_any_type
        flag = "within headroom" if requested <= remaining else "exceeds headroom"

    return {
        "iso": iso.strip(),
        "state_or_county": state_or_county.strip(),
        "resource_type": resource_type.strip(),
        "mw_requested": requested,
        "nearby_entries_any_type": len(nearby),
        "active_mw_any_type": active_mw_any_type,
        "matched_entries": len(matched),
        "active_entries": len(active),
        "active_mw": active_mw,
        "withdrawn_entries": withdrawn,
        "withdrawal_share_of_exited": withdrawn / exited if exited else None,
        "withdrawal_share_of_matched": withdrawn / len(matched) if matched else None,
        "study_durations_days": sorted(durations),
        "median_study_duration_days": float(median(durations)) if durations else None,
        "headroom_mw": headroom,
        "remaining_headroom_mw": remaining,
        "headroom_flag": flag,
        "queue_basis": source,
        "retrieval_date": retrieved,
        "method": (
            "Selection by ISO and state or county; withdrawal share of exited entries is "
            "withdrawn / (withdrawn + operational); study duration is agreement_date - queue_date; "
            "remaining headroom is headroom_mw less active MW across all resource types in "
            "that ISO and place. This screen's definitions, not a published statistic's."
        ),
        "warnings": warnings,
        "notice": SCREENING_NOTICE,
    }
