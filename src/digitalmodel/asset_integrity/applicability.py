# ABOUTME: Shared applicability/validity layer for the FFS strength methods —
# ABOUTME: one Applicability(ok, flags, notes) record raised instead of silent extrapolation.
"""Applicability flags for the FFS remaining-strength methods (issue #1094).

Every assessment method here (ASME B31G family, DNV-RP-F101, API 579 Level 2)
is calibrated over a bounded range — relative depth, sizing accuracy, flaw
length parameter.  Outside that range the closed forms still return a number,
and the 2026-06-28 adversarial review found that number was returned silently.

This module gives every method the same small record to say so:

    Applicability(ok=False,
                  flags=["B31G_DT_GT_0.80"],
                  notes=["d/t=0.900 exceeds the ASME B31G validity limit 0.80 ..."])

The number is always still computed and returned — the flag travels next to it.
Downstream, :func:`~digitalmodel.asset_integrity.assessment.ffs_decision.FFSDecision.decide`
turns any raised flag into an ``ESCALATE`` verdict instead of a numeric one and
the HTML report lists the flags in its footer.

``flags`` are short stable machine codes (safe to match on); ``notes`` are the
human-readable explanation, one per flag, in the same order.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Iterable, Mapping, Optional

from digitalmodel.common import validate

# ---------------------------------------------------------------------------
# Flag codes.  Stable identifiers; the numeric limit is part of the code so a
# future limit change is visible to any consumer that matches on it.
# ---------------------------------------------------------------------------
B31G_RELATIVE_DEPTH_FLAG = "B31G_DT_GT_0.80"
"""ASME B31G / Modified B31G / RSTRENG: relative depth d/t exceeds 0.80."""

DNV_F101_RELATIVE_DEPTH_FLAG = "DNV_F101_DT_GT_0.85"
"""DNV-RP-F101 single-defect capacity: relative depth d/t exceeds 0.85."""

DNV_F101_GRADE_FLAG = "DNV_F101_SMTS_GT_X80"
"""DNV-RP-F101 (October 2010) Sec. 1.8: line pipe grade above X80."""

DNV_F101_SIZING_STD_FLAG = "DNV_F101_STD_GT_0.16"
"""DNV-RP-F101 Part-A PSF: sizing StD[d/t] beyond the 0.16 calibration range."""

API579_FOLIAS_LAMBDA_FLAG = "API579_FOLIAS_LAMBDA_GT_20"
"""API 579-1 Table 4.4 Folias factor: shell parameter lambda beyond 20 (frozen)."""

APPLICABILITY_UNFLAGGED_INVALID_FLAG = "APPLICABILITY_NOT_OK_UNFLAGGED"
"""A record stated ``ok=False`` (or a non-boolean ok) without naming a flag (#3279 A16)."""

APPLICABILITY_RECORD_MISSING_FLAG = "APPLICABILITY_RECORD_MISSING"

# Relative tolerance for a value at an upper limit (floating-point rounding only).
_LIMIT_REL_TOL = 1e-9
"""Validity evidence was required but absent; applicability is unknown (#3279 A16)."""


@dataclass
class Applicability:
    """Whether a result lies inside its method's qualified range.

    Attributes:
        ok: ``True`` when no applicability limit was exceeded.
        flags: stable machine codes for every limit exceeded (empty when ok).
        notes: one human-readable note per flag, same order.
    """

    ok: bool = True
    flags: list[str] = field(default_factory=list)
    notes: list[str] = field(default_factory=list)

    def to_dict(self) -> dict:
        """JSON-friendly form."""
        return {
            "ok": self.ok is True and not self.flags,
            "flags": list(self.flags),
            "notes": list(self.notes),
        }

    @property
    def note(self) -> Optional[str]:
        """All notes joined with ``"; "``, or ``None`` when nothing is flagged.

        This is the legacy ``details["applicability_note"]`` value.
        """
        return "; ".join(self.notes) if self.notes else None

    def legacy_details(self) -> dict:
        """The pre-#1094 ``details`` keys, kept so existing consumers still work."""
        return {
            "within_applicability": self.ok is True and not self.flags,
            "applicability_note": self.note,
        }


def flagged(flag: str, note: str) -> Applicability:
    """A single raised flag."""
    return Applicability(ok=False, flags=[flag], notes=[note])


def check_upper_limit(
    value: float,
    limit: float,
    *,
    flag: str,
    quantity: str,
    method: str,
    advice: str = "assess by repair/replace criteria",
) -> Applicability:
    """Flag ``value > limit`` for finite nonnegative magnitudes. Equality is in range.

    Args:
        value: the quantity checked (e.g. ``d/t``).
        limit: the method's calibrated upper bound.
        flag: stable code to raise, one of the module constants.
        quantity: symbol for the note, e.g. ``"d/t"``.
        method: method / standard name for the note.
        advice: what to do instead of trusting the extrapolated number.
    """
    # Depth ratios, sizing scatter, strength and shell parameters are magnitudes.
    try:
        value = validate.non_negative("value", value)
        limit = validate.non_negative("limit", limit)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    # A value that equals the limit up to floating-point rounding (for example
    # d = 0.8 t computed in inches) is inside the range (review of #4965).
    if value <= limit or math.isclose(value, limit, rel_tol=_LIMIT_REL_TOL):
        return Applicability()
    return flagged(
        flag,
        f"{quantity}={value:.3f} exceeds the {method} validity limit "
        f"{limit:.2f}; {advice}",
    )


def merge(*items: Optional[Applicability]) -> Applicability:
    """Combine several records; ``None`` entries are skipped.

    The result is ok only when every input is ok; flags and notes keep their
    input order.  An input stating ``ok=False`` (or a non-boolean ``ok``)
    without any flag still makes the result not-ok and gains the
    :data:`APPLICABILITY_UNFLAGGED_INVALID_FLAG` flag, so validity is never
    reconstructed from the flag list alone (#3279 A16).
    """
    flags: list[str] = []
    notes: list[str] = []
    for item in items:
        if item is None:
            continue
        if not isinstance(item, Applicability):
            raise TypeError(
                f"merge() expects Applicability records or None, got {type(item).__name__}"
            )
        flags.extend(item.flags)
        notes.extend(item.notes)
        if item.ok is not True and not item.flags:
            flags.append(APPLICABILITY_UNFLAGGED_INVALID_FLAG)
            notes.append(
                f"an applicability record stated ok={item.ok!r} without naming a "
                "flag; the result is outside its qualified range or unknown"
            )
    return Applicability(ok=not flags, flags=flags, notes=notes)


def from_details(details: Mapping, *, flag: str) -> Applicability:
    """Rebuild a record from the legacy ``within_applicability`` /
    ``applicability_note`` detail keys.

    A missing ``within_applicability`` key is unknown validity, not "within
    range": it returns a not-ok record flagged
    :data:`APPLICABILITY_RECORD_MISSING_FLAG` (#3279 A16).
    """
    if not isinstance(details, Mapping) or "within_applicability" not in details:
        return flagged(
            APPLICABILITY_RECORD_MISSING_FLAG,
            f"within_applicability not recorded for {flag}; applicability is unknown",
        )
    if details["within_applicability"] is True:
        return Applicability()
    note = details.get("applicability_note") or f"{flag} raised"
    return flagged(flag, str(note))


def collect(results: Iterable) -> Applicability:
    """Merge result applicability records. An empty collection has unknown validity.

    A result without an ``applicability`` record (attribute missing or
    ``None``) contributes :data:`APPLICABILITY_RECORD_MISSING_FLAG` instead of
    being skipped, so lost validity evidence never reads as all-clear
    (#3279 A16).
    """
    records: list[Applicability] = []
    if not isinstance(results, Iterable):
        results = ()
    for r in results:
        record = getattr(r, "applicability", None)
        if record is None:
            record = flagged(
                APPLICABILITY_RECORD_MISSING_FLAG,
                f"{type(r).__name__} result carries no applicability record; "
                "applicability is unknown",
            )
        records.append(record)
    if not records:
        return flagged(APPLICABILITY_RECORD_MISSING_FLAG, "No results to establish applicability")
    return merge(*records)


__all__ = [
    "API579_FOLIAS_LAMBDA_FLAG",
    "APPLICABILITY_RECORD_MISSING_FLAG",
    "APPLICABILITY_UNFLAGGED_INVALID_FLAG",
    "Applicability",
    "B31G_RELATIVE_DEPTH_FLAG",
    "DNV_F101_GRADE_FLAG",
    "DNV_F101_RELATIVE_DEPTH_FLAG",
    "DNV_F101_SIZING_STD_FLAG",
    "check_upper_limit",
    "collect",
    "flagged",
    "from_details",
    "merge",
]
