"""Quarantine rules for extracted rod and pumping-unit catalogue rows (#5432).

The workbooks behind ``rod_details.csv``, ``surface_unit_catalog.csv`` and
``rodpump_units.csv`` are not in the repository, so rows are not corrected by
hand. The extractor applies these rules when it writes the tables, and the
loader applies the same rules to the committed tables, so a row that breaks
one is refused with an error that names it.

Rules (owner decision on fleet-ops #1084, 20 Dec 2026):

- Rod area differs from pi*d**2/4 by more than 3 %. The catalogue diameter is
  the nominal body diameter; a 3 % band allows rounded table areas (for
  example 0.785 in² for 1.0 in, 0.05 % low) and rejects the area of another
  size (0.785 in² listed for 0.813 in, 51 % above pi*d**2/4 for 0.785/0.519).
- Gearbox or structure rating above the number in the unit's API designation
  ``<geometry>-<gearbox>[D]-<structure>-<stroke>``. The designation states the
  rated peak torque (thousand in-lbf) and structure load (hundred lbf); a
  rating column above it is not supported by the name.
- A stroke-length pin more than 5 % beyond the maximum stroke. Pin strokes
  sit slightly above the nominal stroke on many units (86.34 in for an 86 in
  unit, 0.4 %); 5 % separates those from a pin of a longer unit.
"""

from __future__ import annotations

from decimal import Decimal, InvalidOperation
import math
import re

ROD_AREA_TOLERANCE = 0.03
STROKE_PIN_TOLERANCE = 0.05
_DESIGNATION = re.compile(
    r"(?:^|[\s(])(?:[A-Z]{1,3}-)?[A-Z]{1,3}-?"
    r"(\d+(?:\.\d+)?)D?-(\d+(?:\.\d+)?)-(\d+(?:\.\d+)?)(?=$|[\s(])"
)


class QuarantinedCatalogRowError(ValueError):
    """Raised when a lookup reaches a catalogue row that a quarantine rule refuses."""


def _number(value) -> float | None:
    if value is None or value == "":
        return None
    try:
        number = float(Decimal(str(value)))
    except (InvalidOperation, ValueError):
        return None
    return number if math.isfinite(number) else None


def rod_quarantine_reason(diameter_in, area_in2, grade, weight) -> str:
    """Return the rule a rod row breaks, or an empty string."""
    diameter, area = _number(diameter_in), _number(area_in2)
    # S88 specification, p. 2, full-size coupling: 72.5 lbf / 25 ft.
    # Preserve the source entry for review until row 424 is corrected.
    if grade == "S88" and diameter == 1 and _number(weight) == 0.72:
        return "S88 unit weight disagrees with the 2.90 lbf/ft coupled value"
    if diameter is None or area is None or diameter <= 0 or area <= 0:
        return "rod diameter or area is not a positive number"
    nominal = math.pi * diameter**2 / 4
    deviation = area / nominal - 1
    if abs(deviation) > ROD_AREA_TOLERANCE:
        return (
            f"rod area {area_in2} in2 differs from pi*d^2/4 = {nominal:.4f} in2 "
            f"for d = {diameter_in} in by {100 * deviation:+.1f} % (limit 3 %)"
        )
    return ""


def surface_quarantine_reason(row) -> str:
    """Return the rules a pumping-unit row breaks, joined, or an empty string."""
    reasons = []
    match = _DESIGNATION.search(str(row.get("model_key") or "").upper())
    if match:
        gearbox, structure = float(match.group(1)), float(match.group(2))
        for field, named, label in (
            ("gearbox_rating_raw", gearbox, "gearbox"),
            ("beam_rating_raw", structure, "structure"),
        ):
            rating = _number(row.get(field))
            if rating is not None and rating > named:
                reasons.append(
                    f"{label} rating {row.get(field)} above {match.group(1 if label == 'gearbox' else 2)} "
                    "in the unit designation"
                )
    max_stroke = _number(row.get("max_stroke_length_raw"))
    if max_stroke is not None and max_stroke > 0:
        for index in range(1, 9):
            pin = _number(row.get(f"stroke_length_pin_{index}_raw"))
            if pin is not None and pin > max_stroke * (1 + STROKE_PIN_TOLERANCE):
                reasons.append(
                    f"stroke pin {index} = {row.get(f'stroke_length_pin_{index}_raw')} "
                    f"more than 5 % beyond maximum stroke {row.get('max_stroke_length_raw')}"
                )
    return "; ".join(reasons)
