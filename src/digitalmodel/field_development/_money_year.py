# ABOUTME: Optional money-year restatement of the 2024-basis screening CAPEX and OPEX.
# ABOUTME: Issue #3961; uses the worldenergydata public cost index when it is importable.
"""Restate 2024-basis screening costs to a requested money year.

The CAPEX and OPEX screening assumptions in this package are held on a 2024
basis. ``restatement(money_year)`` returns the factor and the ``basis`` text to
apply to them:

* ``money_year=None``: factor 1.0 and the unchanged ``2024 basis, not
  escalated`` clause.
* worldenergydata not importable: factor 1.0; the clause says the amounts are
  not escalated and names the requested year. The same year bounds apply
  whether or not the index is installed.
* worldenergydata importable: the factor is
  ``IndexAdjustment().factor(2024, money_year)``, which calls
  ``CostEscalator.factor(..., public_only=True)`` on the public BLS indices. The
  clause names the target year, the factor and the index used, and the full
  index note is appended. A year whose index trace needs extrapolation is not
  a covered year and raises ``ValueError``. A year resting on a provisional
  partial-year print is returned with a ``provisional partial-year index`` flag.
  The accepted year range (1970 to 2040) is worldenergydata's ``validate_year``
  range. Actual coverage may be narrower.

Only ``ImportError`` falls back, and the result then has
``unavailable=True``. A caller that returns amounts without the basis text
(``build_economics_schedule``) must refuse that result rather than pass 2024
figures off as the requested year. ``FileNotFoundError`` (no index file) and
``ValueError`` (uncovered year) propagate, so an unescalated figure is never
labelled as restated.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Optional

from .production_profile import _validate_number

HELD_BASIS_YEAR = 2024
_PARTIAL_YEAR_MARK = "Provisional partial-year means"


@dataclass(frozen=True)
class Restatement:
    """Multiplier for 2024-basis amounts and the text that records it."""

    factor: float
    clause: str
    index_note: str
    #: True when a year was requested but the index could not be imported, so
    #: the factor of 1.0 leaves the amounts on the 2024 basis.
    unavailable: bool = False


def restatement(money_year: Optional[int]) -> Restatement:
    """Return the factor and basis text that restate 2024 amounts to ``money_year``.

    Raises
    ------
    ValueError
        If ``money_year`` is outside 1970 to 2040 or not an integer, or, with
        worldenergydata importable, if the year is outside the held index
        coverage or needs an extrapolated index.
    FileNotFoundError
        With worldenergydata importable, if its public index file is absent.
    """
    if money_year is None:
        return Restatement(1.0, f"{HELD_BASIS_YEAR} basis, not escalated; ", "")
    if isinstance(money_year, bool) or not isinstance(money_year, int):
        raise ValueError(f"money_year must be an integer year, got {money_year!r}")
    if not 1970 <= money_year <= 2040:
        raise ValueError("money_year must be in [1970, 2040]")
    try:
        from worldenergydata.cost.calibration.index_adjustment import IndexAdjustment
    except ImportError:
        return Restatement(
            1.0,
            f"{HELD_BASIS_YEAR} basis, not escalated (money_year={money_year} "
            "requested; worldenergydata not importable); ",
            "",
            unavailable=True,
        )
    escalation = IndexAdjustment().factor(HELD_BASIS_YEAR, money_year)
    if any(step.get("method") == "extrapolated" for step in escalation.trace):
        raise ValueError(
            f"money_year={money_year} is outside held index coverage; "
            f"{escalation.index_used} requires extrapolation"
        )
    _validate_number("index factor", escalation.factor)
    if escalation.factor == 0:
        raise ValueError("index factor must be positive")
    clause = (
        f"{HELD_BASIS_YEAR} basis restated to {money_year} USD by factor "
        f"{escalation.factor:.4f} via {escalation.index_used}"
    )
    if _PARTIAL_YEAR_MARK in escalation.note:
        clause += "; provisional partial-year index"
    return Restatement(escalation.factor, clause + "; ", f" Index note: {escalation.note}")
