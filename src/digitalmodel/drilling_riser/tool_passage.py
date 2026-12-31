"""Drilling riser tool passage calculations — clearance, spacing, minimum ID.

Implements tool passage analysis per 144507 SpaceOut drawing data
and API SPEC 16F riser running equipment requirements.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common import validate as _v

# ---------------------------------------------------------------------------
# Default margins (industry practice)
# ---------------------------------------------------------------------------
DEFAULT_MARGIN_M: float = 1.5  # [m] default spacing margin for tool passage


def _finite_result(value: float, name: str) -> float:
    """Refuse a result that left the float range although every input was finite."""
    if not math.isfinite(value):
        raise ValueError(f"{name} is not finite: the inputs overflow the float range")
    return value


def annular_clearance_mm(
    riser_id_mm: float,
    tool_od_mm: float,
) -> float:
    """Calculate radial annular clearance between riser ID and tool OD.

    clearance = (riser_ID - tool_OD) / 2

    Per 144507 SpaceOut — tool passage clearance assessment.

    Parameters
    ----------
    riser_id_mm : float
        Riser internal diameter [mm].
    tool_od_mm : float
        Tool outer diameter [mm].

    Returns
    -------
    float
        Radial annular clearance [mm]. Negative when the tool OD exceeds the
        riser ID (interference). This function compares the clearance with no
        criterion; ``tool_passage_check`` does.
    """
    riser_id_mm = _v.positive("riser_id_mm", riser_id_mm)
    tool_od_mm = _v.positive("tool_od_mm", tool_od_mm)
    return (riser_id_mm - tool_od_mm) / 2.0


@dataclass(frozen=True)
class ToolPassageCheck:
    """Radial clearance of a tool in a riser bore against a caller criterion."""

    clearance_mm: float
    required_clearance_mm: float
    margin_mm: float
    passes: bool


def tool_passage_check(
    riser_id_mm: float,
    tool_od_mm: float,
    required_clearance_mm: float,
) -> ToolPassageCheck:
    """Compare the radial clearance of a tool with a required radial clearance.

    clearance = (riser_ID - tool_OD) / 2; margin = clearance - required;
    passes when margin >= 0 (inclusive).

    The required radial clearance has no default: no public source for a
    generic value is held, so the caller states the criterion it applies.

    Parameters
    ----------
    riser_id_mm : float
        Riser internal diameter [mm], > 0.
    tool_od_mm : float
        Tool outer diameter [mm], > 0.
    required_clearance_mm : float
        Required radial clearance [mm], >= 0.

    Returns
    -------
    ToolPassageCheck
        Clearance, criterion and margin [mm], and the verdict.
    """
    required_clearance_mm = _v.non_negative("required_clearance_mm", required_clearance_mm)
    clearance = annular_clearance_mm(riser_id_mm, tool_od_mm)
    margin = _finite_result(clearance - required_clearance_mm, "tool passage margin")
    return ToolPassageCheck(
        clearance_mm=float(clearance),
        required_clearance_mm=float(required_clearance_mm),
        margin_mm=float(margin),
        passes=bool(margin >= 0.0),
    )


def minimum_riser_id_required(
    tool_od_mm: float,
    clearance_mm: float,
) -> float:
    """Calculate minimum riser ID required for tool passage.

    min_ID = tool_OD + 2 * clearance

    Parameters
    ----------
    tool_od_mm : float
        Tool outer diameter [mm].
    clearance_mm : float
        Required radial clearance [mm].

    Returns
    -------
    float
        Minimum required riser internal diameter [mm].
    """
    tool_od_mm = _v.positive("tool_od_mm", tool_od_mm)
    clearance_mm = _v.non_negative("clearance_mm", clearance_mm)
    return _finite_result(tool_od_mm + 2.0 * clearance_mm, "minimum riser ID")


def spacing_requirement_m(
    connector_length_m: float,
    tool_length_m: float,
    margin_m: float = DEFAULT_MARGIN_M,
) -> float:
    """Calculate connector spacing requirement for tool passage.

    spacing = connector_length + tool_length + margin

    Per 144507 SpaceOut drawing — component spacing.

    Parameters
    ----------
    connector_length_m : float
        Riser connector length [m].
    tool_length_m : float
        Downhole tool assembly length [m].
    margin_m : float, optional
        Safety margin [m]. Default 1.5.

    Returns
    -------
    float
        Required spacing between connectors [m].
    """
    connector_length_m = _v.non_negative("connector_length_m", connector_length_m)
    tool_length_m = _v.non_negative("tool_length_m", tool_length_m)
    margin_m = _v.non_negative("margin_m", margin_m)
    return _finite_result(connector_length_m + tool_length_m + margin_m, "spacing requirement")
