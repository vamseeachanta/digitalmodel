"""
S-N Curve Library API — Programmatic Access to 224 Curves
==========================================================

High-level API wrapping :mod:`sn_library` to provide a clean, typed interface
for listing, querying, and computing with the full S-N curve catalogue.

This module exposes:

- :func:`list_curves` — list/filter the 224-curve catalogue
- :func:`get_curve` — look up one curve by ``curve_id``
- :func:`calculate_endurance` — allowable cycles for a stress range
- :func:`compare_curves` — multi-curve comparison data (plot-ready)

All models are Pydantic v2 for type safety and serialisation.

Issue: #1676 (P0 — fatigue expansion)

References
----------
- DNV-RP-C203 (October 2011), Fatigue Design of Offshore Steel Structures;
  S-N values checked against this edition only, later editions not checked
- BS 7608:2014, Fatigue design and assessment of steel structures
- API RP 2A-WSD (2014), Section 5
"""

import math
from typing import List, Optional, Union

import numpy as np
from pydantic import BaseModel, Field

from .sn_library import (
    SNCurveRecord,
    _bilinear_cycles,
    _switch_stress,
    get_library_curve,
    require_confirmed_curve,
    search_curves as _search_curves,
)


# ---------------------------------------------------------------------------
# Pydantic API models
# ---------------------------------------------------------------------------

class CurveInfo(BaseModel):
    """Lightweight summary of an S-N curve for listing/filtering.

    Attributes
    ----------
    curve_id : str
        Unique identifier (e.g. ``"DNV-RP-C203:D:air"``).
    standard : str
        Source standard name.
    weld_class : str
        Detail category or FAT class label.
    environment : str
        ``"air"``, ``"seawater_cp"``, or ``"free_corrosion"``.
    m1 : float
        Primary (high-stress) slope.
    endurance_limit : float | None
        CAFL in MPa, or None if single-slope.
    """

    curve_id: str
    standard: str
    weld_class: str
    environment: str
    m1: float
    endurance_limit: Optional[float] = None


class SNCurve(BaseModel):
    """Full S-N curve parameters for engineering calculations.

    Attributes
    ----------
    curve_id : str
        Unique identifier.
    standard : str
        Source standard name.
    weld_class : str
        Detail category / FAT class.
    environment : str
        Exposure environment.
    m1 : float
        Negative inverse slope, first segment.
    log_a1 : float
        log10(intercept) for first segment.
    m2 : float | None
        Slope of second segment (beyond knee). None for single-slope.
    log_a2 : float | None
        Intercept of second segment.
    knee_point : float | None
        Cycle count at slope change (N_D); ``None`` for a single-slope
        curve with no knee.
    endurance_limit : float | None
        CAFL in MPa as the standard states it (DNV-RP-C203: the fatigue
        limit at 1e7 cycles). Not the slope-change stress.
    thickness_ref : float
        Reference thickness for correction (mm).
    thickness_exponent : float
        Thickness correction exponent k.
    note : str
        Free-text description.
    unconfirmed : str | None
        Refusal text of a withdrawn library curve; :func:`calculate_endurance`
        refuses it, and also refuses a withdrawn library ``curve_id`` (#5886).
    """

    curve_id: str
    standard: str
    weld_class: str = ""
    environment: str = "air"
    m1: float
    log_a1: float
    m2: Optional[float] = None
    log_a2: Optional[float] = None
    knee_point: Optional[float] = 1e7
    endurance_limit: Optional[float] = None
    thickness_ref: float = 25.0
    thickness_exponent: float = 0.25
    note: str = ""
    unconfirmed: Optional[str] = None


class ComparisonData(BaseModel):
    """Multi-curve comparison data, ready for plotting.

    Attributes
    ----------
    curve_names : list[str]
        Curve IDs in order.
    stress_ranges : object
        The stress range array (stored as list for serialisation).
    endurance_cycles : list
        List of endurance-cycle arrays, one per curve.
    """

    curve_names: List[str]
    stress_ranges: List[float] = Field(default_factory=list)
    endurance_cycles: List  # list of np.ndarray — serialised as lists

    class Config:
        arbitrary_types_allowed = True


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

def _record_to_curve_info(rec: SNCurveRecord) -> CurveInfo:
    """Convert an SNCurveRecord to a CurveInfo summary."""
    return CurveInfo(
        curve_id=rec.curve_id,
        standard=rec.standard,
        weld_class=rec.curve_class,
        environment=rec.environment,
        m1=rec.m1,
        endurance_limit=rec.endurance_limit,
    )


def _record_to_sncurve(rec: SNCurveRecord) -> SNCurve:
    """Convert an SNCurveRecord to a full SNCurve model."""
    return SNCurve(
        curve_id=rec.curve_id,
        standard=rec.standard,
        weld_class=rec.curve_class,
        environment=rec.environment,
        m1=rec.m1,
        log_a1=rec.log_a1,
        m2=rec.m2,
        log_a2=rec.log_a2,
        knee_point=rec.n_transition,
        endurance_limit=rec.endurance_limit,
        thickness_ref=rec.thickness_ref,
        thickness_exponent=rec.thickness_exponent,
        note=rec.note,
        unconfirmed=rec.unconfirmed,
    )


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

def list_curves(
    standard: Optional[str] = None,
    weld_class: Optional[str] = None,
) -> List[CurveInfo]:
    """List available S-N curves, optionally filtered.

    Parameters
    ----------
    standard : str, optional
        Filter by standard name (e.g. ``"DNV-RP-C203"``).
    weld_class : str, optional
        Filter by weld/detail class (e.g. ``"D"``, ``"F2"``).

    Returns
    -------
    list[CurveInfo]
        Lightweight summaries of matching curves.

    Examples
    --------
    >>> len(list_curves())  # all 224 curves
    224
    >>> len(list_curves(standard="BS 7608"))  # 20 BS 7608 curves
    20
    """
    records = _search_curves(standard=standard, curve_class=weld_class)
    return [_record_to_curve_info(r) for r in records]


def get_curve(curve_id: str) -> SNCurve:
    """Look up a single S-N curve by its unique ID.

    Parameters
    ----------
    curve_id : str
        Unique identifier, e.g. ``"DNV-RP-C203:D:air"``.

    Returns
    -------
    SNCurve
        Full curve parameters.

    Raises
    ------
    KeyError
        If the curve_id is not in the library.

    Examples
    --------
    >>> c = get_curve("DNV-RP-C203:D:air")
    >>> c.m1
    3.0
    """
    rec = get_library_curve(curve_id)
    return _record_to_sncurve(rec)


def calculate_endurance(
    curve: SNCurve,
    stress_range: Union[float, np.ndarray],
) -> Union[float, np.ndarray]:
    """Calculate allowable cycles N for a given stress range.

    Uses the same switch stress as the catalog record: the calculated knee
    for DNV-RP-C203 and every BS 7608 class in air, otherwise the
    endurance limit (#2165)::

        if S >= S_s:  N = 10^(log_a1) · S^(-m1)
        else:         N = 10^(log_a2) · S^(-m2)   (if m2 defined)

    For single-slope curves, one slope is used throughout.

    Parameters
    ----------
    curve : SNCurve
        S-N curve parameters.
    stress_range : float or np.ndarray
        Applied stress range(s) in MPa: Python or NumPy int/float, including
        an object-dtype array or pandas Series holding only such numbers.

    Returns
    -------
    float or np.ndarray
        Allowable number of cycles. ``inf`` for zero/negative stress.

    Raises
    ------
    UnconfirmedSNCurveError
        If ``curve.unconfirmed`` is set or ``curve.curve_id`` is a withdrawn
        library curve (#5886 review).
    ValueError
        If a curve parameter is nonfinite, a slope or knee is nonpositive,
        or the stress range contains NaN (#6489).
    TypeError
        If ``stress_range`` is None, boolean, text, a date or timedelta
        (including ``np.timedelta64`` and NaT) or another non-numeric type.
    OverflowError
        If ``stress_range`` holds a Python int beyond float range.

    Examples
    --------
    >>> c = get_curve("DNV-RP-C203:D:air")
    >>> calculate_endurance(c, 100.0)  # ≈ 1.46e6
    """
    require_confirmed_curve(curve.curve_id, curve.unconfirmed)
    for name in ("m1", "m2", "log_a1", "log_a2", "knee_point", "endurance_limit",
                 "thickness_ref", "thickness_exponent"):
        value = getattr(curve, name)
        if value is None and name in ("m2", "log_a2", "knee_point", "endurance_limit"):
            continue
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite")
        if name in ("m1", "m2", "knee_point") and value <= 0:
            raise ValueError(f"{name} must be positive")
    s_switch = _switch_stress(
        curve.standard,
        curve.log_a1,
        curve.m1,
        curve.m2,
        curve.log_a2,
        curve.knee_point,
        curve.endurance_limit,
        curve.curve_id,
    )
    return _bilinear_cycles(
        stress_range, curve.log_a1, curve.m1, curve.m2, curve.log_a2, s_switch
    )


def compare_curves(
    names: List[str],
    stress_ranges: np.ndarray,
) -> ComparisonData:
    """Generate comparison data for multiple S-N curves.

    Parameters
    ----------
    names : list[str]
        Curve IDs to compare.
    stress_ranges : np.ndarray
        Array of stress range values (MPa) for the comparison.

    Returns
    -------
    ComparisonData
        Contains curve names, shared stress ranges, and per-curve
        endurance cycle arrays.

    Raises
    ------
    KeyError
        If any curve name is not found.

    Examples
    --------
    >>> data = compare_curves(
    ...     ["DNV-RP-C203:D:air", "DNV-RP-C203:E:air"],
    ...     np.linspace(10, 300, 50),
    ... )
    >>> len(data.endurance_cycles)  # one array per curve
    2
    """
    curves = [get_curve(name) for name in names]
    endurance_arrays = [calculate_endurance(c, stress_ranges) for c in curves]

    return ComparisonData(
        curve_names=list(names),
        stress_ranges=np.asarray(stress_ranges, dtype=float).tolist(),
        endurance_cycles=endurance_arrays,
    )
