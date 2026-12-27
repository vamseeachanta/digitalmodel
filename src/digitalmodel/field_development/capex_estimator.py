# ABOUTME: CAPEX estimation module for offshore host facilities using GoM benchmarks.
# ABOUTME: Issue #1843 — Concept Selection Framework for field_development.
"""
digitalmodel.field_development.capex_estimator
==============================================

Estimates capital expenditure (CAPEX) for offshore host facilities using
screening assumptions, not sourced benchmarks. Returns a low/base/high USD
range scaled by production capacity and water depth. Amounts are on a 2024
basis and are escalated only when ``money_year`` is given (see ``_money_year``).

GoM Benchmark Data (2024 basis):
- TLP:            $2-6B (Mars 896 m, Ursa 1067 m)
- Spar:           $3-7B (GoM-UD-Spar 2438 m)
- Semi:           $4-10B (Whale over 2600 m, Thunder Horse 1844 m)
- FPSO:           $5-12B (emerging GoM, Brazil pre-salt analogue)
- Dry-tree unit:  $3.5-8B
- Tieback screening assumptions at 100,000 bopd (low, base, high)
  through 10 km are $100M, $350M and $500M. Interpolate linearly to
  $500M, $850M and $1.2B at 20 km. Beyond 20 km add $12M, $20M and
  $28M per additional km respectively.
- Whale host and depth from Shell's January 2025 production announcement.

Host values are at 100,000 bopd and 1500 m or less. Capacity scales by
(bopd/100,000)^0.6 (^0.4 for tiebacks); depth adds 0.015 % per metre beyond
1500 m (none for tiebacks).

Usage
-----
>>> from digitalmodel.field_development.capex_estimator import estimate_capex
>>> from digitalmodel.field_development.concept_selection import HostType
>>> est = estimate_capex(HostType.TLP, production_capacity_bopd=100_000, water_depth=900)
>>> print(f"${est.base_usd_bn:.1f}B")
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Optional

from digitalmodel.common import validate as _v

from ._money_year import restatement
from .concept_selection import HostType


# ---------------------------------------------------------------------------
# Data classes
# ---------------------------------------------------------------------------

@dataclass
class CAPEXEstimate:
    """CAPEX estimate for an offshore host facility.

    Attributes
    ----------
    host_type : HostType
        The facility type being estimated.
    low_usd_bn : float
        Low-case CAPEX in USD billions.
    base_usd_bn : float
        Base-case (P50) CAPEX in USD billions.
    high_usd_bn : float
        High-case CAPEX in USD billions.
    basis : str
        Description of benchmark basis and assumptions.
    """

    host_type: HostType
    low_usd_bn: float
    base_usd_bn: float
    high_usd_bn: float
    basis: str


# ---------------------------------------------------------------------------
# Internal benchmark data
# ---------------------------------------------------------------------------

# Base CAPEX (low, base, high) in USD billions at reference conditions
# Reference: 100,000 bopd, 1500 m water depth
_BASE_CAPEX: dict[HostType, tuple[float, float, float]] = {
    HostType.TLP:            (2.0,  4.0,  6.0),
    HostType.SPAR:           (3.0,  5.0,  7.0),
    HostType.SEMI:           (4.0,  7.0, 10.0),
    HostType.FPSO:           (5.0,  8.5, 12.0),
    HostType.SUBSEA_TIEBACK: (0.20, 0.45, 1.2),   # overridden by distance logic
    HostType.DRY_TREE_UNIT:  (3.5,  6.0,  8.0),    # dry-tree FPU; between Spar and Semi
}

_REF_CAPACITY_BOPD = 100_000.0
_REF_DEPTH_M = 1500.0

# Subsea tieback benchmarks keyed by distance band (km)
# (low_bn, base_bn, high_bn)
_TIEBACK_NEAR = (0.10, 0.35, 0.50)   # < 10 km; 10-20 km interpolates to FAR
_TIEBACK_FAR  = (0.50, 0.85, 1.20)   # > 20 km


# ---------------------------------------------------------------------------
# Scaling factors
# ---------------------------------------------------------------------------

def _capacity_scale(capacity_bopd: float) -> float:
    """Non-linear capacity scale factor using a 0.6 power law (economies of scale)."""
    return (capacity_bopd / _REF_CAPACITY_BOPD) ** 0.6


def _depth_scale(depth_m: float, host: HostType) -> float:
    """Depth scale factor relative to reference depth.

    Deeper water increases CAPEX due to longer risers, mooring,
    and installation costs: the factor is 1 up to 1500 m and rises by
    0.015% per metre beyond it. Floating hosts only; a subsea tieback's
    CAPEX does not depend on water depth (#7936), so it is refused.
    """
    if host is HostType.SUBSEA_TIEBACK:
        raise ValueError(
            "Subsea_Tieback CAPEX does not depend on water depth; "
            "_depth_scale applies to floating hosts only."
        )
    return 1.0 + max(0.0, depth_m - _REF_DEPTH_M) * 0.00015


def _tieback_capex(distance_km: float) -> tuple[float, float, float]:
    """Return (low, base, high) CAPEX in USD bn for a subsea tieback."""
    if distance_km < 10.0:
        lo, ba, hi = _TIEBACK_NEAR
    elif distance_km <= 20.0:
        # Interpolate between NEAR and FAR based on fraction within 10-20 km
        frac = (distance_km - 10.0) / 10.0
        lo = _TIEBACK_NEAR[0] + frac * (_TIEBACK_FAR[0] - _TIEBACK_NEAR[0])
        ba = _TIEBACK_NEAR[1] + frac * (_TIEBACK_FAR[1] - _TIEBACK_NEAR[1])
        hi = _TIEBACK_NEAR[2] + frac * (_TIEBACK_FAR[2] - _TIEBACK_NEAR[2])
    else:
        # Scale beyond 20 km
        lo, ba, hi = _TIEBACK_FAR
        excess = max(0.0, distance_km - 20.0)
        cost_per_km = 0.020  # $20M/km for longer tieback infrastructure
        lo += excess * cost_per_km * 0.6
        ba += excess * cost_per_km
        hi += excess * cost_per_km * 1.4
    return (round(lo, 3), round(ba, 3), round(hi, 3))


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

def reference_capex_range(host_type: HostType) -> tuple[float, float]:
    """Return unscaled low/high screening CAPEX in USD billions (2024 basis).

    These endpoints are a screening assumption, not sourced, and not escalated.
    No capacity, depth or tieback-distance scaling is applied.
    """
    low, _, high = _BASE_CAPEX[host_type]
    return (low, high)


def estimate_capex(
    host_type: HostType,
    production_capacity_bopd: float,
    water_depth: float,
    tieback_distance_km: Optional[float] = None,
    *,
    money_year: Optional[int] = None,
) -> CAPEXEstimate:
    """Estimate CAPEX using unsourced screening assumptions (2024 basis).

    Parameters
    ----------
    host_type : HostType
        The facility type to estimate (TLP, Spar, Semi, FPSO, Subsea_Tieback,
        Dry_Tree_Unit).
    production_capacity_bopd : float
        Peak production capacity in barrels of oil per day (must be > 0).
    water_depth : float
        Water depth in metres (must be > 0). Scales floating-host CAPEX
        above 1500 m; a Subsea_Tieback estimate does not depend on it.
    tieback_distance_km : float, optional
        For Subsea_Tieback only — distance to host in km (must be >= 0).
        Required when host_type is HostType.SUBSEA_TIEBACK.
    money_year : int, optional
        Keyword only. Restate the 2024-basis amounts to this money year with
        the worldenergydata public cost index when it is importable; otherwise
        the 2024 amounts are returned and ``basis`` says they are not escalated.

    Returns
    -------
    CAPEXEstimate
        Low / base / high CAPEX estimates in USD billions.

    Raises
    ------
    ValueError
        If production_capacity_bopd <= 0, water_depth <= 0,
        or tieback_distance_km is missing/negative for tieback type,
        or money_year is not an integer or not covered by the held index.
    FileNotFoundError
        If worldenergydata is importable but its index file is absent.

    Examples
    --------
    >>> est = estimate_capex(HostType.TLP, 100_000, 900)
    >>> est.low_usd_bn < est.base_usd_bn < est.high_usd_bn
    True
    """
    # --- Validation ---
    host_type = HostType(host_type)
    # #6299: NaN passed the <= checks; max(0, nan - 1500) gave the 1500 m value.
    _v.finite("production_capacity_bopd", production_capacity_bopd)
    _v.finite("water_depth", water_depth)
    if production_capacity_bopd <= 0:
        raise ValueError(
            f"production_capacity_bopd must be positive, got {production_capacity_bopd!r}. "
            "Provide design capacity in barrels per day."
        )
    if water_depth <= 0:
        raise ValueError(
            f"water_depth must be positive, got {water_depth!r}. "
            "Provide water depth in metres."
        )
    if host_type is HostType.SUBSEA_TIEBACK:
        if tieback_distance_km is None:
            raise ValueError(
                "tieback_distance_km is required for Subsea_Tieback host type. "
                "Provide the distance from subsea wells to the host facility in km."
            )
        _v.finite("tieback_distance_km", tieback_distance_km)
        if tieback_distance_km < 0:
            raise ValueError(
                f"tieback_distance_km must be >= 0, got {tieback_distance_km!r}."
            )

    money = restatement(money_year)

    # --- Estimation ---
    if host_type is HostType.SUBSEA_TIEBACK:
        low, base, high = _tieback_capex(tieback_distance_km)  # type: ignore[arg-type]
        # Scale by production rate (smaller effect for tiebacks)
        cap_factor = (production_capacity_bopd / _REF_CAPACITY_BOPD) ** 0.4
        low  = round(low  * cap_factor * money.factor, 3)
        base = round(base * cap_factor * money.factor, 3)
        high = round(high * cap_factor * money.factor, 3)
        basis = (
            "screening assumption, not sourced; " + money.clause +
            f"GoM subsea tieback; distance={tieback_distance_km:.1f} km, "
            f"capacity={production_capacity_bopd:,.0f} bopd, depth={water_depth:.0f} m "
            "(depth not applied to tieback CAPEX)."
            + money.index_note
        )
    else:
        ref_low, ref_base, ref_high = _BASE_CAPEX[host_type]
        cap_factor = _capacity_scale(production_capacity_bopd)
        dep_factor = _depth_scale(water_depth, host_type)
        low  = round(ref_low  * cap_factor * dep_factor * money.factor, 3)
        base = round(ref_base * cap_factor * dep_factor * money.factor, 3)
        high = round(ref_high * cap_factor * dep_factor * money.factor, 3)
        basis = (
            "screening assumption, not sourced; " + money.clause +
            f"GoM {host_type.value}; "
            f"ref 100k bopd / 1500 m; capacity_factor={cap_factor:.3f}, "
            f"depth_factor={dep_factor:.3f}. "
            "[unsourced] "
            f"Analogues: GoM-UD-Spar Spar $3-7B, Thunder Horse Semi $4-10B, "
            f"Mars TLP $2-6B."
            + money.index_note
        )

    return CAPEXEstimate(
        host_type=host_type,
        low_usd_bn=low,
        base_usd_bn=base,
        high_usd_bn=high,
        basis=basis,
    )
