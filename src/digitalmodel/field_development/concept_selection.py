# ABOUTME: Host facility concept selection module — ranks TLP/Spar/Semi/FPSO options.
# ABOUTME: Issue #1843/#2053 — Concept Selection Framework with empirical benchmark weighting.
"""
digitalmodel.field_development.concept_selection
================================================

Ranks offshore host facility options (TLP, Spar, Semi-submersible, FPSO, Subsea Tieback)
based on water depth, reservoir size, distance to existing infrastructure, and fluid type.

GoM benchmark data from:
- subseaiq-scan-latest.md / .json (10 reference fields, host selection matrix)
- Water depth ranges: TLP 300-1800 m, Spar 1200-3000 m, Semi 600-2500 m, FPSO 600-3000 m
- Reservoir sizing thresholds: tieback <50 MMbbl, mini-host 50-200 MMbbl, full host >200 MMbbl
- Distance heuristic: tieback preferred <15 km, marginal 15-30 km, standalone >30 km

Usage
-----
>>> from digitalmodel.field_development.concept_selection import concept_selection
>>> result = concept_selection(
...     water_depth=900,
...     reservoir_size_mmbbl=200,
...     distance_to_infra_km=50,
...     fluid_type="oil",
... )
>>> print(result.selected_host)
HostType.TLP
"""

from __future__ import annotations
import math

from dataclasses import dataclass, field
from enum import Enum
from typing import Optional

from digitalmodel.common import validate

from .benchmarks import _label_key


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------

class HostType(str, Enum):
    """Enumeration of offshore host facility types."""

    TLP = "TLP"
    SPAR = "Spar"
    SEMI = "Semi"
    FPSO = "FPSO"
    SUBSEA_TIEBACK = "Subsea_Tieback"
    # Dry-tree unit: column-stabilised floating production unit carrying surface
    # (dry) trees for continuous well access (FrPS / floating-production-spar
    # class variant). Added for concept screening (W6). Depth/CAPEX bands sit
    # between Spar and Semi; its differentiator is dry-tree continuous access,
    # rewarded by the intervention axis. Bands here are GENERIC GoM defaults.
    DRY_TREE_UNIT = "Dry_Tree_Unit"


# ---------------------------------------------------------------------------
# Data classes
# ---------------------------------------------------------------------------

@dataclass
class ConceptOption:
    """A single ranked host concept option with score and rationale.

    Attributes
    ----------
    host_type : HostType
        The facility type being evaluated.
    score : float
        Composite suitability score 0-100 (higher is better).
    capex_estimate_usd_bn : tuple[float, float]
        Indicative CAPEX range (low, high) in USD billions.
    rationale : str
        Human-readable explanation of score drivers.
    """

    host_type: HostType
    score: float
    capex_estimate_usd_bn: tuple[float, float]
    rationale: str


@dataclass
class ConceptSelectionResult:
    """Full concept selection output with ranked options.

    Attributes
    ----------
    ranked_options : list[ConceptOption]
        Host types ordered by score descending (best first).
    selected_host : HostType
        The top-ranked recommendation, or None if no host is feasible.
    summary : str
        One-paragraph plain-text summary for FDP reports.
    """

    ranked_options: list[ConceptOption]
    selected_host: Optional[HostType]
    summary: str


# ---------------------------------------------------------------------------
# Internal constants (GoM benchmark data)
# ---------------------------------------------------------------------------

# Hard depth limits per host type (metres)
_DEPTH_LIMITS: dict[HostType, tuple[float, float]] = {
    HostType.TLP:            (300.0,   1800.0),
    HostType.SPAR:           (1200.0,  3000.0),
    HostType.SEMI:           (600.0,   2500.0),
    HostType.FPSO:           (600.0,   3000.0),
    HostType.SUBSEA_TIEBACK: (100.0,   3000.0),
    HostType.DRY_TREE_UNIT:  (900.0,   2600.0),   # dry-tree FPU band (Spar/Semi overlap)
}

# Optimal depth bands per host type (metres, based on GoM analogues)
_OPTIMAL_DEPTH: dict[HostType, tuple[float, float]] = {
    HostType.TLP:            (500.0,  1600.0),
    HostType.SPAR:           (1500.0, 2500.0),
    HostType.SEMI:           (1000.0, 2200.0),
    HostType.FPSO:           (800.0,  2500.0),
    HostType.SUBSEA_TIEBACK: (100.0,  2000.0),
    HostType.DRY_TREE_UNIT:  (1100.0, 2400.0),
}

# Reservoir size thresholds (MMbbl)
_TIEBACK_MAX_RESERVOIR = 50.0    # below this → tieback preferred
_TIEBACK_MARGINAL_RESERVOIR = 150.0
_STANDALONE_THRESHOLD = 200.0    # above this → full standalone host

# Distance thresholds (km)
_TIEBACK_PREFERRED_KM = 15.0
_TIEBACK_MARGINAL_KM = 30.0
_TIEBACK_MAX_VIABLE_KM = 60.0

# Valid fluid types
_VALID_FLUID_TYPES = {"oil", "gas", "condensate"}

# Core host types ranked by the legacy :func:`concept_selection` API. DRY_TREE_UNIT
# is a screening-only extension (W6) — fully scored via the shared helpers, but
# deliberately excluded from the legacy ranker so its established 5-option contract
# and downstream consumers (subsea_bridge) are unchanged. W6's screen_concepts()
# opts DRY_TREE_UNIT in explicitly via its own candidate list.
LEGACY_HOST_TYPES: tuple[HostType, ...] = (
    HostType.TLP,
    HostType.SPAR,
    HostType.SEMI,
    HostType.FPSO,
    HostType.SUBSEA_TIEBACK,
)


# ---------------------------------------------------------------------------
# Scoring helpers
# ---------------------------------------------------------------------------

def _depth_score(host: HostType, depth: float) -> float:
    """Return 0-100 depth suitability score. 0 if outside hard limits."""
    lo, hi = _DEPTH_LIMITS[host]
    if depth < lo or depth > hi:
        return 0.0

    opt_lo, opt_hi = _OPTIMAL_DEPTH[host]
    if opt_lo <= depth <= opt_hi:
        return 100.0
    # Linear ramp from edge to optimal
    if depth < opt_lo:
        return 60.0 + 40.0 * (depth - lo) / max(opt_lo - lo, 1.0)
    # depth > opt_hi
    return 60.0 + 40.0 * (hi - depth) / max(hi - opt_hi, 1.0)


def _reservoir_score(host: HostType, reservoir_mmbbl: float, distance_km: Optional[float]) -> float:
    """Score 0-100 based on reservoir size fit for host type."""
    if host is HostType.SUBSEA_TIEBACK:
        if reservoir_mmbbl <= _TIEBACK_MAX_RESERVOIR:
            return 100.0
        if reservoir_mmbbl <= _TIEBACK_MARGINAL_RESERVOIR:
            # linearly reduce from 100→50
            frac = (reservoir_mmbbl - _TIEBACK_MAX_RESERVOIR) / (
                _TIEBACK_MARGINAL_RESERVOIR - _TIEBACK_MAX_RESERVOIR
            )
            return 100.0 - 50.0 * frac
        # Large reservoir — tieback technically possible but suboptimal
        return max(5.0, 50.0 - (reservoir_mmbbl - _TIEBACK_MARGINAL_RESERVOIR) / 10.0)
    else:
        # Standalone hosts: penalise small reservoirs (economics marginal)
        if reservoir_mmbbl < 50.0:
            return 30.0
        if reservoir_mmbbl < _STANDALONE_THRESHOLD:
            return 60.0 + 40.0 * (reservoir_mmbbl - 50.0) / (_STANDALONE_THRESHOLD - 50.0)
        return 100.0


def _distance_score(host: HostType, distance_km: Optional[float]) -> float:
    """Score 0-100 based on distance to nearest existing infrastructure."""
    if host is HostType.SUBSEA_TIEBACK:
        if distance_km is None:
            return 0.0
        if distance_km <= _TIEBACK_PREFERRED_KM:
            return 100.0
        if distance_km <= _TIEBACK_MARGINAL_KM:
            # 100→60 linearly
            frac = (distance_km - _TIEBACK_PREFERRED_KM) / (
                _TIEBACK_MARGINAL_KM - _TIEBACK_PREFERRED_KM
            )
            return 100.0 - 40.0 * frac
        if distance_km <= _TIEBACK_MAX_VIABLE_KM:
            frac = (distance_km - _TIEBACK_MARGINAL_KM) / (
                _TIEBACK_MAX_VIABLE_KM - _TIEBACK_MARGINAL_KM
            )
            return 60.0 - 55.0 * frac
        return max(0.0, 5.0 - (distance_km - _TIEBACK_MAX_VIABLE_KM) * 0.1)
    else:
        # Standalone hosts: close infra is nice (topsides synergy) but not critical
        if distance_km is None:
            return 70.0  # neutral — standalone doesn't depend on nearby infra
        if distance_km < 10.0:
            return 60.0  # slightly penalised vs tieback if very close
        return 80.0


def _fluid_score(host: HostType, fluid_type: str) -> float:
    """Score 0-100 based on fluid type suitability."""
    if fluid_type in ("gas", "condensate"):
        # FPSO and Semi have superior gas processing / storage
        weights = {
            HostType.FPSO:           95.0,
            HostType.SEMI:           85.0,
            HostType.SPAR:           75.0,
            HostType.TLP:            65.0,
            HostType.SUBSEA_TIEBACK: 70.0,
            HostType.DRY_TREE_UNIT:  75.0,
        }
    else:  # oil
        weights = {
            HostType.TLP:            90.0,
            HostType.SEMI:           85.0,
            HostType.SPAR:           85.0,
            HostType.FPSO:           80.0,
            HostType.SUBSEA_TIEBACK: 80.0,
            HostType.DRY_TREE_UNIT:  88.0,        # dry-tree oil field strength
        }
    return weights[host]


def _composite_score(
    host: HostType,
    depth: float,
    reservoir_mmbbl: float,
    distance_km: Optional[float],
    fluid_type: str,
) -> float:
    """Weighted composite score 0-100."""
    depth_s = _depth_score(host, depth)
    if depth_s == 0.0:
        return 0.0  # outside hard depth limit → immediately disqualified

    if host is HostType.SUBSEA_TIEBACK and (distance_km is None or math.isinf(distance_km)):
        return 0.0  # no receiving infrastructure
    reservoir_s = _reservoir_score(host, reservoir_mmbbl, distance_km)
    distance_s = _distance_score(host, distance_km)
    fluid_s = _fluid_score(host, fluid_type)

    # Weights: depth is most critical, then reservoir, distance, fluid
    return (
        0.40 * depth_s
        + 0.30 * reservoir_s
        + 0.20 * distance_s
        + 0.10 * fluid_s
    )


def _build_rationale(
    host: HostType,
    score: float,
    depth: float,
    reservoir_mmbbl: float,
    distance_km: Optional[float],
    fluid_type: str,
) -> str:
    """Construct a short human-readable rationale string."""
    depth_s = _depth_score(host, depth)
    res_s = _reservoir_score(host, reservoir_mmbbl, distance_km)
    dist_s = _distance_score(host, distance_km)
    flu_s = _fluid_score(host, fluid_type)
    dist_str = f"{distance_km:.0f} km" if distance_km is not None else "unknown"
    return (
        f"{host.value} score={score:.1f}: "
        f"depth={depth:.0f}m (score {depth_s:.0f}), "
        f"reservoir={reservoir_mmbbl:.0f} MMbbl (score {res_s:.0f}), "
        f"distance={dist_str} (score {dist_s:.0f}), "
        f"fluid={fluid_type} (score {flu_s:.0f})."
    )


_HOST_BY_LABEL = {_label_key(h.value): h for h in HostType}


def _host_weights(weights: object) -> dict[HostType, float]:
    """Key empirical probabilities by host at the ranker boundary.

    ``benchmarks`` labels the tieback ``"Subsea Tieback"`` while
    ``HostType`` spells it ``"Subsea_Tieback"``; both name one host.
    """
    if not hasattr(weights, "items"):
        raise ValueError(f"empirical_weights must be a mapping, got {weights!r}")
    result: dict[HostType, float] = {}
    for key, value in weights.items():
        if not isinstance(key, str) or not key.strip():
            raise ValueError(f"empirical_weights keys must be nonempty text, got {key!r}")
        try:
            probability = validate.in_range(f"empirical_weights[{key}]", value, 0, 1)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        host = _HOST_BY_LABEL.get(_label_key(key))
        if host is None:
            continue
        if host in result:
            raise ValueError(f"empirical_weights names {host.value} more than once")
        result[host] = probability
    return result


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

def concept_selection(
    water_depth: float,
    reservoir_size_mmbbl: float,
    distance_to_infra_km: Optional[float],
    fluid_type: str,
    empirical_weights: Optional[dict[str, float]] = None,
) -> ConceptSelectionResult:
    """Rank offshore host facility options for a deepwater field development.

    Uses GoM benchmarks (GoM-UD-Spar, Mars, Atlantis, Thunder Horse, Appomattox,
    Whale, Mad Dog, Stones, Lucius, Ursa) to score TLP, Spar, Semi,
    FPSO, and Subsea Tieback options.

    Parameters
    ----------
    water_depth : float
        Field water depth in metres (must be > 0).
    reservoir_size_mmbbl : float
        Estimated recoverable reserves in million barrels (must be > 0).
    distance_to_infra_km : float or None
        Distance to the nearest existing host facility or pipeline in km.
        Pass None if no infrastructure exists in the region.
    fluid_type : str
        Primary fluid type: 'oil', 'gas', or 'condensate'.
    empirical_weights : dict[str, float], optional
        Empirical probability weights from SubseaIQ benchmark data,
        keyed by concept type name (e.g. ``{"TLP": 0.45, "Semi": 0.30}``).
        Keys match a host ignoring case and the separator, so the
        benchmark label ``"Subsea Tieback"`` weights ``Subsea_Tieback``.
        Keys naming no host are ignored. Values must be real and in [0, 1].
        When provided, these are blended into the composite score as
        an additional factor (10% weight).  Generated by
        :func:`benchmarks.concept_probability_matrix` or
        :func:`benchmarks.predict_concept_type`.

    Returns
    -------
    ConceptSelectionResult
        Ranked options (highest score first), selected host, and summary text.

    Raises
    ------
    ValueError
        If water_depth or reservoir_size_mmbbl is not a finite real number
        > 0, distance_to_infra_km is not None, infinity or a finite real
        number >= 0, fluid_type is unrecognised, or empirical_weights is not
        a mapping of text labels to real probabilities in [0, 1] naming each
        host at most once.

    Examples
    --------
    >>> result = concept_selection(896, 100, 50, "oil")
    >>> result.selected_host.value
    'TLP'
    """
    # #5364: refuse NaN and values with no physical meaning. The validate
    # helpers also refuse booleans, NumPy booleans, timedelta, datetime,
    # complex, masked and text values; the API reports them as ValueError.
    try:
        water_depth = validate.positive("water_depth", water_depth)
        reservoir_size_mmbbl = validate.positive("reservoir_size_mmbbl", reservoir_size_mmbbl)
        # None or an infinite distance means no infrastructure nearby.
        if distance_to_infra_km is not None:
            distance = validate.real("distance_to_infra_km", distance_to_infra_km)
            if distance != math.inf:
                distance = validate.non_negative("distance_to_infra_km", distance)
            distance_to_infra_km = distance
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    fluid_lower = fluid_type.lower() if isinstance(fluid_type, str) else ""
    if fluid_lower not in _VALID_FLUID_TYPES:
        raise ValueError(
            f"fluid_type must be one of {sorted(_VALID_FLUID_TYPES)}, got {fluid_type!r}."
        )

    # Import locally: the estimator imports HostType from this module.
    from .capex_estimator import reference_capex_range

    if empirical_weights is not None:
        empirical_weights = _host_weights(empirical_weights)

    # --- Score all host types ---
    # Iterate the legacy core set (5) so this API's contract is stable; W6's
    # concept_screening opts DRY_TREE_UNIT in via its own candidate list.
    options: list[ConceptOption] = []
    for host in LEGACY_HOST_TYPES:
        score = _composite_score(
            host=host,
            depth=water_depth,
            reservoir_mmbbl=reservoir_size_mmbbl,
            distance_km=distance_to_infra_km,
            fluid_type=fluid_lower,
        )

        # Blend empirical weights if provided (#2053)
        if empirical_weights is not None and score > 0.0:
            empirical_prob = empirical_weights.get(host, 0.0)
            # Scale probability (0-1) to score space (0-100)
            empirical_score = empirical_prob * 100.0
            # Rebalance: 90% deterministic + 10% empirical
            score = 0.90 * score + 0.10 * empirical_score

        rationale = _build_rationale(
            host=host,
            score=score,
            depth=water_depth,
            reservoir_mmbbl=reservoir_size_mmbbl,
            distance_km=distance_to_infra_km,
            fluid_type=fluid_lower,
        )
        options.append(
            ConceptOption(
                host_type=host,
                score=round(score, 2),
                capex_estimate_usd_bn=reference_capex_range(host),
                rationale=rationale,
            )
        )

    # Sort descending by score
    options.sort(key=lambda o: o.score, reverse=True)

    if options[0].score == 0:
        return ConceptSelectionResult(options, None, "No feasible host for the supplied depth "
                                      "and receiving infrastructure.")
    selected = options[0].host_type
    dist_str = f"{distance_to_infra_km:.0f} km" if distance_to_infra_km is not None else "no nearby infrastructure"
    empirical_note = " Empirical SubseaIQ weights applied." if empirical_weights else ""
    summary = (
        f"Concept Selection Result for {water_depth:.0f} m water depth, "
        f"{reservoir_size_mmbbl:.0f} MMbbl {fluid_lower} field, "
        f"{dist_str} from nearest infrastructure. "
        f"Recommended host: {selected.value} "
        f"(composite score {options[0].score:.1f}/100). "
        f"GoM analogues considered: GoM-UD-Spar (Spar, 2438 m), "
        f"Mars (TLP, 896 m), Atlantis (Semi, 2150 m), "
        f"Thunder Horse (Semi, 1844 m), Stones (FPSO, 2900 m)."
        f"{empirical_note}"
    )

    return ConceptSelectionResult(
        ranked_options=options,
        selected_host=selected,
        summary=summary,
    )


# ---------------------------------------------------------------------------
# Vessel-type → Platform-type mapping (Issue #1973)
# ---------------------------------------------------------------------------

# Maps worldenergydata vessel_type / vessel_subtype strings to HostType.
# Used for linking registered fleet vessels to concept-selection platform types.
_VESSEL_TO_HOST: dict[str, HostType] = {
    # Direct mappings
    "fpso": HostType.FPSO,
    "semi_submersible": HostType.SEMI,
    "semisubmersible": HostType.SEMI,
    "spar": HostType.SPAR,
    "tlp": HostType.TLP,
    "tension_leg_platform": HostType.TLP,
    # Drilling rigs map to their closest host analogue
    "drillship": HostType.FPSO,  # ship-shaped hull
    "jack_up": HostType.SUBSEA_TIEBACK,  # shallow-water
    # Construction/installation vessels — typically semi-submersible hull forms
    "crane_vessel": HostType.SEMI,
    "pipelay_vessel": HostType.FPSO,  # ship-shaped
    "dive_support_vessel": HostType.FPSO,
    "platform_supply_vessel": HostType.FPSO,
    "anchor_handler": HostType.FPSO,
}


def vessel_type_to_host_type(
    vessel_type: Optional[str] = None,
    vessel_subtype: Optional[str] = None,
) -> Optional[HostType]:
    """Map a worldenergydata vessel type to a concept-selection HostType.

    Checks *vessel_subtype* first (more specific), then *vessel_type*.
    Returns ``None`` if no mapping exists.

    Parameters
    ----------
    vessel_type : str or None
        The vessel_type field from a normalised fleet record.
    vessel_subtype : str or None
        The vessel_subtype field from a normalised fleet record.

    Returns
    -------
    HostType or None
    """
    for candidate in (vessel_subtype, vessel_type):
        if candidate is not None:
            key = str(candidate).lower().strip()
            if key in _VESSEL_TO_HOST:
                return _VESSEL_TO_HOST[key]
    return None


def concept_selection_with_benchmarks(
    water_depth: float,
    reservoir_size_mmbbl: float,
    distance_to_infra_km: Optional[float],
    fluid_type: str,
    benchmark_projects: list,
) -> ConceptSelectionResult:
    """Concept selection with empirical weighting from SubseaIQ benchmarks.

    Convenience wrapper that derives empirical probability weights from
    benchmark data and feeds them into :func:`concept_selection`.

    Parameters
    ----------
    water_depth : float
        Field water depth in metres (must be > 0).
    reservoir_size_mmbbl : float
        Estimated recoverable reserves in MMbbl (must be > 0).
    distance_to_infra_km : float or None
        Distance to nearest infrastructure in km, or None.
    fluid_type : str
        Primary fluid: 'oil', 'gas', or 'condensate'.
    benchmark_projects : list
        List of :class:`benchmarks.SubseaProject` objects from SubseaIQ data.

    Returns
    -------
    ConceptSelectionResult
        Same as :func:`concept_selection` but with empirical weights applied.
    """
    from .benchmarks import predict_concept_type

    prediction = predict_concept_type(
        projects=benchmark_projects,
        water_depth=water_depth,
        reservoir_size_mmbbl=reservoir_size_mmbbl,
        distance_to_infra_km=distance_to_infra_km,
    )

    # Map benchmark concept names to HostType values for compatibility
    # SubseaIQ uses "Subsea Tieback" but HostType uses "Subsea_Tieback"
    # Spellings that differ only in case and separator name one host, so
    # their probabilities are summed before concept_selection sees them;
    # concept_selection still refuses a host named twice by a caller.
    mapped_weights: dict[str, float] = {}
    _NAME_MAP = {
        _label_key("Subsea Tieback"): "Subsea_Tieback",
        _label_key("Semi-submersible"): "Semi",
        _label_key("Fixed Platform"): "TLP",  # closest standalone analogue
    }
    for concept, prob in prediction.probabilities.items():
        host = _HOST_BY_LABEL.get(_label_key(concept))
        mapped_name = host.value if host else _NAME_MAP.get(_label_key(concept), concept)
        mapped_weights[mapped_name] = mapped_weights.get(mapped_name, 0.0) + prob

    return concept_selection(
        water_depth=water_depth,
        reservoir_size_mmbbl=reservoir_size_mmbbl,
        distance_to_infra_km=distance_to_infra_km,
        fluid_type=fluid_type,
        empirical_weights=mapped_weights,
    )
