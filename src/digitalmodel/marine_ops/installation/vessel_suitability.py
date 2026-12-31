"""
ABOUTME: Reusable, confidence-weighted vessel suitability ranking for a lift.

Promotes the confidence-weighted capability scoring from the demo into a library
API the GTM suitability work (#591/#592) and chat workflows can call directly.
For a lift requirement it ranks the installation fleet (worldenergydata source of
truth + curated, via `vessel_db.installation_vessels`) by capability margin
weighted by data confidence, and flags whether each ranking is *defensible*.

References:
    DNV-RP-H103 (2011) -- Modelling and Analysis of Marine Operations
"""

from __future__ import annotations

import re
from dataclasses import dataclass, field
from typing import Optional

from digitalmodel.common.validate import in_range
from digitalmodel.lifting_lug.code_checks import lift_dynamic_factor
from digitalmodel.marine_ops._checks import positive
from digitalmodel.marine_ops.vessel_db.confidence import (
    ConfidenceTier,
    capability_score,
)
from digitalmodel.marine_ops.vessel_db.loader import (
    installation_vessels,
    normalize_vessel_name,
)

# Data-source -> base confidence tier for the crane SWL value.
_SOURCE_TIER = {
    "worldenergydata": ConfidenceTier.CITED,  # real IMO + published reach
    "curated": ConfidenceTier.BROCHURE,  # operator brochure / web research
}


@dataclass
class LiftRequirement:
    """What a lift needs of a vessel.

    Give ``daf`` (the project's dynamic factor) or ``lift_location`` ("onshore",
    "inshore" or "offshore"), which takes it from DNVGL-ST-N001 (2016) Table 16-1
    at ``weight_te``, the static hook load. ``daf_basis`` records which was used.
    """

    weight_te: float
    radius_m: float
    daf: Optional[float] = None
    min_dp_class: Optional[int] = None  # e.g. 2 or 3; None = no requirement
    deck_area_m2: Optional[float] = None  # required free deck area
    lift_location: Optional[str] = None
    daf_basis: str = field(init=False, default="")

    def __post_init__(self) -> None:
        positive(weight_te=self.weight_te, radius_m=self.radius_m)
        self.daf, self.daf_basis = lift_dynamic_factor(
            self.weight_te, self.daf, self.lift_location
        )


@dataclass
class SuitabilityResult:
    vessel: str
    score: float  # 0..100, confidence-weighted
    defensible: bool
    confidence: ConfidenceTier  # weakest-link tier
    swl_at_radius_te: float
    margin: float  # SWL@radius / (weight * daf-free) static
    limiting_factors: list[str] = field(default_factory=list)
    source: str = ""


def _dp_int(dp_class: object) -> Optional[int]:
    """Return a single integral DP class in [0, 3], or None for a gap.

    Accept real scalars, standalone digits with optional zero decimals,
    or matching DP/Class designations in text. Ignore unrelated counts.
    """
    if isinstance(dp_class, str):
        text = dp_class.strip()
        tokens = re.findall(r"\b(?:DP(?:[ -]*class)?|class)[ -]*([0-9][\w./-]*)", text, re.I)
        classes = set()
        for token in tokens or [text]:
            match = re.fullmatch(r"([0-3])(?:\.0+)?", token)
            if not match:
                return None
            classes.add(int(match[1]))
        if len(classes) != 1:
            return None
        dp_class = classes.pop()
    try:
        level = in_range("dp_class", dp_class, 0, 3)
    except (TypeError, ValueError):
        return None
    return int(level) if level.is_integer() else None


def crane_rating(info: dict, radius_m: float) -> tuple[float | None, bool]:
    """Best individual rating in tonnes and whether only a headline is available."""
    curves = [info["crane_curve"]]
    if "aux_crane_curve" in info:
        curves.append(info["aux_crane_curve"])
    if all(len(c.radii_m) == 1 and c.radii_m[0] == 0 for c in curves):
        return curves[0].capacity_at_radius(radius_m), True
    supported = (
        curve.capacity_at_radius(radius_m) for curve in curves
        if len(curve.radii_m) and min(curve.radii_m) <= radius_m <= max(curve.radii_m)
    )
    return max(supported, default=None), False


def assess_vessel(name: str, info: dict, req: LiftRequirement) -> SuitabilityResult:
    """Score one installation-vessel entry (from installation_vessels) for a lift."""
    rating, headline_only = crane_rating(info, req.radius_m)
    swl = rating if rating is not None else 0.0
    static_margin = swl / req.weight_te if req.weight_te > 0 else 0.0
    dyn_margin = swl / (req.weight_te * req.daf) if req.weight_te > 0 else 0.0

    base_tier = _SOURCE_TIER.get(info.get("source", ""), ConfidenceTier.GENERIC)
    # Headline-only SWL (no published radius curve) is weaker evidence.
    if rating is None:
        base_tier = ConfidenceTier.GAP
    crane_tier = (
        ConfidenceTier.ESTIMATED
        if headline_only and base_tier.score > ConfidenceTier.ESTIMATED.score
        else base_tier
    )

    margins = {"crane_swl": dyn_margin}
    confidences = {"crane_swl": crane_tier}

    # Optional gated factors.
    if req.min_dp_class is not None:
        dp = _dp_int(info.get("dp_class"))
        margins["dp_class"] = (dp / req.min_dp_class) if dp else 0.0
        confidences["dp_class"] = ConfidenceTier.CITED if dp else ConfidenceTier.GAP
    if req.deck_area_m2 is not None:
        deck = info.get("deck_area_m2")
        margins["deck_area"] = (deck / req.deck_area_m2) if deck else 0.0
        confidences["deck_area"] = ConfidenceTier.CITED if deck else ConfidenceTier.GAP

    cs = capability_score("heavy_lift", margins, confidences)
    return SuitabilityResult(
        vessel=name,
        score=cs.score,
        defensible=cs.defensible,
        confidence=cs.confidence,
        swl_at_radius_te=swl,
        margin=round(static_margin, 2),
        limiting_factors=cs.limiting_factors,
        source=info.get("source", ""),
    )


def rank_fleet(req: LiftRequirement, base=None) -> list[SuitabilityResult]:
    """Rank every installation vessel for the lift, best (highest score) first."""
    fleet = installation_vessels(base)
    results = [assess_vessel(name, info, req) for name, info in fleet.items()]
    results.sort(key=lambda r: r.score, reverse=True)
    return results


def assess_named(
    vessel_name: str, req: LiftRequirement, base=None
) -> Optional[SuitabilityResult]:
    """Suitability for a single named vessel (normalised match), or None."""
    target = normalize_vessel_name(vessel_name)
    for name, info in installation_vessels(base).items():
        if normalize_vessel_name(name) == target:
            return assess_vessel(name, info, req)
    return None
