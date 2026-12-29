"""
ABOUTME: Nearest-neighbour hull form lookup by target vessel dimensions.
ABOUTME: Returns closest matching hull with similarity score and scaling factors.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Any, Optional, Union

import numpy as np

from .catalog import HullCatalog, HullCatalogEntry
from .panel_catalog import PanelCatalog, PanelCatalogEntry


# ---------------------------------------------------------------------------
# Built-in fallback hull set
# ---------------------------------------------------------------------------

_SEAWATER_T_M3 = 1.025

#: Block coefficients assumed for the built-in hulls (#6747). They are typical
#: screening values for each form, not taken from a cited source; BOX-50 is a
#: rectangular box, so Cb = 1 by geometry. Displacement = Cb * 1.025 * L * B * T.
_ASSUMED_BLOCK_COEFFICIENT: dict[str, float] = {
    "FST": 0.85,  # floating storage tanker, full form (assumed)
    "FPSO": 0.85,  # ship-shaped FPSO, full form (assumed)
    "LNGC": 0.75,  # LNG carrier, finer form (assumed)
    "BOX": 1.0,  # rectangular box
}

_BUILTIN_DIMENSIONS: list[tuple[str, float, float, float]] = [
    ("FST-100", 100.0, 18.0, 5.5),
    ("FST-150", 150.0, 25.0, 7.0),
    ("LNGC-250", 250.0, 43.0, 11.5),
    ("LNGC-300", 300.0, 50.0, 13.0),
    ("FPSO-260", 260.0, 46.0, 14.0),
    ("FPSO-320", 320.0, 60.0, 18.0),
    ("BOX-50", 50.0, 12.0, 2.0),
    ("SEMI-100", 100.0, 80.0, 22.0),
]


def _builtin_hull(hull_id: str, loa_m: float, beam_m: float, draft_m: float) -> dict:
    """Built-in record; a semi-submersible gets no displacement, because its
    L x B x T box encloses open water and Cb is not defined for it."""
    cb = _ASSUMED_BLOCK_COEFFICIENT.get(hull_id.split("-")[0])
    displacement = None if cb is None else cb * _SEAWATER_T_M3 * loa_m * beam_m * draft_m
    return {
        "hull_id": hull_id,
        "loa_m": loa_m,
        "beam_m": beam_m,
        "draft_m": draft_m,
        "block_coefficient": cb,
        "displacement_t": displacement,
    }


_BUILTIN_HULLS: list[dict] = [_builtin_hull(*dims) for dims in _BUILTIN_DIMENSIONS]

# Normalisation reference values (order-of-magnitude typical for the fleet)
_NORM_LOA_M = 200.0
_NORM_BEAM_M = 40.0
_NORM_DRAFT_M = 12.0

#: Best score below which no hull is returned. Local screening convention, not a
#: physical limit: the normalised distance is then above 3, i.e. the dimensions
#: differ by several reference lengths.
MIN_SIMILARITY_SCORE = 0.05


# ---------------------------------------------------------------------------
# Data classes
# ---------------------------------------------------------------------------


@dataclass
class HullLookupTarget:
    """Target vessel dimensions for hull form lookup."""

    loa_m: float
    beam_m: float
    draft_m: float
    displacement_t: Optional[float] = None


@dataclass
class HullMatch:
    """Result of a nearest-neighbour hull form lookup."""

    hull_id: str
    similarity_score: float
    scaling_factors: dict
    matched_entry: Any
    source: str
    #: Target over candidate displacement. None when either is not known.
    #: It does not enter the similarity score (HL-17). Built-in displacements
    #: come from an assumed block coefficient, so against them it is a screen.
    displacement_ratio: Optional[float] = None


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------


def _normalised_distance(
    target: HullLookupTarget,
    loa_m: float,
    beam_m: float,
    draft_m: float,
) -> float:
    """Compute normalised L2 distance between target and a candidate hull.

    Each dimension is normalised by a reference value to make the
    three axes comparable before computing the Euclidean distance.
    """
    d_loa = (target.loa_m - loa_m) / _NORM_LOA_M
    d_beam = (target.beam_m - beam_m) / _NORM_BEAM_M
    d_draft = (target.draft_m - draft_m) / _NORM_DRAFT_M
    return math.sqrt(d_loa**2 + d_beam**2 + d_draft**2)


def _distance_to_score(distance: float) -> float:
    """Convert a non-negative L2 distance to a similarity score in [0, 1].

    Uses a decaying exponential so that:
    - distance = 0.0  → score = 1.0 (exact match)
    - distance → inf  → score → 0.0
    """
    return math.exp(-distance)


def _scaling_factors(
    target: HullLookupTarget,
    loa_m: float,
    beam_m: float,
    draft_m: float,
) -> dict:
    """Return per-dimension scale factors to resize the candidate to the target."""
    return {
        "loa": target.loa_m / loa_m if loa_m > 0 else 1.0,
        "beam": target.beam_m / beam_m if beam_m > 0 else 1.0,
        "draft": target.draft_m / draft_m if draft_m > 0 else 1.0,
    }


def _displacement_ratio(target: HullLookupTarget, entry: Any) -> Optional[float]:
    """Target displacement over that of a candidate record, when both are known."""
    if isinstance(entry, dict):
        known = entry.get("displacement_t")
    elif isinstance(entry, HullCatalogEntry):
        known = entry.profile.displacement
    else:
        known = entry.displacement_t
    if target.displacement_t is None or known is None:
        return None
    if isinstance(known, (bool, np.bool_)) or not math.isfinite(known) or known <= 0:
        raise ValueError("catalog displacement_t must be a finite positive number")
    return float(target.displacement_t) / float(known)


def _validate_target(target: HullLookupTarget) -> None:
    """Require finite positive dimensions and any supplied displacement."""
    for name in ("loa_m", "beam_m", "draft_m"):
        value = getattr(target, name)
        if value is None or isinstance(value, (bool, np.bool_)) or not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be a finite positive number")

    displacement = target.displacement_t
    if displacement is not None:
        try:
            valid = (
                not isinstance(displacement, (bool, np.bool_))
                and math.isfinite(displacement)
                and displacement > 0
            )
        except (TypeError, ValueError, OverflowError):
            valid = False
        if not valid:
            raise ValueError("displacement_t must be a finite positive number")
        # Archimedes: a hull inside the box L x B x T cannot displace more than
        # the box does in seawater.
        limit = float(target.loa_m) * float(target.beam_m) * float(target.draft_m) * _SEAWATER_T_M3
        if displacement > limit:
            raise ValueError(
                f"displacement_t {displacement} exceeds the {limit:.0f} t of the box "
                "loa_m x beam_m x draft_m in seawater"
            )


# ---------------------------------------------------------------------------
# Lookup engine
# ---------------------------------------------------------------------------


class HullLookup:
    """Nearest-neighbour hull form lookup.

    Uses normalised L2 distance across [loa, beam, draft] dimensions to
    rank candidate hulls. Falls back to the built-in hull set when the
    supplied catalog contains no entries with valid dimensions.

    Args:
        catalog: Optional ``HullCatalog`` instance whose registered profiles
                 are used as candidates. When *None* or empty, the built-in
                 fallback set is used instead.
    """

    def __init__(
        self,
        catalog: Optional[Union[HullCatalog, PanelCatalog]] = None,
    ) -> None:
        self._catalog = catalog
        self._candidates: list[dict] = self._build_candidates()

    # ------------------------------------------------------------------
    # Public API
    # ------------------------------------------------------------------

    def find_closest(
        self, target: HullLookupTarget, n: int = 3
    ) -> list[HullMatch]:
        """Return the top-*n* closest hull forms, ordered by similarity.

        Args:
            target: Target vessel dimensions.
            n: Positive integer number of results to return; excludes booleans.
               If fewer candidates are available, return all of them.

        Returns:
            List of ``HullMatch`` objects, best match first. The score uses
            length, beam and draft only; a supplied displacement is compared
            in ``displacement_ratio``.

        Raises:
            ValueError: If n is not a positive integer, required dimensions
                        are missing or not finite positive numbers, or supplied
                        displacement is not a finite positive number, or the
                        best score is below ``MIN_SIMILARITY_SCORE``.
        """
        if isinstance(n, bool) or not isinstance(n, int) or n <= 0:
            raise ValueError("n must be a positive integer")
        _validate_target(target)
        scored = self._score_all(target)
        scored.sort(key=lambda x: x.similarity_score, reverse=True)
        best = scored[0]
        if best.similarity_score < MIN_SIMILARITY_SCORE:
            raise ValueError(
                f"no similar hull: the nearest is {best.hull_id!r} with score "
                f"{best.similarity_score:.2g} (minimum {MIN_SIMILARITY_SCORE})"
            )
        return scored[:n]

    def get_hull_form(self, target: HullLookupTarget) -> HullMatch:
        """Return the single best-matching hull form.

        Args:
            target: Target vessel dimensions.

        Returns:
            Best ``HullMatch``.

        Raises:
            ValueError: If required dimensions are missing or not finite
                        positive numbers, or supplied displacement is not a
                        finite positive number, or the best score is below
                        ``MIN_SIMILARITY_SCORE``.
        """
        matches = self.find_closest(target, n=1)
        return matches[0]

    # ------------------------------------------------------------------
    # Private helpers
    # ------------------------------------------------------------------

    def _build_candidates(self) -> list[dict]:
        """Extract candidate records from the catalog or fall back to built-ins."""
        candidates: list[dict] = []

        if self._catalog is not None:
            if isinstance(self._catalog, HullCatalog):
                candidates = self._candidates_from_hull_catalog(self._catalog)
            elif isinstance(self._catalog, PanelCatalog):
                candidates = self._candidates_from_panel_catalog(self._catalog)

        if not candidates:
            candidates = [
                {
                    "hull_id": h["hull_id"],
                    "loa_m": h["loa_m"],
                    "beam_m": h["beam_m"],
                    "draft_m": h["draft_m"],
                    "entry": h,
                    "source": "builtin",
                }
                for h in _BUILTIN_HULLS
            ]

        return candidates

    @staticmethod
    def _candidates_from_hull_catalog(
        catalog: HullCatalog,
    ) -> list[dict]:
        """Build candidate list from a ``HullCatalog``."""
        result = []
        for hull_id in catalog.list_hulls():
            entry: HullCatalogEntry = catalog.get_hull(hull_id)
            p = entry.profile
            if p.length_bp > 0 and p.beam > 0 and p.draft > 0:
                result.append(
                    {
                        "hull_id": hull_id,
                        "loa_m": p.length_bp,
                        "beam_m": p.beam,
                        "draft_m": p.draft,
                        "entry": entry,
                        "source": "catalog",
                    }
                )
        return result

    @staticmethod
    def _candidates_from_panel_catalog(
        catalog: PanelCatalog,
    ) -> list[dict]:
        """Build candidate list from a ``PanelCatalog``."""
        result = []
        for entry in catalog.entries:
            loa = entry.length_m
            beam = entry.beam_m
            draft = entry.draft_m
            if loa and beam and draft and loa > 0 and beam > 0 and draft > 0:
                result.append(
                    {
                        "hull_id": entry.hull_id,
                        "loa_m": loa,
                        "beam_m": beam,
                        "draft_m": draft,
                        "entry": entry,
                        "source": "panel_catalog",
                    }
                )
        return result

    def _score_all(self, target: HullLookupTarget) -> list[HullMatch]:
        """Score every candidate and return unsorted list of ``HullMatch``."""
        results = []
        for cand in self._candidates:
            dist = _normalised_distance(
                target, cand["loa_m"], cand["beam_m"], cand["draft_m"]
            )
            score = _distance_to_score(dist)
            factors = _scaling_factors(
                target, cand["loa_m"], cand["beam_m"], cand["draft_m"]
            )
            results.append(
                HullMatch(
                    hull_id=cand["hull_id"],
                    similarity_score=score,
                    scaling_factors=factors,
                    matched_entry=cand["entry"],
                    source=cand["source"],
                    displacement_ratio=_displacement_ratio(target, cand["entry"]),
                )
            )
        return results


# ---------------------------------------------------------------------------
# Convenience function
# ---------------------------------------------------------------------------


def get_hull_form(target_dimensions: dict) -> HullMatch:
    """Convenience function for one-shot hull form lookup.

    Args:
        target_dimensions: Dict with keys ``loa_m``, ``beam_m``, ``draft_m``
                           and optionally ``displacement_t``.

    Returns:
        Best-matching ``HullMatch``.

    Raises:
        ValueError: If required keys are missing, dimensions are invalid,
                    or the best score is below ``MIN_SIMILARITY_SCORE``.

    Example::

        match = get_hull_form({"loa_m": 250, "beam_m": 43, "draft_m": 11.5})
        print(match.hull_id)           # "LNGC-250"
        print(match.similarity_score)  # close to 1.0
    """
    required = ("loa_m", "beam_m", "draft_m")
    missing = [k for k in required if k not in target_dimensions]
    if missing:
        raise ValueError(
            f"target_dimensions is missing required keys: {missing}"
        )

    target = HullLookupTarget(
        loa_m=target_dimensions["loa_m"],
        beam_m=target_dimensions["beam_m"],
        draft_m=target_dimensions["draft_m"],
        displacement_t=target_dimensions.get("displacement_t"),
    )
    lookup = HullLookup()
    return lookup.get_hull_form(target)


def closest_hull(length: float, beam: float, draft: float, *,
                 catalog: Optional[Union[HullCatalog, PanelCatalog]] = None) -> HullMatch:
    """Return the nearest catalogue hull for dimensions in metres.

    Reuses HullLookup: distance = sqrt((delta_length / 200)^2 +
    (delta_beam / 40)^2 + (delta_draft / 12)^2), score = exp(-distance).
    These are existing lookup normalization scales, not physical tolerances.
    Ties retain catalogue order. HullCatalog length is between perpendiculars;
    PanelCatalog length is overall length. Match the target length convention
    to the supplied catalogue. With no usable catalogue entries, the existing
    built-in fallback is used; HullMatch.source makes that provenance explicit.
    """
    return HullLookup(catalog).get_hull_form(HullLookupTarget(length, beam, draft))


__all__ = [
    "HullLookupTarget",
    "HullMatch",
    "HullLookup",
    "get_hull_form",
    "closest_hull",
]
