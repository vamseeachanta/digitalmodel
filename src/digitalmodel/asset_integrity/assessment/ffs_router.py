"""FFS assessment router — API 579-1 Part 4 (GML) / Part 5 (LML) / Part 6 (pitting).

Classification logic follows the applicability criteria of API 579-1/ASME FFS-1
2021 Edition:

* General Metal Loss (GML, Part 4): degradation extends over a sufficiently
  large area that the assessment length criterion L_a governs.  The degraded
  fraction of the grid exceeds the GML_FRACTION_THRESHOLD.

* Local Metal Loss (LML, Part 5): degradation is confined to a localised
  region whose longitudinal extent is small relative to the shell diameter.

* Pitting (Part 6): many small, mutually separated sharp minima standing
  against an essentially sound background — as opposed to contiguous loss.
  Detected by a simple, documented heuristic (all conditions must hold, so
  grids that previously classified GML/LML keep their classification):

    1. at least ``_PITTING_MIN_PIT_COUNT`` distinct pits (connected
       components of readings below the pit threshold),
    2. the pitted cells cover at most ``_PITTING_MAX_PITTED_FRACTION`` of
       the grid (sharp minima, not area loss),
    3. the largest single pit spans at most
       ``_PITTING_MAX_COMPONENT_FRACTION`` of the grid (no contiguous LTA
       hiding among the pits), and
    4. the background (non-pitted) median thickness is at least
       ``_PITTING_MIN_BACKGROUND_FRACTION`` of nominal (clear contrast),
       by the decimal product or by the float ratio median / nominal.

  Pitting routes to
  :mod:`digitalmodel.asset_integrity.assessment.pitting` (conservative
  Part 6 tracer: characterization + Level 1 screen + Level 2 equivalent-LTA
  bounding).

  One or two pits that meet conditions 2 to 4 route explicitly to Part 5 (LML),
  citing Para. 6.2.5.1(f).  Every result carries a ``routing_basis`` with the
  rule applied, the reason and the reference.

The router computes the fraction of grid cells that have degraded below
(nominal_wt - DEGRADED_THRESHOLD_FRACTION * nominal_wt) to separate uniform
from localised loss patterns.  Engineers may override via ``force_type``
('GML', 'LML' or 'PITTING').
"""

from __future__ import annotations

from decimal import Decimal
from typing import TYPE_CHECKING

import numpy as np
import pandas as pd

from digitalmodel.common import validate
from .grid_parser import GridParser

if TYPE_CHECKING:
    from .pitting import PitFieldCharacterization

# Fraction of nominal WT below which a cell is considered "degraded"
_DEGRADED_FRACTION_OF_NOMINAL = 0.10  # >10 % loss counts as degraded cell

# If more than this fraction of all cells are degraded, classify as GML
_GML_FRACTION_THRESHOLD = 0.25

# --- Pitting-morphology heuristic (all must hold; see module docstring) ----
_PITTING_MIN_PIT_COUNT = 5
_PITTING_MAX_PITTED_FRACTION = 0.10
_PITTING_MAX_COMPONENT_FRACTION = 0.02
_PITTING_MIN_BACKGROUND_FRACTION = 0.95

# One pit, or two pits, on an otherwise sound grid goes to Part 5.
_ISOLATED_MAX_PIT_COUNT = 2
_ISOLATED_REFERENCE = "API 579-1/ASME FFS-1 (2021) Para. 6.2.5.1(f)"
# TODO(#4944): read Para. 6.2.5.1(f) in a verified copy and confirm whether it
# sets a spacing that makes a pair "isolated".  No distance is assumed here.

_VALID_FORCE_TYPES = {"GML", "LML", "PITTING"}
_PART = {"GML": "Part 4", "LML": "Part 5", "PITTING": "Part 6"}


def _wall_threshold(nominal: float, fraction: float) -> float:
    """Multiply decimal inputs before rounding once to the grid's float precision.

    0.400 × 0.90 is 0.360, where the float product is 0.36000000000000004,
    and 0.1 × 0.9 is 0.09, where the float product is 0.09000000000000001.
    Domain: ``nominal`` real, finite and positive; ``fraction`` in (0, 1].
    """
    nominal = validate.positive("nominal_wt_in", nominal)
    fraction = validate.in_range("cutoff fraction", fraction, 0.0, 1.0, low_inclusive=False)
    return float(Decimal(str(nominal)) * Decimal(str(fraction)))


def below_threshold(values, threshold: float) -> np.ndarray:
    """True where a measured cell is strictly below ``threshold``; NaN is never below.

    Readings must be finite real numbers. NaN, None, pd.NA and NaT mark
    unmeasured cells. Booleans, text, complex numbers and nonmissing date,
    time and duration values are refused. The threshold must be positive
    and finite.
    """
    threshold = validate.positive("threshold", threshold)
    arr = _grid_readings(values)
    return ~np.isnan(arr) & (arr < threshold)


def below_wall_cutoff(values, nominal: float, fraction: float) -> np.ndarray:
    """The one cutoff rule for degraded, flaw, pit, background and profile cells.

    A measured cell is below the cutoff when it is strictly under the decimal
    product ``fraction`` × ``nominal`` (:func:`_wall_threshold`): exactly 10 %
    loss is not degraded, and the next float below it is. The router, the
    three Level 2 flaw masks, the pit field, the pitting background and the
    sufficiency profile all use it, so one reading cannot be degraded for one
    and sound for another. No 1e-9 tolerance is applied: it would move the
    flaw-extent jump in the local-loss life search off the threshold itself
    (``tests/asset_integrity/test_local_loss_life.py`` pins it at 0.9 in).
    """
    return below_threshold(values, _wall_threshold(nominal, fraction))


def _grid_readings(grid) -> np.ndarray:
    """Check before casting and map unmeasured cells to NaN without touching the input."""
    sequence = isinstance(grid, (list, tuple))
    if np.ma.isMaskedArray(grid) or (sequence and any(np.ma.isMaskedArray(row) for row in grid)):
        if np.ma.getmaskarray(np.ma.asarray(grid)).any():
            raise ValueError("grid readings must not contain masked entries")
    raw = np.asarray(grid, dtype=object if sequence else None)
    measured = ~pd.isna(raw)
    values = np.full(raw.shape, np.nan)
    values[measured] = validate.finite_values("grid readings", raw[measured])
    return values


def _with_nan(grid):
    """Object columns can cast pd.NA before pandas applies to_numpy's na_value."""
    if isinstance(grid, pd.DataFrame) and any(dtype.kind == "O" for dtype in grid.dtypes):
        return grid.where(grid.notna(), np.nan)
    if isinstance(grid, np.ndarray) and grid.dtype.kind == "O":
        grid = grid.copy()
        grid[pd.isna(grid)] = np.nan
    return grid


def _validate_grid(grid_df, *, require_measured=True) -> int:
    if not isinstance(grid_df, pd.DataFrame) or grid_df.empty:
        raise ValueError("Thickness grid must be a non-empty DataFrame.")
    if any(dtype.kind not in "iuf" for dtype in grid_df.dtypes):
        _grid_readings(grid_df)
    return GridParser.validate_readings(grid_df, require_measured=require_measured)


class FFSRouter:
    """Classify a wall-thickness grid as GML, LML or PITTING per API 579."""

    @staticmethod
    def classify(
        grid_df: pd.DataFrame,
        nominal_od_in: float,
        nominal_wt_in: float,
        *,
        force_type: str | None = None,
    ) -> dict:
        """Classify the damage morphology and return routing metadata.

        Args:
            grid_df: Normalised wall-thickness grid (inches), rows × cols.
            nominal_od_in: Nominal pipe outside diameter (inches).
            nominal_wt_in: Nominal pipe wall thickness (inches).
            force_type: User override — ``'GML'``, ``'LML'`` or ``'PITTING'``.
                When provided the classification heuristic is bypassed and the
                user-specified type is returned.  Any other value raises
                :class:`ValueError`.

        Returns:
            dict with keys:
                assessment_type (str): ``'GML'``, ``'LML'`` or ``'PITTING'``
                degraded_fraction (float): fraction of measured cells below
                    threshold, NaN for an override without any measurements
                nominal_od_in (float): echoed input
                nominal_wt_in (float): echoed input
                auto_classified (bool): True when heuristic was used
                pitting (dict): heuristic metrics when auto-classified —
                    detected flag, pit_count, pitted_cell_fraction,
                    largest_pit_fraction, background_median_ratio,
                    sharp_pits (1 or more pits meeting all but the count)
                routing_basis (dict): rule, part, reason, reference

        Raises:
            ValueError: If force_type is not ``'GML'``, ``'LML'``,
                ``'PITTING'``, or None.
        """
        nominal_od_in = validate.positive("nominal_od_in", nominal_od_in)
        nominal_wt_in = validate.positive("nominal_wt_in", nominal_wt_in)
        if nominal_od_in <= 2 * nominal_wt_in:
            raise ValueError("nominal_od_in must exceed twice nominal_wt_in")
        grid_df = _with_nan(grid_df)
        if force_type is not None:
            if not isinstance(force_type, str):
                raise ValueError("force_type must be GML, LML, PITTING or None")
            _normalised = force_type.upper().strip()
            if _normalised not in _VALID_FORCE_TYPES:
                raise ValueError(
                    f"force_type '{force_type}' is not valid.  "
                    f"Choose from: {sorted(_VALID_FORCE_TYPES)} or None."
                )
            degraded_fraction = FFSRouter._compute_degraded_fraction(
                grid_df, nominal_wt_in, require_measured=False
            )
            return {
                "assessment_type": _normalised,
                "degraded_fraction": degraded_fraction,
                "nominal_od_in": nominal_od_in,
                "nominal_wt_in": nominal_wt_in,
                "auto_classified": False,
                "routing_basis": {
                    "rule": "USER_OVERRIDE",
                    "part": _PART[_normalised],
                    "reason": f"force_type set to {_normalised}; morphology not used.",
                    "reference": None,
                },
            }

        degraded_fraction = FFSRouter._compute_degraded_fraction(
            grid_df, nominal_wt_in
        )

        # Local import: pitting depends on level2_engine; keep router import light.
        from .pitting import characterize_pit_field

        pitting_metrics = FFSRouter.pitting_morphology(
            characterize_pit_field(grid_df, nominal_wt_in)
        )
        assessment_type, basis = FFSRouter._route(pitting_metrics, degraded_fraction)

        return {
            "assessment_type": assessment_type,
            "degraded_fraction": degraded_fraction,
            "nominal_od_in": nominal_od_in,
            "nominal_wt_in": nominal_wt_in,
            "auto_classified": True,
            "pitting": pitting_metrics,
            "routing_basis": basis,
        }

    @staticmethod
    def _route(metrics: dict, degraded_fraction: float) -> tuple[str, dict]:
        """Return the assessment type and the stated basis for it."""
        count = metrics["pit_count"]
        reference = None
        if metrics["detected"]:
            atype, rule = "PITTING", "PIT_FIELD"
            reason = (f"{count} separate pits on a sound background "
                      f"(at least {_PITTING_MIN_PIT_COUNT} needed for a pit field).")
        elif metrics["sharp_pits"] and count <= _ISOLATED_MAX_PIT_COUNT:
            atype = "LML"
            rule = "SINGLE_PIT" if count == 1 else "ISOLATED_PAIR"
            subject = "A single pit" if count == 1 else "Only two pits"
            reason = (f"{subject} on a sound background: assessed as a local thin "
                      "area under Part 5.")
            if count == 2:
                reason += (" The pair is taken as isolated because the grid holds no "
                           "other pit; no spacing limit was checked.")
            reference = _ISOLATED_REFERENCE
        else:
            general = degraded_fraction >= _GML_FRACTION_THRESHOLD
            atype, rule = ("GML" if general else "LML"), "DEGRADED_FRACTION"
            reason = (f"Degraded cell fraction {degraded_fraction:.4f} is "
                      f"{'at or above' if general else 'below'} the "
                      f"{_GML_FRACTION_THRESHOLD} general-loss threshold.")
        return atype, {"rule": rule, "part": _PART[atype], "reason": reason,
                       "reference": reference}

    @staticmethod
    def pitting_morphology(char: PitFieldCharacterization) -> dict:
        """Evaluate the documented pitting-morphology heuristic.

        Returns a small metrics dict with a ``detected`` flag.  Conservative
        by design: the conditions must hold together, so contiguous-loss grids
        (GML/LML) never flip to PITTING.
        """
        nominal_wt_in = char.nominal_wt_in
        total = max(char.total_valid_cells, 1)
        largest_fraction = char.largest_pit_cells / total
        background_limit = _wall_threshold(nominal_wt_in, _PITTING_MIN_BACKGROUND_FRACTION)
        background_ratio = (_PITTING_MIN_BACKGROUND_FRACTION
                            if char.background_median_in == background_limit
                            else char.background_median_in / nominal_wt_in)

        sharp_pits = (
            0.0 < char.pitted_cell_fraction <= _PITTING_MAX_PITTED_FRACTION
            # A one-cell loss is a pit at this grid's resolution even when the
            # grid is too small for the area fraction to show it.
            and (largest_fraction <= _PITTING_MAX_COMPONENT_FRACTION
                 or char.largest_pit_cells == 1)
            # An even count's median is a float mean that can fall one float
            # below the decimal limit; the ratio then rounds back to 0.95.
            and (char.background_median_in >= background_limit
                 or background_ratio >= _PITTING_MIN_BACKGROUND_FRACTION)
        )

        return {
            "detected": bool(sharp_pits and char.pit_count >= _PITTING_MIN_PIT_COUNT),
            "sharp_pits": bool(sharp_pits),
            "pit_count": char.pit_count,
            "pitted_cell_fraction": char.pitted_cell_fraction,
            "largest_pit_fraction": largest_fraction,
            "background_median_ratio": background_ratio,
        }

    @staticmethod
    def _compute_degraded_fraction(
        grid_df: pd.DataFrame, nominal_wt_in: float, *, require_measured: bool = True
    ) -> float:
        """Return the fraction of cells that have lost more than threshold WT."""
        total_cells = _validate_grid(grid_df, require_measured=require_measured)
        if total_cells == 0:
            # An explicit route still permits an unevaluated assessment.
            return float("nan")
        values = grid_df.to_numpy(dtype=float, na_value=np.nan)
        degraded_cells = below_wall_cutoff(
            values, nominal_wt_in, 1.0 - _DEGRADED_FRACTION_OF_NOMINAL).sum()
        return float(degraded_cells) / float(total_cells)


def routing_basis_or_unavailable(grid_df, nominal_od_in, nominal_wt_in) -> dict:
    """The automatic routing basis, or an unavailable basis for a grid without readings.

    Automatic classification still refuses an unmeasured grid; a caller that
    has already produced unevaluated screens reports the route as unavailable.
    """
    grid_df = _with_nan(grid_df)
    if _validate_grid(grid_df, require_measured=False):
        return FFSRouter.classify(grid_df, nominal_od_in, nominal_wt_in)["routing_basis"]
    validate.positive("nominal_od_in", nominal_od_in)
    validate.positive("nominal_wt_in", nominal_wt_in)
    return {"rule": "NO_MEASUREMENTS", "part": None,
            "reason": "Routing unavailable: the grid has no measured cell.",
            "reference": None}
