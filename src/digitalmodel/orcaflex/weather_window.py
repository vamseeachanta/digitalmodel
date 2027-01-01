"""Weather window analysis for marine operations.

Provides wave scatter diagram processing, operability tables from Hs/Tp limits,
persistence analysis (consecutive hours below threshold), seasonal variation,
and waiting-on-weather (WoW) statistics.

Does NOT require OrcFxAPI — operates on hindcast / metocean data.

References:
    - DNV-RP-H103: Modelling and Analysis of Marine Operations (weather criteria)
    - DNV-OS-H101 / DNV-ST-N001: Marine Operations, General
    - API RP 2MET: Metocean Design and Operating Conditions
    - Noble Denton 0027/ND: General Guidelines for Marine Operations
"""

import math
from typing import Dict, List, Optional, Sequence

import numpy as np
from pydantic import BaseModel, Field, field_validator, model_validator

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit


# ---------------------------------------------------------------------------
# Scatter diagram
# ---------------------------------------------------------------------------

class ScatterDiagram(BaseModel):
    """Wave scatter diagram (Hs-Tp joint probability).

    Reference: DNV-RP-C205 Section 3.3 — joint distribution of Hs and Tp.
    """
    hs_bins: List[float] = Field(
        default=[0.5, 1.0, 1.5, 2.0, 2.5, 3.0, 3.5, 4.0, 4.5, 5.0, 5.5, 6.0],
        description="Upper bin edges for Hs (m)",
    )
    tp_bins: List[float] = Field(
        default=[4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16],
        description="Upper bin edges for Tp (s)",
    )
    occurrences: Optional[List[List[float]]] = Field(
        None,
        description="2D array [n_hs x n_tp] of occurrence counts or probabilities",
    )

    @field_validator("hs_bins", "tp_bins", mode="before")
    @classmethod
    def _refuse_bad_edges(cls, value, info):
        """Refuse a NaN, infinite, boolean, time, text or complex bin edge."""
        return validate.finite_values(info.field_name, value).tolist()

    @field_validator("occurrences", mode="before")
    @classmethod
    def _refuse_bad_cells(cls, value):
        """Refuse boolean, NaN, infinite or negative cells (#6408)."""
        if value is not None:
            _check_cells(value)
        return value

    @model_validator(mode="after")
    def _refuse_shape_mismatch(self) -> "ScatterDiagram":
        """Refuse a scatter that is not one row per Hs bin, one cell per Tp bin.

        A cell outside the bins cannot be placed, and leaving it out of the
        total overstates operability (#6623 after-merge read).
        """
        if self.occurrences is not None:
            _check_shape(self.occurrences, len(self.hs_bins), len(self.tp_bins))
        return self

    def generate_default_scatter(self) -> List[List[float]]:
        """Generate a default scatter diagram (GOM-like distribution).

        This is a simplified synthetic distribution for demonstration.
        For real projects, use site-specific hindcast data.

        Returns:
            2D list of occurrence probabilities.
        """
        n_hs = len(self.hs_bins)
        n_tp = len(self.tp_bins)
        scatter = np.zeros((n_hs, n_tp))

        for i, hs in enumerate(self.hs_bins):
            for j, tp in enumerate(self.tp_bins):
                # Bivariate distribution (simplified log-normal-like)
                hs_mid = hs - 0.25
                tp_mid = tp - 0.5
                # Most probable Tp for given Hs: Tp ≈ 4.5 * sqrt(Hs)
                tp_peak = 4.5 * math.sqrt(max(hs_mid, 0.1))
                # Gaussian-ish kernel
                prob = math.exp(-0.5 * ((hs_mid - 1.5) / 1.2) ** 2) * \
                       math.exp(-0.5 * ((tp_mid - tp_peak) / 1.5) ** 2)
                scatter[i, j] = max(0, prob)

        # Normalise to sum to 1
        total = scatter.sum()
        if total > 0:
            scatter = scatter / total

        return scatter.tolist()

    def get_occurrences(self) -> np.ndarray:
        """Return occurrences as numpy array, generating default if not provided."""
        if self.occurrences is not None:
            return np.array(self.occurrences)
        return np.array(self.generate_default_scatter())

    def total_probability_below(self, hs_limit: float, tp_limit: Optional[float] = None) -> float:
        """Calculate total probability of sea states below thresholds.

        Args:
            hs_limit: Maximum significant wave height (m): a real scalar
                (Python or NumPy integer or float, or a 0-d numeric array);
                +/-inf are accepted and give 1 or 0.
            tp_limit: Maximum peak period (s), same domain, or None for no
                Tp limit.

        Occurrences may be counts or probabilities: the operable sum is divided
        by the sum of all cells, so the result is a share of that total (#6408).
        The scatter must have one row per Hs bin and one cell per Tp bin; any
        other shape is refused, so no supplied cell leaves the total.

        Returns:
            Total probability (0-1), rounded to 4 decimals.

        Raises:
            TypeError: ``hs_limit`` or ``tp_limit`` is not a real scalar
                (a bool, np.bool_, timedelta64, datetime, text, complex or
                None ``hs_limit``).
            ValueError: ``hs_limit`` or ``tp_limit`` is NaN; a cell is boolean,
                a time value, text, complex, NaN, infinite or negative; the
                scatter shape does not match the bins; or the cells sum to zero.
        """
        hs_limit = validate.real("hs_limit", hs_limit)
        if math.isnan(hs_limit):
            raise ValueError("hs_limit must not be NaN")
        if tp_limit is not None:
            tp_limit = validate.real("tp_limit", tp_limit)
            if math.isnan(tp_limit):
                raise ValueError("tp_limit must not be NaN")
        if self.occurrences is not None:
            # Repeated here to cover assignment after construction.
            _check_cells(self.occurrences)
            _check_shape(self.occurrences, len(self.hs_bins), len(self.tp_bins))
        scatter = np.asarray(self.get_occurrences(), dtype=float)
        below, total = self._sums(scatter, hs_limit, tp_limit)
        if not math.isfinite(total):
            # Finite cells whose sum overflows: the share is unchanged when
            # every cell is divided by the largest one first.
            below, total = self._sums(scatter / scatter.max(), hs_limit, tp_limit)
        if total <= 0.0:
            raise ValueError("scatter has no occurrences within its Hs/Tp bins")
        return round(float(below / total), 4)

    def _sums(self, scatter: np.ndarray, hs_limit: float, tp_limit: Optional[float]):
        """Return (operable sum, total sum) over every cell of the scatter."""
        below = 0.0
        total = 0.0
        with np.errstate(over="ignore"):
            for i, hs in enumerate(self.hs_bins):
                for j, tp in enumerate(self.tp_bins):
                    total += scatter[i, j]
                    if within_limit(hs, hs_limit) and (
                        tp_limit is None or within_limit(tp, tp_limit)
                    ):
                        below += scatter[i, j]
        return below, total


def _check_cells(rows) -> None:
    """Raise ValueError unless every cell is a finite, non-negative number."""
    if (
        isinstance(rows, (str, bytes))
        or not hasattr(rows, "__iter__")
        or getattr(rows, "ndim", 2) != 2
    ):
        raise ValueError("scatter occurrences must be a 2D array of numbers")
    for row in rows:
        if isinstance(row, (str, bytes)) or not hasattr(row, "__iter__"):
            raise ValueError("scatter occurrences must be a 2D array of numbers")
        for cell in row:
            # A 0-d bool array is not np.bool_, and float() reads it as 1.0.
            if isinstance(cell, (bool, np.bool_)) or getattr(cell, "dtype", None) == bool:
                raise ValueError("scatter occurrences must be numbers, not booleans")
            if getattr(cell, "ndim", 0) != 0:
                raise ValueError(f"scatter occurrence {cell!r} is not a single number")
            try:
                value = float(cell)
            except OverflowError:
                raise ValueError(
                    f"scatter occurrences must be finite, got {cell!r}"
                ) from None
            except (TypeError, ValueError):
                raise ValueError(f"scatter occurrence {cell!r} is not a number") from None
            if not math.isfinite(value) or value < 0.0:
                raise ValueError(
                    "scatter occurrences must be finite and non-negative, got "
                    f"{cell!r}"
                )
        # The shared check also refuses what float() reads silently: a
        # timedelta64 or datetime64 cell, text such as "3", and a 0-d object
        # array holding a bool.
        validate.non_negative_values("scatter occurrences", _unwrap(row))


def _unwrap(row):
    """Replace each 0-d array cell by its element, so a hidden bool shows."""
    if isinstance(row, np.ndarray):
        return row
    return [
        cell[()] if isinstance(cell, np.ndarray) and cell.ndim == 0 else cell
        for cell in row
    ]


def _check_shape(rows, n_hs: int, n_tp: int) -> None:
    """Raise ValueError unless rows hold one row per Hs bin, one cell per Tp bin."""
    lengths = [len(row) for row in rows]
    if len(lengths) != n_hs or any(n != n_tp for n in lengths):
        raise ValueError(
            f"scatter occurrences must be {n_hs} rows of {n_tp} cells (one row "
            "per Hs bin, one cell per Tp bin); got rows of lengths "
            f"{lengths}. Add a bin for cells beyond the last edge rather than "
            "leave them out."
        )


# ---------------------------------------------------------------------------
# Operability table
# ---------------------------------------------------------------------------

class OperabilityInput(BaseModel):
    """Input for wave-only operability calculation.

    Only Hs and Tp criteria can be evaluated from an Hs/Tp scatter diagram.
    Non-None wind/current limits are rejected because their joint occurrence
    data are unavailable; omitting them requests a wave-only assessment.
    """
    hs_limit: float = Field(2.5, gt=0.0, description="Operational Hs limit (m)")
    tp_limit: Optional[float] = Field(None, gt=0.0, description="Operational Tp limit (s)")
    wind_limit_mps: Optional[float] = Field(
        None, gt=0.0,
        description="Wind speed limit (m/s); non-None rejected by wave-only model",
    )
    current_limit_mps: Optional[float] = Field(
        None, gt=0.0,
        description="Current speed limit (m/s); non-None rejected by wave-only model",
    )
    scatter: ScatterDiagram = Field(default_factory=ScatterDiagram)

    @model_validator(mode="after")
    def _require_wave_only_limits(self) -> "OperabilityInput":
        """Reject unsupported active criteria rather than silently ignore them."""
        unsupported = [
            name for name in ("wind_limit_mps", "current_limit_mps")
            if getattr(self, name) is not None
        ]
        if unsupported:
            raise ValueError(
                "Cannot evaluate " + ", ".join(unsupported)
                + " from an Hs/Tp scatter diagram. OperabilityInput supports "
                "only hs_limit and tp_limit. Omit wind/current limits only for "
                "a wave-only assessment; combined criteria require joint "
                "wave, wind and current occurrence data."
            )
        return self

    def calculate_operability(self) -> Dict[str, Optional[float]]:
        """Calculate wave-only operability percentage.

        Raises:
            ValueError: A wind/current limit is active, including one added
                through assignment or a trusted-data model copy.

        Returns:
            Dict with wave-only operability metrics.
        """
        self._require_wave_only_limits()
        prob = self.scatter.total_probability_below(self.hs_limit, self.tp_limit)

        return {
            "operability_pct": round(prob * 100.0, 1),
            "non_operability_pct": round((1.0 - prob) * 100.0, 1),
            "hs_limit_m": self.hs_limit,
            "tp_limit_s": self.tp_limit,
        }


class OperabilityTable(BaseModel):
    """Generate operability for a range of Hs limits.

    Reference: Noble Denton 0027/ND Section 4.
    """
    hs_limits: List[float] = Field(
        default=[1.0, 1.5, 2.0, 2.5, 3.0, 3.5, 4.0, 5.0],
        description="Hs limits to evaluate (m)",
    )
    scatter: ScatterDiagram = Field(default_factory=ScatterDiagram)

    def generate_table(self) -> List[Dict[str, float]]:
        """Generate operability vs Hs limit table.

        Returns:
            List of dicts with hs_limit and operability_pct.
        """
        return [
            {
                "hs_limit_m": hs,
                "operability_pct": round(self.scatter.total_probability_below(hs) * 100.0, 1),
            }
            for hs in self.hs_limits
        ]


# ---------------------------------------------------------------------------
# Persistence analysis
# ---------------------------------------------------------------------------

class PersistenceResult(BaseModel):
    """Result of persistence (weather window) analysis."""
    hs_limit: float = Field(..., description="Hs threshold (m)")
    mean_window_hours: float = Field(..., description="Mean weather window duration (hours)")
    median_window_hours: float = Field(..., description="Median weather window duration (hours)")
    p10_window_hours: float = Field(..., description="10th percentile window (hours)")
    p90_window_hours: float = Field(..., description="90th percentile window (hours)")
    max_window_hours: float = Field(..., description="Maximum weather window (hours)")
    num_windows: int = Field(..., description="Number of windows found")
    total_hours_below: float = Field(..., description="Total hours below threshold")


def analyse_persistence(
    hs_timeseries: np.ndarray,
    hs_limit: float,
    time_step_hours: float = 3.0,
) -> PersistenceResult:
    """Analyse persistence of weather windows in Hs time series.

    A 'weather window' is a consecutive period where Hs <= hs_limit.

    Args:
        hs_timeseries: Array of Hs values (m).
        hs_limit: Operational Hs limit (m).
        time_step_hours: Time step between observations (hours).

    Returns:
        PersistenceResult with window statistics.

    Raises:
        ValueError: if ``time_step_hours`` is not finite and positive, or
            ``hs_limit`` is not finite. A NaN Hs value stays a gap.

    Reference: DNV-OS-H101 Section 3, Noble Denton 0027/ND.
    """
    # Window hours are steps x step length, so a zero, negative or NaN step
    # would go straight into the result; a NaN limit fails every comparison
    # and would report a record with no workable window (#6210).
    if not math.isfinite(time_step_hours) or time_step_hours <= 0:
        raise ValueError("time_step_hours must be finite and positive")
    if not math.isfinite(hs_limit):
        raise ValueError("hs_limit must be finite")
    below = np.array([within_limit(hs, hs_limit) for hs in hs_timeseries], dtype=bool)
    total_below = float(np.sum(below)) * time_step_hours

    # Find consecutive windows
    windows: List[float] = []
    current_window = 0
    for val in below:
        if val:
            current_window += 1
        else:
            if current_window > 0:
                windows.append(current_window * time_step_hours)
            current_window = 0
    if current_window > 0:
        windows.append(current_window * time_step_hours)

    if len(windows) == 0:
        return PersistenceResult(
            hs_limit=hs_limit,
            mean_window_hours=0.0,
            median_window_hours=0.0,
            p10_window_hours=0.0,
            p90_window_hours=0.0,
            max_window_hours=0.0,
            num_windows=0,
            total_hours_below=total_below,
        )

    arr = np.array(windows)
    return PersistenceResult(
        hs_limit=hs_limit,
        mean_window_hours=round(float(np.mean(arr)), 1),
        median_window_hours=round(float(np.median(arr)), 1),
        p10_window_hours=round(float(np.percentile(arr, 10)), 1),
        p90_window_hours=round(float(np.percentile(arr, 90)), 1),
        max_window_hours=round(float(np.max(arr)), 1),
        num_windows=len(windows),
        total_hours_below=round(total_below, 1),
    )


# ---------------------------------------------------------------------------
# Seasonal variation
# ---------------------------------------------------------------------------

class SeasonalOperability(BaseModel):
    """Monthly/seasonal operability statistics.

    Reference: API RP 2MET Section 5.
    """
    month_names: List[str] = Field(
        default=["Jan", "Feb", "Mar", "Apr", "May", "Jun",
                 "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"],
    )
    operability_pct: List[float] = Field(
        default=[40, 45, 55, 65, 75, 85, 90, 88, 80, 65, 50, 42],
        description="Monthly operability percentages (example for North Sea)",
    )
    hs_limit: float = Field(2.5, gt=0.0, description="Hs limit used (m)")

    def best_months(self, min_operability: float = 70.0) -> List[str]:
        """Return months with operability above threshold.

        Args:
            min_operability: Minimum operability % to be considered suitable.

        Returns:
            List of suitable month names.
        """
        return [
            m for m, op in zip(self.month_names, self.operability_pct)
            if within_limit(min_operability, op)
        ]

    def annual_average(self) -> float:
        """Annual average operability (%)."""
        return round(sum(self.operability_pct) / len(self.operability_pct), 1)


# ---------------------------------------------------------------------------
# Waiting on Weather (WoW) statistics
# ---------------------------------------------------------------------------

class WoWEstimate(BaseModel):
    """Waiting-on-Weather estimate for operation planning.

    Use estimate_wow_hours for operability screening or replay_wow_hours
    for a fixed-duration operation in a regularly sampled Hs record.

    References: Noble Denton 0027/ND Section 4, DNV-OS-H101.
    """
    operation_duration_hours: float = Field(72.0, gt=0.0, description="Reference operation duration (hours)")
    operability_pct: float = Field(70.0, gt=0.0, le=100.0, description="Operability (%)")
    contingency_factor: float = Field(1.5, ge=1.0, description="Contingency factor on WoW")

    def estimate_wow_hours(self) -> Dict[str, float]:
        """Screen using the operability fraction, ignoring storm clustering.

        Return the historical estimates rounded to one decimal place.
        Raise ValueError when operability_pct is so small that the wait is
        not a finite number of hours (#8420).
        """
        op_frac = self.operability_pct / 100.0
        summary = None
        if op_frac > 0.0:
            wow_base = (1.0 / op_frac - 1.0) * self.operation_duration_hours
            summary = self._duration_summary(wow_base)
        if summary is None or not all(math.isfinite(v) for v in summary.values()):
            raise ValueError(
                f"operability_pct={self.operability_pct!r} gives no finite wait in hours"
            )
        return {k: round(v, 1) for k, v in summary.items()}

    def screening_wow_hours(self) -> Dict[str, float]:
        """Alias for the operability screening estimate."""
        return self.estimate_wow_hours()

    def replay_wow_hours(
        self, hs_timeseries: Sequence[float], hs_limit: float, time_step_hours: float = 1.0
    ) -> Dict[str, float]:
        """Replay a fixed operation as in metocean-stats WeatherWindow 1.3.

        Each sample covers one time step. A full window requires consecutive
        samples at or below the inclusive Hs maximum. NaN breaks a window.
        HourlyCampaign retains its separate strict stop threshold (Hs < limit).

        Average waits to the next feasible start, including zero waits.
        Starts after the last feasible start are right-censored and excluded.
        Raise ValueError if no complete window exists. The conditional mean
        ignores operability_pct. Only the design wait includes contingency.
        """
        if not math.isfinite(time_step_hours) or time_step_hours <= 0:
            raise ValueError("time_step_hours must be finite and positive")
        hs = np.asarray(hs_timeseries, dtype=float)
        if hs.ndim != 1 or np.isinf(hs).any() or (hs < 0).any():
            raise ValueError("expected a series of nonnegative Hs values or NaN")
        if not math.isfinite(hs_limit) or hs_limit <= 0:
            raise ValueError("hs_limit must be finite and positive")

        steps = math.ceil(self.operation_duration_hours / time_step_hours)
        bad = np.r_[0, np.cumsum(~(hs <= hs_limit))]
        starts = np.flatnonzero(bad[steps:] == bad[:-steps])
        if not starts.size:
            raise ValueError("no complete weather window for the operation")

        # Between feasible starts d steps apart the waits are d-1, ..., 0.
        gaps = np.diff(starts, prepend=-1).astype(float)
        mean_steps = np.sum(gaps * (gaps - 1) / 2) / (starts[-1] + 1)
        return self._duration_summary(float(mean_steps * time_step_hours))

    def _duration_summary(self, wow_base: float) -> Dict[str, float]:
        wow_design = wow_base * self.contingency_factor
        total_duration = self.operation_duration_hours + wow_design
        return {
            "base_wow_hours": wow_base,
            "design_wow_hours": wow_design,
            "total_operation_hours": total_duration,
            "total_operation_days": total_duration / 24.0,
        }
