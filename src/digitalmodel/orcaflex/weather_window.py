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
        """Refuse edges that are not finite, non-negative and increasing (#9851)."""
        return _check_edges(info.field_name, value)

    @field_validator("occurrences", mode="before")
    @classmethod
    def _refuse_bad_cells(cls, value):
        """Refuse boolean, NaN, infinite or negative cells (#6408)."""
        if value is not None:
            _check_cells(value)
        return value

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
            hs_limit: Maximum significant wave height (m).
            tp_limit: Maximum peak period (s). If None, no Tp limit.

        Occurrences may be counts or probabilities: the operable sum is divided
        by the sum of all cells that have both an Hs and a Tp bin, so the result
        is a share of that total (#6408). Cells beyond the bins are not counted.

        Returns:
            Total probability (0-1), rounded to 4 decimals.

        Accepted domain: each limit is a finite real scalar (``tp_limit`` may
        be None); bin edges are finite, non-negative and strictly increasing.
        Edges and cells are checked again here, so values assigned after
        construction are refused too (#9851).

        Raises:
            TypeError: a limit is not a real scalar (boolean, text, complex,
                None for ``hs_limit``).
            ValueError: a limit is NaN or infinite; an edge is not finite,
                negative or out of order; a cell is not a finite,
                non-negative number; or the counted cells sum to zero.
        """
        hs_limit = validate.finite("hs_limit", hs_limit)
        if tp_limit is not None:
            tp_limit = validate.finite("tp_limit", tp_limit)
        _check_edges("hs_bins", self.hs_bins)
        _check_edges("tp_bins", self.tp_bins)
        if self.occurrences is not None:
            _check_cells(self.occurrences)  # also covers assignment after construction
        scatter = self.get_occurrences()
        below = 0.0
        total = 0.0
        for i, hs in enumerate(self.hs_bins):
            for j, tp in enumerate(self.tp_bins):
                if i < scatter.shape[0] and j < scatter.shape[1]:
                    total += scatter[i, j]
                    if within_limit(hs, hs_limit) and (
                        tp_limit is None or within_limit(tp, tp_limit)
                    ):
                        below += scatter[i, j]
        if total <= 0.0:
            raise ValueError("scatter has no occurrences within its Hs/Tp bins")
        return round(float(below / total), 4)


def _check_edges(name: str, edges) -> List[float]:
    """Return ``edges`` as floats; raise ValueError unless they are finite,
    non-negative and strictly increasing. Two edges within ``rel_tol=1e-9``
    of each other count as repeated."""
    try:
        values = validate.non_negative_values(name, edges)
    except TypeError as exc:
        raise ValueError(f"{name} must be finite, non-negative numbers: {exc}") from None
    if values.ndim != 1:
        raise ValueError(f"{name} must be a 1D list of bin edges")
    for low, high in zip(values[:-1], values[1:]):
        if high <= low or math.isclose(low, high, rel_tol=1e-9):
            raise ValueError(f"{name} must be strictly increasing, got {low!r} then {high!r}")
    return values.tolist()


def _check_cells(rows) -> None:
    """Raise ValueError unless every cell is a finite, non-negative number.

    Rows must be lists, tuples or arrays: a set has no cell order. Each row is
    checked with ``validate.non_negative_values`` before any float cast, so
    booleans, text, complex, time values, None and masked cells are refused
    without a ``ComplexWarning`` (#9851).
    """
    if isinstance(rows, (str, bytes)) or not isinstance(rows, (list, tuple, np.ndarray)):
        raise ValueError("scatter occurrences must be a 2D array of numbers")
    if np.ma.isMaskedArray(rows) and np.ma.getmask(rows).any():
        raise ValueError("scatter occurrences must not have masked cells")
    for row in rows:
        if not isinstance(row, (list, tuple, np.ndarray)) or np.ndim(row) != 1:
            raise ValueError("scatter occurrences must be a 2D array of numbers")
        try:
            validate.non_negative_values("scatter occurrences", row)
        except TypeError as exc:
            raise ValueError(f"scatter occurrences must be numbers: {exc}") from None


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

    @field_validator(
        "hs_limit", "tp_limit", "wind_limit_mps", "current_limit_mps", mode="before"
    )
    @classmethod
    def _refuse_coercion(cls, value, info):
        """Refuse booleans, text and complex before pydantic casts them (#9851)."""
        if value is None:
            return value
        try:
            return validate.positive(info.field_name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from None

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
                through assignment or a trusted-data model copy; or
                ``hs_limit``/``tp_limit`` is not finite and positive.
            TypeError: A limit assigned after construction is not a real
                scalar (boolean, text, complex).

        Returns:
            Dict with wave-only operability metrics.
        """
        self._require_wave_only_limits()
        validate.positive("hs_limit", self.hs_limit)  # assignment skips the field check
        if self.tp_limit is not None:
            validate.positive("tp_limit", self.tp_limit)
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
