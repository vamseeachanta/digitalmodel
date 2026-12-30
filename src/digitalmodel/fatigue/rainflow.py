"""
Rainflow Cycle Counting for Time-Series Fatigue Analysis

Provides rainflow counting via pyLife's FourPointDetector, stress range
histogramming, and an end-to-end fatigue life pipeline that connects
time series -> rainflow -> histogram -> Miner's damage -> design life.

References:
    ASTM E1049-85 Standard Practices for Cycle Counting in Fatigue Analysis
    pyLife v2.2 rainflow module documentation
"""

import numpy as np
import pandas as pd
from pylife.stress.rainflow import FourPointDetector
from pylife.stress.rainflow.recorders import LoopValueRecorder

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import positive

from .damage import miner_damage
from .sn_curves import get_sn_curve


def _checked_series(time_series) -> np.ndarray:
    """Return ``time_series`` as a 1-D float array or raise ValueError naming it."""
    if np.ma.is_masked(time_series):
        raise ValueError("time_series contains masked samples")
    raw = np.asarray(time_series)
    if raw.dtype == bool:
        raise ValueError("time_series must hold numbers, not booleans")
    # A list such as [0.0, True] or an object array coerces True to 1.0, so
    # look at the entries themselves unless the container is already numeric.
    numeric_container = isinstance(time_series, (np.ndarray, pd.Series)) and (
        raw.dtype.kind in "iufc"
    )
    if not numeric_container:
        entries = np.asarray(time_series, dtype=object).ravel()
        if any(isinstance(v, (bool, np.bool_)) for v in entries):
            raise ValueError("time_series must hold numbers, not booleans")
    if raw.dtype.kind == "c":
        raise ValueError("time_series must hold real numbers, not complex values")
    if raw.dtype.kind not in "iuf":
        try:
            raw = raw.astype(float)
        except (TypeError, ValueError) as exc:
            raise ValueError(f"time_series must hold real numbers: {exc}") from None
    values = raw.astype(float)
    if values.ndim != 1:
        raise ValueError(
            f"time_series must be a 1-D sequence (got {values.ndim} dimensions)"
        )
    if not values.size:
        raise ValueError("time_series must not be empty")
    if np.isnan(values).any():
        raise ValueError("time_series must not contain NaN values")
    if not np.isfinite(values).all():
        raise ValueError("time_series must not contain infinite values")
    return values


def rainflow_count(
    time_series: np.ndarray | pd.Series,
    time: np.ndarray | pd.Series | None = None,
) -> pd.DataFrame:
    """
    Perform rainflow cycle counting on a stress time series.

    Implements ASTM E1049-85 (Reapproved 2017), Sec. 5.4.4 "Rainflow
    Counting". Closed hysteresis loops are found with pyLife's
    FourPointDetector, which gives the same full cycles as the three-point
    procedure of Sec. 5.4.4; the residual reversals left at the end of the
    history are counted as half-cycles (0.5), as Sec. 5.4.4 counts the
    remaining ranges. For the Fig. 6 history of the standard,
    [-2, 1, -3, 5, -1, 3, -4, 4, -2], the counts are range 3: 0.5, 4: 1.5,
    6: 0.5, 8: 1.0 and 9: 0.5 cycles (the table in Sec. 5.4.4).

    Parameters
    ----------
    time_series : array-like
        1-D sequence of stress or load values in any consistent unit
        (e.g. MPa). Every value must be a finite real number; booleans,
        NaN, infinity, non-numeric entries and arrays of more than one
        dimension are refused with a ValueError naming ``time_series``.
    time : array-like, optional
        Corresponding time array. Stored for reference but not used
        in counting. When given it must be 1-D and the same length as
        ``time_series``.

    Returns
    -------
    pd.DataFrame
        Columns: 'stress_range', 'mean_stress', 'cycles', in the unit of
        the input. Each row is one counted cycle (1.0) or half-cycle (0.5).
        A constant or one-point history has no reversal and gives no row.

    Raises
    ------
    ValueError
        If ``time_series`` or ``time`` is outside the input contract above.
    """
    signal = pd.Series(_checked_series(time_series))
    if time is not None:
        times = np.asarray(time)
        if times.ndim != 1 or times.shape[0] != signal.shape[0]:
            raise ValueError(
                "time must be 1-D and the same length as time_series "
                f"(got shape {times.shape}, time_series has {signal.shape[0]} values)"
            )

    recorder = LoopValueRecorder()
    detector = FourPointDetector(recorder)
    detector.process(signal)

    # -- Full cycles from closed hysteresis loops --
    rows = []
    frm = np.asarray(recorder.values_from, dtype=float)
    to = np.asarray(recorder.values_to, dtype=float)
    if len(frm) > 0:
        stress_range = np.abs(to - frm)
        mean_stress = (to + frm) / 2.0
        for sr, ms in zip(stress_range, mean_stress):
            rows.append({"stress_range": sr, "mean_stress": ms, "cycles": 1.0})

    # -- Half-cycles from residual turning points --
    residuals = detector.residuals
    if len(residuals) > 1:
        for i in range(len(residuals) - 1):
            sr = abs(residuals[i + 1] - residuals[i])
            if sr == 0.0:
                # A constant or one-point history has no reversal (#5965).
                continue
            ms = (residuals[i] + residuals[i + 1]) / 2.0
            rows.append({"stress_range": float(sr), "mean_stress": float(ms), "cycles": 0.5})

    if not rows:
        return pd.DataFrame(columns=["stress_range", "mean_stress", "cycles"])

    return pd.DataFrame(rows)


def stress_histogram(
    cycle_counts: pd.DataFrame,
    bin_edges: np.ndarray | None = None,
    n_bins: int = 20,
) -> pd.DataFrame:
    """
    Bin rainflow cycle counts into a stress range histogram.

    Parameters
    ----------
    cycle_counts : pd.DataFrame
        Output from :func:`rainflow_count` with columns
        'stress_range' and 'cycles'.
    bin_edges : array-like, optional
        Explicit bin edges. If *None*, ``n_bins`` equally spaced bins
        are generated spanning the data range. Explicit edges must cover
        every stress range.
    n_bins : int
        Number of bins when ``bin_edges`` is not provided (default 20).

    Returns
    -------
    pd.DataFrame
        Columns: 'stress_range' (bin centre) and 'cycles' (weighted sum).
        Rows with a stress range of exactly 0 are left out.
        Compatible with :func:`~digitalmodel.fatigue.damage.miner_damage`.

    Raises
    ------
    ValueError
        If explicit ``bin_edges`` leave out any cycle; dropping cycles would
        understate the damage.
        If ``cycle_counts`` lacks the 'stress_range' or 'cycles' column.
    """
    if bin_edges is None and (
        isinstance(n_bins, bool) or not isinstance(n_bins, (int, np.integer)) or n_bins <= 0
    ):
        raise ValueError("n_bins must be a positive integer")
    missing = [c for c in ("stress_range", "cycles") if c not in cycle_counts.columns]
    if missing:
        raise ValueError(f"cycle_counts lacks column(s) {missing}")

    # A zero range does no damage; binning would move it to a positive bin
    # centre (#5965), so it is left out before binning.
    ranges = np.asarray(cycle_counts["stress_range"].values, dtype=float)
    weights = np.asarray(cycle_counts["cycles"].values, dtype=float)
    keep = ranges != 0.0
    ranges = ranges[keep]
    weights = weights[keep]
    if ranges.size == 0:
        return pd.DataFrame(columns=["stress_range", "cycles"])

    if bin_edges is None:
        lo = ranges.min()
        hi = ranges.max()
        # Avoid degenerate single-value range
        if np.isclose(lo, hi):
            hi = lo + 1.0
        bin_edges = np.linspace(lo, hi, n_bins + 1)
    else:
        bin_edges = np.asarray(bin_edges, dtype=float)
        if ranges.min() < bin_edges[0] or ranges.max() > bin_edges[-1]:
            raise ValueError(
                f"bin_edges [{bin_edges[0]:g}, {bin_edges[-1]:g}] do not cover the "
                f"stress ranges [{ranges.min():g}, {ranges.max():g}]"
            )

    # Weighted histogram: sum cycle counts per bin
    counts, edges = np.histogram(ranges, bins=bin_edges, weights=weights)

    centres = (edges[:-1] + edges[1:]) / 2.0

    # Drop empty bins
    mask = counts > 0
    return pd.DataFrame({
        "stress_range": centres[mask],
        "cycles": counts[mask],
    }).reset_index(drop=True)


def fatigue_life(
    time_series: np.ndarray | pd.Series,
    sn_curve_name: str,
    environment: str = "air",
    n_bins: int = 20,
    target_years: float = 25.0,
) -> dict:
    """
    End-to-end fatigue pipeline: time series to design life assessment.

    Steps:
        1. Rainflow cycle counting
        2. Stress range histogramming for display
        3. Miner damage accumulation on unbinned cycles
        4. Design life evaluation

    Parameters
    ----------
    time_series : array-like
        1-D stress time history (MPa). The series is taken as one year of
        loading: ``years_to_failure`` is ``1 / damage`` with no duration
        scaling. Scale the result for any other record length.
    sn_curve_name : str
        DNV-RP-C203 curve name, e.g. 'D', 'F', 'B1'.
    environment : str
        One of 'air', 'seawater_cp', 'free_corrosion'.
    n_bins : int
        Number of histogram bins (default 20).
    target_years : float
        Required design life in years (default 25).

    Returns
    -------
    dict
        Keys:
        - damage : float — total Miner's damage for this time series
        - life_factor : float — years_to_failure / target_years
        - years_to_failure : float
        - pass_fail : str — 'PASS' or 'FAIL'
        - histogram : pd.DataFrame — binned stress histogram
        - cycle_count : pd.DataFrame — raw rainflow output
    """
    # target_years=True was read as a 1-year target; 0 raised ZeroDivisionError.
    positive("target_years", target_years)
    sn_curve = get_sn_curve(sn_curve_name, environment)
    cycles = rainflow_count(time_series)
    hist = stress_histogram(cycles, n_bins=n_bins)

    if cycles.empty:
        return {
            "damage": 0.0,
            "life_factor": float("inf"),
            "years_to_failure": float("inf"),
            "pass_fail": "PASS",
            "histogram": hist,
            "cycle_count": cycles,
        }

    damage_df = miner_damage(cycles, sn_curve)
    total_damage = damage_df.attrs["total_damage"]

    if total_damage > 0:
        years_to_failure = 1.0 / total_damage
    else:
        years_to_failure = float("inf")

    life_factor = years_to_failure / target_years

    return {
        "damage": total_damage,
        "life_factor": life_factor,
        "years_to_failure": years_to_failure,
        "pass_fail": "PASS" if within_limit(1.0, life_factor) else "FAIL",
        "histogram": hist,
        "cycle_count": cycles,
    }
