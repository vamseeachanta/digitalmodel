"""Reconcile measured motion against a forecast (digitalmodel #1367).

All alignment is on the shared absolute wall-clock (``MotionForecast.t`` and
``MeasuredMotion.t`` are both absolute seconds). The forecast is **resampled**
onto the measured timestamps before any metric is taken. Metrics only — the
#1360 learning loop consumes these; recalibration lives there.
"""

from __future__ import annotations

from dataclasses import dataclass
from numbers import Integral
from typing import Dict, List, Optional, Tuple

import numpy as np

from digitalmodel.marine_ops.installation.go_no_go import DecisionState

from .criteria import Criterion
from .decision import DISPLAY_LABEL, _classify
from .derived import compute_governing
from .measured import MeasuredMotion
from .models import DOF_NAMES

Offset = Tuple[float, float, float]


def _resample(forecast, t_query: np.ndarray) -> Dict[str, np.ndarray]:
    """Per-DOF interpolate the forecast onto ``t_query`` (absolute s).

    Fail-closed: raises if any query time is outside the forecast's range
    (no extrapolation beyond the predictable zone).
    """
    ft = np.asarray(forecast.t, dtype=float)
    tq = np.asarray(t_query, dtype=float)
    if tq.size and (tq.min() < ft[0] - 1e-9 or tq.max() > ft[-1] + 1e-9):
        raise ValueError(
            f"query times [{tq.min():.3f}, {tq.max():.3f}] outside forecast "
            f"range [{ft[0]:.3f}, {ft[-1]:.3f}] (no extrapolation)"
        )
    return {d: np.interp(tq, ft, np.asarray(forecast.dof[d], dtype=float))
            for d in DOF_NAMES}


def _min_samples(value) -> int:
    """Refuse a sample count that is not an integer >= 1 (#7107 F22)."""
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral) or value < 1:
        raise ValueError(f"min_overlap_samples must be an integer >= 1, got {value!r}")
    return int(value)


def seam_offset(measured: MeasuredMotion, forecast) -> Dict[str, float]:
    """Per-DOF ``measured(now) - forecast(now)`` at the measured "now".

    Raises if ``measured.now`` is outside the forecast range.
    """
    now = measured.now
    fc = _resample(forecast, np.array([now]))
    return {d: float(measured.dof[d][-1] - fc[d][0]) for d in DOF_NAMES}


@dataclass
class DofError:
    """Per-DOF overlap error; ``None`` metrics mean too few finite pairs (F23)."""

    rmse: Optional[float]
    bias: Optional[float]
    correlation: Optional[float]
    dropped_samples: int = 0


def overlap_residuals(
    measured: MeasuredMotion, forecast, *, min_overlap_samples: int = 3
) -> Tuple[np.ndarray, Dict[str, Tuple[np.ndarray, np.ndarray, np.ndarray]]]:
    """Per-DOF ``(measured, forecast_resampled, residual)`` on the time overlap.

    The forecast is interpolated onto the measured timestamps within the
    absolute-time overlap ``[max(starts), min(ends)]``. Returns the absolute
    query times ``tq`` and, per DOF, the aligned ``(m, fc, m - fc)`` arrays.
    Raises on no overlap or fewer than ``min_overlap_samples``. This is the
    primitive the #1360 skill layer pools across records.
    ``min_overlap_samples`` shall be an integer >= 1; anything else raises
    ValueError.
    """
    min_overlap_samples = _min_samples(min_overlap_samples)
    mt = measured.t
    lo = max(mt[0], forecast.t[0])
    hi = min(mt[-1], forecast.t[-1])
    if hi <= lo:
        raise ValueError("no time overlap between measured and forecast")
    mask = (mt >= lo) & (mt <= hi)
    tq = mt[mask]
    if tq.size < min_overlap_samples:
        raise ValueError(
            f"overlap has {tq.size} samples (< min_overlap_samples={min_overlap_samples})"
        )
    fc = _resample(forecast, tq)
    res: Dict[str, Tuple[np.ndarray, np.ndarray, np.ndarray]] = {}
    for d in DOF_NAMES:
        m = measured.dof[d][mask]
        res[d] = (m, fc[d], m - fc[d])
    return tq, res


def overlap_error(
    measured: MeasuredMotion, forecast, *, min_overlap_samples: int = 3
) -> Dict[str, DofError]:
    """Per-DOF RMSE / bias / correlation of forecast vs measured on their overlap.

    Correlation is ``None`` on a zero-variance window (RMSE/bias remain defined).
    A sample whose measured or forecast value is not finite (an MRU dropout) is
    dropped from that DOF, as ``aggregate_skill`` does, and counted in
    ``dropped_samples``. A DOF left with fewer than ``min_overlap_samples``
    finite pairs (an unrecorded DOF) gets ``None`` RMSE, bias and correlation,
    as ``aggregate_skill`` reports an empty pool (#7107 F23).
    Thin wrapper over :func:`overlap_residuals`.
    """
    _tq, res = overlap_residuals(measured, forecast, min_overlap_samples=min_overlap_samples)
    out: Dict[str, DofError] = {}
    for d in DOF_NAMES:
        m, fc, err = res[d]
        finite = np.isfinite(m) & np.isfinite(fc)
        kept = int(finite.sum())
        dropped = int(finite.size - kept)
        if kept < min_overlap_samples:
            out[d] = DofError(rmse=None, bias=None, correlation=None,
                              dropped_samples=dropped)
            continue
        m, fc, err = m[finite], fc[finite], err[finite]
        rmse = float(np.sqrt(np.mean(err**2)))
        bias = float(np.mean(err))
        # Rounding the mean can give a constant series a nonzero standard deviation.
        if m.min() < m.max() and fc.min() < fc.max():
            corr = float(np.corrcoef(m, fc)[0, 1])
        else:
            corr = None
        out[d] = DofError(rmse=rmse, bias=bias, correlation=corr,
                          dropped_samples=dropped)
    return out


@dataclass
class MeasuredDecision:
    """Instantaneous measured-mode go/no-go (mirrors RollingDecision, no lead time)."""

    operation: str
    governing: str
    unit: str
    state: DecisionState
    current_value: float
    caution: float
    limit: float
    t: np.ndarray
    values: np.ndarray
    states: List[DecisionState]

    @property
    def display(self) -> str:
        return DISPLAY_LABEL[self.state]


def measured_status(
    measured: MeasuredMotion, criterion: Criterion, *, offset: Optional[Offset] = None
) -> MeasuredDecision:
    """Classify the **latest** measured governing value (now = ``t[-1]``).

    Uses the same ``decision._classify`` as the forecast mode, so measured and
    forecast classify identically (strict boundaries + NaN -> NO-GO).
    """
    if measured.t.size < 2:
        raise ValueError(
            "measured_status requires >= 2 samples (a velocity governing needs a time base)"
        )
    series = compute_governing(measured, criterion.governing, offset or criterion.poi_offset)
    v = series.values
    current = float(v[-1])
    state = _classify(current, criterion.caution, criterion.limit)
    states = [_classify(float(x), criterion.caution, criterion.limit) for x in v]
    return MeasuredDecision(
        operation=criterion.key, governing=criterion.governing, unit=series.unit,
        state=state, current_value=current,
        caution=criterion.caution, limit=criterion.limit,
        t=series.t, values=v, states=states,
    )
