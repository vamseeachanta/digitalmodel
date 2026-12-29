"""Islanding detection — ROCOF and vector shift methods.

Implements rate-of-change-of-frequency (ROCOF) via linear regression
and voltage vector shift detection. A basis in IEEE 1547.4-2011 §6.4
for the trip settings is not established. Both thresholds must be finite
and positive. A trip occurs at or above either threshold. Samples and
angles must be finite, the two sample lists of one length, and the times
not all equal: a NaN would read as no trip (#7106 F15, F16).
"""

from __future__ import annotations

from dataclasses import dataclass

from digitalmodel.common.validate import finite, finite_values, in_range, positive


@dataclass
class DetectionResult:
    """Result of islanding detection evaluation.

    Attributes
    ----------
    tripped : bool
        True if any detection method triggered.
    rocof_value : float
        Computed ROCOF [Hz/s].
    vector_shift_value : float
        Computed vector shift [degrees].
    rocof_tripped : bool
        True if |ROCOF| reached the threshold.
    vector_shift_tripped : bool
        True if vector shift reached the threshold.
    """

    tripped: bool
    rocof_value: float
    vector_shift_value: float
    rocof_tripped: bool
    vector_shift_tripped: bool


class IslandDetector:
    """Islanding detector using ROCOF and vector shift methods.

    Parameters
    ----------
    rocof_threshold : float
        ROCOF trip threshold [Hz/s]. Default 1.0 (assumed value).
    vector_shift_threshold : float
        Vector shift trip threshold in (0, 180] degrees. Default 10.0.
    """

    def __init__(
        self,
        rocof_threshold: float = 1.0,
        vector_shift_threshold: float = 10.0,
    ) -> None:
        self.rocof_threshold = positive("rocof_threshold", rocof_threshold)
        self.vector_shift_threshold = in_range(
            "vector_shift_threshold", vector_shift_threshold, 0, 180, low_inclusive=False
        )

    @staticmethod
    def compute_rocof(
        timestamps: list[float],
        frequencies: list[float],
    ) -> float:
        """Compute rate-of-change-of-frequency via linear regression.

        Fits f(t) = a + b*t using least-squares on centred samples; ROCOF = b [Hz/s].

        Parameters
        ----------
        timestamps : list[float]
            Time values [seconds].
        frequencies : list[float]
            Frequency measurements [Hz].

        Returns
        -------
        float
            ROCOF slope [Hz/s].

        Raises
        ------
        ValueError
            If fewer than 2 samples, nested or unequal lists, a non-finite
            sample, or timestamps that are all equal.
        """
        times = finite_values("timestamps", timestamps)
        freqs = finite_values("frequencies", frequencies)
        if times.ndim != 1 or freqs.ndim != 1:
            raise ValueError("timestamps and frequencies must be one-dimensional")
        n = times.size
        if n < 2:
            raise ValueError(f"Need at least 2 samples, got {n}")
        if freqs.size != n:
            raise ValueError(
                f"timestamps and frequencies must have the same length, got {n} and {freqs.size}"
            )
        timestamps = [float(t) for t in times]
        frequencies = [float(f) for f in freqs]
        if min(timestamps) == max(timestamps):
            raise ValueError("timestamps must hold at least two distinct times")
        # Least-squares slope on centred samples: b = S_tf / S_tt. Centring keeps
        # S_tt > 0 for distinct times with a large offset (t near 1e9 s), where
        # n*sum(t^2) - (sum t)^2 cancels to 0 in floating point.
        t_mean = sum(timestamps) / n
        f_mean = sum(frequencies) / n
        s_tt = sum((t - t_mean) ** 2 for t in timestamps)
        s_tf = sum((t - t_mean) * (f - f_mean) for t, f in zip(timestamps, frequencies))
        return s_tf / s_tt

    @staticmethod
    def compute_vector_shift(
        angle_prev: float,
        angle_curr: float,
    ) -> float:
        """Compute voltage vector shift magnitude.

        Handles angular wrapping at 360 degrees, returning the
        minimum absolute shift [0, 180].

        Parameters
        ----------
        angle_prev : float
            Previous voltage angle [degrees].
        angle_curr : float
            Current voltage angle [degrees].

        Returns
        -------
        float
            Absolute angular shift [degrees], in [0, 180].

        Raises
        ------
        ValueError
            If either angle is not finite.
        """
        angle_prev = finite("angle_prev", angle_prev)
        angle_curr = finite("angle_curr", angle_curr)
        diff = (angle_curr - angle_prev) % 360.0
        if diff > 180.0:
            diff = 360.0 - diff
        return diff

    def detect(
        self,
        timestamps: list[float],
        frequencies: list[float],
        voltage_angle_prev: float,
        voltage_angle_curr: float,
    ) -> DetectionResult:
        """Run full islanding detection evaluation.

        Parameters
        ----------
        timestamps : list[float]
            Time values [seconds].
        frequencies : list[float]
            Frequency measurements [Hz].
        voltage_angle_prev : float
            Previous voltage angle [degrees].
        voltage_angle_curr : float
            Current voltage angle [degrees].

        Returns
        -------
        DetectionResult
            Detection outcome with per-method results.
        """
        rocof = self.compute_rocof(timestamps, frequencies)
        shift = self.compute_vector_shift(voltage_angle_prev, voltage_angle_curr)
        rocof_tripped = abs(rocof) >= self.rocof_threshold
        vs_tripped = shift >= self.vector_shift_threshold
        return DetectionResult(
            tripped=rocof_tripped or vs_tripped,
            rocof_value=rocof,
            vector_shift_value=shift,
            rocof_tripped=rocof_tripped,
            vector_shift_tripped=vs_tripped,
        )
