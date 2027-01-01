"""Causality indicator using the Kramers-Kronig (Ogilvie) relation.

For a causal radiation problem the added mass A(w) and the radiation
damping B(w) follow from one retardation function K(t) (Ogilvie 1964):

    A(w) = A(inf) - (1/w) * integral_0^inf K(t) sin(w t) dt
    B(w) = integral_0^inf K(t) cos(w t) dt

Eliminating K(t) gives the Kramers-Kronig relation used here:

    A(w) - A(inf) = (2/pi) * P.V. integral_0^inf B(w') / (w'^2 - w^2) dw'

Source: T. F. Ogilvie, "Recent progress toward the understanding and
prediction of ship motions", Proc. 5th Symposium on Naval Hydrodynamics,
Bergen, 1964, section on the time-domain representation of the radiation
force (page locator not verified against a copy in this repository).

Treatment of the finite frequency range. B(w) is linear between tabulated
frequencies and the principal value over the tabulated range is integrated
exactly. Outside the range B is extended as a constant B(w_min) down to w = 0
and as B(w_max) (w_max / w)^2 above w_max. These tail shapes are modelling
choices, not properties of the data. A(inf) is not taken from the data; it is
fitted as the mean offset between A(w) and the integral. The end frequencies
are excluded from the comparison because the tail integrals are singular there.

The result is a rough indicator. On an exactly causal pair whose damping is
not small at the ends of the grid, the error depends on the unknown tails:
with K(t) = exp(-0.3 t) (cos 0.6 t + 0.5 sin 0.6 t) the indicator reads 0.007
on a 0.05-5 rad/s grid of 100 points and 0.15 on a 0.3-1.5 rad/s grid of 13
points, against a 0.10 tolerance.
Exceedances are therefore reported as warnings, not errors.
"""

from typing import Optional
import numpy as np
from loguru import logger

from digitalmodel.common.validate import finite_values
from digitalmodel.hydrodynamics.diffraction import (
    DiffractionResults,
    AddedMassSet,
    DampingSet,
)
from ..core.interfaces import ValidatorInterface, ValidationReport

#: Minimum number of tabulated frequencies: two interior points are needed
#: once the end frequencies are excluded and A(inf) is fitted.
MIN_KK_FREQUENCIES = 4

ROUGH_INDICATOR_NOTE = (
    "rough indicator: the Kramers-Kronig integral is truncated to the "
    "tabulated frequency range with assumed tails"
)


def _pv_segment_sum(w: np.ndarray, b: np.ndarray, c: float) -> float:
    """P.V. integral over [w0, wN] of B(w') / (w' - c) for piecewise-linear B."""
    if len(w) < 2:
        return 0.0
    width = np.diff(w)
    slope = np.diff(b) / width
    b_at_c = b[:-1] + slope * (c - w[:-1])
    # integral of (B(c) + slope (w' - c)) / (w' - c); a log term at an end
    # equal to c cancels with the adjacent segment (B is continuous).
    distance = np.abs(w - c)
    log = np.log(np.where(distance == 0.0, 1.0, distance))
    # cumsum adds the segments in order, so the rounding is that of a running total
    return np.cumsum(b_at_c * np.diff(log) + slope * width)[-1]


def kramers_kronig_added_mass(
    frequencies: np.ndarray, damping: np.ndarray
) -> np.ndarray:
    """(2/pi) P.V. integral of B(w') / (w'^2 - w^2) at the interior frequencies.

    ``frequencies`` must be strictly increasing and non-negative. Returns an
    array of the interior values (end frequencies excluded), including the
    assumed tails described in the module docstring.
    """
    w = np.asarray(frequencies, dtype=float)
    b = np.asarray(damping, dtype=float)
    if w.ndim != 1 or b.shape != w.shape or len(w) < 2:
        raise ValueError("Expected matching one-dimensional arrays with at least two points")
    if not np.all(np.isfinite(w)) or (w.size and w[0] < 0) or np.any(np.diff(w) <= 0):
        raise ValueError(
            "frequencies must be finite, >= 0 rad/s and strictly increasing, "
            f"got {w!r}"
        )
    if not np.all(np.isfinite(b)):
        raise ValueError(f"damping must be finite, got {b!r}")
    w0, wn = w[0], w[-1]
    out = np.empty(len(w) - 2)
    for m, x in enumerate(w[1:-1]):
        # 1 / (w'^2 - x^2) = (1 / 2x) (1 / (w' - x) - 1 / (w' + x))
        grid = (_pv_segment_sum(w, b, x) - _pv_segment_sum(w, b, -x)) / (2.0 * x)
        low = b[0] / (2.0 * x) * np.log(abs((w0 - x) / (w0 + x))) if w0 > 0 else 0.0
        high = b[-1] * wn ** 2 / x ** 2 * (
            np.log((wn + x) / (wn - x)) / (2.0 * x) - 1.0 / wn
        )
        out[m] = (2.0 / np.pi) * (grid + low + high)
    return out


def kramers_kronig_error(
    frequencies: np.ndarray,
    added_mass: np.ndarray,
    damping: np.ndarray,
    scale: float = 0.0,
) -> Optional[float]:
    """Relative Kramers-Kronig residual of one A(w), B(w) pair.

    The residual A(w) - KK(w), less its mean (the fitted A(inf)), is divided
    by the larger of the variation of A, the variation of KK and ``scale``
    (finite and >= 0, else ValueError).
    Returns NaN for non-finite input and None when the grid is too short or
    has negative or repeated frequencies.
    """
    if not (np.isfinite(scale) and scale >= 0.0):
        raise ValueError(f"scale must be finite and >= 0, got {scale!r}")
    w = np.asarray(frequencies, dtype=float)
    a = np.asarray(added_mass, dtype=float)
    b = np.asarray(damping, dtype=float)
    if w.ndim != 1 or a.shape != w.shape or b.shape != w.shape:
        raise ValueError("Expected matching one-dimensional frequency and coefficient arrays")
    if not (np.all(np.isfinite(w)) and np.all(np.isfinite(a)) and np.all(np.isfinite(b))):
        return float("nan")
    order = np.argsort(w, kind="stable")
    w, a, b = w[order], a[order], b[order]
    if len(w) < MIN_KK_FREQUENCIES or w[0] < 0 or np.any(np.diff(w) <= 0):
        return None
    kk = kramers_kronig_added_mass(w, b)
    residual = a[1:-1] - kk
    residual = residual - residual.mean()
    norm = max(float(np.ptp(a[1:-1])), float(np.ptp(kk)), float(scale))
    if norm <= 0.0:
        return 0.0
    return float(np.max(np.abs(residual)) / norm)


def _normalization_floors(a_all):
    """Use kg, kg m and kg m² scales for the corresponding submatrices."""
    variation = np.ptp(a_all, axis=0)
    return 1e-6 * variation.reshape(2, 3, 2, 3).max(axis=(1, 3))


class CausalityChecker(ValidatorInterface):
    """Causality indicator from the Kramers-Kronig (Ogilvie) relation.

    See the module docstring for the relation, its source and the treatment
    of the finite frequency range. Missing, mismatched or non-finite
    coefficients are errors. An exceedance of ``tolerance``, or a grid too
    short to evaluate, is a warning: the indicator is rough (review finding 3
    on AQ-01).

    Attributes:
        tolerance: Maximum acceptable relative error for K-K relation.
        n_integration_points: Retained for API compatibility; the integral
            is evaluated exactly on the tabulated grid.
    """

    def __init__(
        self,
        tolerance: float = 0.1,
        n_integration_points: int = 1000,
    ):
        """Initialize causality checker.

        Args:
            tolerance: Maximum acceptable relative K-K error (default 10%).
            n_integration_points: Retained for API compatibility (unused).
        """
        self.tolerance = tolerance
        self.n_integration_points = n_integration_points

    def validate(self, results: DiffractionResults) -> ValidationReport:
        """Validate causality of hydrodynamic coefficients.

        Args:
            results: Diffraction results with added mass and damping.

        Returns:
            ValidationReport with K-K error metrics and warnings.
        """
        report = ValidationReport()

        # AQ-01: a causality check that cannot be evaluated is not a pass.
        if results.added_mass is None or results.damping is None:
            report.add_error(
                "Causality not evaluated: both added mass and damping are "
                "required for the Kramers-Kronig check"
            )
            return report

        am_matrices = list(getattr(results.added_mass, "matrices", None) or [])
        dp_matrices = list(getattr(results.damping, "matrices", None) or [])

        am_freqs = np.array([m.frequency for m in am_matrices], dtype=float)
        dp_freqs = np.array([m.frequency for m in dp_matrices], dtype=float)
        if am_freqs.shape != dp_freqs.shape or not np.allclose(
            am_freqs, dp_freqs, rtol=1e-6, atol=0.0
        ):
            report.add_error(
                "Causality not evaluated: added-mass and damping frequency "
                "grids do not match"
            )
            return report
        # A short grid warrants a warning only if its coefficients are usable.
        try:
            for sample in am_matrices + dp_matrices:
                finite_values("coefficients", sample.matrix)
        except ValueError as exc:
            report.add_error(f"Causality not evaluated: {exc}")
            return report
        if len(am_freqs) < MIN_KK_FREQUENCIES:
            report.add_warning(
                "Kramers-Kronig indicator not evaluated: at least "
                f"{MIN_KK_FREQUENCIES} frequencies of added mass and damping are "
                f"required (got {len(am_freqs)})"
            )
            return report
        a_all = np.array([m.matrix for m in am_matrices], dtype=float)
        floors = _normalization_floors(a_all)

        # Check Kramers-Kronig for each DOF pair
        dof_names = ["surge", "sway", "heave", "roll", "pitch", "yaw"]

        for i in range(6):
            for j in range(6):
                dof_pair = f"{dof_names[i]}-{dof_names[j]}"
                kk_error = self._check_kramers_kronig(
                    results.added_mass,
                    results.damping,
                    i,
                    j,
                    scale=floors[i // 3, j // 3],
                )

                if kk_error is None:
                    report.add_error(
                        f"Kramers-Kronig check not evaluated for {dof_pair}: "
                        "frequencies are negative or repeated"
                    )
                    continue

                report.set_metric(f"kk_error_{dof_pair}", kk_error)

                if not np.isfinite(kk_error):
                    report.add_error(
                        f"Kramers-Kronig error for {dof_pair} is non-finite "
                        f"({kk_error}); coefficients contain NaN/Inf"
                    )
                elif kk_error > self.tolerance:
                    report.add_warning(
                        f"Kramers-Kronig indicator for {dof_pair}: "
                        f"error={kk_error:.2%} exceeds tolerance "
                        f"{self.tolerance:.2%} ({ROUGH_INDICATOR_NOTE})"
                    )

        return report

    def is_valid(self, results: DiffractionResults) -> bool:
        """Quick check if results satisfy causality.

        Args:
            results: Diffraction results to validate.

        Returns:
            True if results satisfy causality checks.
        """
        report = self.validate(results)
        return report.is_valid

    def _check_kramers_kronig(
        self,
        added_mass: AddedMassSet,
        damping: DampingSet,
        i: int,
        j: int,
        scale: float = 0.0,
    ) -> Optional[float]:
        """Relative Kramers-Kronig residual for component (i, j).

        Returns NaN for non-finite coefficients and None when the frequency
        grid cannot be evaluated (see ``kramers_kronig_error``).
        """
        frequencies = np.array([m.frequency for m in added_mass.matrices], dtype=float)
        a_values = np.array([m.matrix[i, j] for m in added_mass.matrices], dtype=float)
        b_values = np.array([m.matrix[i, j] for m in damping.matrices], dtype=float)
        try:
            return kramers_kronig_error(frequencies, a_values, b_values, scale)
        except (ValueError, FloatingPointError) as exc:
            logger.warning(f"Kramers-Kronig check failed for ({i},{j}): {exc}")
            return None


def check_causality(results: DiffractionResults) -> ValidationReport:
    """Convenience function to check causality.

    Args:
        results: Diffraction results to validate.

    Returns:
        ValidationReport with K-K validation results.
    """
    checker = CausalityChecker()
    return checker.validate(results)
