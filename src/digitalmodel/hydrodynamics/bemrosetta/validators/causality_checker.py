"""Causality checker using Kramers-Kronig relations.

Validates that hydrodynamic coefficients satisfy causality through
the Kramers-Kronig relations which connect the real and imaginary
parts of a causal linear response function.

For a radiation pair with retardation function
``K(t) = (2/pi) * integral_0^inf B(w) cos(wt) dw`` the relation is::

    A(w) - A_inf = -(1/w) * integral_0^inf K(t) sin(wt) dt
                 = (2/pi) * P.V. integral_0^inf B(u) / (u**2 - w**2) du

The sign and scaling were confirmed against the closed-form causal pair
``K(t) = exp(-a t) (cos bt + c sin bt)``, whose transform is
``F(iw) = (iw + a + c b) / ((iw + a)**2 + b**2)`` with ``B = Re F`` and
``A - A_inf = Im F / w``.
"""

from typing import Optional
import numpy as np
from scipy import integrate
from loguru import logger

from digitalmodel.hydrodynamics.diffraction import (
    DiffractionResults,
    AddedMassSet,
    DampingSet,
)
from ..core.interfaces import ValidatorInterface, ValidationReport

#: Minimum number of distinct positive frequencies for a K-K check. The two
#: end frequencies are not compared (their P.V. integrals depend most on the
#: unknown behaviour outside the grid) and A_inf is fitted, so 5 frequencies
#: leave 3 compared points; fewer would make the check pass by construction.
MIN_KK_FREQUENCIES = 5


class CausalityChecker(ValidatorInterface):
    """Validate causality using Kramers-Kronig relations.

    The Kramers-Kronig relations connect the real and imaginary parts
    of a causal linear response function. For hydrodynamics:
    - Added mass A(w) and damping B(w) are related through:
      A(w) - A(inf) = (2/pi) * P.V. integral_0^inf B(u) / (u^2 - w^2) du

    Violation indicates numerical errors, grid truncation or non-physical
    data. Severity (AQ-01, issue #4979):

    - errors: the check cannot be evaluated (missing added mass or damping,
      fewer than ``MIN_KK_FREQUENCIES`` (5) frequencies, mismatched frequency grids, NaN/Inf
      coefficients, an evaluation failure). Not evaluated is not a pass.
    - warnings: a K-K residual above ``tolerance``. The discrete relation is
      evaluated on a finite, often coarse, BEM grid with unknown behaviour
      outside it (truncation below the first and above the last frequency,
      irregular-frequency spikes), so an exceedance is a diagnostic and not
      proof of non-causal data. See :func:`kramers_kronig_error` for the
      measured error of exactly causal data on representative grids.

    Attributes:
        tolerance: Maximum acceptable relative error for K-K relation.
        n_integration_points: Number of points for numerical integration.
    """

    def __init__(
        self,
        tolerance: float = 0.1,
        n_integration_points: int = 1000,
    ):
        """Initialize causality checker.

        Args:
            tolerance: Relative K-K residual above which a warning is raised
                (default 10%). Exactly causal data give 0.40% on a 60-point
                0.05-3 rad/s grid and 1.0% on a 20-point 0.1-2 rad/s grid;
                a sign-reversed pair gives 117-147% (see
                :func:`kramers_kronig_error`).
            n_integration_points: Points for numerical integration.
        """
        self.tolerance = tolerance
        self.n_integration_points = n_integration_points

    def validate(self, results: DiffractionResults) -> ValidationReport:
        """Validate causality of hydrodynamic coefficients.

        Args:
            results: Diffraction results with added mass and damping.

        Returns:
            ValidationReport with K-K error metrics, warnings for K-K
            residuals above tolerance and errors for unevaluated checks.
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
        if (
            len(am_matrices) < MIN_KK_FREQUENCIES
            or len(dp_matrices) < MIN_KK_FREQUENCIES
        ):
            report.add_error(
                "Causality not evaluated: at least "
                f"{MIN_KK_FREQUENCIES} frequencies of added mass "
                f"and damping are required (got {len(am_matrices)} added-mass, "
                f"{len(dp_matrices)} damping)"
            )
            return report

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
                )

                if kk_error is None:
                    report.add_error(
                        f"Kramers-Kronig check not evaluated for {dof_pair}"
                    )
                    continue

                report.set_metric(f"kk_error_{dof_pair}", kk_error)

                if not np.isfinite(kk_error):
                    report.add_error(
                        f"Kramers-Kronig error for {dof_pair} is non-finite "
                        f"({kk_error}); coefficients contain NaN/Inf"
                    )
                elif kk_error > self.tolerance:
                    # Diagnostic only: finite-grid truncation can exceed the
                    # tolerance for causal data (see kramers_kronig_error).
                    report.add_warning(
                        f"Kramers-Kronig violation for {dof_pair}: "
                        f"error={kk_error:.2%} exceeds tolerance "
                        f"{self.tolerance:.2%}"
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
    ) -> Optional[float]:
        """Check Kramers-Kronig relation for component (i, j).

        Delegates to :func:`kramers_kronig_error`.

        Args:
            added_mass: Added mass coefficient set.
            damping: Damping coefficient set.
            i: Row index (0-5 for 6 DOFs).
            j: Column index (0-5 for 6 DOFs).

        Returns:
            Relative error as float, NaN for non-finite coefficients, or
            None if the relation cannot be evaluated.
        """
        # Extract frequency-dependent values
        frequencies = np.array([m.frequency for m in added_mass.matrices])

        if len(frequencies) < MIN_KK_FREQUENCIES:
            return None

        a_values = np.array([m.matrix[i, j] for m in added_mass.matrices])
        b_values = np.array([m.matrix[i, j] for m in damping.matrices])

        if not (np.all(np.isfinite(a_values)) and np.all(np.isfinite(b_values))):
            # Non-finite coefficients make the relation unevaluable; NaN is
            # reported so that validate() records an error.
            return float("nan")

        try:
            error = kramers_kronig_error(frequencies, a_values, b_values)
        except Exception as e:  # reported by validate() as not evaluated
            logger.warning(f"Kramers-Kronig check failed for ({i},{j}): {e}")
            return None
        if error is None:
            logger.warning(f"Kramers-Kronig check not evaluable for ({i},{j})")
        return error


def kramers_kronig_hilbert(
    frequencies: np.ndarray, b_values: np.ndarray
) -> np.ndarray:
    """Return (2/pi) * P.V. integral_0^inf B(u) / (u^2 - w^2) du at each w.

    The singularity is removed by subtraction::

        P.V. int_L^U B(u)/(u^2-w^2) du = int_L^U (B(u)-B(w))/(u^2-w^2) du
                                         + B(w) * ln|(U-w)(L+w)/((U+w)(L-w))| / (2w)

    The smooth first integral is evaluated with the trapezoidal rule on the
    given grid (its value at u = w is B'(w)/(2w)). Below the first
    frequency L, B is extended as the even function p + r u^2 that matches
    B(L) and the first-interval slope (B is even in w). Above the last
    frequency U, B is truncated; for w well below U that omission is close
    to a constant offset, which the A_inf fit in
    :func:`kramers_kronig_error` absorbs. At w = U the P.V. integral is
    log-divergent and the result is ``-inf``/``+inf``/NaN; callers shall
    exclude that point.

    Args:
        frequencies: Strictly increasing positive frequencies [rad/s].
        b_values: Damping at those frequencies.

    Returns:
        Array of A(w) - A_inf estimates, same length as ``frequencies``.
    """
    w = np.asarray(frequencies, dtype=float)
    b = np.asarray(b_values, dtype=float)
    lower, upper = w[0], w[-1]
    slope = np.gradient(b, w)
    # Even extension of B below L: B_ext(u) = p + r u^2, matching B(L) and
    # the first-interval slope (B is an even function of w).
    r = (b[1] - b[0]) / (w[1] - w[0]) / (2.0 * lower)
    p = b[0] - r * lower**2
    out = np.empty_like(w)
    for k, wk in enumerate(w):
        den = w**2 - wk**2
        g = np.empty_like(w)
        off = den != 0.0
        g[off] = (b[off] - b[k]) / den[off]
        g[~off] = slope[k] / (2.0 * wk)
        value = integrate.trapezoid(g, w)
        with np.errstate(divide="ignore", invalid="ignore"):
            # B(w) * P.V. int_0^U du / (u^2 - w^2)
            value += b[k] / (2.0 * wk) * np.log(abs((upper - wk) / (upper + wk)))
            # int_0^L (B_ext(u) - B(w)) / (u^2 - w^2) du with
            # B_ext = p + r u^2, which equals r L + c ln|(L-w)/(L+w)| / (2w)
            # where c = p + r w^2 - B(w) (c = 0 at w = L).
            value += r * lower
            if k != 0:
                value += (p + r * wk**2 - b[k]) / (2.0 * wk) * np.log(
                    abs((lower - wk) / (lower + wk))
                )
        out[k] = (2.0 / np.pi) * value
    return out


def kramers_kronig_error(
    frequencies: np.ndarray,
    a_values: np.ndarray,
    b_values: np.ndarray,
) -> Optional[float]:
    """Relative Kramers-Kronig residual of one added-mass/damping component.

    ``A(w) - A_inf`` is predicted from B with :func:`kramers_kronig_hilbert`.
    A_inf is unknown on a finite grid, so it is fitted as the median of
    ``A - prediction`` over the compared points; the constant part of the
    high-frequency truncation is absorbed in that fit. The first and last
    frequencies are not compared: at the last the P.V. integral is
    log-divergent, and at both the value depends most on the unknown
    behaviour outside the grid. The metric is::

        max |A - A_inf_fit - prediction| / max(ptp(A), ptp(prediction))

    over the compared points.

    Measured on the exactly causal pair K(t) = exp(-0.3t)(cos 0.6t +
    0.5 sin 0.6t) (A_inf = 5): 0.40% on a 60-point 0.05-3 rad/s grid, 1.0%
    on 20 points 0.1-2 rad/s, 1.4% on 20 points 0.2-2 rad/s and 4.1% on 10
    points 0.3-1.5 rad/s. Reversing the sign of A - A_inf, or of B, gives
    117-147% on the same grids. The previous running-integral comparison
    (not the K-K relation) gave 98-149% for the causal pair. A 10%
    threshold separates the two cases on these grids, but real BEM data add
    effects the analytic pair does not have (irregular-frequency spikes,
    slowly decaying B beyond the last frequency), so exceedances are
    warnings, not errors.

    Args:
        frequencies: Frequencies [rad/s]; non-positive values are ignored.
        a_values: Added mass at those frequencies.
        b_values: Damping at those frequencies.

    Returns:
        Relative residual (0.0 for a component that is identically
        constant and undamped), NaN if any coefficient is non-finite, or
        None if fewer than ``MIN_KK_FREQUENCIES`` distinct positive
        frequencies are available.
    """
    w = np.asarray(frequencies, dtype=float)
    a = np.asarray(a_values, dtype=float)
    b = np.asarray(b_values, dtype=float)
    if not (np.all(np.isfinite(a)) and np.all(np.isfinite(b))):
        return float("nan")
    if not np.all(np.isfinite(w)):
        return None

    keep = w > 0.0
    w, a, b = w[keep], a[keep], b[keep]
    order = np.argsort(w)
    w, a, b = w[order], a[order], b[order]
    if len(w) < MIN_KK_FREQUENCIES or np.any(np.diff(w) <= 0.0):
        return None

    prediction = kramers_kronig_hilbert(w, b)[1:-1]
    a_cmp = a[1:-1]
    if not np.all(np.isfinite(prediction)):
        return None

    scale = max(float(np.ptp(a_cmp)), float(np.ptp(prediction)))
    if scale <= 1e-10:
        return 0.0

    difference = a_cmp - prediction
    residual = difference - np.median(difference)
    return float(np.max(np.abs(residual)) / scale)


def check_causality(results: DiffractionResults) -> ValidationReport:
    """Convenience function to check causality.

    Args:
        results: Diffraction results to validate.

    Returns:
        ValidationReport with K-K validation results.
    """
    checker = CausalityChecker()
    return checker.validate(results)
