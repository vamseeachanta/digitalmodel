# ABOUTME: Torque balance analysis for pumping unit counterbalance optimization.
# ABOUTME: Provides analytical estimation and objective function for optimal counterbalance.

import math
from typing import Optional
import numpy as np
from scipy.optimize import brentq

from digitalmodel.common.validate import finite, finite_values, non_negative

from .models import (
    DynacardAnalysisContext,
    TorqueBalanceAnalysis,
)
from .base import BaseCalculator
from .exceptions import DynacardException, ConfigurationError, ValidationError


class TorqueBalanceCalculator(BaseCalculator[TorqueBalanceAnalysis]):
    """
    Analyzes torque balance for pumping unit counterbalance optimization.

    Solves for equal stroke peaks using API 11E torque factors.

    The objective function J(M) = |max(upstroke torque) - max(downstroke torque)|
    is minimized to find the optimal counterbalance moment.
    """

    def __init__(self, context: DynacardAnalysisContext):  
        """Initialize torque balance optimizer.

        Args:
            context: Complete well analysis context with surface unit
                geometry and surface card data.
        """
        super().__init__(context)
        # Computed geometry parameters
        self._psi: Optional[np.ndarray] = None
        self._theta: Optional[np.ndarray] = None
        self._torque_factor: Optional[np.ndarray] = None
        self._transition_index: int = 0

    def _create_result(self) -> TorqueBalanceAnalysis:
        return TorqueBalanceAnalysis()

    def calculate(self) -> TorqueBalanceAnalysis:
        """
        Require a finite paired card with both strokes, a reachable positive
        linkage, a known rotation and finite phase, imbalance and moment.

        Returns:
            TorqueBalanceAnalysis with analytical counterbalance estimate.

        Raises:
            ValidationError: If surface unit data is missing.
            ConfigurationError: If pumping unit geometry is invalid.
        """
        # Validate surface unit geometry (raises exceptions on failure)
        try:
            self.validate_surface_card()
        except (TypeError, ValueError, OverflowError) as exc:
            raise ValidationError("Invalid card measurements", field="surface_card") from exc
        self.validate_surface_unit()
        su = self.ctx.surface_unit
        for name in ("dimensional_a", "dimensional_c", "dimensional_i", "dimensional_k",
                     "dimensional_p", "radius", "phase_angle", "structural_imbalance",
                     "counterbalance_moment"):
            try:
                finite(name, getattr(su, name))
            except (TypeError, ValueError) as exc:
                raise ConfigurationError(f"{name} must be a finite number", parameter=name) from exc
        self.validate_surface_unit_geometry()

        if su.radius <= 0 or su.dimensional_p <= 0:
            raise ConfigurationError(
                "Missing R or P dimensions for torque balance calculation",
                parameter="dimensional_r_p",
                details={"r": su.radius, "p": su.dimensional_p}
            )

        if (su.dimensional_p - su.radius <= abs(su.dimensional_k - su.dimensional_c)
                or su.dimensional_p + su.radius >= su.dimensional_k + su.dimensional_c):
            raise ConfigurationError("Linkage cannot complete a nonsingular stroke", parameter="P, R")

        # Extract geometry parameters
        geometry = self._extract_geometry()
        if geometry is None:
            raise ConfigurationError(
                "Invalid pumping unit geometry - unable to extract parameters",
                parameter="pumping_unit"
            )

        # Calculate torque parameters
        self._calculate_torque_parameters(geometry)

        self._calculate_objective_values(geometry)

        return self.result


    def _extract_geometry(self) -> Optional[dict]:
        """Extract and compute geometry parameters from surface unit."""
        su = self.ctx.surface_unit

        try:
            K = su.dimensional_k
            I = su.dimensional_i
            h = math.sqrt(K ** 2 - I ** 2)
            phi = math.atan2(I, h)
            tau = math.radians(su.phase_angle)

            # Determine rotation direction
            direction = su.geometry.strip().lower()
            if direction in ("clockwise", "cw"):
                rotation = 1
            elif direction in ("ccw", "counterclockwise", "counter-clockwise", "c. clockwise"):
                rotation = -1
            else:
                raise ConfigurationError("Unrecognised rotation direction", parameter="geometry")

            # Counterbalance moment in in-lbs
            M = su.counterbalance_moment * 1000.0 if su.counterbalance_moment else 0.0

            self.result.actual_counterbalance_moment = su.counterbalance_moment
            self.result.rotation_direction = rotation

            return {
                'A': su.dimensional_a,
                'B': su.structural_imbalance,
                'C': su.dimensional_c,
                'I': I,
                'K': K,
                'P': su.dimensional_p,
                'R': su.radius,
                'h': h,
                'phi': phi,
                'tau': tau,
                'M': M,
                'rotation': rotation,
            }
        except (TypeError, ValueError, AttributeError):
            return None

    def _safe_acos(self, x: float) -> float:
        """Clamp value to [-1, 1] before computing arccos."""
        return math.acos(max(-1.0, min(1.0, x)))

    def _calculate_torque_parameters(self, geometry: dict) -> None:
        """Require paired finite vectors covering a regularly sampled cycle.

        Geometry comes from the validated positive linkage. Stroke length
        is finite and nonnegative in inches. Zero selects the linkage
        travel. Check reversal coverage before scaling the measured span.
        Assume sinusoidal travel near reversals. Allow whole-inch rounding
        only when the supplied stroke matches the rounded linkage travel.
        calc_params.fd_sampling is endpoint_exclusive or endpoint_inclusive;
        endpoint_inclusive drops the final pair as a repeat of the first phase.
        """
        try:
            position = finite_values("position", self.ctx.surface_card.position)
            load = finite_values("load", self.ctx.surface_card.load)
        except (TypeError, ValueError) as exc:
            raise ValidationError(str(exc), field="surface_card") from exc
        try:
            stroke = non_negative("stroke_length", self.ctx.surface_unit.stroke_length)
        except (TypeError, ValueError) as exc:
            raise ConfigurationError(str(exc), parameter="stroke_length") from exc
        if position.ndim != 1 or load.ndim != 1:
            raise ValidationError("Surface card requires vectors", field="surface_card")
        # The acquisition convention says whether the final pair repeats
        # the first phase. A bitwise closing copy never adds a phase.
        sampling = self.ctx.calc_params.fd_sampling
        if not isinstance(sampling, str) or sampling not in (
            "endpoint_exclusive", "endpoint_inclusive"
        ):
            raise ConfigurationError(
                "fd_sampling must be endpoint_exclusive or endpoint_inclusive",
                parameter="fd_sampling",
            )
        if len(position) != len(load):
            raise ValidationError("Surface card requires paired samples", field="surface_card")
        if sampling == "endpoint_inclusive" or (
                len(position) > 1 and position[-1] == position[0] and load[-1] == load[0]):
            position, load = position[:-1], load[:-1]
        # A wrap from the last sample to the first is not a recorded stroke.
        travel = np.diff(position)
        if not (np.any(travel > 0) and np.any(travel < 0)):
            raise ValidationError("Surface card requires both strokes", field="surface_card")
        bottom = int(np.argmin(position))
        position = np.roll(position, -bottom) - position[bottom]
        self._load = np.roll(load, -bottom)
        n = len(position)

        A = geometry['A']
        C = geometry['C']
        K = geometry['K']
        P = geometry['P']
        R = geometry['R']
        phi = geometry['phi']
        rotation = geometry['rotation']

        psi_bottom = self._safe_acos((C**2 + K**2 - (P + R)**2) / (2 * C * K))
        psi_top = self._safe_acos((C**2 + K**2 - (P - R)**2) / (2 * C * K))
        linkage_span = A * (psi_bottom - psi_top)
        expected_span = stroke or linkage_span
        top = int(np.argmax(position))
        span = position[top]
        # With n equally spaced phases, each reversal is within pi/n of
        # a sample. The two missed ends together cost at most 1 - cos(pi/n)
        # of the full sinusoidal stroke, even when neither is sampled.
        sampling_loss = expected_span * (1 - math.cos(math.pi / n))
        rounding = abs(expected_span - linkage_span) if stroke == round(linkage_span) else 0.0
        # A missed reversal and whole-inch rounding can occur together.
        span_tolerance = sampling_loss + rounding + math.ulp(expected_span)
        # The largest sinusoidal step is at most pi/2 times the mean.
        # Allow twice the mean of the better sampled stroke, but never
        # skip half a stroke.
        mean_step = span / max(top, n - top)
        largest_gap = np.max(np.abs(np.diff(position, append=0.0)))
        if (
            abs(span - expected_span) > span_tolerance
            or largest_gap >= span / 2
            or largest_gap > 2 * mean_step
        ):
            raise ValidationError("Surface card must cover both strokes", field="surface_card")
        self._transition_index = top
        self.result.stroke_transition_index = (bottom + top) % n

        # Keep each sample's measured displacement. The full travel is the
        # linkage travel when the stroke is that travel rounded, otherwise
        # the expected span. Lift the card by the travel missed at the
        # bottom. Sinusoidal travel x = S/2 (1 - cos t) sampled every
        # 2 pi/n puts the lowest sample at phase f from the reversal with
        # x(next) - x(previous) = S sin f sin(2 pi/n). The missed travel
        # is then S/2 (1 - cos f), with |f| at most pi/n.
        full_travel = max(linkage_span if rounding else expected_span, span)
        rise = (position[1] - position[-1]) / (full_travel * math.sin(2 * math.pi / n))
        miss = math.asin(min(abs(rise), math.sin(math.pi / n)))
        offset = full_travel / 2 * (1 - math.cos(miss))
        psi = psi_bottom - ((position + offset) / full_travel) * (psi_bottom - psi_top)
        E = np.zeros(n)
        alpha = np.zeros(n)
        epsilon = np.zeros(n)
        beta = np.zeros(n)
        theta = np.zeros(n)
        torque_factor = np.zeros(n)

        # Use the two stroke branches even if a sample jitters locally.
        for i in range(n):
            direction = rotation if i <= top else -rotation

            # Distance from equalizer bearing to slow speed shaft
            E[i] = math.sqrt(C**2 + K**2 - 2 * C * K * math.cos(psi[i]))

            # Alpha angle
            alpha[i] = direction * self._safe_acos(
                (P**2 + R**2 - E[i]**2) / (2 * P * R)
            )

            # Epsilon angle
            epsilon[i] = direction * self._safe_acos(
                (E[i]**2 + P**2 - R**2) / (2 * E[i] * P)
            )

            # Beta angle
            beta[i] = self._safe_acos(
                (C**2 + E[i]**2 - K**2) / (2 * C * E[i])
            ) - epsilon[i]

            # Theta angle (API 11E)
            theta[i] = beta[i] + psi[i] + phi - alpha[i]

            # Torque factor
            if abs(math.sin(beta[i])) > 1e-10:
                torque_factor[i] = (A * R / C) * (math.sin(alpha[i]) / math.sin(beta[i]))
            else:
                torque_factor[i] = 0.0

        self._psi = psi
        self._theta = theta
        self._torque_factor = torque_factor

    def _calculate_objective_values(self, geometry: dict) -> None:
        """Re-evaluate both peak envelopes as the moment changes (lbf·in)."""
        a = self._torque_factor * (self._load - geometry["B"])
        b = np.sin(self._theta + geometry["tau"])
        idx = self._transition_index

        def peaks(moment):
            torque = geometry["rotation"] * (a - moment * b) / 1000
            return float(torque[:idx].max()), float(torque[idx:].max())

        def difference(moment):
            up, down = peaks(moment)
            return up - down

        up, down = peaks(geometry["M"])
        self.result.upstroke_peak_torque = round(up, 1)
        self.result.downstroke_peak_torque = round(down, 1)
        self.result.peak_torque_difference = round(abs(up - down), 1)
        self.result.objective_at_actual = self.result.peak_torque_difference

        upper = max(1.0, float(np.max(np.abs(a))))
        initial = difference(0)
        for _ in range(32):
            if initial * difference(upper) <= 0:
                optimum = brentq(difference, 0, upper)
                self.result.estimated_optimal_moment = optimum / 1000
                self.result.objective_at_optimal = round(abs(difference(optimum)), 1)
                return
            upper *= 2
        raise ConfigurationError("Cannot bracket equal stroke peaks at a nonnegative moment")


def calculate_torque_balance(
    context: DynacardAnalysisContext,
    raise_on_error: bool = False,
) -> TorqueBalanceAnalysis:
    """
    Convenience function to calculate torque balance analysis.

    Args:
        context: Complete analysis context with surface card and surface unit data.
        raise_on_error: If True, raises exceptions on validation errors.
                       If False, returns result with warning message set.

    Returns:
        TorqueBalanceAnalysis with analytical counterbalance estimate.

    Raises:
        ValidationError: If raise_on_error=True and validation fails.
        ConfigurationError: If raise_on_error=True and configuration is invalid.
    """
    calculator = TorqueBalanceCalculator(context)
    if raise_on_error:
        return calculator.calculate()

    try:
        return calculator.calculate()
    except DynacardException as e:
        calculator.result.warning_message = e.message
        return calculator.result


def estimate_optimal_counterbalance(
    context: DynacardAnalysisContext,
) -> float:
    """
    Quick estimation of optimal counterbalance moment.

    Recomputes the controlling peaks at each trial moment.

    Args:
        context: Complete analysis context.

    Returns:
        Estimated optimal counterbalance moment in M-in-lbs.
    """
    result = calculate_torque_balance(context, raise_on_error=True)
    return result.estimated_optimal_moment


def calculate_torque_objective(
    context: DynacardAnalysisContext,
    counterbalance_moment: float,
) -> float:
    """
    Calculate objective function value for a given counterbalance moment.

    Objective J(M) = |max(upstroke torque) - max(downstroke torque)|

    Args:
        context: Complete analysis context.
        counterbalance_moment: Counterbalance moment in M-in-lbs to evaluate.

    Returns:
        Objective function value (peak torque difference).
    """
    # Create modified context with specified counterbalance
    from copy import deepcopy
    ctx_copy = deepcopy(context)
    ctx_copy.surface_unit.counterbalance_moment = counterbalance_moment

    result = calculate_torque_balance(ctx_copy, raise_on_error=True)
    return result.objective_at_actual
