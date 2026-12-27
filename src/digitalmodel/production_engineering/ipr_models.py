# ABOUTME: Inflow Performance Relationship (IPR) models for production engineering
# ABOUTME: Implements Vogel (1968), Fetkovich (1973), Linear PI, and Composite IPR

"""
Inflow Performance Relationship (IPR) Models
=============================================
IPR curves describe the relationship between bottomhole flowing pressure (Pwf)
and liquid production rate (q). Each model applies to specific reservoir
and fluid conditions.

Models implemented:
- LinearIpr    — PI model; valid above bubble point (undersaturated oil)
- VogelIpr     — Solution-gas drive below bubble point (Vogel 1968, JPT)
- FetkovichIpr — Isochronal test-based, generalised flow exponent (SPE 4529)
- CompositeIpr — Linear above Pb + Vogel below Pb (linear-plus-Vogel composite)

All models expose the same interface:
    flow_rate(pwf_psi)    → q (bopd)
    flowing_pressure(q)   → Pwf (psi)

Vogel calibration: Vogel (1968), JPT 20(1), 83-92, doi:10.2118/1476-PA,
Eq. (1), p. 88; stabilized-test example, p. 89. Authoritative locator:
https://doi.org/10.2118/1476-PA
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Optional

from scipy.optimize import brentq

from digitalmodel.common.validate import in_range, positive


@dataclass
class ReservoirConditions:
    """Static reservoir parameters for IPR calculations."""

    reservoir_pressure_psi: float
    bubble_point_psi: float
    productivity_index_bopd_psi: float  # PI = dq/d(Pr - Pwf) above bubble point


def _finite_pwf(pwf_psi: float) -> float:
    """Return Pwf as float, refusing NaN and infinity (issue #5983).

    The models clamp through ``max``/``min``, which silently turn NaN into
    0.0 STB/d; an upstream VLP or gauge failure must raise instead.
    """
    value = float(pwf_psi)
    if not math.isfinite(value):
        raise ValueError(f"pwf_psi must be finite, got {pwf_psi!r}")
    return value


def _finite_rate(q_bopd: float) -> float:
    """Return q as float, refusing NaN and infinity (issue #7109).

    ``flowing_pressure`` clamps through ``max``/``min``, which turned a NaN
    rate into Pwf = Pr (Vogel) or 0 psi (Fetkovich) instead of raising.
    """
    value = float(q_bopd)
    if not math.isfinite(value):
        raise ValueError(f"q_bopd must be finite, got {q_bopd!r}")
    return value


# ---------------------------------------------------------------------------
# Linear IPR (PI model) — above bubble point
# ---------------------------------------------------------------------------

def liquid_fraction_of_ipr_rate(ipr: object, watercut: float) -> float:
    """Return the fraction of gross liquid that ``ipr``'s rate measures.

    An IPR declares ``rate_basis`` "liquid" (default) or "oil". Gross liquid
    rate is the IPR rate divided by this fraction: 1 for a liquid basis and
    1 - watercut for an oil basis. Accepted domain: watercut a finite real in
    [0, 1] (``validate.in_range``); an oil basis with watercut 1 has no oil and
    is refused with ValueError.
    """
    wc = in_range("watercut", watercut, 0.0, 1.0)
    basis = getattr(ipr, "rate_basis", "liquid")
    if basis == "liquid":
        return 1.0
    if basis != "oil":
        raise ValueError(f"rate_basis must be 'liquid' or 'oil', got {basis!r}")
    fraction = 1.0 - wc
    if fraction <= 0.0:
        raise ValueError("an oil-rate IPR needs a positive oil fraction (watercut < 1)")
    return fraction


class LinearIpr:
    """
    Linear (Productivity Index) IPR.
    q = PI * (Pr - Pwf)

    Valid for undersaturated oil (Pwf > bubble point pressure).
    PI = dq/dΔP is measured from build-up or flow tests.
    """

    def __init__(self, reservoir: ReservoirConditions, pi_bopd_psi: float) -> None:
        positive("reservoir_pressure_psi", reservoir.reservoir_pressure_psi)
        self.reservoir = reservoir
        self.pi = positive("pi_bopd_psi", pi_bopd_psi)

    def flow_rate(self, pwf_psi: float) -> float:
        """Return liquid rate (bopd) at flowing bottomhole pressure Pwf."""
        pwf_psi = _finite_pwf(pwf_psi)
        q = self.pi * max(0.0, self.reservoir.reservoir_pressure_psi - pwf_psi)
        return max(0.0, q)

    def flowing_pressure(self, q_bopd: float) -> float:
        """Return Pwf (psi) at given liquid rate."""
        q_bopd = _finite_rate(q_bopd)
        return self.reservoir.reservoir_pressure_psi - q_bopd / self.pi


# ---------------------------------------------------------------------------
# Vogel IPR — solution-gas drive below bubble point
# ---------------------------------------------------------------------------

class VogelIpr:
    """
    Vogel (1968) IPR for solution-gas drive reservoirs.
    q/qmax = 1 - 0.2*(Pwf/Pr) - 0.8*(Pwf/Pr)^2

    Reference: Vogel, J.V. (1968). Inflow Performance Relationships for
    Solution-Gas Drive Wells. JPT, 20(1), 83-92.
    """

    rate_basis = "liquid"

    def __init__(
        self,
        reservoir: ReservoirConditions,
        qmax_bopd: float,
    ) -> None:
        positive("reservoir_pressure_psi", reservoir.reservoir_pressure_psi)
        self.reservoir = reservoir
        self.qmax_bopd = positive("qmax_bopd", qmax_bopd)

    @classmethod
    def from_productivity_index(
        cls,
        reservoir: ReservoirConditions,
        pi_bopd_psi: float,
    ) -> "VogelIpr":
        """
        Use only the zero-drawdown tangent PI, giving qmax = PI * Pr / 1.8.
        For a measured rate and flowing pressure use from_test_point.
        """
        qmax = positive("pi_bopd_psi", pi_bopd_psi) * reservoir.reservoir_pressure_psi / 1.8
        return cls(reservoir=reservoir, qmax_bopd=qmax)

    @classmethod
    def from_test_point(
        cls,
        reservoir: ReservoirConditions,
        test_rate_bopd: float,
        test_pressure_psi: float,
    ) -> "VogelIpr":
        """Calibrate oil qmax from a stabilized test using Vogel (1968), Eq. (1).

        Rate is oil BOPD; pressures must share a common datum. The p. 89
        example labels pressures "psi" without specifying gauge or absolute;
        its ratios use those printed values without a datum conversion. The
        two-phase solution-gas-drive assumption is supplied by the caller.
        The reservoir must be at or below bubble point (p. 84). The PI field
        is unused. Shut-in tests cannot identify qmax; invalid observations
        raise ValueError rather than being clipped. This calibration does
        not establish field prediction accuracy (paper, pp. 89-91).
        """
        pr = reservoir.reservoir_pressure_psi
        pb = reservoir.bubble_point_psi
        if not all(math.isfinite(v) for v in (pr, pb, test_rate_bopd, test_pressure_psi)):
            raise ValueError("Reservoir pressures and test observations must be finite")
        # Vogel (1968), Eq. (1), p. 88: pr is a positive normalizing pressure.
        if pr <= 0.0:
            raise ValueError("Reservoir pressure must be positive")
        if pr > pb:
            raise ValueError("Reservoir pressure must not exceed bubble point")
        # Eq. (1), pp. 88-89: positive production and 0 <= pwf/pr < 1 for fitting.
        if test_rate_bopd <= 0.0:
            raise ValueError("Test oil rate must be positive")
        if not 0.0 <= test_pressure_psi < pr:
            raise ValueError("Require 0 <= test pressure < reservoir pressure")
        ratio = test_pressure_psi / pr
        # Vogel (1968), Eq. (1), p. 88: 1 - 0.2*r - 0.8*r**2
        # = (1-r)*(1+0.8*r). Use (pr-pwf)/pr to avoid shut-in cancellation.
        factor = ((pr - test_pressure_psi) / pr) * (1.0 + 0.8 * ratio)
        qmax = test_rate_bopd / factor
        if not math.isfinite(qmax):
            raise ValueError("The calibrated maximum oil rate must be finite")
        model = cls(reservoir=reservoir, qmax_bopd=qmax)
        model.rate_basis = "oil"  # The calibration test explicitly supplies stock-tank oil.
        return model

    def flow_rate(self, pwf_psi: float) -> float:
        """Return liquid rate (bopd) at flowing bottomhole pressure Pwf."""
        pwf_psi = _finite_pwf(pwf_psi)
        pr = self.reservoir.reservoir_pressure_psi
        ratio = max(0.0, min(1.0, pwf_psi / pr))
        q = self.qmax_bopd * (1.0 - 0.2 * ratio - 0.8 * ratio**2)
        return max(0.0, q)

    def flowing_pressure(self, q_bopd: float) -> float:
        """Return Pwf (psi) at given liquid rate using quadratic formula."""
        q_bopd = _finite_rate(q_bopd)
        pr = self.reservoir.reservoir_pressure_psi
        # 0.8*(Pwf/Pr)^2 + 0.2*(Pwf/Pr) + (q/qmax - 1) = 0
        # Use quadratic: x = Pwf/Pr
        a, b = 0.8, 0.2
        c = q_bopd / self.qmax_bopd - 1.0
        discriminant = b**2 - 4 * a * c
        if discriminant < 0:
            return 0.0
        x = (-b + math.sqrt(discriminant)) / (2 * a)
        return max(0.0, min(pr, x * pr))


# ---------------------------------------------------------------------------
# Fetkovich IPR — isochronal / multirate tests
# ---------------------------------------------------------------------------

class FetkovichIpr:
    """
    Fetkovich (1973) IPR: q = C * (Pr^2 - Pwf^2)^n, the gas-well
    back-pressure form that the paper's oil-well tests followed.
    C and n are fitted to the test; both coefficients must be finite and positive.

    Theoretical reading of n: 1.0 Darcy (laminar), 0.5 fully turbulent,
    transitional between. That is not an observed validity range: some
    40 oil-well tests gave n from 0.568 to 1.000 (deposited abstract).

    Reference: Fetkovich, M.J. (1973). The Isochronal Testing of Oil Wells.
    Fall Meeting of the SPE of AIME, SPE 4529, doi:10.2118/4529-MS.
    """

    def __init__(
        self,
        reservoir: ReservoirConditions,
        c_coeff: float,
        n_exponent: float = 1.0,
    ) -> None:
        positive("reservoir_pressure_psi", reservoir.reservoir_pressure_psi)
        self.reservoir = reservoir
        self.c = positive("c_coeff", c_coeff)
        self.n = positive("n_exponent", n_exponent)

    def flow_rate(self, pwf_psi: float) -> float:
        """Return liquid rate (bopd) at Pwf."""
        pwf_psi = _finite_pwf(pwf_psi)
        pr = self.reservoir.reservoir_pressure_psi
        delta_p_squared = max(0.0, pr**2 - pwf_psi**2)
        return self.c * delta_p_squared**self.n

    def flowing_pressure(self, q_bopd: float) -> float:
        """Return Pwf (psi) at given rate using inverse of Fetkovich equation."""
        q_bopd = _finite_rate(q_bopd)
        pr = self.reservoir.reservoir_pressure_psi
        if self.c <= 0 or q_bopd <= 0:
            return pr
        delta_p_sq = (q_bopd / self.c) ** (1.0 / self.n)
        pwf_sq = max(0.0, pr**2 - delta_p_sq)
        return math.sqrt(pwf_sq)


# ---------------------------------------------------------------------------
# Composite IPR — linear above Pb, Vogel below Pb
# ---------------------------------------------------------------------------

class CompositeIpr:
    """
    Composite IPR: linear-plus-Vogel form.

    The form matches the open wiki's attribution to Vogel (1968), with Brown
    (1984) and Neely (1976). These two secondary sources still need checking
    before the attribution is finalised. The registered Klins and Clark (1993)
    paper concerns predicting future IPR curves, not this composite form.
    - Above bubble point (Pwf ≥ Pb): linear, q = PI*(Pr - Pwf)
    - Below bubble point (Pwf < Pb): Vogel extension from q_b

    This properly models the kink at bubble point where dissolved gas
    comes out of solution and significantly changes the flow behaviour.
    """

    def __init__(self, reservoir: ReservoirConditions) -> None:
        positive("reservoir_pressure_psi", reservoir.reservoir_pressure_psi)
        self.reservoir = reservoir
        self._pi = positive("productivity_index_bopd_psi", reservoir.productivity_index_bopd_psi)
        pr = reservoir.reservoir_pressure_psi
        pb = reservoir.bubble_point_psi
        # Below Pb the Vogel branch is normalised by Pb, not Pr, so it would
        # give flow at zero drawdown (Pwf = Pr). A saturated reservoir is the
        # VogelIpr case.
        if pr < pb:
            raise ValueError(
                f"reservoir pressure {pr} psi is below bubble point {pb} psi; "
                "the composite form needs Pr >= Pb, use VogelIpr")
        # Rate at bubble point from linear segment
        self._q_b = self._pi * max(0.0, pr - pb)
        # AOF contribution from Vogel extension below Pb
        # q_max_vogel = q_b * (1 + PI*Pb/1.8/q_b) when q_b > 0
        # Standard formula: qmax = q_b + PI*Pb/1.8
        self._qmax = self._q_b + self._pi * pb / 1.8

    def flow_rate(self, pwf_psi: float) -> float:
        """Return liquid rate (bopd) at Pwf."""
        pwf_psi = _finite_pwf(pwf_psi)
        pb = self.reservoir.bubble_point_psi

        if pwf_psi >= pb:
            # Linear region above bubble point
            pr = self.reservoir.reservoir_pressure_psi
            return max(0.0, self._pi * (pr - pwf_psi))

        # Vogel region below bubble point
        ratio = pwf_psi / pb
        vogel_factor = 1.0 - 0.2 * ratio - 0.8 * ratio**2
        q = self._q_b + (self._qmax - self._q_b) * vogel_factor
        return max(0.0, q)

    def flowing_pressure(self, q_bopd: float) -> Optional[float]:
        """Return Pwf (psi) at given rate (bisection search)."""
        q_bopd = _finite_rate(q_bopd)
        pr = self.reservoir.reservoir_pressure_psi
        if q_bopd <= 0:
            return pr
        if q_bopd >= self._qmax:
            return 0.0

        def residual(pwf: float) -> float:
            return self.flow_rate(pwf) - q_bopd

        return brentq(residual, 0.0, pr, xtol=0.1, maxiter=100)
