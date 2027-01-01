"""
Allowable free span length from the DNV-RP-F105 screening fatigue criteria.

DNV-RP-F105, February 2006. Clause and table locations are assumed pending
edition verification. Two screens are solved for the span length L:

1. In-line VIV (Sec. 2.3.3):
       fn_IL / gamma_IL > Uc / (VR_onset_IL D) x (1 - (L/D)/250) / alpha
       alpha = max(Uc / (Uc + Uw), 0.6)
2. Cross-flow VIV (Sec. 2.3.4):
       fn_CF / gamma_CF > (Uc + Uw) / (VR_onset_CF D)

Uc is the 100 year current and Uw the significant 1 year wave induced velocity at
pipe level. gamma_IL = gamma_CF = 1.4 (Table 2-1). VR_onset_IL = 1.0 / gamma_on_IL,
the value for a low stability parameter (Sec. 4.3.5); VR_onset_CF follows
Sec. 4.4.5 with the seabed proximity factor.

The module uses Uc + Uw in place of Uc / alpha. The two are equal for
alpha >= 0.6; for a wave dominated flow Uc + Uw is larger and gives a shorter
span. ``wave_fatigue_check_required`` reports where Sec. 2.3.6 asks for a fatigue
analysis for direct wave action.

3. Axial stability, for a compressive effective axial force only: spans at or
   above the length whose Euler load equals the compression buckle.

The screens calibrate VIV fatigue to a life above 50 years. They are not a strength
check: Sec. 2.3.1 requires the ULS criterion of Sec. 2.5 in every case.

``expected_scour_span_m`` estimates the length at one outer diameter of
static deflection. The attribution to Sec. 2.2.2 is assumed. The allowable
span is checked separately.
"""
from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Callable

from digitalmodel.common import validate

from .models import BoundaryConditionF105, PipeSpanInput, combined_velocity, hydrodynamic_diameter
from .span_natural_frequency import (
    _C1,
    _EULER_FACTORS,
    _validate_finite,
    _validate_span_input,
)

# Reduced onset velocity for a stability parameter below 0.4 (Sec. 4.3.5), the lowest value.
_VR_ONSET_IL_DEFAULT: float = 1.0

# Divisor of L/D in the in-line screen (Sec. 2.3.3).
_LD_DIVISOR: float = 250.0

_TWO_PI = 2.0 * math.pi

# Integrating EI*y''''=w with fixed-pinned ends gives
# y*EI/(w*L^4) = t^4/24 - 5*t^3/48 + t^2/16, t=x/L.
# Its interior maximum is at t=(15-sqrt(33))/16, not at midspan.
_FP_MAX_LOCATION = (15.0 - math.sqrt(33.0)) / 16.0
_STATIC_COEFFICIENT = {
    BoundaryConditionF105.PINNED_PINNED: 5.0 / 384.0,
    BoundaryConditionF105.FIXED_FIXED: 1.0 / 384.0,
    BoundaryConditionF105.FIXED_PINNED: (
        _FP_MAX_LOCATION**4 / 24.0
        - 5.0 * _FP_MAX_LOCATION**3 / 48.0
        + _FP_MAX_LOCATION**2 / 16.0
    ),
}

CRITERION_IN_LINE = "in-line VIV screen, DNV-RP-F105 (2006) Sec. 2.3.3"
CRITERION_CROSS_FLOW = "cross-flow VIV screen, DNV-RP-F105 (2006) Sec. 2.3.4"
CRITERION_AXIAL = "axial stability (Euler load)"
CRITERION_NONE = "none: no flow velocity and no effective compression"


@dataclass(frozen=True)
class SpanLimits:
    """Span limits [m]; ``math.inf`` where a criterion gives no limit."""

    in_line_m: float
    cross_flow_m: float
    axial_m: float

    @property
    def allowable_m(self) -> float:
        """The smallest of the three lengths."""
        return min(self.in_line_m, self.cross_flow_m, self.axial_m)

    @property
    def criterion(self) -> str:
        """Name of the criterion that gives ``allowable_m``."""
        if math.isinf(self.allowable_m):
            return CRITERION_NONE
        return {
            self.axial_m: CRITERION_AXIAL,
            self.cross_flow_m: CRITERION_CROSS_FLOW,
            self.in_line_m: CRITERION_IN_LINE,
        }[self.allowable_m]


def _in_line_demand(inp: PipeSpanInput, velocity: float) -> float:
    """(Uc + Uw) / (VR_onset_IL D) [Hz], before the (1 - (L/D)/250) factor (Sec. 2.3.3)."""
    return velocity * inp.gamma_on_IL / (_VR_ONSET_IL_DEFAULT * hydrodynamic_diameter(inp))


def _cross_flow_demand(inp: PipeSpanInput, velocity: float) -> float:
    """(Uc + Uw) / (VR_onset_CF D) [Hz] (Sec. 2.3.4)."""
    from .span_onset_screening import _cf_onset_velocity

    return velocity / (_cf_onset_velocity(inp) * hydrodynamic_diameter(inp))


# Ratio between successive lengths of the march in ``_first_violation``.
_STEP_RATIO: float = 1.02

# Golden-section ratio, used to search a bracketed local minimum of a margin.
_INV_PHI: float = (math.sqrt(5.0) - 1.0) / 2.0


def _bisect(margin: Callable[[float], float], low: float, high: float) -> float:
    """Length in [low, high] at which ``margin`` turns negative; margin(low) >= 0 > margin(high)."""
    for _ in range(100):
        middle = (low + high) / 2.0
        if margin(middle) < 0.0:
            high = middle
        else:
            low = middle
    return low


def _bracketed_minimum(
    margin: Callable[[float], float], low: float, high: float
) -> tuple[float, float]:
    """Golden-section search for the local minimum of ``margin`` bracketed by [low, high]."""
    inner_low = high - _INV_PHI * (high - low)
    inner_high = low + _INV_PHI * (high - low)
    m_inner_low, m_inner_high = margin(inner_low), margin(inner_high)
    for _ in range(200):
        if m_inner_low < 0.0:
            return inner_low, m_inner_low
        if m_inner_high < 0.0:
            return inner_high, m_inner_high
        if high - low <= 1e-15 * high:
            break
        if m_inner_low <= m_inner_high:
            high, inner_high, m_inner_high = inner_high, inner_low, m_inner_low
            inner_low = high - _INV_PHI * (high - low)
            m_inner_low = margin(inner_low)
        else:
            low, inner_low, m_inner_low = inner_low, inner_high, m_inner_high
            inner_high = low + _INV_PHI * (high - low)
            m_inner_high = margin(inner_high)
    if m_inner_low <= m_inner_high:
        return inner_low, m_inner_low
    return inner_high, m_inner_high


def _first_violation(margin: Callable[[float], float], start: float, cap: float) -> float:
    """Smallest length in (start, cap] at which ``margin`` turns negative, else inf.

    The march samples the margin at lengths a ratio ``_STEP_RATIO`` apart. A margin
    that is not monotone (the in-line screen, whose demand falls to zero at
    L = 250 D) can dip below zero between two samples and recover. Each local
    minimum that three samples bracket is therefore searched before the march
    goes on, so a failing window narrower than one step is not stepped over.
    """
    low = start
    m_low = margin(low)
    if m_low < 0.0:
        raise ValueError("no allowable span: the screen fails at a span of one tenth of a diameter")
    previous: float | None = None
    m_previous = math.inf
    while low < cap:
        high = min(low * _STEP_RATIO, cap)
        m_high = margin(high)
        if m_high < 0.0:
            return _bisect(margin, low, high)
        if previous is not None and m_low < m_previous and m_low <= m_high:
            length_min, m_min = _bracketed_minimum(margin, previous, high)
            if m_min < 0.0:
                return _bisect(margin, previous, length_min)
        previous, m_previous = low, m_low
        low, m_low = high, m_high
    return math.inf


class SpanAllowableLength:
    """Allowable free span length from the F105 (2006) Sec. 2.3 screens.

    Parameters
    ----------
    inp                  PipeSpanInput; wave_velocity_ms must be resolved if a
                         sea state is given (FreespanVIVFatigue does that)
    submerged_weight_N_m Submerged weight of pipe + contents + coating [N/m],
                         used only by ``expected_scour_span_m``
    m_e                  Effective mass [kg/m]; if None it is estimated from inp
                         at each call, so a later change to inp is followed
    EI                   Bending stiffness [N·m²]; if None computed from inp
                         at each call; supplied values are used as given
    external_frequencies (fn_IL, fn_CF) [Hz] of the span of inp.span_length_m
                         from a modal analysis. They are scaled with 1/L² in
                         place of the straight-beam frequency, from the span
                         length at construction.
    """

    def __init__(
        self,
        inp: PipeSpanInput,
        submerged_weight_N_m: float,
        m_e: float | None = None,
        EI: float | None = None,
        external_frequencies: tuple[float, float] | None = None,
    ) -> None:
        _validate_span_input(inp)
        _validate_finite("submerged_weight_N_m", submerged_weight_N_m, minimum=0.0)
        if inp.wave_velocity_ms is None and any(
            value is not None for value in (inp.Hs_m, inp.Tp_s, inp.water_depth_m)
        ):
            raise ValueError(
                "No allowable span: a sea state is given without wave_velocity_ms; "
                "resolve the wave induced velocity at pipe level first"
            )
        self._inp = inp
        self._W_sub = submerged_weight_N_m
        self._EI_supplied = EI
        self._m_e_supplied = m_e
        self._external = external_frequencies
        # Span of the modal analysis that gave external_frequencies [m].
        self._external_length = inp.span_length_m
        _validate_finite("EI", self._EI, strictly_positive=True)
        _validate_finite("m_e", self._m_e, strictly_positive=True)
        validate.positive("EI", self._EI)
        validate.positive("m_e", self._m_e)

    # EI and m_e not supplied are derived from the input as it is now, so a
    # change to the geometry, gap or contents after construction is not
    # screened with the properties of the old input.

    @property
    def _EI(self) -> float:
        return self._EI_supplied if self._EI_supplied is not None else self._compute_EI()

    @property
    def _m_e(self) -> float:
        return self._m_e_supplied if self._m_e_supplied is not None else self._compute_m_e()

    # ------------------------------------------------------------------
    # Fallback geometry helpers (used when EI/m_e not supplied)
    # ------------------------------------------------------------------

    def _compute_EI(self) -> float:
        inp = self._inp
        id_m = inp.od_m - 2.0 * inp.wt_m
        I = math.pi / 64.0 * (inp.od_m**4 - id_m**4)
        return inp.e_modulus_pa * I

    def _compute_m_e(self) -> float:
        """Effective mass [kg/m]; Ca near the seabed from DNV-RP-F105 (2006) Sec. 6.9.1."""
        from .span_natural_frequency import _added_mass_coefficient
        inp = self._inp
        id_m = inp.od_m - 2.0 * inp.wt_m
        A_steel = math.pi / 4.0 * (inp.od_m**2 - id_m**2)
        A_bore = math.pi / 4.0 * id_m**2
        m_pipe = inp.steel_density_kgm3 * A_steel
        m_content = inp.content_density_kgm3 * A_bore
        d_h = hydrodynamic_diameter(inp)
        Ca = _added_mass_coefficient(inp.seabed_gap_m / d_h)
        m_added = Ca * inp.water_density_kgm3 * math.pi / 4.0 * d_h**2
        return m_pipe + m_content + inp.coating_mass_kgm + m_added

    # ------------------------------------------------------------------
    # Allowable span limits
    # ------------------------------------------------------------------

    def _frequency(self, length: float, mode: int) -> float:
        """Natural frequency [Hz] at span ``length``; mode 0 = in-line, 1 = cross-flow.

        The straight-beam value is the SpanNaturalFrequency form without the sag
        term, which raises the frequency and belongs to the surveyed span.
        """
        if self._external is not None:
            return self._external[mode] * (self._external_length / length) ** 2
        stiffening = 1.0 + self._inp.concrete_stiffness_factor  # F105 (2006) Sec. 6.7.2
        axial = 1.0 + self._inp.effective_axial_force_N * length**2 / (
            _EULER_FACTORS[self._inp.bc] * self._EI * stiffening
        )
        return (
            _C1[self._inp.bc] / (_TWO_PI * length**2)
            * math.sqrt(stiffening * self._EI / self._m_e) * math.sqrt(max(0.0, axial))
        )

    def _flow_velocity(self) -> float:
        """Recheck non-negative finite speeds and any sea state on each call."""
        return combined_velocity(self._inp)

    def meets_frequency_screens(self) -> bool:
        """Apply both strict frequency comparisons at the submitted length.

        The input is read as it is at the call: it is validated again, and EI
        and m_e that were not supplied are derived from it. Accepted domain:
        every PipeSpanInput field as ``_validate_span_input`` states it, with
        each consumed number a real finite scalar (booleans, NumPy booleans,
        time values, complex values, None where a number is required and text
        are refused): positive for the diameters, wall, span, modulus,
        densities of steel and water, and safety factors; non-negative for the
        content density, coating mass, stiffness factor, gap and velocities;
        any finite value for the effective axial force.
        """
        inp = self._inp
        _validate_span_input(inp)
        for name in ("od_m", "wt_m", "span_length_m", "e_modulus_pa", "steel_density_kgm3",
                     "water_density_kgm3", "gamma_on_IL", "gamma_on_CF", "gamma_IL", "gamma_CF"):
            validate.positive(name, getattr(inp, name))
        for name in ("content_density_kgm3", "coating_mass_kgm", "concrete_stiffness_factor",
                     "seabed_gap_m", "current_velocity_ms"):
            validate.non_negative(name, getattr(inp, name))
        validate.finite("effective_axial_force_N", inp.effective_axial_force_N)
        if inp.hydrodynamic_od_m is not None:
            validate.positive("hydrodynamic_od_m", inp.hydrodynamic_od_m)
        if inp.wave_velocity_ms is not None:
            validate.non_negative("wave_velocity_ms", inp.wave_velocity_ms)
        _validate_finite("EI", self._EI, strictly_positive=True)
        _validate_finite("m_e", self._m_e, strictly_positive=True)
        length = inp.span_length_m
        velocity = self._flow_velocity()
        factor = 1.0 - length / (_LD_DIVISOR * hydrodynamic_diameter(inp))
        return (self._frequency(length, 0) / inp.gamma_IL > _in_line_demand(inp, velocity) * factor
                and self._frequency(length, 1) / inp.gamma_CF > _cross_flow_demand(inp, velocity))

    def _L_max_in_line(self) -> float:
        """Span limit of the in-line screen, Sec. 2.3.3 [m]."""
        inp = self._inp
        velocity = self._flow_velocity()
        if velocity <= 0.0:
            return math.inf
        demand = _in_line_demand(inp, velocity)
        ld_limit = _LD_DIVISOR * hydrodynamic_diameter(inp)  # Sec. 2.3.3: D incl. coating

        def margin(length: float) -> float:
            return self._frequency(length, 0) / inp.gamma_IL - demand * (1.0 - length / ld_limit)

        return _first_violation(margin, 0.1 * inp.od_m, min(ld_limit, self._L_max_axial()))

    def _L_max_cross_flow(self) -> float:
        """Span limit of the cross-flow screen, Sec. 2.3.4 [m]."""
        inp = self._inp
        velocity = self._flow_velocity()
        if velocity <= 0.0:
            return math.inf
        demand = _cross_flow_demand(inp, velocity)

        def margin(length: float) -> float:
            return self._frequency(length, 1) / inp.gamma_CF - demand

        return _first_violation(margin, 0.1 * inp.od_m, min(1e6 * inp.od_m, self._L_max_axial()))

    def _L_max_axial(self) -> float:
        """Span length at which effective compression equals the Euler load [m].

        The next lower representable length is returned, so the limit itself is
        stable under the strict check in SpanNaturalFrequency.
        """
        compression = -self._inp.effective_axial_force_N
        if compression <= 0.0:
            return math.inf
        stiffening = 1.0 + self._inp.concrete_stiffness_factor  # Pcr, F105 (2006) Sec. 6.7.2
        length = math.sqrt(_EULER_FACTORS[self._inp.bc] * self._EI * stiffening / compression)
        return length * (1.0 - 1e-12)

    # ------------------------------------------------------------------
    # Public interface
    # ------------------------------------------------------------------

    def limits(self) -> SpanLimits:
        """The three span limits and the one that governs."""
        return SpanLimits(self._L_max_in_line(), self._L_max_cross_flow(), self._L_max_axial())

    def max_span_m(self) -> float:
        """Allowable free span length [m], the smallest of the three limits.

        ``math.inf`` means that there is no flow and no compression, so no
        screen applies. It does not mean that the span is acceptable: the ULS
        criterion of Sec. 2.5 is not evaluated here.
        """
        return self.limits().allowable_m

    @property
    def wave_fatigue_check_required(self) -> bool:
        """True where Uc / (Uc + Uw) <= 2/3: Sec. 2.3.6 then requires a fatigue
        analysis for direct wave action, whatever the span length."""
        velocity = self._flow_velocity()
        return velocity > 0.0 and self._inp.current_velocity_ms <= 2 * (self._inp.wave_velocity_ms or 0.0)

    def expected_scour_span_m(self) -> float:
        """Estimated scour span at one outer diameter of static deflection [m].

        The DNV-RP-F105 (February 2006) attributions are assumed pending
        verification against that edition. The model uses one diameter
        (Sec. 2.2.2), an axial multiplier (Sec. 6.7.7) and the span L as
        effective length in Pcr (Sec. 6.7.2). The deflection is
        ``C6 q L^4 / (EI (1 + CSF)) / (1 + Seff / Pcr)`` with
        ``Pcr = (1 + CSF) C2 pi^2 EI / L^2``. With ``x = L^2`` it is the positive
        root of ``a x^2 - D b x - D = 0``, ``a = C6 q / (EI (1 + CSF))`` and
        ``b = Seff / (C2 pi^2 EI (1 + CSF))``. For positive submerged weight,
        tension lengthens the span and compression shortens it below the
        Euler length. At zero weight, infinity means no finite one-diameter
        solution. The separate axial stability limit still applies.
        """
        if self._W_sub == 0.0:
            return math.inf
        coefficient = _STATIC_COEFFICIENT[self._inp.bc]
        stiffness = self._EI * (1.0 + self._inp.concrete_stiffness_factor)
        a = coefficient * self._W_sub / stiffness
        b = self._inp.effective_axial_force_N / (_EULER_FACTORS[self._inp.bc] * stiffness)
        # Steel od_m: F105 (2006) ties no clause to this one-diameter sag length,
        # so whether it takes the coated D (as delta/D in Sec. 6.7.2) is not
        # established (#7298).
        d = self._inp.od_m
        if b == 0.0:
            return (d / a) ** 0.25
        root = math.sqrt((d * b) ** 2 + 4.0 * a * d)
        # Two algebraically equal forms; each avoids cancellation for its sign of b.
        x = (d * b + root) / (2.0 * a) if b > 0.0 else 2.0 * d / (root - d * b)
        return math.sqrt(x)
