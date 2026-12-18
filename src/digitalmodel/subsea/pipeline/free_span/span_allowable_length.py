"""
DNV RP F105 Section 4.2 Level 1 — Allowable free span length.

Two complementary Level-1 checks are applied; the controlling (smaller) limit governs:

1. Static deflection criterion (F105 Sec 4.2 simplified):
       δ_static = c_bc × W_sub × L⁴ / EI   [uniform load]
       c_PP = 5/384; c_FF = 1/384; c_FP from the integrated beam polynomial
       δ_allow  = 0.0225 × D                  [DNV static limit]
       → L_max_static = (EI × 0.0225 × D / (c_bc × W_sub))^0.25

2. Natural frequency / onset criterion (Uc must not exceed IL onset velocity):
       fn_min = Uc / (Vr_onset_IL × D)        [minimum fn to avoid IL onset]
       fn     = C1 / (2π L²) × √(EI/m_e)
       → L_max_freq = √( C1 × √(EI/m_e) × D × Vr_onset_IL / (2π × Uc) )

3. Axial stability, for a compressive effective axial force only:
       P_cr = k_bc × EI / L²  (Euler load for the selected supports)
       → L_max_axial = √( k_bc × EI / |S_eff| ); lengths at or above it buckle.

Governing limit: the smallest of the three. The onset criterion uses the current
only. If neither weight, current nor compression bounds the span while a wave
velocity or sea state is present, no limit is returned: ValueError is raised.
"""
from __future__ import annotations

import math

from .models import BoundaryConditionF105, PipeSpanInput
from .span_natural_frequency import (
    _EULER_FACTORS,
    _validate_finite,
    _validate_span_input,
)

# C1 factors — same as span_natural_frequency
_C1 = {
    BoundaryConditionF105.PINNED_PINNED: 9.87,
    BoundaryConditionF105.FIXED_FIXED: 22.4,
    BoundaryConditionF105.FIXED_PINNED: 15.42,
}

# Static deflection allowable: δ_allow = _DELTA_FACTOR × D  (F105 Sec 4.2)
_DELTA_FACTOR: float = 0.0225

# IL onset Ks threshold — use Ks=0 (most conservative: Vr_onset=1.0)
_VR_ONSET_IL_DEFAULT: float = 1.0  # conservative; no Ks correction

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


class SpanAllowableLength:
    """Level-1 allowable free-span length per F105 Sec 4.2.

    Parameters
    ----------
    inp                  PipeSpanInput
    submerged_weight_N_m Submerged weight of pipe + contents + coating [N/m]
    m_e                  Effective mass [kg/m]; if None it is estimated from inp
    EI                   Bending stiffness [N·m²]; if None computed from inp
    """

    def __init__(
        self,
        inp: PipeSpanInput,
        submerged_weight_N_m: float,
        m_e: float | None = None,
        EI: float | None = None,
    ) -> None:
        _validate_span_input(inp)
        _validate_finite("submerged_weight_N_m", submerged_weight_N_m, minimum=0.0)
        self._inp = inp
        self._W_sub = submerged_weight_N_m
        self._EI = EI if EI is not None else self._compute_EI()
        self._m_e = m_e if m_e is not None else self._compute_m_e()
        _validate_finite("EI", self._EI, strictly_positive=True)
        _validate_finite("m_e", self._m_e, strictly_positive=True)

    # ------------------------------------------------------------------
    # Fallback geometry helpers (used when EI/m_e not supplied)
    # ------------------------------------------------------------------

    def _compute_EI(self) -> float:
        inp = self._inp
        id_m = inp.od_m - 2.0 * inp.wt_m
        I = math.pi / 64.0 * (inp.od_m**4 - id_m**4)
        return inp.e_modulus_pa * I

    def _compute_m_e(self) -> float:
        """Effective mass with seabed proximity Ca correction (F105 Sec 6.8.2)."""
        from .span_natural_frequency import _added_mass_coefficient
        inp = self._inp
        id_m = inp.od_m - 2.0 * inp.wt_m
        A_steel = math.pi / 4.0 * (inp.od_m**2 - id_m**2)
        A_bore = math.pi / 4.0 * id_m**2
        m_pipe = inp.steel_density_kgm3 * A_steel
        m_content = inp.content_density_kgm3 * A_bore
        Ca = _added_mass_coefficient(inp.seabed_gap_m / inp.od_m)
        m_added = Ca * inp.water_density_kgm3 * math.pi / 4.0 * inp.od_m**2
        return m_pipe + m_content + m_added

    # ------------------------------------------------------------------
    # Allowable span limits
    # ------------------------------------------------------------------

    def _L_max_static(self) -> float:
        """Level-1 span limit from static deflection criterion [m]."""
        delta_allow = _DELTA_FACTOR * self._inp.od_m
        if self._W_sub == 0.0:
            return math.inf  # No static load, hence no static deflection bound.
        coefficient = _STATIC_COEFFICIENT[self._inp.bc]
        return (self._EI * delta_allow / (coefficient * self._W_sub)) ** 0.25

    def _L_max_freq(self) -> float:
        """Level-1 span limit from IL onset natural frequency criterion [m].

        Ensure fn ≥ fn_min = Uc / (Vr_onset × D) by solving for L.
        Uses the conservative Vr_onset_IL = 1.0 / gamma_on_IL.
        """
        inp = self._inp
        if inp.current_velocity_ms <= 0.0:
            return math.inf
        Vr_onset = _VR_ONSET_IL_DEFAULT / inp.gamma_on_IL
        fn_min = inp.current_velocity_ms / (Vr_onset * inp.od_m)
        C1 = _C1[inp.bc]
        # fn = C1 / (2π L²) × √(EI/m_e)  → L² = C1 / (2π fn_min) × √(EI/m_e)
        freq_factor = C1 / (_TWO_PI * fn_min) * math.sqrt(self._EI / self._m_e)
        return math.sqrt(freq_factor)

    def _L_max_axial(self) -> float:
        """Span length at which effective compression equals the Euler load [m].

        The next lower representable length is returned, so the limit itself is
        stable under the strict check in SpanNaturalFrequency.
        """
        compression = -self._inp.effective_axial_force_N
        if compression <= 0.0:
            return math.inf
        length = math.sqrt(_EULER_FACTORS[self._inp.bc] * self._EI / compression)
        return length * (1.0 - 1e-12)

    # ------------------------------------------------------------------
    # Public interface
    # ------------------------------------------------------------------

    def max_span_m(self) -> float:
        """Governing Level-1 allowable free span length [m].

        Returns min(L_static, L_freq, L_axial).
        """
        limit = min(self._L_max_static(), self._L_max_freq(), self._L_max_axial())
        inp = self._inp
        if math.isinf(limit) and (inp.wave_velocity_ms or inp.Hs_m):
            raise ValueError(
                "No allowable span: weight, current and axial force give no limit, and "
                "the Level-1 onset criterion does not cover wave velocity alone"
            )
        return limit
