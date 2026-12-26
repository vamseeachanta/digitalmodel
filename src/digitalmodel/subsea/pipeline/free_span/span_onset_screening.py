"""
DNV RP F105 Section 4.3.5 / 4.4.6 — IL and CF VIV onset screening.

Stability parameter (F105 Eq 4.3-5):
    Ks = 4π me ζ_T / (ρ_w D²) / γ_k

IL onset reduced velocity (F105 Sec 4.3.5, piecewise):
    Vr_onset_IL = 1.0           (Ks < 0.4)
                = 0.6 + Ks      (0.4 ≤ Ks ≤ 1.6)
                = 2.2           (Ks > 1.6)
    Apply safety: Vr_onset_IL /= γ_on_IL

CF onset reduced velocity (F105 Sec 4.4.6):
    ψ_prox = 0.2(4 + 1.25 e/D)  (e/D < 0.8)
           = 1.0                 (e/D ≥ 0.8)
    Vr_onset_CF = 3.0 × ψ_prox / γ_on_CF

Total reduced velocity:
    Ur = (Uc + Uw) / (fn × D)
"""
from __future__ import annotations

import math

from digitalmodel.common.limits import within_limit

from .models import OnsetScreeningResult, PipeSpanInput, hydrodynamic_diameter
from .span_natural_frequency import SpanNaturalFrequency, _validate_finite, _validate_span_input


def _cf_onset_velocity(inp: PipeSpanInput) -> float:
    """CF onset reduced velocity with the proximity and γ_on_CF factors applied."""
    e_over_D = max(0.0, inp.seabed_gap_m / hydrodynamic_diameter(inp))  # a negative gap is impossible
    psi = 1.0 if e_over_D >= 0.8 else 0.2 * (4.0 + 1.25 * e_over_D)
    return 3.0 * psi / inp.gamma_on_CF


class SpanOnsetScreening:
    """VIV onset screening per DNV RP F105 Sec 4.3.5 (IL) and 4.4.6 (CF).

    Parameters
    ----------
    inp     PipeSpanInput instance
    fn_IL   In-line natural frequency [Hz]
    fn_CF   Cross-flow natural frequency [Hz]
    m_e     Effective mass per unit length [kg/m]
    """

    def __init__(
        self,
        inp: PipeSpanInput,
        fn_IL: float,
        fn_CF: float,
        m_e: float,
    ) -> None:
        _validate_span_input(inp)
        SpanNaturalFrequency(inp).require_axial_stability()
        _validate_finite("fn_IL", fn_IL, strictly_positive=True)
        _validate_finite("fn_CF", fn_CF, strictly_positive=True)
        _validate_finite("m_e", m_e, strictly_positive=True)
        self._inp = inp
        self._fn_IL = fn_IL
        self._fn_CF = fn_CF
        self._m_e = m_e

    # ------------------------------------------------------------------
    # Stability parameter
    # ------------------------------------------------------------------

    def stability_parameter(self) -> float:
        """Ks = 4π me ζ_T / (ρ_w D²) / γ_k  (F105 Eq 4.3-5).

        ζ_T = ζ_structural + ζ_hydrodynamic (total damping ratio).
        Returns Ks with the γ_k safety factor already divided out.
        """
        inp = self._inp
        zeta_T = inp.structural_damping + inp.hydrodynamic_damping
        Ks_char = (
            4.0 * math.pi * self._m_e * zeta_T
            / (inp.water_density_kgm3 * hydrodynamic_diameter(inp) ** 2)
        )
        return Ks_char / inp.gamma_k

    # ------------------------------------------------------------------
    # IL onset
    # ------------------------------------------------------------------

    def il_onset_velocity(self, Ks: float) -> float:
        """IL onset reduced velocity with γ_on_IL safety factor applied.

        Piecewise per F105 Sec 4.3.5 / Fig 4-2:
            Ks < 0.4  → Vr_onset = 1.0
            0.4–1.6   → Vr_onset = 0.6 + Ks
            Ks > 1.6  → Vr_onset = 2.2
        """
        if Ks < 0.4:
            Vr = 1.0
        elif Ks <= 1.6:
            Vr = 0.6 + Ks
        else:
            Vr = 2.2
        return Vr / self._inp.gamma_on_IL

    # ------------------------------------------------------------------
    # CF onset
    # ------------------------------------------------------------------

    def cf_onset_velocity(self) -> float:
        """CF onset reduced velocity with γ_on_CF safety factor applied."""
        return _cf_onset_velocity(self._inp)

    # ------------------------------------------------------------------
    # Reduced velocity
    # ------------------------------------------------------------------

    def _reduced_velocity(self, fn: float) -> float:
        """Ur = (Uc + Uw) / (fn × D)."""
        SpanNaturalFrequency(self._inp).require_axial_stability()
        _validate_finite("fn", fn, strictly_positive=True)
        wave_v = self._inp.wave_velocity_ms
        total_v = self._inp.current_velocity_ms + (0.0 if wave_v is None else wave_v)
        return total_v / (fn * hydrodynamic_diameter(self._inp))

    # ------------------------------------------------------------------
    # Public interface
    # ------------------------------------------------------------------

    def screening_flags(self) -> OnsetScreeningResult:
        """Compute all onset screening flags and return OnsetScreeningResult."""
        Ks = self.stability_parameter()
        Ur_IL = self._reduced_velocity(self._fn_IL)
        Ur_CF = self._reduced_velocity(self._fn_CF)
        Vr_on_IL = self.il_onset_velocity(Ks)
        Vr_on_CF = self.cf_onset_velocity()
        return OnsetScreeningResult(
            Ks=Ks,
            Ur_IL=Ur_IL,
            Ur_CF=Ur_CF,
            Ur_onset_IL=Vr_on_IL,
            Ur_onset_CF=Vr_on_CF,
            il_viv_onset=within_limit(Vr_on_IL, Ur_IL),
            cf_viv_onset=within_limit(Vr_on_CF, Ur_CF),
        )
