"""
DNV RP F105 Sections 4.3.4 / 4.4.4 — IL and CF VIV amplitude response.

In-line amplitude (F105 Sec 4.3.4, Fig 4-2):
    A2_IL = 0.13 × (1 − Ks/1.8)                          lower plateau
    A1_IL = max(0.18 × (1 − Ks/1.2), A2_IL)              peak
    Vr_end = 3.7  (Ks ≥ 1)  or  4.5 − 0.8 Ks  (Ks < 1)
    Piecewise linear over [Vr_onset, Vr_onset+10A1, Vr_end−2A2, Vr_end]

Cross-flow amplitude (F105 Sec 4.4.4, Fig 4-5):
    Rk = max(1 − 0.15 Ks, 0)                             damping reduction
    A1_CF: 0.9 (current-dominated, α > 0.8)
           wave-dominated: 0.7 (KC<10) / 0.9 (KC>30) / interpolated
    Vr_1 = 7 − (7 − Vr_onset)/1.15 × (1.3 − A1_CF)        peak (Feb 2006 edition)
    Piecewise from Vr_onset → Vr_1 → Vr_end=16

Stress (F105 Feb 2006, clause and equation locators assumed, Sec 6.7 Eq 6.9, Table 6-1, Sec 4.3.3 / 4.4.3):
    A_unit = C4 (1 + CSF) D (D − t) E / L²      unit-diameter stress amplitude
    S      = 2 × A_unit × (A/D)                 stress range (ψ = γ_s = 1)
CSF is the opt-in PipeSpanInput.concrete_stiffness_factor (default 0, F105 Sec. 6.2.3).
    Valid for screening; FEA mode shapes give accurate values.
"""
from __future__ import annotations

import math

from digitalmodel.common import validate

from .models import BoundaryConditionF105, PipeSpanInput, hydrodynamic_diameter
from .span_natural_frequency import SpanNaturalFrequency, _validate_finite

# Fixed-pinned C4 from Euler-Bernoulli beam theory (assumed; not in Table 6-1).
# C4 = (L² κ_max / y_max) / 2, the definition that returns π²/2 = 4.935
# pinned-pinned and 14.09 fixed-fixed. First mode, zero axial force, x from
# the pin, z = qx/L: φ(z) = sin z − (sin q / sinh q) sinh z, tan q = tanh q,
# q = 3.92660231. Peak curvature is at the fixed end, 2|sin q| q²/L²;
# max φ = 1.06676844 at z = 1.64582418. C4 = q² |sin q| / max φ = 10.2160.
_C4_FIXED_PINNED_BEAM = 10.21597659

# DNV-RP-F105 (Feb 2006) Table 6-1, C4 (fixed-pinned: beam theory, above).
_C4_TABLE_6_1 = {
    BoundaryConditionF105.PINNED_PINNED: 4.93,
    BoundaryConditionF105.FIXED_FIXED: 14.1,
    BoundaryConditionF105.FIXED_PINNED: _C4_FIXED_PINNED_BEAM,
}


class SpanVIVAmplitude:
    """Piecewise VIV amplitude model per DNV RP F105.

    Parameters
    ----------
    inp     PipeSpanInput
    Ks      Stability parameter (with γ_k applied)
    fn_IL   In-line natural frequency [Hz]
    fn_CF   Cross-flow natural frequency [Hz]
    EI      Bending stiffness [N·m²]
    m_e     Effective mass per unit length [kg/m]  (unused here, for future)
    """

    def __init__(
        self,
        inp: PipeSpanInput,
        Ks: float,
        fn_IL: float,
        fn_CF: float,
        EI: float,
        m_e: float,
    ) -> None:
        self._inp = inp
        self._Ks = Ks
        self._fn_IL = fn_IL
        self._fn_CF = fn_CF
        self._EI = EI
        self._m_e = m_e

    # ------------------------------------------------------------------
    # Reduced velocity helpers
    # ------------------------------------------------------------------

    def _Ur(self, fn: float) -> float:
        SpanNaturalFrequency(self._inp).require_axial_stability()
        _validate_finite("fn", fn, strictly_positive=True)
        wave_v = self._inp.wave_velocity_ms
        total_v = self._inp.current_velocity_ms + (0.0 if wave_v is None else wave_v)
        return total_v / (fn * hydrodynamic_diameter(self._inp))

    def _seabed_prox(self) -> float:
        e_D = self._inp.seabed_gap_m / hydrodynamic_diameter(self._inp)
        return 1.0 if e_D >= 0.8 else 0.2 * (4.0 + 1.25 * e_D)

    # ------------------------------------------------------------------
    # In-line amplitude (F105 Sec 4.3.4)
    # ------------------------------------------------------------------

    def il_amplitude_over_D(self) -> float:
        """IL response amplitude A_IL/D (F105 Sec 4.3.4 piecewise model)."""
        Ks = self._Ks
        Ur = self._Ur(self._fn_IL)
        Vr_onset = self._il_onset_Vr(Ks)
        if Ur < Vr_onset:
            return 0.0
        A2 = max(0.13 * (1.0 - Ks / 1.8), 0.0)
        A1 = max(0.18 * (1.0 - Ks / 1.2), A2)
        Vr_end = 3.7 if Ks >= 1.0 else 4.5 - 0.8 * Ks
        Vr1 = Vr_onset + 10.0 * A1
        Vr2 = Vr_end - 2.0 * A2
        return _piecewise_il(Ur, Vr_onset, Vr1, Vr2, Vr_end, A1, A2)

    def _il_onset_Vr(self, Ks: float) -> float:
        """IL onset Vr with γ_on_IL safety factor (same logic as screening)."""
        if Ks < 0.4:
            Vr = 1.0
        elif Ks <= 1.6:
            Vr = 0.6 + Ks
        else:
            Vr = 2.2
        return Vr / self._inp.gamma_on_IL

    # ------------------------------------------------------------------
    # Cross-flow amplitude (F105 Sec 4.4.4)
    # ------------------------------------------------------------------

    def cf_amplitude_over_D(
        self, alpha: float = 1.0, KC: float = 30.0
    ) -> float:
        """CF response amplitude A_CF/D (F105 Sec 4.4.4 piecewise model).

        Parameters
        ----------
        alpha   current / (current + wave) velocity ratio; > 0.8 = current-dominated
        KC      Keulegan-Carpenter number (used in wave-dominated regime)
        """
        Ks = self._Ks
        Ur = self._Ur(self._fn_CF)
        Vr_onset = 3.0 * self._seabed_prox() / self._inp.gamma_on_CF
        if Ur < Vr_onset:
            return 0.0
        Rk = max(1.0 - 0.15 * Ks, 0.0)
        A1_unreduced = self._cf_peak_amplitude(alpha, KC)
        A1 = A1_unreduced * Rk
        A2 = 0.3 * Rk
        # Peak reduced velocity V_R,1 (DNV-RP-F105 Feb 2006 Sec 4.4.4, #5794),
        # taken with the undamped A_Z,1/D; R_k scales the amplitude only.
        Vr_peak = _cf_peak_Vr(Vr_onset, A1_unreduced)
        Vr_end = 16.0
        return _piecewise_cf(Ur, Vr_onset, Vr_peak, Vr_end, A1, A2)

    @staticmethod
    def _cf_peak_amplitude(alpha: float, KC: float) -> float:
        """Peak CF amplitude factor as a function of α and KC (F105 Sec 4.4.4)."""
        if alpha > 0.8:  # current-dominated
            return 0.9
        # wave-dominated
        if KC < 10.0:
            return 0.7
        if KC > 30.0:
            return 0.9
        return 0.7 + 0.01 * (KC - 10.0)

    # ------------------------------------------------------------------
    # Stress from amplitude (simplified beam formula)
    # ------------------------------------------------------------------

    def stress_from_amplitude(
        self, A_over_D: float, fn: float, mode: str = "IL"
    ) -> float:
        """VIV stress range S [MPa] (DNV-RP-F105 Feb 2006, screening level).

        Unit-diameter stress amplitude, Sec. 6.7.5:
            A_unit = C4 × (1 + CSF) × D (D_s − t) × E / L²
        with CSF = inp.concrete_stiffness_factor (opt-in, default 0).
        with D the hydrodynamic (coated) diameter, so that the amplitude
        (A/D) × D is the deflection, and D_s the steel outer diameter, so that
        (D_s − t) / 2 is the fibre distance (#7298). For a bare pipe D = D_s.
        Stress range, Sec 4.3.3 / 4.4.3 (ψ = γ_s = 1):
            S = 2 × A_unit × A/D

        C4 per Table 6-1: pinned-pinned 4.93, fixed-fixed 14.1 (#5795).
        Table 6-1 has no fixed-pinned value; fixed-pinned uses the first-mode
        beam-theory C4 = 10.2160 (assumed, see _C4_FIXED_PINNED_BEAM).
        E is taken as EI / I_steel so that it matches the supplied EI.
        """
        inp = self._inp
        try:
            csf = validate.non_negative("concrete_stiffness_factor", inp.concrete_stiffness_factor)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if A_over_D <= 0.0:
            return 0.0
        c4 = _C4_TABLE_6_1.get(inp.bc, _C4_TABLE_6_1[BoundaryConditionF105.PINNED_PINNED])
        D_s = inp.od_m
        t = inp.wt_m
        id_m = D_s - 2.0 * t
        I_sec = math.pi / 64.0 * (D_s**4 - id_m**4)
        E = self._EI / I_sec
        unit_stress_pa = (c4 * (1.0 + csf)
                          * hydrodynamic_diameter(inp) * (D_s - t) * E / inp.span_length_m**2)
        return 2.0 * unit_stress_pa * A_over_D / 1.0e6  # Pa → MPa


# ---------------------------------------------------------------------------
# Module-level piecewise helpers (pure functions, no side effects)
# ---------------------------------------------------------------------------

def _piecewise_il(
    Ur: float,
    Vr_on: float,
    Vr1: float,
    Vr2: float,
    Vr_end: float,
    A1: float,
    A2: float,
) -> float:
    """Piecewise linear IL amplitude curve (F105 Fig 4-2)."""
    if Ur <= Vr_on:
        return 0.0
    if Ur <= Vr1:
        dV = max(Vr1 - Vr_on, 1.0e-9)
        return A1 * (Ur - Vr_on) / dV
    if Ur <= Vr2:
        dV = max(Vr2 - Vr1, 1.0e-9)
        return A1 + (A2 - A1) * (Ur - Vr1) / dV
    if Ur <= Vr_end:
        dV = max(Vr_end - Vr2, 1.0e-9)
        return A2 * (Vr_end - Ur) / dV
    return 0.0


def _cf_peak_Vr(Vr_onset: float, A1_over_D: float) -> float:
    """Cross-flow peak reduced velocity V_R,1 (F105 Feb 2006 Sec 4.4.4).

    V_R,1 = 7 − (7 − V_R,onset)/1.15 × (1.3 − A_Z,1/D)

    The clause mapping and the undamped A_Z,1/D input are assumed, pending
    verification against the February 2006 edition.
    """
    return 7.0 - (7.0 - Vr_onset) / 1.15 * (1.3 - A1_over_D)


def _piecewise_cf(
    Ur: float,
    Vr_on: float,
    Vr_peak: float,
    Vr_end: float,
    A1: float,
    A2: float,
) -> float:
    """Piecewise linear CF amplitude curve (F105 Fig 4-5)."""
    if Ur <= Vr_on:
        return 0.0
    if Ur <= Vr_peak:
        dV = max(Vr_peak - Vr_on, 1.0e-9)
        return A1 * (Ur - Vr_on) / dV
    if Ur <= Vr_end:
        dV = max(Vr_end - Vr_peak, 1.0e-9)
        t = (Ur - Vr_peak) / dV
        return A1 + (A2 - A1) * t
    return max(A2, 0.0)
