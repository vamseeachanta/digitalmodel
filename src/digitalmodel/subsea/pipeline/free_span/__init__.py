"""
digitalmodel.subsea.pipeline.free_span
=======================================
DNV RP F105 free-spanning pipeline VIV assessment.

Public API
----------
FreespanVIVFatigue   Top-level facade — runs the complete F105 assessment
                     (``assess_long_term``: annual damage over current and
                     wave-scatter states, see ``span_long_term``)
PipeSpanInput        Input dataclass
SpanVIVResult        Output dataclass
BoundaryConditionF105
EnvironmentType

Quick-start::

    from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
    from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput

    inp = PipeSpanInput(od_m=0.2731, wt_m=0.0127, span_length_m=45.0)
    result = FreespanVIVFatigue(inp, submerged_weight_N_m=850.0).assess()
    print(f"fn_IL={result.fn_IL_hz:.3f} Hz  fatigue_life={result.fatigue_life_years:.1f} yr")
"""
from __future__ import annotations

import math
from dataclasses import replace

from .models import (
    BoundaryConditionF105,
    EnvironmentType,
    ExternalFrequencySpanVIVResult,
    NaturalFrequencyResult,
    OnsetScreeningResult,
    PipeSpanInput,
    SpanVIVResult,
    hydrodynamic_diameter,
)
from .span_allowable_length import SpanAllowableLength
from .span_fatigue_damage import SpanFatigueDamage
from .span_natural_frequency import (
    SpanNaturalFrequency,
    _validate_finite,
    _validate_span_input,
)
from .span_onset_screening import SpanOnsetScreening
from .span_viv_response import SpanVIVAmplitude
from .wave_velocity import compute_wave_velocity

__all__ = [
    "FreespanVIVFatigue",
    "PipeSpanInput",
    "SpanVIVResult",
    "BoundaryConditionF105",
    "EnvironmentType",
]


def _validate_frequencies(
    fn: tuple[float, float] | None,
) -> tuple[float, float] | None:
    """Return (fn_IL, fn_CF) as floats, or None; ValueError if not finite > 0."""
    if fn is None:
        return None
    try:
        il, cf = fn
    except (TypeError, ValueError):
        raise ValueError("natural_frequencies must be (fn_IL_hz, fn_CF_hz)") from None
    for name, v in (("fn_IL_hz", il), ("fn_CF_hz", cf)):
        if isinstance(v, bool) or not isinstance(v, (int, float)):
            raise ValueError(f"{name} must be a number")
        if not math.isfinite(v) or v <= 0.0:
            raise ValueError(f"{name} must be finite and strictly positive")
    return float(il), float(cf)


class FreespanVIVFatigue:
    """Top-level F105 free-span VIV fatigue assessment facade.

    Orchestrates the five sub-calculators in the correct sequence:

    1. SpanNaturalFrequency  — fn_IL, fn_CF, m_e, EI
    2. SpanOnsetScreening    — Ks, Ur, onset flags
    3. SpanVIVAmplitude      — IL/CF amplitude, stress
    4. SpanFatigueDamage     — annual damage, fatigue life
    5. SpanAllowableLength   — allowable span, F105 (2006) Sec. 2.3 screens

    Parameters
    ----------
    inp                   PipeSpanInput with all pipeline and site data
    submerged_weight_N_m  Submerged weight W_sub [N/m], validated only; the
                          allowable span does not depend on it
    alpha                 Optional current / (current+wave) ratio override
    KC                    Optional Keulegan-Carpenter number override
    natural_frequencies   Optional (fn_IL_hz, fn_CF_hz) from an external
                          modal analysis (for example a jumper). Each value
                          must be finite and positive. See below.

    External natural frequencies
    ----------------------------
    When ``natural_frequencies`` is given, the straight-beam fn_IL and fn_CF
    are replaced everywhere they are used: onset screening, IL and CF
    amplitude (reduced velocity), fatigue cycle rate, and the result. The
    straight-beam m_e and EI are kept for the stress formulas, which remain
    straight-span approximations. The screens on span length use the external
    values rescaled with 1/L^2, not the straight-beam formula. The values
    are fixed: they do not change with current speed or added mass per call,
    so the caller must supply them for the added mass it intends. Result
    ``frequency_source`` is "external"; default is "straight_beam".

    When velocity is omitted and a sea state is supplied, the existing wave
    calculator provides Uw [m/s] and Tu [s] at the pipe centre. The dimensionless
    definitions are KC = Uw*Tu/OD and alpha = Uc/(Uc+Uw), with OD in metres.
    For zero total speed, alpha is defined as 1 (the no-wave convention);
    automatic zero Uw gives KC = 0. Explicit alpha and KC independently override
    their derived values, including zero and the former default values.
    Without automatic velocity resolution, omitted alpha and KC retain the
    legacy defaults 1 and 30 from this facade's existing API.
    """

    def __init__(
        self,
        inp: PipeSpanInput,
        submerged_weight_N_m: float = 850.0,
        alpha: float | None = None,
        KC: float | None = None,
        natural_frequencies: tuple[float, float] | None = None,
    ) -> None:
        self._external_fn = _validate_frequencies(natural_frequencies)
        self._inp = inp
        self._W_sub = submerged_weight_N_m
        self._alpha = alpha
        self._KC = KC

    def assess(self) -> SpanVIVResult:
        """Run the complete F105 assessment and return SpanVIVResult."""
        inp, alpha, KC = self._resolve_wave_input()

        # 1 — Natural frequencies
        freq_calc = SpanNaturalFrequency(inp)
        freq = freq_calc.compute()
        external = self._external_fn is not None
        if external:
            freq = replace(
                freq, fn_IL_hz=self._external_fn[0], fn_CF_hz=self._external_fn[1]
            )

        # 2 — Onset screening
        scr = SpanOnsetScreening(
            inp, freq.fn_IL_hz, freq.fn_CF_hz, freq.m_effective_kgm
        )
        flags = scr.screening_flags()

        # 3 — Amplitude and stress
        amp = SpanVIVAmplitude(
            inp, flags.Ks, freq.fn_IL_hz, freq.fn_CF_hz,
            freq.EI_Nm2, freq.m_effective_kgm,
        )
        il_A = amp.il_amplitude_over_D()
        cf_A = amp.cf_amplitude_over_D(alpha=alpha, KC=KC)
        # S_eff = S x SCF x gamma_s (F105 2006 Sec. 4; #1732); both default to 1.0.
        factor = inp.stress_concentration_factor * inp.gamma_s
        il_sigma = amp.stress_from_amplitude(il_A, freq.fn_IL_hz, mode="IL") * factor
        cf_sigma = amp.stress_from_amplitude(cf_A, freq.fn_CF_hz, mode="CF") * factor

        # 4 — Fatigue: sum IL and CF contributions (F105 Sec 7.3)
        # D_total = D_IL + D_CF  (both modes contribute to Miner sum)
        fat_IL = SpanFatigueDamage(inp, freq.fn_IL_hz, il_sigma)
        fat_CF = SpanFatigueDamage(inp, freq.fn_CF_hz, cf_sigma)
        # Use combined damage object for result; store summed values below
        # fat = fat_CF  # kept for life calculation via summed damage

        # 5 — Allowable span
        allow = SpanAllowableLength(
            inp, self._W_sub,
            m_e=freq.m_effective_kgm,
            EI=freq.EI_Nm2,
            external_frequencies=self._external_fn,
        )
        limits = allow.limits()
        L_allow = limits.allowable_m
        utilization = inp.span_length_m / L_allow if L_allow > 0 else math.inf

        D_IL = fat_IL.damage_per_year()
        D_CF = fat_CF.damage_per_year()
        D_total = D_IL + D_CF
        life_total = 1.0 / D_total if D_total > 0.0 else math.inf

        result_cls = ExternalFrequencySpanVIVResult if external else SpanVIVResult
        return result_cls(
            fn_IL_hz=freq.fn_IL_hz,
            fn_CF_hz=freq.fn_CF_hz,
            Ks=flags.Ks,
            Ur_IL=flags.Ur_IL,
            Ur_CF=flags.Ur_CF,
            Ur_onset_IL=flags.Ur_onset_IL,
            Ur_onset_CF=flags.Ur_onset_CF,
            il_viv_onset=flags.il_viv_onset,
            cf_viv_onset=flags.cf_viv_onset,
            il_A_over_D=il_A,
            cf_A_over_D=cf_A,
            il_stress_mpa=il_sigma,
            cf_stress_mpa=cf_sigma,
            damage_per_year=D_total,
            fatigue_life_years=life_total,
            allowable_span_m=L_allow,
            span_length_m=inp.span_length_m,
            span_utilization=utilization,
            allowable_span_criterion=limits.criterion,
            wave_fatigue_check_required=allow.wave_fatigue_check_required,
        )

    def assess_modes(
        self,
        modes,
        *,
        gamma_s: float | None = None,
        psi_alpha_IL: float = 1.0,
    ):
        """Damage from FE modes in place of the beam formula (#3839, first slice).

        ``modes`` is a sequence of :class:`span_modes.SpanMode` (or a table loaded with
        :func:`span_modes.load_span_modes`). Each mode's response amplitude A/D comes from the
        F105 response model at that mode's own frequency (reduced velocity); the cross-flow
        model already includes R_k, so R_k = 1 in the stress range. The stress range is
        F105 Sec. 4: ``2 A (A/D) psi_alpha,IL gamma_s`` (IL) or ``2 A (A/D) R_k gamma_s`` (CF).
        ``gamma_s`` defaults to ``PipeSpanInput.gamma_s``; a value passed here replaces it.
        The input's ``stress_concentration_factor`` multiplies each stress range, as in
        :meth:`assess`; leave it at 1.0 when the FE unit stresses already include the detail
        SCF. Both are resolved once, by :func:`span_modes.modal_fatigue`. The multi-mode total
        is the independent-mode approximation (see ``ModalFatigueResult.method``), not the
        F105 Appendix A combination.
        One current speed; wave scatter and direct wave loading are not included.
        """
        from .span_modes import modal_fatigue, span_modes

        modes = span_modes(modes)
        inp, alpha, KC = self._resolve_wave_input()
        freq = SpanNaturalFrequency(inp).compute()
        amplitudes = []
        for mode in modes:
            f = mode.frequency_hz
            Ks = SpanOnsetScreening(inp, f, f, freq.m_effective_kgm).screening_flags().Ks
            amp = SpanVIVAmplitude(inp, Ks, f, f, freq.EI_Nm2, freq.m_effective_kgm)
            amplitudes.append(amp.il_amplitude_over_D() if mode.direction == "IL"
                              else amp.cf_amplitude_over_D(alpha=alpha, KC=KC))
        return modal_fatigue(inp, modes, amplitudes, R_k=1.0, psi_alpha_IL=psi_alpha_IL,
                             gamma_s=gamma_s)

    def screen_modes(self, modes):
        """F105 (2006) Sec. 2.3 fatigue screens on FE modes (:func:`span_modes.modal_screening`).

        Uw is resolved from the sea state first; the input's current is taken as the
        100 year current and the resolved Uw as the 1 year wave velocity.
        """
        from .span_modes import modal_screening

        return modal_screening(self.resolved_input(), modes)

    def resolved_input(self) -> PipeSpanInput:
        """Input copy with the wave induced velocity resolved from the sea state."""
        return self._resolve_wave_input()[0]

    def _resolve_wave_input(self) -> tuple[PipeSpanInput, float, float]:
        """Resolve a fresh input copy and response ratios for this assessment."""
        inp = self._inp
        _validate_span_input(inp)
        if self._alpha is not None:
            _validate_finite("alpha", self._alpha, minimum=0.0)
            if self._alpha > 1.0:
                raise ValueError("alpha must be <= 1.0")
        if self._KC is not None:
            _validate_finite("KC", self._KC, minimum=0.0)
        Hs, Tp, depth = inp.Hs_m, inp.Tp_s, inp.water_depth_m
        # Existing API defaults, retained outside automatic sea-state resolution.
        alpha, KC = 1.0, 30.0
        velocity = inp.wave_velocity_ms
        if any(value is not None for value in (Hs, Tp, depth)):
            if Hs is None or Tp is None or depth is None:
                raise ValueError("Hs_m, Tp_s and water_depth_m must be supplied together")
            for name, value in zip(("Hs_m", "Tp_s", "water_depth_m"), (Hs, Tp, depth)):
                _validate_finite(name, value, strictly_positive=True)
            if velocity is None:
                wave = compute_wave_velocity(
                    Hs=Hs, Tp=Tp, water_depth_m=depth,
                    pipe_elevation_m=inp.seabed_gap_m, pipe_od_m=hydrodynamic_diameter(inp),
                )
                velocity = wave.Uw_ms
                KC = velocity * wave.Tu_s / hydrodynamic_diameter(inp)
                total = inp.current_velocity_ms + velocity
                alpha = inp.current_velocity_ms / total if total != 0.0 else 1.0
        if self._alpha is not None:
            alpha = self._alpha
        if self._KC is not None:
            KC = self._KC
        if velocity is None:
            velocity = 0.0
        return replace(inp, wave_velocity_ms=velocity), alpha, KC

    # ------------------------------------------------------------------
    # Long-term current and wave-scatter damage (#3839 item 4)
    # ------------------------------------------------------------------

    def assess_long_term(
        self,
        states=None,
        *,
        current_bins=None,
        sea_states=None,
    ):
        """Annual VIV damage summed over (Uc, Hs, Tp) states, with the governing state.

        Give either ``states`` (a joint table of ``{current_ms, hs_m, tp_s,
        probability}``) or both ``current_bins`` ((speed, probability) pairs) and
        ``sea_states`` (``{hs_m, tp_s, probability}``, for example
        ``span_cases.scatter_sea_states(...)["sea_states"]``), which are combined as
        independent. Each state replaces the input's current, Hs and Tp and resolves
        its own Uw, alpha and KC; ``water_depth_m`` must be set and the alpha and KC
        overrides must be omitted. Returns
        :class:`span_long_term.LongTermDamageResult`; see that module for the method
        (DNV-RP-F105 (2006) Sec. 2.6.2) and what is not included.
        """
        from .span_long_term import independent_states, joint_states, long_term_damage

        if states is not None:
            if current_bins is not None or sea_states is not None:
                raise ValueError("give states, or current_bins with sea_states, not both")
            return long_term_damage(self, joint_states(states), "joint")
        if current_bins is None or sea_states is None:
            raise ValueError("give states, or both current_bins and sea_states")
        return long_term_damage(
            self, independent_states(current_bins, sea_states), "independent")

    # ------------------------------------------------------------------
    # Multi-current probability-weighted assessment
    # ------------------------------------------------------------------

    def assess_multi_current(
        self,
        current_bins: list[tuple[float, float]],
    ) -> SpanVIVResult:
        """Probability-weighted VIV fatigue over multiple current speed bins.

        Computes damage at each current speed and sums weighted by
        occurrence probability, matching the MATLAB approach:

            D_total = Σ D(Uc_i) × prob_i

        Parameters
        ----------
        current_bins
            List of (current_speed_ms, probability) tuples.
            Full-year occurrence probabilities, finite and nonnegative, must
            sum to 1.0 (absolute roundoff tolerance 1e-12). Partial-year
            exposures and unnormalized counts are not supported. Zero-weight
            bins are validated but excluded from evaluation and reporting.

        Returns
        -------
        SpanVIVResult
            Result with probability-weighted damage.  Frequencies, onset
            screening, amplitudes, and stresses correspond to the current
            speed with positive exposure that produces the maximum
            (unweighted) damage.
        """
        if not isinstance(current_bins, (list, tuple)) or not current_bins:
            raise ValueError("current_bins must be a nonempty list of speed/probability pairs")

        # Validate the entire distribution before evaluating even its first bin.
        for i, bin_values in enumerate(current_bins):
            if not isinstance(bin_values, (tuple, list)) or len(bin_values) != 2:
                raise ValueError(f"current_bins[{i}] must contain speed and probability")
            speed, prob = bin_values
            _validate_finite(f"current_bins[{i}].speed", speed, minimum=0.0)
            _validate_finite(f"current_bins[{i}].probability", prob, minimum=0.0)
            if prob > 1.0:
                raise ValueError(f"current_bins[{i}].probability must be <= 1.0")
        total_probability = math.fsum(prob for _, prob in current_bins)
        if not math.isclose(total_probability, 1.0, rel_tol=0.0, abs_tol=1e-12):
            raise ValueError("current_bins probabilities must sum to 1.0 for full-year exposure")

        weighted_damage = 0.0
        max_damage = -1.0
        worst_result = None

        for speed, prob in current_bins:
            if prob == 0.0:
                continue
            inp_i = replace(self._inp, current_velocity_ms=speed)
            facade_i = FreespanVIVFatigue(
                inp_i, self._W_sub, self._alpha, self._KC,
                natural_frequencies=self._external_fn,
            )
            result_i = facade_i.assess()
            weighted_damage += result_i.damage_per_year * prob

            if result_i.damage_per_year > max_damage:
                max_damage = result_i.damage_per_year
                worst_result = result_i

        # Build combined result using worst-case details but weighted damage
        assert worst_result is not None
        life = 1.0 / weighted_damage if weighted_damage > 0 else math.inf

        result_cls = type(worst_result)
        return result_cls(
            fn_IL_hz=worst_result.fn_IL_hz,
            fn_CF_hz=worst_result.fn_CF_hz,
            Ks=worst_result.Ks,
            Ur_IL=worst_result.Ur_IL,
            Ur_CF=worst_result.Ur_CF,
            Ur_onset_IL=worst_result.Ur_onset_IL,
            Ur_onset_CF=worst_result.Ur_onset_CF,
            il_viv_onset=worst_result.il_viv_onset,
            cf_viv_onset=worst_result.cf_viv_onset,
            il_A_over_D=worst_result.il_A_over_D,
            cf_A_over_D=worst_result.cf_A_over_D,
            il_stress_mpa=worst_result.il_stress_mpa,
            cf_stress_mpa=worst_result.cf_stress_mpa,
            damage_per_year=weighted_damage,
            fatigue_life_years=life,
            allowable_span_m=worst_result.allowable_span_m,
            span_length_m=worst_result.span_length_m,
            span_utilization=worst_result.span_utilization,
            allowable_span_criterion=worst_result.allowable_span_criterion,
            wave_fatigue_check_required=worst_result.wave_fatigue_check_required,
        )
