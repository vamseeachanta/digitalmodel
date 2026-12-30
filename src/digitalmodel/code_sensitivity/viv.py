"""Compare existing onset methods on a common pinned, straight, submerged span."""
import math

from .core import (REQUIRED, LOAD_FACTOR, RESISTANCE, RESULT, CodeEntry,
                   CodeRun, ModuleEntry, NotAvailable, OtherCode, Step, _number)

F105 = "DNV-RP-F105 (2006), free-span onset"
C205 = "DNV-RP-C205 (2010), submerged onset boundary"


def check_inputs(inputs):
    if inputs["direction"] not in ("in_line", "cross_flow"):
        raise ValueError("direction must be in_line or cross_flow")
    for name, value in inputs.items():
        if name != "direction":
            _number(name, value)
    if inputs["structural_damping"] >= 1:
        raise ValueError("structural_damping must be a fraction below 1 for an oscillatory mode")
    # Source validation enforces geometry, factors and physical domains.
    _span(inputs)


def _span(inputs):
    from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
    from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import SpanNaturalFrequency

    inp = PipeSpanInput(**{k: v for k, v in inputs.items() if k != "direction"},
                        wave_velocity_ms=0.0, hydrodynamic_damping=0.0)
    return inp, SpanNaturalFrequency(inp).compute()


def run(method):
    def calculate(inputs):
        from digitalmodel.common.limits import within_limit
        from digitalmodel.orcaflex.viv_screening import VIVScreeningInput
        from digitalmodel.subsea.pipeline.free_span.span_onset_screening import SpanOnsetScreening
        from digitalmodel.viv_lock_in_bands import CF_LOCK_IN_VR_LOW_MASS_RATIO, IL_LOCK_IN_KS_MAX, IL_LOCK_IN_VR

        inp, freq = _span(inputs)
        cf = inputs["direction"] == "cross_flow"
        fn = freq.fn_CF_hz if cf else freq.fn_IL_hz
        mass_ratio = freq.m_effective_kgm / (inp.water_density_kgm3 * math.pi * inp.od_m**2 / 4)
        screen = VIVScreeningInput(outer_diameter=inp.od_m, current_speed=inp.current_velocity_ms,
                                  mass_ratio=mass_ratio, damping_ratio=inp.structural_damping)
        ks = screen.stability_parameter
        vr = inp.current_velocity_ms / (fn * inp.od_m)
        if method == F105:
            flags = SpanOnsetScreening(inp, freq.fn_IL_hz, freq.fn_CF_hz,
                                      freq.m_effective_kgm).screening_flags()
            threshold = flags.Ur_onset_CF if cf else flags.Ur_onset_IL
            gamma = inp.gamma_on_CF if cf else inp.gamma_on_IL
            gamma_k = inp.gamma_k
            design_ks = flags.Ks
            passed = not (flags.cf_viv_onset if cf else flags.il_viv_onset)
            basis = "DNV-RP-F105 (February 2006), Sec. 4.3.5 / Fig. 4-2 (IL), 4.4.6 (CF); Table 2-2"
        else:
            if not cf and ks > IL_LOCK_IN_KS_MAX:
                raise NotAvailable(f"C205 pure in-line onset not established at Ks = {ks:.4g} > {IL_LOCK_IN_KS_MAX}")
            threshold = (CF_LOCK_IN_VR_LOW_MASS_RATIO if cf else IL_LOCK_IN_VR)[0]
            gamma = gamma_k = 1.0
            design_ks = ks
            passed = not within_limit(threshold, vr)
            basis = ("DNV-RP-C205 (October 2010), Sec. 9.1.7 (CF), 9.1.8 (Ks); "
                     "IL onset 1.0: Sec. 9.6.3.2, p. 94 (steady current)")
        steps = {
            "natural frequency": Step(fn, RESULT, "Hz"),
            "effective mass": Step(freq.m_effective_kgm, RESULT, "kg/m"),
            "bending stiffness": Step(freq.EI_Nm2, RESULT, "N m2"),
            "characteristic stability parameter": Step(ks, RESULT),
            "design stability parameter": Step(design_ks, RESULT),
            "stability safety factor": Step(gamma_k, LOAD_FACTOR),
            "onset safety factor": Step(gamma, LOAD_FACTOR),
            "unfactored onset Vr": Step(threshold * gamma, RESISTANCE),
            "onset Vr": Step(threshold, RESULT),
            "reduced velocity": Step(vr, RESULT),
            "onset current": Step(threshold * fn * inp.od_m, RESULT, "m/s"),
        }
        return CodeRun(vr / threshold, passed, steps, basis, (
            "PASS means strictly below onset (equality fails, relative tolerance 1e-9); "
            "no recovery above the finite lock-in band and no fatigue acceptance.",
            "Common F105 frequency and added mass isolate onset criteria; pinned first mode, "
            "zero sag, zero axial force, current only, structural damping only.",
        ))
    return calculate


VIV_SCREENING = ModuleEntry(
    module="viv_screening", title="Free-span VIV onset comparison",
    quantity="current / onset current (direction selected by input)", unit="-",
    higher_is_more_onerous=True,
    source_modules=("digitalmodel.subsea.pipeline.free_span", "digitalmodel.orcaflex.viv_screening"),
    shared_inputs={k: REQUIRED for k in (
        "direction", "od_m", "wt_m", "span_length_m", "e_modulus_pa", "steel_density_kgm3",
        "content_density_kgm3", "water_density_kgm3", "current_velocity_ms", "seabed_gap_m",
        "structural_damping", "gamma_on_IL", "gamma_on_CF", "gamma_k")},
    input_units={"od_m": "m", "wt_m": "m", "span_length_m": "m", "e_modulus_pa": "Pa",
                 "steel_density_kgm3": "kg/m3", "content_density_kgm3": "kg/m3",
                 "water_density_kgm3": "kg/m3", "current_velocity_ms": "m/s", "seabed_gap_m": "m",
                 "structural_damping": "fraction", "gamma_on_IL": "-", "gamma_on_CF": "-", "gamma_k": "-"},
    codes=(CodeEntry(F105, "digitalmodel.subsea.pipeline.free_span.span_onset_screening.SpanOnsetScreening.screening_flags",
                     run(F105), "factored onset"),
           CodeEntry(C205, "digitalmodel.viv_lock_in_bands", run(C205), "unfactored onset boundary")),
    other_codes=(
        OtherCode("Response amplitude models", "amplitude and response intervals answer another question; "
                  "neither zero amplitude nor exit from a response band establishes onset avoidance"),
        OtherCode("Shear7", "input generation and result processing present; no independent offline onset solver"),
        OtherCode("EN 1991-1-4", "wind-exposed member, not a submerged free span")),
    note="Physics: F105 IL onset depends on stability and CF onset on seabed proximity; "
         "C205 boundaries are fixed where applicable. Pure in-line onset requires Ks <= 1.8. Convention: F105 applies onset and stability factors. "
         "Frequency, mode and added mass are held common. These are implementation comparisons, "
         "not certification of editions or complete code checks. C205 IL onset is Sec. 9.6.3.2 (steady current).",
    check_inputs=check_inputs,
)
