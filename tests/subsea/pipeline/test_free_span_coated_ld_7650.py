"""Follow-up to #7650: the L/D terms of the free-span screens use the coated diameter.

DNV-RP-F105 (2006) Sec. 2.3.3 gives the in-line screen as
fn_IL / gamma_IL > Uc / (VR_onset_IL D) (1 - (L/D)/250) / alpha with "D outer pipe
diameter incl. coating"; Sec. 1.14 defines D as including any coating and Ds as the
steel diameter. Sec. 6.7.2 writes the sag ratio as delta/D with the same D.

Hand checks use only the formulas above, Ca from Sec. 6.9.1 and the engine's C1.
Coating densities and the 50 mm concrete are caller inputs, not catalogue values.
"""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span import models
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength
from digitalmodel.subsea.pipeline.free_span.span_cases import evaluate_case, expand_cases
from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
    _C1,
    SpanNaturalFrequency,
)

FBE = {"name": "fbe", "thickness_m": 0.0005, "density_kgm3": 1440.0}
CWC = {"name": "concrete", "thickness_m": 0.05, "density_kgm3": 3040.0}
OD, WT = 0.3239, 0.0159
PIPE = {"name": "p1", "od_m": OD, "wt_m": WT, "coatings": [FBE, CWC]}
D_OUT = OD + 2 * (0.0005 + 0.05)  # 0.4249 m
IDM = OD - 2 * WT
EI = 207e9 * math.pi / 64 * (OD**4 - IDM**4)
COATING_MASS = (math.pi / 4 * ((OD + 0.001) ** 2 - OD**2) * 1440.0
                + math.pi / 4 * (D_OUT**2 - (OD + 0.001) ** 2) * 3040.0)


def _coated(**kw):
    base = dict(od_m=OD, wt_m=WT, span_length_m=40.0, current_velocity_ms=0.1,
                seabed_gap_m=0.0, coating_mass_kgm=COATING_MASS, hydrodynamic_od_m=D_OUT)
    base.update(kw)
    return models.PipeSpanInput(**base)


def _hand_in_line_limit(uc, gap):
    """First L where fn/1.4 < Uc 1.1 / D (1 - L/(250 D)), D the coated diameter."""
    e_over_d = gap / D_OUT
    ca = 0.68 + 1.6 / (1 + 5 * e_over_d) if e_over_d < 0.8 else 1.0
    m_e = (math.pi / 4 * (OD**2 - IDM**2) * 7850.0 + math.pi / 4 * IDM**2 * 900.0
           + COATING_MASS + ca * 1025.0 * math.pi / 4 * D_OUT**2)
    c1 = _C1[models.BoundaryConditionF105.PINNED_PINNED]

    def margin(length):
        fn = c1 / (2 * math.pi * length**2) * math.sqrt(EI / m_e)
        return fn / 1.4 - uc * 1.1 / D_OUT * (1 - length / (250 * D_OUT))

    length = 1.0
    while margin(length + 0.01) >= 0:
        length += 0.01
    low, high = length, length + 0.01
    for _ in range(60):
        mid = (low + high) / 2
        low, high = (mid, high) if margin(mid) >= 0 else (low, mid)
    return low


@pytest.mark.parametrize("uc, gap, pinned", [(0.1, 0.0, 40.465), (0.1, 0.5, 45.559),
                                             (0.2, 0.5, 28.452)])
def test_in_line_limit_uses_the_coated_ld_factor(uc, gap, pinned):
    screen = SpanAllowableLength(_coated(current_velocity_ms=uc, seabed_gap_m=gap), 0.0)
    in_line = screen.limits().in_line_m
    assert in_line == pytest.approx(_hand_in_line_limit(uc, gap), rel=1e-9)
    assert in_line == pytest.approx(pinned, abs=5e-4)


def test_coated_case_past_the_steel_ld_cap_is_outside_the_screen():
    # 250 Ds = 80.975 m; the coated factor stays positive to 250 D = 106.225 m.
    case = expand_cases(pipes=[PIPE], span_lengths_m=[43.845], gaps_m=[0.0],
                        current_velocities_ms=[0.1])[0]
    result = evaluate_case(case)
    assert result["allowable_span_m"] == pytest.approx(40.465, abs=5e-4)
    assert result["span_within_screen"] is False


def test_modal_screen_length_factor_uses_the_coated_diameter():
    modes = [{"frequency_hz": 0.5, "direction": "IL", "unit_stress_mpa": 1.0},
             {"frequency_hz": 0.5, "direction": "CF", "unit_stress_mpa": 1.0}]
    result = modal_screening(_coated(), modes)
    factor = 1 - 40.0 / (250 * D_OUT)  # 0.62344; steel OD would give 0.50602
    assert factor == pytest.approx(0.62344, abs=5e-6)
    assert result.in_line_required_hz == pytest.approx(1.4 * 0.1 * 1.1 / D_OUT * factor, rel=1e-12)


def test_sag_ratio_uses_the_coated_diameter():
    flat = SpanNaturalFrequency(_coated(seabed_gap_m=0.5)).compute()
    sagged = SpanNaturalFrequency(_coated(seabed_gap_m=0.5, sag_m=0.2)).compute()
    # pinned-pinned Ce: IL 0.4, CF 0.2 (the engine's table)
    assert sagged.fn_IL_hz / flat.fn_IL_hz == pytest.approx(
        math.sqrt(1 + 0.4 * (0.2 / D_OUT) ** 2), rel=1e-12)
    assert sagged.fn_CF_hz / flat.fn_CF_hz == pytest.approx(
        math.sqrt(1 + 0.2 * (0.2 / D_OUT) ** 2), rel=1e-12)


def test_bare_pipe_ld_terms_unchanged():
    bare = models.PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=40.0, current_velocity_ms=0.1)
    same = models.PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=40.0, current_velocity_ms=0.1,
                                hydrodynamic_od_m=OD)
    assert (SpanAllowableLength(bare, 0.0).limits()
            == SpanAllowableLength(same, 0.0).limits())


_BAD = [True, np.bool_(False), np.ma.masked, float("nan"), None, np.timedelta64(1, "s"),
        datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1), 1 + 0j, "0.42", "x"]
_FIELDS = ["od_m", "wt_m", "span_length_m", "e_modulus_pa", "steel_density_kgm3",
           "water_density_kgm3", "gamma_k", "gamma_on_IL", "gamma_on_CF", "gamma_IL",
           "gamma_CF", "stress_concentration_factor", "gamma_s", "coating_mass_kgm",
           "concrete_stiffness_factor", "content_density_kgm3", "current_velocity_ms",
           "seabed_gap_m", "sag_m", "structural_damping", "hydrodynamic_damping",
           "effective_axial_force_N"]
_OPTIONAL = ["hydrodynamic_od_m", "wave_velocity_ms"]  # None is their documented default


@pytest.mark.parametrize("field", _FIELDS + _OPTIONAL)
@pytest.mark.parametrize("bad", _BAD, ids=repr)
def test_screen_inputs_refuse_non_real_values(field, bad):
    if bad is None and field in _OPTIONAL:
        pytest.skip("None means bare pipe / no waves")
    inp = _coated(**{field: bad})
    modes = [{"frequency_hz": 0.5, "direction": "IL", "unit_stress_mpa": 1.0},
             {"frequency_hz": 0.5, "direction": "CF", "unit_stress_mpa": 1.0}]
    for call in (lambda: SpanNaturalFrequency(inp), lambda: SpanAllowableLength(inp, 0.0),
                 lambda: modal_screening(inp, modes)):
        with pytest.raises((TypeError, ValueError)):
            call()


@pytest.mark.parametrize("value", [np.int64(1), np.float32(0.5)])
def test_numpy_reals_are_accepted(value):
    inp = _coated(sag_m=value)
    assert math.isfinite(SpanNaturalFrequency(inp).compute().fn_IL_hz)


@pytest.mark.parametrize("name", ["m_e", "EI", "submerged_weight_N_m"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), np.timedelta64(5, "s"), float("nan")],
                         ids=repr)
def test_allowable_length_refuses_bad_overrides(name, bad):
    kwargs = {"submerged_weight_N_m": 0.0}
    kwargs[name] = bad
    with pytest.raises((TypeError, ValueError)):
        SpanAllowableLength(_coated(), **kwargs)


@pytest.mark.parametrize("bad", [(True, 1.0), (1.0, np.timedelta64(1, "s")), (1.0, float("nan")),
                                 (0.0, 1.0)], ids=repr)
def test_allowable_length_refuses_bad_external_frequencies(bad):
    with pytest.raises((TypeError, ValueError)):
        SpanAllowableLength(_coated(), 0.0, external_frequencies=bad)
