"""Coating mass and the coated hydrodynamic diameter in the free-span screens (#7298).

Hand checks: the effective mass is steel + contents + coating layers + added
mass Ca(e/Dh) rho_w (pi/4) Dh^2, with Dh the outer coated diameter and Ca from
DNV-RP-F105 (2006) Sec. 6.9.1; EI stays the steel pipe's (no concrete
stiffening). Reduced velocities, the gap ratio and Ks use Dh.
"""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span import models
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import (
    _cross_flow_demand,
    _in_line_demand,
)
from digitalmodel.subsea.pipeline.free_span.span_cases import (
    NOT_ESTABLISHED,
    evaluate_case,
    expand_cases,
)
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
    _C1,
    SpanNaturalFrequency,
)
from digitalmodel.subsea.pipeline.free_span.span_onset_screening import (
    SpanOnsetScreening,
    _cf_onset_velocity,
)

# Caller inputs for the arithmetic check, not catalogue values.
FBE = {"name": "fbe", "thickness_m": 0.0005, "density_kgm3": 1440.0}
CWC = {"name": "concrete", "thickness_m": 0.05, "density_kgm3": 3040.0}
OD, WT = 0.3239, 0.0159
PIPE = {"name": "p1", "od_m": OD, "wt_m": WT, "coatings": [FBE, CWC]}
D_OUT = OD + 2 * (0.0005 + 0.05)


def _ring(d_in, t):
    return math.pi / 4 * ((d_in + 2 * t) ** 2 - d_in**2)


COATING_MASS = _ring(OD, 0.0005) * 1440.0 + _ring(OD + 0.001, 0.05) * 3040.0


def _ca(e_over_d):
    # DNV-RP-F105 (2006) Sec. 6.9.1
    return 0.68 + 1.6 / (1 + 5 * e_over_d) if e_over_d < 0.8 else 1.0


def _one(pipe, gap=0.5):
    return expand_cases(pipes=[pipe], span_lengths_m=[20.0], gaps_m=[gap],
                        current_velocities_ms=[0.3])[0]


@pytest.mark.parametrize("gap", [0.1, 0.5])
def test_coated_frequency_by_hand(gap):
    result = evaluate_case(_one(PIPE, gap))
    idm = OD - 2 * WT
    ei = 207e9 * math.pi / 64 * (OD**4 - idm**4)
    m_e = (math.pi / 4 * (OD**2 - idm**2) * 7850.0 + math.pi / 4 * idm**2 * 900.0
           + COATING_MASS + _ca(gap / D_OUT) * 1025.0 * math.pi / 4 * D_OUT**2)
    c1 = _C1[models.BoundaryConditionF105.PINNED_PINNED]
    expected = c1 / (2 * math.pi * 20.0**2) * math.sqrt(ei / m_e)
    assert result["fn_IL_hz"] == pytest.approx(expected, rel=1e-12)


def test_bare_pipe_input_is_unchanged():
    bare = models.PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=20.0)
    same = models.PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=20.0,
                                coating_mass_kgm=0.0, hydrodynamic_od_m=OD)
    assert SpanNaturalFrequency(bare).compute().fn_IL_hz == SpanNaturalFrequency(same).compute().fn_IL_hz
    assert models.hydrodynamic_diameter(bare) == OD


def test_onset_screens_use_the_coated_diameter():
    inp = models.PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=20.0, seabed_gap_m=0.2,
                               coating_mass_kgm=COATING_MASS, hydrodynamic_od_m=D_OUT)
    e_over_d = 0.2 / D_OUT
    psi = 0.2 * (4.0 + 1.25 * e_over_d)
    assert _cf_onset_velocity(inp) == pytest.approx(3.0 * psi / 1.2, rel=1e-12)
    assert _cross_flow_demand(inp, 1.0) == pytest.approx(1.0 / (3.0 * psi / 1.2 * D_OUT), rel=1e-12)
    assert _in_line_demand(inp, 1.0) == pytest.approx(1.1 / (1.0 * D_OUT), rel=1e-12)
    screen = SpanOnsetScreening(inp, 1.0, 1.0, 500.0)
    ks = 4 * math.pi * 500.0 * 0.015 / (1025.0 * D_OUT**2) / 1.15
    assert screen.stability_parameter() == pytest.approx(ks, rel=1e-12)


@pytest.mark.parametrize("field, value", [
    ("hydrodynamic_od_m", OD * 0.99),
    ("hydrodynamic_od_m", float("nan")),
    ("coating_mass_kgm", -1.0),
    ("coating_mass_kgm", float("inf")),
])
def test_bad_coating_inputs_are_refused(field, value):
    inp = models.PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=20.0, **{field: value})
    with pytest.raises(ValueError):
        SpanNaturalFrequency(inp)


def test_coated_case_names_only_the_stiffening_gap():
    gaps = evaluate_case(_one(PIPE))["gaps"]
    coating_gaps = [g for g in gaps if "coating" in g]
    assert len(coating_gaps) == 1
    assert coating_gaps[0].startswith(NOT_ESTABLISHED)
    assert "stiffening" in coating_gaps[0]
    assert "bare steel pipe" not in coating_gaps[0]


def test_stress_range_takes_the_deflection_on_the_coated_diameter():
    from digitalmodel.subsea.pipeline.free_span.span_viv_response import SpanVIVAmplitude

    bare = models.PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=20.0)
    coated = models.PipeSpanInput(od_m=OD, wt_m=WT, span_length_m=20.0,
                                  hydrodynamic_od_m=D_OUT)
    ei = 207e9 * math.pi / 64 * (OD**4 - (OD - 2 * WT) ** 4)
    s_bare = SpanVIVAmplitude(bare, 0.1, 1.0, 1.0, ei, 500.0).stress_from_amplitude(0.5, 1.0)
    s_coat = SpanVIVAmplitude(coated, 0.1, 1.0, 1.0, ei, 500.0).stress_from_amplitude(0.5, 1.0)
    # pinned-pinned C4 = 4.93 (F105 2006 Table 6-1); S = 2 C4 D (Ds - t) E / L^2 (A/D)
    assert s_bare == pytest.approx(2 * 4.93 * OD * (OD - WT) * 207e9 / 400.0 * 0.5 / 1e6, rel=1e-12)
    assert s_coat / s_bare == pytest.approx(D_OUT / OD, rel=1e-12)


def test_wave_kinematics_at_the_coated_pipe_centre():
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import compute_wave_velocity

    case = expand_cases(pipes=[PIPE], span_lengths_m=[20.0], gaps_m=[0.5],
                        current_velocities_ms=[0.3], water_depth_m=60.0,
                        sea_states=[{"hs_m": 3.0, "tp_s": 9.0}])[0]
    wave = compute_wave_velocity(Hs=3.0, Tp=9.0, water_depth_m=60.0,
                                 pipe_elevation_m=0.5, pipe_od_m=D_OUT)
    assert case["environment"]["wave_velocity_ms"] == pytest.approx(wave.Uw_ms, rel=1e-12)
