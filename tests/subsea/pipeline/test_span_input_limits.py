"""Synthetic span and fatigue boundary checks."""

import math

import pytest

from digitalmodel.subsea.pipeline.free_span._bilinear_sn import get_sn_curve
from digitalmodel.subsea.pipeline.free_span.models import BoundaryConditionF105, PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength
from digitalmodel.subsea.pipeline.span_rectification import design_rectification, router


def test_span_override():
    span = dict(od_m=0.2731, wt_m=0.0127, span_length_m=45, bc="pinned-pinned",
                environment="seawater_cp", current_velocity_ms=1)
    with pytest.raises((ValueError, TypeError), match="actual_span"):
        router({"span_rectification": dict(pipe_span=span, actual_span_length_m=True)})


def test_support_count():
    layout = design_rectification(49.2, 16.4)
    assert layout["n_supports"] == 2
    assert layout["support_spacing_m"] == pytest.approx(16.4)
    assert design_rectification(49.201, 16.4)["n_supports"] == 3


def test_wave_boundary():
    inp = PipeSpanInput(0.5, 0.025, 30, current_velocity_ms=0.6, wave_velocity_ms=0.3)
    assert SpanAllowableLength(inp, 1500).wave_fatigue_check_required


def test_input_snapshot():
    inp = PipeSpanInput(0.5, 0.025, 30)
    calc = SpanAllowableLength(inp, 1500)
    inp.hydrodynamic_od_m = 0.7
    inp.coating_mass_kgm = 400
    assert calc.max_span_m() == pytest.approx(21.200, abs=0.001)
    assert SpanAllowableLength(inp, 1500).max_span_m() == pytest.approx(20.595, abs=0.001)


def test_fixed_pinned_midspan():
    inp = PipeSpanInput(0.5, 0.025, 30, bc=BoundaryConditionF105.FIXED_PINNED,
                        effective_axial_force_N=1e6)
    length = SpanAllowableLength(inp, 1500).expected_scour_span_m()
    # At x/L = 1/2 the integrated beam polynomial gives 1/192.
    assert 1500 * length**4 / (192 * 218399901 * (1 + 0.0002267752 * length**2)) == pytest.approx(0.5)


def test_compression_warning():
    def utilization(force):
        inp = PipeSpanInput(0.5, 0.025, 20, effective_axial_force_N=force)
        return 20 / SpanAllowableLength(inp, 1500).max_span_m()

    assert utilization(0) < 1 < utilization(-2e6)
    assert "compression" in PipeSpanInput.__doc__.lower()


@pytest.mark.parametrize("kwargs", [dict(thickness_mm=50, thickness_exponent=-0.25),
                                    dict(thickness_mm=math.nan),
                                    dict(thickness_mm=50, thickness_ref_mm=0)])
def test_thickness_domain(kwargs):
    assert get_sn_curve("F", thickness_mm=50).get_allowable_cycles(45) == pytest.approx(4672937)
    with pytest.raises(ValueError):
        get_sn_curve("F", **kwargs)


@pytest.mark.parametrize("bad", [math.nan, 0, -1, -math.inf])
def test_inverse_life(bad):
    curve = get_sn_curve("F")
    assert curve.get_stress_range(math.inf) == curve.fatigue_limit
    with pytest.raises(ValueError):
        curve.get_stress_range(bad)


def test_stress_range():
    curve = get_sn_curve("F")
    assert curve.get_allowable_cycles(0) == math.inf
    with pytest.raises(ValueError):
        curve.get_allowable_cycles(-100)
