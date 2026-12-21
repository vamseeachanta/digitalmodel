# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""External natural frequencies and jumper modal inputs for the free-span facade."""
import dataclasses
import json
import math
import sys
from pathlib import Path

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.jumper_modes import (
    decompose_current,
    jumper_assessment,
    load_modal_export,
    lowest_by_direction,
)
from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput

FIXTURE = Path(__file__).parents[2] / "fixtures/free_span/jumper_modes_synthetic.json"


def _inp(**kw):
    base = dict(od_m=0.2731, wt_m=0.0127, span_length_m=30.0, current_velocity_ms=0.8)
    base.update(kw)
    return PipeSpanInput(**base)


def test_identity_override_equals_default():
    inp = _inp()
    base = FreespanVIVFatigue(inp).assess()
    ext = FreespanVIVFatigue(
        inp, natural_frequencies=(base.fn_IL_hz, base.fn_CF_hz)
    ).assess()
    assert base.frequency_source == "straight_beam"
    assert ext.frequency_source == "external"
    a, b = dataclasses.asdict(base), dataclasses.asdict(ext)
    assert "frequency_source" not in a  # default serialisation unchanged
    b.pop("frequency_source")
    for k in a:
        assert a[k] == pytest.approx(b[k], rel=1e-9), k


def test_higher_cf_frequency_does_not_raise_cf_response():
    inp = _inp()
    base = FreespanVIVFatigue(inp).assess()
    hi = FreespanVIVFatigue(
        inp, natural_frequencies=(base.fn_IL_hz, base.fn_CF_hz * 2.0)
    ).assess()
    assert hi.Ur_CF < base.Ur_CF
    assert hi.cf_viv_onset <= base.cf_viv_onset
    assert hi.cf_A_over_D <= base.cf_A_over_D
    assert hi.damage_per_year <= base.damage_per_year


def test_override_used_in_every_path():
    inp = _inp()
    r = FreespanVIVFatigue(inp, natural_frequencies=(0.5, 0.7)).assess()
    assert (r.fn_IL_hz, r.fn_CF_hz) == (0.5, 0.7)
    # Ur = U / (fn D), hand arithmetic: 0.8 / (0.5 * 0.2731) = 5.8588
    assert r.Ur_IL == pytest.approx(0.8 / (0.5 * 0.2731), rel=1e-9)
    assert r.Ur_CF == pytest.approx(0.8 / (0.7 * 0.2731), rel=1e-9)
    # Level-1 frequency limit: fn_min = U/(Vr D), Vr = 1/1.1;
    # L_freq = L sqrt(fn/fn_min)
    fn_min = 0.8 / ((1.0 / 1.1) * 0.2731)
    l_freq = 30.0 * math.sqrt(0.5 / fn_min)
    assert r.allowable_span_m <= l_freq + 1e-9


@pytest.mark.parametrize("bad", [(0.0, 1.0), (1.0, -1.0), (math.nan, 1.0),
                                 (1.0, math.inf), (True, 1.0), (1.0,), "ab"])
def test_bad_frequencies_rejected(bad):
    with pytest.raises(ValueError):
        FreespanVIVFatigue(_inp(), natural_frequencies=bad)


def test_multi_current_passes_override_to_every_bin():
    inp = _inp()
    fac = FreespanVIVFatigue(inp, natural_frequencies=(0.45, 0.38))
    bins = [(0.2, 0.5), (0.9, 0.5)]
    res = fac.assess_multi_current(bins)
    assert res.frequency_source == "external"
    assert (res.fn_IL_hz, res.fn_CF_hz) == (0.45, 0.38)
    expect = sum(
        FreespanVIVFatigue(
            dataclasses.replace(inp, current_velocity_ms=u),
            natural_frequencies=(0.45, 0.38),
        ).assess().damage_per_year * p
        for u, p in bins
    )
    assert res.damage_per_year == pytest.approx(expect, rel=1e-12)


def test_decompose_current():
    u_out, u_in = decompose_current(1.0, 30.0, 0.0)
    assert u_out == pytest.approx(0.866025, abs=1e-6)
    assert u_in == pytest.approx(0.5, abs=1e-6)
    assert decompose_current(1.0, 0.0, 0.0) == pytest.approx((1.0, 0.0), abs=1e-12)
    assert decompose_current(1.0, 90.0, 0.0) == pytest.approx((0.0, 1.0), abs=1e-12)
    # signed: current from the other side keeps magnitude, flips sign
    u_out, u_in = decompose_current(2.0, 180.0, 0.0)
    assert u_out == pytest.approx(-2.0, abs=1e-12)
    with pytest.raises(ValueError):
        decompose_current(math.nan, 0.0, 0.0)


def test_lowest_by_direction_and_unclassified():
    modes = load_modal_export(FIXTURE)
    low = lowest_by_direction(modes)
    assert low == {"in-plane": 0.45, "out-of-plane": 0.38}
    with pytest.raises(ValueError):
        lowest_by_direction(modes + [{"mode": 5, "frequency_hz": 1.0, "direction": None}])
    with pytest.raises(ValueError):
        lowest_by_direction([m for m in modes if m["direction"] == "in-plane"])


def test_load_modal_export_no_solver_import():
    modes = load_modal_export(FIXTURE)
    assert len(modes) == 4
    assert "OrcFxAPI" not in sys.modules
    assert json.loads(FIXTURE.read_text(encoding="utf-8"))["synthetic"] is True


def test_jumper_assessment_total_is_sum_and_uses_magnitude():
    modes = load_modal_export(FIXTURE)
    inp = _inp()
    bins = [(0.6, 20.0, 0.5), (1.0, 200.0, 0.3), (0.0, 0.0, 0.2)]
    res = jumper_assessment(inp, modes, bins, plane_normal_azimuth_deg=0.0)
    assert math.isfinite(res.damage_total)
    assert res.damage_total == res.damage_out_of_plane_current + res.damage_in_plane_current
    assert res.damage_total >= 0.0
    # 200 deg gives a negative out-of-plane component (cos 200 < 0); the
    # damage must equal that of the reversed current 20 deg, not be dropped.
    still = (0.0, 0.0, 0.7)  # the rest of the year, so probabilities sum to 1
    flipped = jumper_assessment(inp, modes, [(1.0, 20.0, 0.3), still], 0.0)
    neg = jumper_assessment(inp, modes, [(1.0, 200.0, 0.3), still], 0.0)
    assert neg.damage_out_of_plane_current == pytest.approx(
        flipped.damage_out_of_plane_current, rel=1e-12)
    assert neg.damage_out_of_plane_current > 0.0
    with pytest.raises(ValueError):
        jumper_assessment(inp, modes, [], 0.0)
    with pytest.raises(ValueError, match="sum to 1"):
        jumper_assessment(inp, modes, [(1.0, 20.0, 0.3)], 0.0)


@pytest.mark.parametrize("waves", [
    {"wave_velocity_ms": 0.6}, {"Hs_m": 2.0, "Tp_s": 8.0, "water_depth_m": 30.0},
])
def test_jumper_assessment_rejects_waves_without_a_direction(waves):
    modes, bins = load_modal_export(FIXTURE), [(0.0, 0.0, 1.0)]
    with pytest.raises(ValueError, match="current only"):
        jumper_assessment(_inp(**waves), modes, bins, 0.0)
    # An explicit zero wave velocity is still current only.
    assert jumper_assessment(_inp(wave_velocity_ms=0.0), modes, bins, 0.0).damage_total == 0
