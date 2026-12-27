"""Synthetic E1-E4 catenary force balances and Miner damage checks."""

import math

import numpy as np
import pytest

from digitalmodel.subsea.catenary_riser import models, planning, scr_fatigue
from digitalmodel.subsea.catenary_riser.effective_weight import EffectiveWeightCalculator
from digitalmodel.subsea.catenary_riser.simple_catenary import SimpleCatenaryAnalyzer


def riser():
    return models.RiserConfiguration("SCR", 0.3, 0.02, 1200, models.STEEL_API_5L_X65,
                                     models.PRODUCTION_OIL, water_depth=1000)


def test_integer_length_tension():
    state, = planning.sweep_simple(weight=np.int32(1000), water_depth=np.int32(1000),
                                   suspended_lengths=[np.int32(2500)], hang_off_angles=[],
                                   top_tensions=[]).cases
    assert state.bottom_tension == 2625000  # w(s²-d²)/(2d)
    assert state.top_tension == 3625000


def test_integer_lazy_wave_tension():
    state, = planning.sweep_lazy_wave(
        weight=np.int32(1000), buoyancy_start=np.int32(400), buoyancy_length=np.int32(600),
        net_buoyancy=np.int32(1000), suspended_lengths=[np.int32(1600)],
        top_tensions=[np.int32(550000)], hang_off_angles=[]).cases
    assert state.bottom_tension == pytest.approx(math.sqrt(550000**2 - 400000**2))
    assert state.top_tension == pytest.approx(550000)


def test_zero_sag_is_contact():
    # Symmetric reversal from +129800 to -129800 N gives zero net rise.
    result = planning.sweep_lazy_wave(
        weight=1000, buoyancy_start=129.8, buoyancy_length=236, net_buoyancy=1100,
        suspended_lengths=[1600], top_tensions=[], hang_off_angles=[30])
    assert not result.cases and len(result.rejected) == 1


def test_separate_presets(monkeypatch):
    first, second = riser(), riser()
    monkeypatch.setattr(second.external_fluid, "density", 1100)
    assert first.effective_weight_per_length == pytest.approx(1086.756)
    assert second.effective_weight_per_length == pytest.approx(1034.749)


def test_module_export():
    module = models.BuoyancyModule("foam", 200, 0.8, 500, 100)
    data = EffectiveWeightCalculator().calculate_with_buoyancy_module(riser(), module).to_dict()
    force = (500 - 1025) * math.pi * (0.8**2 - 0.3**2) * 9.81 / 4
    assert data["buoyancy_module_force_N_per_m"] == pytest.approx(force)
    assert data["effective_weight_with_buoyancy_N_per_m"] == pytest.approx(-1137.992)


@pytest.mark.parametrize("bad", [True, None])
def test_bad_angle_does_not_displace_valid_candidate(bad):
    result = planning.sweep_simple(weight=1000, water_depth=1000, hang_off_angles=[bad, 30],
                                   top_tensions=[], suspended_lengths=[])
    assert len(result.rejected) == 1
    state, = result.cases
    assert state.top_tension == pytest.approx(2e6)  # wd/(1-sin(30°))


def test_boolean_module_inner_diameter():
    module = models.BuoyancyModule("foam", 200, 1.5, 500, 100)
    with pytest.raises(ValueError):
        module.buoyancy_force_per_length(models.SEAWATER, True)


def test_hog_tension_minimum():
    tensions = [math.hypot(300, planning._section(300, 400, -1, x)[2])
                for x in (300, 400, 500)]
    assert tensions == pytest.approx([316.227766, 300, 316.227766])
    assert "minimum" in models.LazyWaveResult.__doc__


def test_integer_miner_damage():
    # n * S**m / A, unit soil factor at KC=10.
    assert scr_fatigue.fatigue_damage_tdz([np.int64(10**8)], [2e6], [10], 1e30, 3) == 2


def test_short_riser_has_no_design_verdict():
    solver = SimpleCatenaryAnalyzer()
    result = solver.analyze_riser(riser(), horizontal_tension=500000)
    assert result.arc_length == pytest.approx(1385.70, abs=0.01)
    with pytest.raises(ValueError, match="converg"):
        solver.check_design_limits(result, max_top_tension=2e6)


def test_integer_touchdown_tension():
    solver = SimpleCatenaryAnalyzer()
    result = solver.analyze_riser(riser(), horizontal_tension=np.int32(100000))
    _, tension = solver.calculate_tension_along_riser(result, 3)
    assert tension[0] == 100000  # V=0


@pytest.mark.parametrize("inputs", [dict(horizontal_tension=100000, water_depth=True),
                                    dict(horizontal_tension=True)])
def test_boolean_overrides(inputs):
    with pytest.raises(ValueError):
        SimpleCatenaryAnalyzer().analyze_riser(riser(), **inputs)


@pytest.mark.parametrize("limits", [dict(max_curvature=True), dict(max_top_tension=math.inf)])
def test_invalid_limits(limits):
    solver = SimpleCatenaryAnalyzer()
    result = solver.analyze_riser(riser(), horizontal_tension=100000)
    with pytest.raises(ValueError):
        solver.check_design_limits(result, **limits)


def test_low_kc_inertia():
    kc = scr_fatigue.keulegan_carpenter_number(0.05, 10, 0.5)
    assert kc / (2 * math.pi**2) == pytest.approx(0.05066, abs=1e-5)
    assert "inertia" in scr_fatigue.keulegan_carpenter_number.__doc__.lower()
