"""FATG hs, tz and spreading weights must be finite (#4349, after #4427)."""

import math

import pytest

from digitalmodel.fatigue.fatg import (
    FatgSeaState,
    fatg_annual_damage,
    fatg_heading_cycles,
    fatg_significant_stress_range,
    fatg_sea_state_damage,
)
from tests.fatigue.test_fatg_occurrence_fractions_4349 import ONE_STATE_FULL_YEAR, run
from tests.fatigue.test_fatg_workflow import OMEGA, RAO

NONFINITE = [math.nan, math.inf, -math.inf]


@pytest.mark.parametrize("value", NONFINITE)
def test_kernel_rejects_non_finite_hs(value):
    with pytest.raises(ValueError, match="hs"):
        fatg_significant_stress_range(OMEGA, RAO, value, 5.0)


@pytest.mark.parametrize("value", NONFINITE)
def test_kernel_rejects_non_finite_tz(value):
    with pytest.raises(ValueError, match="tz"):
        fatg_significant_stress_range(OMEGA, RAO, 3.0, value)
    with pytest.raises(ValueError, match="tz"):
        fatg_heading_cycles(value, 1.0)


@pytest.mark.parametrize("index", [0, 1, 2])
@pytest.mark.parametrize("value", NONFINITE)
def test_kernel_rejects_non_finite_spreading(index, value):
    spreading = [0.6, 0.3, 0.1]
    spreading[index] = value
    with pytest.raises(ValueError, match="spreading"):
        fatg_heading_cycles(5.0, 1.0, tuple(spreading))
    with pytest.raises(ValueError, match="spreading"):
        fatg_annual_damage(OMEGA, RAO, [FatgSeaState(3.0, 5.0, 1.0, tuple(spreading))])


@pytest.mark.parametrize("key", ["hs", "tz"])
@pytest.mark.parametrize("value", NONFINITE)
def test_router_rejects_non_finite_sea_state(tmp_path, monkeypatch, key, value):
    import tests.fatigue.test_fatg_occurrence_fractions_4349 as base

    monkeypatch.setattr(base, "STATES", [(value, 5.0)] if key == "hs" else [(3.0, value)])
    with pytest.raises(ValueError, match=rf"sea_states\[0\]\.{key}"):
        run(tmp_path, [1.0])


@pytest.mark.parametrize("key", ["p0", "p45", "p90"])
@pytest.mark.parametrize("value", NONFINITE)
def test_router_rejects_non_finite_spreading(tmp_path, key, value):
    from digitalmodel.fatg_spectral_fatigue.workflow import router

    spreading = {"p0": 0.6, "p45": 0.3, "p90": 0.1, key: value}
    cfg = {
        "basename": "fatg_spectral_fatigue",
        "_config_dir_path": str(tmp_path),
        "fatg_spectral_fatigue": {
            "design_life_years": 20.0, "dff": 1.0, "sn_curve": "F",
            "rao": {"omega_rad_per_s": OMEGA, "stress_per_wave_height": RAO},
            "sea_states": [{"hs": 3.0, "tz": 5.0, "spreading": spreading}],
            "output_dir": str(tmp_path / "results"),
        },
    }
    with pytest.raises(ValueError, match=rf"spreading\.{key}"):
        router(cfg)


def test_finite_inputs_unchanged(tmp_path):
    # Base-revision value for hs 3, tz 5, a full year, uniform spreading.
    assert run(tmp_path, [1.0])["annual_damage"] == pytest.approx(ONE_STATE_FULL_YEAR, rel=1e-12)


@pytest.mark.parametrize("key", ["design_life_years", "dff", "log10_a", "slope"])
@pytest.mark.parametrize("value", NONFINITE)
def test_router_rejects_non_finite_design_and_sn_inputs(tmp_path, key, value):
    from digitalmodel.fatg_spectral_fatigue.workflow import router
    from tests.fatigue.test_fatg_rao_spreading_4349 import cfg

    config = cfg(tmp_path)
    settings = config["fatg_spectral_fatigue"]
    if key in ("log10_a", "slope"):
        settings["sn_curve"] = {"log10_a": 18.2845, "slope": 3, key: value}
    else:
        settings[key] = value
    with pytest.raises(ValueError, match=key):
        router(config)


@pytest.mark.parametrize("key, value", [
    ("log10_a", math.nan), ("log10_a", math.inf), ("log10_a", -math.inf),
    ("slope", math.nan), ("slope", math.inf), ("slope", -math.inf),
    ("slope", 0), ("slope", -3),
])
def test_kernel_rejects_invalid_sn_parameters(key, value):
    parameters = {"log10_a": 18.2845, "slope": 3, key: value}
    with pytest.raises(ValueError, match=key):
        fatg_sea_state_damage(1000, 5, 1, **parameters)
    with pytest.raises(ValueError, match=key):
        fatg_annual_damage(OMEGA, RAO, [FatgSeaState(3, 5, 1)], **parameters)


@pytest.mark.parametrize("log10_a", [-1.0, 0.0, 18.2845])
def test_kernel_accepts_finite_sn_intercepts(log10_a):
    damage = fatg_sea_state_damage(1, 5, 1, log10_a)
    assert math.isfinite(damage) and damage > 0
