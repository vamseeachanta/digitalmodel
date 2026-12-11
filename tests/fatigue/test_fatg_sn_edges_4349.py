"""FATG S-N finiteness, type rules and the occurrence-total edge (#4349, after #4430)."""

import math
import warnings

import pytest

from digitalmodel.fatigue.fatg import FatgSeaState, fatg_annual_damage
from tests.fatigue.test_fatg_occurrence_fractions_4349 import STATES, kernel, run
from tests.fatigue.test_fatg_workflow import OMEGA, RAO

NONFINITE = [math.nan, math.inf]


def router_cfg(tmp_path, **settings):
    from digitalmodel.fatg_spectral_fatigue.workflow import router

    base = {
        "design_life_years": 20.0, "dff": 1.0, "sn_curve": "F",
        "rao": {"omega_rad_per_s": OMEGA, "stress_per_wave_height": RAO},
        "sea_states": [{"hs": 3.0, "tz": 5.0}], "output_dir": str(tmp_path / "results"),
    }
    base.update(settings)
    return router({"basename": "fatg_spectral_fatigue", "_config_dir_path": str(tmp_path),
                   "fatg_spectral_fatigue": base})


@pytest.mark.parametrize("value", NONFINITE)
def test_router_rejects_non_finite_slope(tmp_path, value):
    with pytest.raises(ValueError, match=r"sn_curve\.slope.*finite"):
        router_cfg(tmp_path, sn_curve={"log10_a": 18.2845, "slope": value})


@pytest.mark.parametrize("key", ["design_life_years", "dff"])
@pytest.mark.parametrize("value", NONFINITE)
def test_router_rejects_non_finite_life_inputs(tmp_path, key, value):
    with pytest.raises(ValueError, match=rf"{key}.*finite"):
        router_cfg(tmp_path, **{key: value})


@pytest.mark.parametrize("value", NONFINITE)
def test_router_rejects_non_finite_log10_a(tmp_path, value):
    with pytest.raises(ValueError, match=r"sn_curve\.log10_a.*finite"):
        router_cfg(tmp_path, sn_curve={"log10_a": value, "slope": 3.0})


@pytest.mark.parametrize("kwargs", [
    {"log10_a": math.nan}, {"log10_a": math.inf}, {"log10_a": 18.2845, "slope": math.nan},
    {"log10_a": 18.2845, "slope": math.inf}, {"log10_a": 18.2845, "slope": 0.0},
    {"sn_curve": "F", "slope": math.nan},
])
def test_kernel_rejects_non_finite_sn(kwargs):
    with pytest.raises(ValueError, match="log10_a|slope"):
        fatg_annual_damage(OMEGA, RAO, [FatgSeaState(3.0, 5.0, 1.0)], **kwargs)


@pytest.mark.parametrize("value", [True, "abc"])
def test_router_rejects_non_numeric_fraction(tmp_path, value):
    with pytest.raises(ValueError, match="occurrence_fraction"):
        run(tmp_path, [value])


@pytest.mark.parametrize("value", [True, "0.5"])
def test_kernel_takes_numbers_only(value):
    # The kernel accepts int or float only; the router converts numeric strings.
    with pytest.raises(ValueError, match="occurrence"):
        kernel([value])


@pytest.mark.parametrize("dtype", ["float64", "float32", "int64"])
def test_kernel_accepts_numpy_scalar_fractions(dtype):
    # Base revision accepted any real scalar; a float32/int64 scatter column
    # must give the same full-year damage as the Python float.
    import numpy as np

    value = np.dtype(dtype).type(1)
    assert kernel([value]).annual_damage == pytest.approx(1.134663164171911, rel=1e-12)


def test_router_converts_numeric_string(tmp_path):
    assert run(tmp_path, ["1.0"])["annual_damage"] == pytest.approx(1.134663164171911, rel=1e-12)


def test_decimal_total_at_the_edge_is_accepted(tmp_path):
    # 0.55 + 0.35 + 0.101 is 1.001 in decimal but 1.0010000000000001 in binary.
    assert math.fsum([0.55, 0.35, 0.101]) > 1.001
    assert kernel([0.55, 0.35, 0.101]).annual_damage > 0
    assert run(tmp_path, [0.55, 0.35, 0.101])["annual_damage"] > 0


def test_total_just_beyond_the_edge_is_rejected(tmp_path):
    with pytest.raises(ValueError, match="exceeds one year"):
        kernel([0.55, 0.35, 0.1011])


def test_tolerance_is_documented_one_sided():
    from digitalmodel.fatigue import fatg

    assert "one-sided" in fatg.validate_occurrences.__doc__


def test_partial_year_total_warns(tmp_path):
    with pytest.warns(UserWarning, match=r"occurrence.*total 0\.9.*partial year"):
        kernel([0.55, 0.35])
    with pytest.warns(UserWarning, match="partial year"):
        run(tmp_path, [0.55, 0.35])


@pytest.mark.parametrize("fractions", [(0.55, 0.35, 0.10), (0.55, 0.35, 0.099)])
def test_total_at_or_above_0999_does_not_warn(fractions):
    with warnings.catch_warnings():
        warnings.simplefilter("error", UserWarning)
        assert kernel(fractions).annual_damage > 0
