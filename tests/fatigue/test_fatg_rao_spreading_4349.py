"""FATG RAO finiteness and spreading-weight totals (#4349, after #4429).

Spreading inputs are fractions summing to 1 within 0.001. The legacy matrix
weights the heading counts; its column sums are 0.75, 1.5 and 0.75.
"""

import math

import pytest

from digitalmodel.fatg_spectral_fatigue.workflow import router
from digitalmodel.fatigue.fatg import (
    FatgSeaState,
    fatg_annual_damage,
    fatg_heading_cycles,
    fatg_significant_stress_range,
    validate_spreading,
)
from tests.fatigue.test_fatg_workflow import OMEGA, RAO

NONFINITE = [math.nan, math.inf, -math.inf]


@pytest.mark.parametrize("value", NONFINITE)
@pytest.mark.parametrize("which", ["omega", "rao"])
def test_kernel_rejects_non_finite_rao(which, value):
    omega, rao = list(OMEGA), list(RAO)
    (omega if which == "omega" else rao)[3] = value
    with pytest.raises(ValueError, match="finite"):
        fatg_significant_stress_range(omega, rao, 3.0, 5.0)


def cfg(tmp_path, omega=OMEGA, rao=RAO, spreading=None):
    state = {"hs": 3.0, "tz": 5.0}
    if spreading is not None:
        state["spreading"] = dict(zip(("p0", "p45", "p90"), spreading))
    return {
        "basename": "fatg_spectral_fatigue",
        "_config_dir_path": str(tmp_path),
        "fatg_spectral_fatigue": {
            "design_life_years": 20.0, "dff": 1.0, "sn_curve": "F",
            "rao": {"omega_rad_per_s": list(omega), "stress_per_wave_height": list(rao)},
            "sea_states": [state], "output_dir": str(tmp_path / "results"),
        },
    }


@pytest.mark.parametrize("value", NONFINITE)
@pytest.mark.parametrize("key", ["omega_rad_per_s", "stress_per_wave_height"])
def test_router_rejects_non_finite_rao(tmp_path, key, value):
    config = cfg(tmp_path)
    config["fatg_spectral_fatigue"]["rao"][key][3] = value
    with pytest.raises(ValueError, match=rf"rao\.{key}.*finite.*\[3\]"):
        router(config)


BAD_SUMS = [(0.5, 0.3, 0.1), (0.6, 0.3, 0.102), (0.0, 0.0, 0.0), (1.0, 1.0, 1.0)]


@pytest.mark.parametrize("spreading", BAD_SUMS)
def test_kernel_rejects_spreading_not_summing_to_one(spreading):
    with pytest.raises(ValueError, match="spreading.*sum"):
        fatg_heading_cycles(5.0, 1.0, spreading)
    with pytest.raises(ValueError, match="spreading.*sum"):
        fatg_annual_damage(OMEGA, RAO, [FatgSeaState(3.0, 5.0, 1.0, spreading)])


@pytest.mark.parametrize("spreading", BAD_SUMS)
def test_router_rejects_spreading_not_summing_to_one(tmp_path, spreading):
    with pytest.raises(ValueError, match=r"sea_states\[0\]\.spreading.*sum"):
        router(cfg(tmp_path, spreading=spreading))


def test_unit_sum_cycles_unchanged():
    # Base-revision value: 365-day year / Tz 5 s / 3 blocks = 2,102,400 per block,
    # times 0.75 p0 + 1.5 p45 + 0.75 p90 = 0.975 for (0.6, 0.3, 0.1). The short
    # set (0.5, 0.3, 0.1) gave 1,892,160 at the base revision, 7.7 % fewer.
    assert sum(fatg_heading_cycles(5.0, 1.0, (0.6, 0.3, 0.1))) == pytest.approx(
        2_049_840.0, rel=1e-12)


@pytest.mark.parametrize("spreading", [(0.6, 0.3, 0.1), (0.6, 0.3, 0.1009), (0.6, 0.3, 0.0991)])
def test_sums_within_tolerance_are_accepted(tmp_path, spreading):
    assert sum(fatg_heading_cycles(5.0, 1.0, spreading)) > 0
    assert router(cfg(tmp_path, spreading=spreading))["fatg_spectral_fatigue"]["annual_damage"] > 0


@pytest.mark.parametrize("spreading", [
    (math.nan, 0, 1), (math.inf, 0, 1), (-math.inf, 0, 1),
    (-1, 1, 1), (1,), (), (1, 0, 0, 0), (True, 0, 0), ("1", 0, 0),
    (1e308, 1e308, 1e308),
    pytest.param((10**400, 0, 0), id="oversized-integer"),
])
def test_public_validator_rejects_invalid_fractions(spreading):
    with pytest.raises(ValueError, match="custom spreading"):
        validate_spreading(spreading, "custom spreading")


@pytest.mark.parametrize("dtype, values", [
    ("float32", (0.6, 0.3, 0.1)), ("float64", (0.6, 0.3, 0.1)), ("int64", (1, 0, 0)),
])
def test_numpy_real_spreading_matches_python_floats(dtype, values):
    # The base revision accepted NumPy scalars; occurrence also accepts them.
    import numpy as np

    spreading = tuple(np.array(values, dtype=dtype))
    validate_spreading(spreading)
    expected = fatg_heading_cycles(5.0, 1.0, tuple(float(p) for p in spreading))
    assert fatg_heading_cycles(5.0, 1.0, spreading) == pytest.approx(expected, rel=1e-12)
    with pytest.raises(ValueError, match="spreading"):
        validate_spreading((np.bool_(True), 0, 0))


@pytest.mark.parametrize("spreading", [(0.6, 0.3, 0.099), (0.6, 0.3, 0.101)])
def test_spreading_edges_are_inclusive(tmp_path, spreading):
    validate_spreading(spreading)
    assert sum(fatg_heading_cycles(5, 1, spreading)) > 0
    assert router(cfg(tmp_path, spreading=spreading))["fatg_spectral_fatigue"]["annual_damage"] > 0


@pytest.mark.parametrize("dtype", ["float64", "float32", "int64"])
def test_numpy_real_spreading_is_accepted(dtype):
    # Base revision accepted these; numpy reals are valid like the occurrence path.
    import numpy as np

    spreading = np.array([1, 0, 0], dtype=dtype)
    validate_spreading(spreading)
    assert fatg_heading_cycles(5.0, 1.0, spreading) == pytest.approx(
        fatg_heading_cycles(5.0, 1.0, (1.0, 0.0, 0.0)), rel=1e-12)
    with pytest.raises(ValueError, match="spreading"):
        validate_spreading((np.bool_(True), 0, 0))


@pytest.mark.parametrize("total", [
    math.nextafter(0.999, -math.inf), math.nextafter(1.001, math.inf),
])
def test_first_outside_spreading_totals_are_rejected(tmp_path, total):
    spreading = (total, 0, 0)
    for check in (validate_spreading, lambda p: fatg_heading_cycles(5, 1, p)):
        with pytest.raises(ValueError, match="spreading.*sum"):
            check(spreading)
    with pytest.raises(ValueError, match="spreading.*sum"):
        router(cfg(tmp_path, spreading=spreading))


@pytest.mark.parametrize("dtype", ["float64", "float32", "int32", "int64"])
def test_numpy_real_spreading_is_accepted(dtype):
    # Same rule as occurrence: numpy real scalars are fractions; the base
    # revision accepted them and the spreading-sum check must not reject them.
    import numpy as np

    weights = (1, 0, 0) if dtype.startswith("int") else (0.6, 0.3, 0.1)
    spreading = np.array(weights, dtype=dtype)
    validate_spreading(spreading)
    expected = fatg_heading_cycles(5.0, 0.5, tuple(float(p) for p in spreading))
    assert fatg_heading_cycles(5.0, 0.5, spreading) == pytest.approx(expected, rel=1e-12)
    with pytest.raises(ValueError, match="spreading"):
        validate_spreading(np.array([True, False, False]))
