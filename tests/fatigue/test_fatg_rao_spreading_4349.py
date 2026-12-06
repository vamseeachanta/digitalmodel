"""FATG RAO finiteness and spreading-weight totals (#4349, after #4429).

Spreading weights split a sea state's cycles over the 0/45/90 heading groups;
they must sum to 1 within the scatter path's 0.001 tolerance. A sum below one
drops cycles and understates damage.
"""

import math

import pytest

from digitalmodel.fatg_spectral_fatigue.workflow import router
from digitalmodel.fatigue.fatg import (
    FatgSeaState,
    fatg_annual_damage,
    fatg_heading_cycles,
    fatg_significant_stress_range,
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


@pytest.mark.parametrize("value", [math.nan, math.inf])
def test_router_rejects_non_finite_rao(tmp_path, value):
    rao = list(RAO)
    rao[3] = value
    with pytest.raises(ValueError, match="finite"):
        router(cfg(tmp_path, rao=rao))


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
