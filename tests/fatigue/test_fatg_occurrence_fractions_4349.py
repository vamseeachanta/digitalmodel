"""FATG occurrence fractions follow the #4420 exposure rules (#4349 leftover).

Each fraction is finite and in [0, 1]. An omitted fraction means a full year and
is allowed only for a single sea state. The total is at most 1 within the
structural scatter path's 0.001 tolerance. Literal damages come from the base
revision with explicit fractions, before this change.
"""

import math

import pytest

from digitalmodel.fatg_spectral_fatigue.workflow import router
from digitalmodel.fatigue.fatg import FatgSeaState, fatg_annual_damage
from tests.fatigue.test_fatg_workflow import OMEGA, RAO

ONE_STATE_FULL_YEAR = 1.134663164171911     # hs 3, tz 5, occurrence 1.0
FIRST_TWO_STATES = 4.2264729455591485      # (3, 5, 0.55) + (8, 7, 0.35)
STATES = [(3.0, 5.0), (8.0, 7.0), (15.0, 9.5)]


def kernel(fractions):
    states = [FatgSeaState(hs=hs, tz=tz, occurrence=f) for (hs, tz), f in zip(STATES, fractions)]
    return fatg_annual_damage(OMEGA, RAO, states, sn_curve="F", member_type="general")


OMITTED = object()


def run(tmp_path, fractions):
    sea_states = []
    for (hs, tz), f in zip(STATES, fractions):
        state = {"hs": hs, "tz": tz}
        if f is not OMITTED:
            state["occurrence_fraction"] = f
        sea_states.append(state)
    cfg = {
        "basename": "fatg_spectral_fatigue",
        "_config_dir_path": str(tmp_path),
        "fatg_spectral_fatigue": {
            "design_life_years": 20.0, "dff": 1.0, "sn_curve": "F", "member_type": "general",
            "rao": {"omega_rad_per_s": OMEGA, "stress_per_wave_height": RAO},
            "sea_states": sea_states, "output_dir": str(tmp_path / "results"),
        },
    }
    return router(cfg)["fatg_spectral_fatigue"]


INVALID = [
    (math.nan,), (math.inf,), (-0.1,), (1.2,),
    (0.55, 0.35, 0.111),          # total 1.011 > 1.001
    (0.0, 0.0),                   # no exposure
    (0.55, math.nan, 0.10),
]


@pytest.mark.parametrize("fractions", INVALID)
def test_kernel_rejects_invalid_fractions(fractions):
    with pytest.raises(ValueError, match="occurrence"):
        kernel(fractions)


@pytest.mark.parametrize("fractions", INVALID + [(0.55, OMITTED), (OMITTED, OMITTED), (None,)])
def test_router_rejects_invalid_fractions(tmp_path, fractions):
    with pytest.raises(ValueError, match="occurrence_fraction"):
        run(tmp_path, fractions)


def test_single_omitted_fraction_is_a_full_year(tmp_path):
    result = run(tmp_path, [OMITTED])
    assert result["annual_damage"] == pytest.approx(ONE_STATE_FULL_YEAR, rel=1e-12)
    assert result["sea_states"][0]["occurrence_fraction"] == 1.0


def test_zero_fraction_state_contributes_nothing(tmp_path):
    # Total 0.9 is a partial year and warns.
    with pytest.warns(UserWarning, match="partial year"):
        assert kernel([0.55, 0.35, 0.0]).annual_damage == pytest.approx(
            FIRST_TWO_STATES, rel=1e-12)
    with pytest.warns(UserWarning, match="partial year"):
        assert run(tmp_path, [0.55, 0.35, 0.0])["annual_damage"] == pytest.approx(
            FIRST_TWO_STATES, rel=1e-12)


def test_kernel_accepts_numpy_scalar_fractions():
    # Base revision accepted any numeric occurrence; float32/int64 scalars
    # (scatter tables read with numpy) must give the same damage as floats.
    np = pytest.importorskip("numpy")
    one = FatgSeaState(hs=3.0, tz=5.0, occurrence=np.int64(1))
    assert fatg_annual_damage(OMEGA, RAO, [one]).annual_damage == pytest.approx(
        ONE_STATE_FULL_YEAR, rel=1e-12)
    fractions = np.array([0.55, 0.35], dtype=np.float32)
    with pytest.warns(UserWarning, match="partial year"):
        damage = kernel(list(fractions)).annual_damage
    assert damage == pytest.approx(FIRST_TWO_STATES, rel=1e-6)


def test_kernel_rejects_numpy_bool_fraction():
    np = pytest.importorskip("numpy")
    with pytest.raises(ValueError, match="occurrence"):
        kernel([np.bool_(True)])


@pytest.mark.parametrize("fractions", [(0.55, 0.35, 0.1009), (0.5, 0.5), (0.25,)])
def test_totals_up_to_one_within_tolerance_are_accepted(tmp_path, fractions):
    # 1.0009 sits inside the 0.001 tolerance; a partial year is allowed but warns.
    import warnings

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        assert kernel(fractions).annual_damage > 0
        assert run(tmp_path, fractions)["annual_damage"] > 0
