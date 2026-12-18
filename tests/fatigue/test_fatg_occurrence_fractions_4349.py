"""FATG occurrence fractions follow the #4420 exposure rules (#4349 leftover).

Each fraction is finite and in [0, 1]. An omitted fraction means a full year and
is allowed only for a single sea state. The total is at most 1 within the
one-sided FATG 0.001 excess cap.
"""

import math

import pytest

from digitalmodel.fatg_spectral_fatigue.workflow import router
from digitalmodel.fatigue.fatg import FatgSeaState, fatg_annual_damage
from tests.fatigue.test_fatg_workflow import OMEGA, RAO

# Frozen Miner sums for uniform exposure on the test_fatg.GOLDEN_SIGMAS stresses.
# Each state contributes math.fsum of n * S**3 / 10**18.2845 (curve F), with
# n = 31536000 * occurrence / (3 * tz) cycles per block and heading.
# S is the reference stress times a block factor (1.271, 0.59, 0.28) and a
# general-member heading factor (1, cos(pi/4), cos(7*pi/16)). These angles
# use math.pi. The legacy rounded pi changes both sums by 9.5e-11 relative.
ONE_STATE_FULL_YEAR = 1.1346631641719116  # hs 3, tz 5, occurrence 1.0
FIRST_TWO_STATES = 4.226472945559152      # (3, 5, 0.55) + (8, 7, 0.35)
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
    assert kernel([0.55, 0.35, 0.0]).annual_damage == pytest.approx(FIRST_TWO_STATES, rel=1e-12)
    assert run(tmp_path, [0.55, 0.35, 0.0])["annual_damage"] == pytest.approx(
        FIRST_TWO_STATES, rel=1e-12)


@pytest.mark.parametrize("fractions", [(0.55, 0.35, 0.1009), (0.5, 0.5), (0.25,)])
def test_totals_up_to_one_within_tolerance_are_accepted(tmp_path, fractions):
    # 1.0009 sits inside the one-sided FATG cap; a partial year is allowed.
    assert kernel(fractions).annual_damage > 0
    assert run(tmp_path, fractions)["annual_damage"] > 0


@pytest.mark.parametrize("entry_point", ["kernel", "router"])
@pytest.mark.parametrize(
    "value", [True, False, "abc", "0.5", None, 10**400, 10**4300],
    ids=[
        "true", "false", "text", "numeric-string", "none", "oversized-integer",
        "exceeds-decimal-digit-limit",
    ],
)
def test_occurrence_type_errors_are_labelled(tmp_path, entry_point, value):
    label = "occurrence_fraction" if entry_point == "router" else "occurrence"
    with pytest.raises(ValueError, match=rf"sea_states\[0\]\.{label}\b"):
        if entry_point == "kernel":
            kernel([value])
        else:
            run(tmp_path, [value])


@pytest.mark.parametrize("entry_point", ["kernel", "router"])
def test_numpy_boolean_is_not_exposure(tmp_path, entry_point):
    import numpy as np

    with pytest.raises(ValueError, match="occurrence"):
        if entry_point == "kernel":
            kernel([np.bool_(True)])
        else:
            run(tmp_path, [np.bool_(True)])


@pytest.mark.parametrize("value_type, scalar", [("float32", 0.5), ("float64", 0.5), ("int64", 1)])
def test_numpy_real_occurrences_are_accepted(tmp_path, value_type, scalar):
    import numpy as np

    value = getattr(np, value_type)(scalar)
    assert kernel([value]).annual_damage == pytest.approx(ONE_STATE_FULL_YEAR * scalar)
    assert run(tmp_path, [value])["annual_damage"] == pytest.approx(ONE_STATE_FULL_YEAR * scalar)


@pytest.mark.parametrize("fractions", [(0.55, 0.35, 0.101), (0.5, 0.501)])
def test_inclusive_decimal_upper_limit(tmp_path, fractions):
    assert kernel(fractions).annual_damage > 0
    assert run(tmp_path, fractions)["annual_damage"] > 0


def test_total_beyond_boundary_roundoff_is_rejected(tmp_path):
    fractions = (0.55, 0.35, 0.101000000001)
    with pytest.raises(ValueError, match="occurrence.*exceeds"):
        kernel(fractions)
    with pytest.raises(ValueError, match="occurrence_fraction.*exceeds"):
        run(tmp_path, fractions)


def test_partial_year_damage_ratio_and_exposure_summary(tmp_path):
    import csv

    full = run(tmp_path / "full", [1.0])
    partial = run(tmp_path / "partial", [0.25])
    assert kernel([0.25]).annual_damage / kernel([1.0]).annual_damage == pytest.approx(0.25)
    assert partial["annual_damage"] / full["annual_damage"] == pytest.approx(0.25)
    assert full["occurrence_fraction_total"] == 1.0
    assert partial["occurrence_fraction_total"] == 0.25
    with open(partial["summary_csv"], newline="", encoding="utf-8") as stream:
        row = next(csv.DictReader(stream))
    assert float(row["occurrence_fraction_total"]) == 0.25


def test_zero_exposure_short_period_keeps_exposed_damage(tmp_path):
    from tests.fatigue.test_fatg_workflow import _cfg

    states = [FatgSeaState(3.0, 5.0, 1.0), FatgSeaState(3.0, 0.4, 0.0)]
    result = fatg_annual_damage(OMEGA, RAO, states)
    assert result.annual_damage == pytest.approx(kernel([1.0]).annual_damage)
    assert len(result.sea_states) == 2
    assert result.sea_states[1].damage_per_year == 0.0
    assert result.sea_states[1].significant_stress_range is None
    cfg = _cfg(tmp_path, member_type="general", sea_states=[
        {"hs": state.hs, "tz": state.tz, "occurrence_fraction": state.occurrence}
        for state in states
    ])
    routed = router(cfg)["fatg_spectral_fatigue"]
    assert routed["annual_damage"] == pytest.approx(run(tmp_path / "alone", [1.0])["annual_damage"])
    assert len(routed["sea_states"]) == 2
    assert routed["sea_states"][1]["damage_per_year"] == 0.0
    assert routed["sea_states"][1]["significant_stress_range"] is None


@pytest.mark.parametrize("field", ["hs", "tz"])
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, 0.0, -1.0])
def test_invalid_zero_exposure_row_is_rejected(tmp_path, field, value):
    from tests.fatigue.test_fatg_workflow import _cfg

    bad = {"hs": 3.0, "tz": 0.4, "occurrence": 0.0, field: value}
    with pytest.raises(ValueError, match=field):
        fatg_annual_damage(OMEGA, RAO, [FatgSeaState(3.0, 5.0, 1.0), FatgSeaState(**bad)])
    bad["occurrence_fraction"] = bad.pop("occurrence")
    cfg = _cfg(tmp_path, sea_states=[
        {"hs": 3.0, "tz": 5.0, "occurrence_fraction": 1.0}, bad,
    ])
    with pytest.raises(ValueError, match=field):
        router(cfg)


@pytest.mark.parametrize("spreading", [(math.nan, 0.0, 0.0), (-1.0, 1.0, 1.0)])
def test_invalid_zero_exposure_spreading_is_rejected(tmp_path, spreading):
    from tests.fatigue.test_fatg_workflow import _cfg

    states = [FatgSeaState(3.0, 5.0, 1.0), FatgSeaState(3.0, 0.4, 0.0, spreading)]
    with pytest.raises(ValueError, match="spreading"):
        fatg_annual_damage(OMEGA, RAO, states)
    cfg = _cfg(tmp_path, sea_states=[
        {"hs": 3.0, "tz": 5.0, "occurrence_fraction": 1.0},
        {"hs": 3.0, "tz": 0.4, "occurrence_fraction": 0.0,
         "spreading": dict(zip(("p0", "p45", "p90"), spreading))},
    ])
    with pytest.raises(ValueError, match="spreading"):
        router(cfg)
