"""Follow-up to #8104 (after-merge read): closure flag at the sample cap, yield
warning at equality, the closure warning text and the rainflow input domain."""

import datetime

import numpy as np
import pytest

from digitalmodel.fatigue.fatigue_margin import fatigue_margin_screen, rainflow_miner_damage
from digitalmodel.structural.rainflow_cycles import count_cycles

# --- 1. closure is untested (None) above the sample cap, measured below it ----------


def test_closure_is_measured_at_the_one_million_sample_cap():
    # 1,000,000 samples: 3 x 1e6 = 3e6 reaches the cap, so the passes are counted.
    r = rainflow_miner_damage([0, 100] + [0] * 999_998, 3, 1000, "none")
    assert r["inputs"]["samples"] == 1_000_000
    assert r["block_closed"] is True
    # One 100 MPa cycle a pass: (100 / 1000)^3 = 1e-3, so 1,000 passes to D = 1.
    assert r["steady_state_damage_per_block"] == pytest.approx(1e-3, rel=1e-12)
    assert r["repeats_to_failure"] == pytest.approx(1000.0, rel=1e-12)


def test_closure_is_null_not_false_above_the_cap():
    # 1,000,001 samples: the same reversals, but the passes are not counted.
    history = [0, 100] + [0] * 999_999
    r = rainflow_miner_damage(history, 3, 1000, "none")
    assert r["inputs"]["samples"] == 1_000_001
    assert r["block_closed"] is None
    assert r["steady_state_damage_per_block"] is None
    assert r["repeats_to_failure"] is None
    assert any(n.startswith("block closure") for n in r["not_established"])
    assert any("closure is not tested" in w for w in r["warnings"])
    # The same reversals do close: D(1), D(2), D(3) = 1e-3, 2e-3, 3e-3.
    reversals = [0, 100, 0]
    for n in (1, 2, 3):
        damage = sum(c.count * (c.range_value / 1000) ** 3 for c in count_cycles(reversals * n))
        assert damage == pytest.approx(n * 1e-3, rel=1e-12)


def test_closure_is_null_for_a_history_without_cycles():
    r = rainflow_miner_damage([5.0, 5.0, 5.0], 3, 1000, "none")
    assert r["damage"] == 0.0
    assert r["block_closed"] is None


def test_a_measured_mismatch_is_still_false():
    r = rainflow_miner_damage([0, 100, 50], 3, 1000, "none")
    assert r["block_closed"] is False


# --- 2. the yield warnings fire when the peak reaches Sy ------------------------------


def _peak_case(sy):
    return fatigue_margin_screen(100, 100, 600, 240, kt=2, notch_sensitivity=0,
                                 yield_strength_mpa=sy)


def test_elastic_peak_equal_to_sy_warns_with_reaches():
    # Peak = Kt (Sa + |Sm|) = 2 x (100 + 100) = 400 MPa = Sy, so n = 1.
    r = _peak_case(400)
    assert r["elastic_peak_stress_mpa"] == 400.0
    assert r["elastic_peak_yield_factor_of_safety"] == 1.0
    assert any("400 MPa (Kt x nominal) reaches Sy 400 MPa" in w for w in r["warnings"])
    assert not any("exceeds Sy" in w for w in r["warnings"])


def test_elastic_peak_either_side_of_sy():
    below = _peak_case(399)  # 399 / 400 = 0.9975
    assert below["elastic_peak_yield_factor_of_safety"] == pytest.approx(0.9975, rel=1e-12)
    assert any("400 MPa (Kt x nominal) exceeds Sy 399 MPa" in w for w in below["warnings"])
    above = _peak_case(401)  # 401 / 400 = 1.0025
    assert above["elastic_peak_yield_factor_of_safety"] == pytest.approx(1.0025, rel=1e-12)
    assert not any("Sy" in w for w in above["warnings"])


def test_langer_yield_equal_to_sy_warns_with_reaches():
    # Kf = 1 + 1 x (2 - 1) = 2; sigma_max = 2 x (100 + 100) = 400 MPa = Sy.
    r = fatigue_margin_screen(100, 100, 600, 240, kt=2, notch_sensitivity=1,
                              yield_strength_mpa=400)
    assert r["first_cycle_yield_factor_of_safety"] == 1.0
    assert any("sigma_max reaches Sy" in w for w in r["warnings"])


# --- 3. the closure warning states only what is measured ------------------------------


def test_unclosed_warning_reports_residue_and_damage_change_separately():
    r = rainflow_miner_damage([0, 100, 50], 3, 1000, "none")
    # One pass: half cycles of 100 and 50 MPa, 0.5 (0.1^3 + 0.05^3) = 0.0005625.
    assert r["residual_half_cycles"] == 2
    assert r["damage"] == pytest.approx(0.0005625, rel=1e-12)
    # Each further pass adds one full 100 MPa cycle, (0.1)^3 = 0.001.
    assert r["steady_state_damage_per_block"] == pytest.approx(0.001, rel=1e-12)
    # 1 + (1 - 0.0005625) / 0.001 = 1,000.4375 equivalent blocks.
    assert r["equivalent_blocks_to_failure"] == pytest.approx(1000.4375, rel=1e-12)
    (warning,) = [w for w in r["warnings"] if "does not close" in w]
    assert "pair" not in warning
    assert "one pass leaves 2 residual half cycle(s)" in warning
    assert "0.0005625" in warning and "each further pass, 0.001" in warning


def test_the_two_pass_count_pairs_only_one_half_cycle_across_the_join():
    # The evidence for point 3: only (1, 3) crosses the join at index 2/3.
    pairs = [(c.start_index, c.end_index, c.count) for c in count_cycles([0, 100, 50] * 2)]
    assert pairs == [(0, 1, 0.5), (1, 3, 0.5), (3, 4, 0.5), (4, 5, 0.5)]


# --- input domain of rainflow_miner_damage --------------------------------------------

NOT_REAL = {
    "bool": True,
    "numpy bool": np.True_,
    "numpy timedelta": np.timedelta64(3),
    "timedelta": datetime.timedelta(days=1),
    "datetime": datetime.datetime(2026, 1, 1),
    "complex": 3 + 0j,
    "text": "3",
    "malformed text": "3x",
    "masked": np.ma.masked,
    "None": None,
}
SCALARS = ("sn_slope_m", "sn_intercept", "ultimate_strength_mpa")
# A 0.5 MPa peak, so a coerced Sut of 1 (True) or 3 ("3") would pass the Sut check.
BASE = dict(stress_history=[0.0, 0.5, 0.0], sn_slope_m=3.0, sn_intercept=1000.0,
            mean_stress_correction="goodman", ultimate_strength_mpa=600.0)


@pytest.mark.parametrize("label", sorted(NOT_REAL))
@pytest.mark.parametrize("name", SCALARS)
def test_scalar_inputs_refuse_non_real_values(name, label):
    if name == "ultimate_strength_mpa" and label == "None":
        pytest.skip("None is the documented 'not given' value")
    with pytest.raises((TypeError, ValueError)):
        rainflow_miner_damage(**{**BASE, name: NOT_REAL[label]})


@pytest.mark.parametrize("name", SCALARS)
@pytest.mark.parametrize("value", [float("nan"), float("inf"), 0.0, -1.0])
def test_scalar_inputs_refuse_nonfinite_and_nonpositive(name, value):
    with pytest.raises(ValueError):
        rainflow_miner_damage(**{**BASE, name: value})


@pytest.mark.parametrize("label", sorted(NOT_REAL))
@pytest.mark.parametrize("position", [0, 1, 2])
def test_history_refuses_non_real_samples(label, position):
    history = [0.0, 100.0, 0.0]
    history[position] = NOT_REAL[label]
    with pytest.raises((TypeError, ValueError)):
        rainflow_miner_damage(**{**BASE, "stress_history": history})


@pytest.mark.parametrize("history", [
    [0.0, float("nan"), 0.0],
    np.ma.array([0.0, 100.0, 0.0], mask=[False, True, False]),
    np.array([0, 100, 0], dtype="timedelta64[s]"),
    np.array([True, False, True]),
    [None, None, None],
    [],
    [[0.0, 100.0], [0.0, 50.0]],
    "0,100,0",
])
def test_history_refuses_malformed_arrays(history):
    with pytest.raises((TypeError, ValueError)):
        rainflow_miner_damage(**{**BASE, "stress_history": history})


@pytest.mark.parametrize("history", [
    [np.int64(0), np.int32(100), np.int16(0)],
    np.array([0, 100, 0], dtype=np.int64),
    (x for x in (0, 100, 0)),
])
def test_history_accepts_numpy_integers_and_iterators(history):
    r = rainflow_miner_damage(history, np.int64(3), np.int32(1000), "none")
    assert r["damage"] == pytest.approx(1e-3, rel=1e-12)


@pytest.mark.parametrize("correction", [np.True_, 1, None, "Goodman"])
def test_correction_must_be_one_of_the_named_texts(correction):
    with pytest.raises(ValueError):
        rainflow_miner_damage(**{**BASE, "mean_stress_correction": correction})
