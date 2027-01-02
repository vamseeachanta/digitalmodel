"""Tests for fatigue damage accumulation."""

import numpy as np
import pandas as pd
import pytest
from pylife.materiallaws.woehlercurve import WoehlerCurve

from digitalmodel.fatigue.sn_curves import get_sn_curve
from digitalmodel.fatigue.damage import (
    miner_damage,
    design_life_check,
    thickness_correction,
)


@pytest.fixture
def f_curve():
    return get_sn_curve("F")


@pytest.fixture
def simple_histogram():
    return pd.DataFrame({
        "stress_range": [120.0, 100.0, 80.0, 60.0, 40.0],
        "cycles":       [1e3,   5e3,   2e4,  8e4,  5e5],
    })


class TestMinerDamage:
    @pytest.mark.parametrize("explicit_endurance", [False, True])
    def test_mixed_finite_and_perfect_endurance_bins(self, explicit_endurance):
        # Synthetic Basquin curve: N(200) = 1e6 * (200/100)^-3 = 125000;
        # Miner sum = 1/125000 + 10000/infinity = 8e-6. pyLife's
        # WoehlerCurve contract defines absent k_2 as perfect endurance.
        parameters = {"SD": 100.0, "ND": 1e6, "k_1": 3.0}
        if explicit_endurance:
            parameters["k_2"] = np.inf
        curve = WoehlerCurve(pd.Series(parameters))
        histogram = pd.DataFrame({"stress_range": [200.0, 50.0], "cycles": [1, 10000]})
        result = miner_damage(histogram, curve)
        assert result["allowable_cycles"].tolist() == [125000.0, np.inf]
        assert result["damage"].tolist() == pytest.approx([8e-6, 0.0])
        assert result.attrs["total_damage"] == pytest.approx(8e-6, rel=1e-12)

    @pytest.mark.parametrize("k_2", [5.0, np.inf])
    def test_infinity_above_endurance_limit_is_rejected(self, monkeypatch, k_2):
        curve = WoehlerCurve(pd.Series({"SD": 100.0, "ND": 1e6, "k_1": 3.0, "k_2": k_2}))
        monkeypatch.setattr(curve, "cycles", lambda stress: np.full(len(stress), np.inf))
        with pytest.raises(ValueError, match="allowable"):
            miner_damage(pd.DataFrame({"stress_range": [200.0], "cycles": [1]}), curve)

    @pytest.mark.parametrize("stress, cycles", [([0.0], [10.0]), ([100.0], [0.0])])
    def test_unloaded_histogram_has_zero_damage(self, f_curve, stress, cycles):
        result = miner_damage(pd.DataFrame({"stress_range": stress, "cycles": cycles}), f_curve)
        assert result.attrs["total_damage"] == 0.0
        assert result["damage"].tolist() == [0.0]

    def test_returns_dataframe_with_damage_columns(self, simple_histogram, f_curve):
        result = miner_damage(simple_histogram, f_curve)
        assert "allowable_cycles" in result.columns
        assert "damage" in result.columns

    def test_total_damage_attribute(self, simple_histogram, f_curve):
        result = miner_damage(simple_histogram, f_curve)
        total = result.attrs["total_damage"]
        assert total > 0
        assert abs(total - result["damage"].sum()) < 1e-10

    def test_damage_sum_reasonable(self, simple_histogram, f_curve):
        """For a moderate histogram the damage should be < 1 (safe)."""
        result = miner_damage(simple_histogram, f_curve)
        assert 0 < result.attrs["total_damage"] < 1.0

    def test_high_stress_high_damage(self, f_curve):
        """A single very high stress bin should produce large damage."""
        hist = pd.DataFrame({
            "stress_range": [200.0],
            "cycles": [1e6],
        })
        result = miner_damage(hist, f_curve)
        assert result.attrs["total_damage"] > 1.0

    def test_does_not_modify_input(self, simple_histogram, f_curve):
        original_cols = list(simple_histogram.columns)
        miner_damage(simple_histogram, f_curve)
        assert list(simple_histogram.columns) == original_cols


class TestDesignLifeCheck:
    def test_design_fails_25_year_target(self, simple_histogram, f_curve):
        """Hand check on the DNV-RP-C203 (2011) Table 2-1 F curve in air.

        Table values: m1 = 3, log a1 = 11.855; m2 = 5, log a2 = 15.091; knee
        stress S_D = 10**((11.855 - 7)/3) = 41.527 MPa. get_sn_curve keeps
        S_D and lowers the knee cycles so the m2 segment equals the table
        (sn_curves._knee_cycles_on_safe_side); the m1 segment then has
        log a1' = 15.091 - (2/3)*4.855 = 11.854333, a 0.153 % shorter life.
        Bins 120, 100, 80 and 60 MPa lie on the m1 segment:
          (1e3*120**3 + 5e3*100**3 + 2e4*80**3 + 8e4*60**3) / 10**11.854333
          = 3.4248e10 / 7.1504e11 = 0.0478963
        The 40 MPa bin lies below the knee:
          5e5 * 40**5 / 10**15.091 = 5.12e13 / 1.2331e15 = 0.0415212
        Annual damage 0.0894175, life 11.1835 years, so the 25-year target
        fails: damage 2.235437, life factor 0.447340. The old assertion
        ``pass_fail in ("PASS", "FAIL")`` could not fail.
        """
        result = design_life_check(simple_histogram, f_curve, target_years=25)
        assert result["pass_fail"] == "FAIL"
        assert result["damage"] == pytest.approx(2.2354374, rel=1e-6)
        assert result["years_to_failure"] == pytest.approx(11.183494, rel=1e-6)
        assert result["life_factor"] == pytest.approx(0.44733974, rel=1e-6)

    @pytest.mark.parametrize("name, bad", [
        ("target_years", True), ("target_years", np.nan),
        ("target_years", 0), ("target_years", -1),
        ("annual_cycles_factor", False), ("annual_cycles_factor", 0),
    ])
    def test_invalid_exposure(self, simple_histogram, f_curve, name, bad):
        with pytest.raises((TypeError, ValueError), match=name):
            design_life_check(simple_histogram, f_curve, **{name: bad})

    @pytest.mark.parametrize("column, bad", [("cycles", True), ("stress_range", "1")])
    def test_invalid_bin_before_scaling(self, f_curve, column, bad):
        hist = pd.DataFrame({"stress_range": [120], "cycles": [1000]})
        hist[column] = bad
        with pytest.raises(ValueError):
            design_life_check(hist, f_curve)

    @pytest.mark.parametrize("bad", [np.complex64(1 + 9j), pd.Timestamp(0)])
    def test_nonreal_cycle_count(self, f_curve, bad):
        dtype = object if isinstance(bad, np.complex64) else None
        hist = pd.DataFrame({"stress_range": [120], "cycles": pd.Series([bad], dtype=dtype)})
        with pytest.raises(ValueError):
            design_life_check(hist, f_curve)

    def test_scaling_cannot_erase_exposure(self, f_curve):
        # F curve above the knee: N = 10**11.854333 / (1e100)**3.
        # 1e-350 cycles/year for 1e65 years gives damage about 1399, not zero.
        hist = pd.DataFrame({"stress_range": [1e100], "cycles": [1e-200]})
        with pytest.raises(ValueError, match="cycles"):
            design_life_check(hist, f_curve, target_years=1e65, annual_cycles_factor=1e-150)

    def test_integer_cycle_scaling_does_not_wrap(self, f_curve):
        hist = pd.DataFrame({"stress_range": [f_curve.SD], "cycles": [2**62]})
        result = design_life_check(hist, f_curve, target_years=1, annual_cycles_factor=4)
        assert result["damage"] == pytest.approx(2**64 / f_curve.ND)
        assert result["pass_fail"] == "FAIL"

    def test_damage_overflow(self, f_curve):
        hist = pd.DataFrame({"stress_range": [f_curve.SD], "cycles": [2 * f_curve.ND]})
        with pytest.raises(ValueError, match="damage"):
            design_life_check(hist, f_curve, target_years=1e308)

    def test_damage_limit(self, f_curve):
        # At the knee, ND cycles consume exactly one design life.
        hist = pd.DataFrame({"stress_range": [f_curve.SD], "cycles": [f_curve.ND / 25]})
        assert design_life_check(hist, f_curve, target_years=25)["pass_fail"] == "PASS"
        assert design_life_check(hist, f_curve, target_years=25.01)["pass_fail"] == "FAIL"

    def test_annual_factor_scales_damage(self, simple_histogram, f_curve):
        r1 = design_life_check(simple_histogram, f_curve, annual_cycles_factor=1.0)
        r2 = design_life_check(simple_histogram, f_curve, annual_cycles_factor=2.0)
        assert abs(r2["damage"] - 2 * r1["damage"]) < 1e-10

    def test_pass_fail_logic(self, f_curve):
        """Very light loading should always pass."""
        hist = pd.DataFrame({
            "stress_range": [30.0],
            "cycles": [100.0],
        })
        result = design_life_check(hist, f_curve, target_years=25)
        assert result["pass_fail"] == "PASS"


class TestThicknessCorrection:
    def test_no_correction_below_ref(self):
        """Thickness <= t_ref should return unchanged stress."""
        s = np.array([100.0, 80.0])
        corrected = thickness_correction(s, t_actual=20.0, t_ref=25.0)
        np.testing.assert_array_equal(corrected, s)

    def test_correction_above_ref(self):
        """Thickness > t_ref should increase stress."""
        s = np.array([100.0])
        corrected = thickness_correction(s, t_actual=50.0, t_ref=25.0)
        expected = 100.0 * (50.0 / 25.0) ** 0.25
        np.testing.assert_allclose(corrected, [expected], rtol=1e-10)

    def test_correction_formula(self):
        """Verify exact formula: S * (t_actual / t_ref)^k."""
        s = np.array([80.0])
        t_act, t_ref, k = 40.0, 25.0, 0.20
        corrected = thickness_correction(s, t_actual=t_act, t_ref=t_ref, k=k)
        expected = 80.0 * (40.0 / 25.0) ** 0.20
        np.testing.assert_allclose(corrected, [expected], rtol=1e-10)

    def test_at_ref_thickness(self):
        """Exactly at reference thickness: no correction."""
        s = np.array([100.0])
        corrected = thickness_correction(s, t_actual=25.0, t_ref=25.0)
        np.testing.assert_array_equal(corrected, s)
