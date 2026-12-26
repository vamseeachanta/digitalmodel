"""Tests for digitalmodel.orcaflex.weather_window module."""

import numpy as np
import pytest

from digitalmodel.orcaflex.weather_window import (
    OperabilityInput,
    OperabilityTable,
    PersistenceResult,
    ScatterDiagram,
    SeasonalOperability,
    WoWEstimate,
    analyse_persistence,
)


class TestScatterDiagram:
    """Tests for wave scatter diagram."""

    def test_default_scatter_sums_to_one(self):
        """Default scatter diagram probabilities should sum to 1."""
        sd = ScatterDiagram()
        scatter = sd.generate_default_scatter()
        total = sum(sum(row) for row in scatter)
        assert total == pytest.approx(1.0, abs=0.01)

    def test_probability_below_large_limit(self):
        """Large Hs limit should capture most probability."""
        sd = ScatterDiagram()
        prob = sd.total_probability_below(hs_limit=100.0)
        assert prob > 0.95

    def test_probability_below_zero_limit(self):
        """Zero Hs limit should capture no probability."""
        sd = ScatterDiagram()
        prob = sd.total_probability_below(hs_limit=0.0)
        assert prob == 0.0

    def test_get_occurrences_shape(self):
        """Occurrences array should match bin dimensions."""
        sd = ScatterDiagram()
        arr = sd.get_occurrences()
        assert arr.shape == (len(sd.hs_bins), len(sd.tp_bins))


class TestOperability:
    """Tests for operability calculations."""

    def test_operability_percentage(self):
        """Operability should be between 0 and 100%."""
        op_input = OperabilityInput(hs_limit=2.5)
        result = op_input.calculate_operability()
        assert 0 <= result["operability_pct"] <= 100
        assert result["operability_pct"] + result["non_operability_pct"] == pytest.approx(100.0)

    def test_higher_limit_higher_operability(self):
        """Higher Hs limit should give higher operability."""
        sd = ScatterDiagram()
        op1 = OperabilityInput(hs_limit=1.5, scatter=sd).calculate_operability()
        op2 = OperabilityInput(hs_limit=3.5, scatter=sd).calculate_operability()
        assert op2["operability_pct"] >= op1["operability_pct"]

    def test_operability_table(self):
        """Operability table should increase monotonically with Hs limit."""
        ot = OperabilityTable(hs_limits=[1.0, 2.0, 3.0, 4.0, 5.0])
        table = ot.generate_table()
        assert len(table) == 5
        for i in range(len(table) - 1):
            assert table[i + 1]["operability_pct"] >= table[i]["operability_pct"]


class TestPersistence:
    """Tests for persistence (weather window) analysis."""

    def test_all_below_threshold(self):
        """All data below threshold should give one large window."""
        hs = np.ones(100) * 1.0  # all 1.0 m
        result = analyse_persistence(hs, hs_limit=2.0, time_step_hours=3.0)
        assert result.num_windows == 1
        assert result.mean_window_hours == pytest.approx(300.0)  # 100 * 3

    def test_all_above_threshold(self):
        """All data above threshold should give zero windows."""
        hs = np.ones(100) * 5.0
        result = analyse_persistence(hs, hs_limit=2.0)
        assert result.num_windows == 0
        assert result.mean_window_hours == 0.0

    def test_alternating_pattern(self):
        """Alternating above/below should give many short windows."""
        hs = np.array([1.0, 5.0] * 50)  # alternating
        result = analyse_persistence(hs, hs_limit=2.0, time_step_hours=1.0)
        assert result.num_windows == 50
        assert result.mean_window_hours == pytest.approx(1.0)

    def test_total_hours_below(self):
        """Total hours below should be counted correctly."""
        hs = np.array([1.0, 1.0, 5.0, 1.0])
        result = analyse_persistence(hs, hs_limit=2.0, time_step_hours=3.0)
        assert result.total_hours_below == pytest.approx(9.0)  # 3 points * 3 hours

    @pytest.mark.parametrize("step", [0.0, -3.0, float("nan"), float("inf")])
    def test_refuses_non_positive_or_non_finite_step(self, step):
        """#6210: a 0 h step gave 1 window of 0 h, -3 h a max of -6 h."""
        with pytest.raises(ValueError, match="time_step_hours"):
            analyse_persistence(np.array([1.0, 1.0, 2.0]), hs_limit=1.5, time_step_hours=step)

    @pytest.mark.parametrize("limit", [float("nan"), float("inf"), float("-inf")])
    def test_refuses_non_finite_limit(self, limit):
        """#6210: a NaN limit reported 0 windows and no error."""
        with pytest.raises(ValueError, match="hs_limit"):
            analyse_persistence(np.array([1.0, 1.0, 2.0]), hs_limit=limit, time_step_hours=3.0)

    def test_nan_hs_value_stays_a_gap(self):
        """A NaN Hs value still splits windows; it is not an input error."""
        hs = np.array([1.0, np.nan, 1.0, 1.0])
        result = analyse_persistence(hs, hs_limit=1.5, time_step_hours=3.0)
        assert result.num_windows == 2
        assert result.max_window_hours == pytest.approx(6.0)

    def test_three_windows_hand_case(self):
        """Benchmark control: Hs [1,2,1,1,1,3,1,1] m, limit 1.5 m, 6 h steps.

        Windows of 1, 3 and 2 steps: 6, 18 and 12 h; max 18 h, mean 12 h.
        """
        hs = np.array([1.0, 2.0, 1.0, 1.0, 1.0, 3.0, 1.0, 1.0])
        result = analyse_persistence(hs, hs_limit=1.5, time_step_hours=6.0)
        assert result.num_windows == 3
        assert result.max_window_hours == pytest.approx(18.0)
        assert result.mean_window_hours == pytest.approx(12.0)


class TestSeasonalOperability:
    """Tests for seasonal operability."""

    def test_best_months_default(self):
        """Default North Sea data should have summer months as best."""
        so = SeasonalOperability()
        best = so.best_months(min_operability=70.0)
        assert "Jul" in best
        assert "Aug" in best

    def test_annual_average(self):
        """Annual average should be computed correctly."""
        so = SeasonalOperability(operability_pct=[50.0] * 12)
        assert so.annual_average() == pytest.approx(50.0)

    def test_no_months_with_high_threshold(self):
        """Very high threshold should return no suitable months."""
        so = SeasonalOperability()
        best = so.best_months(min_operability=99.0)
        assert len(best) == 0


class TestWoW:
    """Tests for Waiting-on-Weather estimate."""

    def test_wow_basic(self):
        """WoW should be positive for less than 100% operability."""
        wow = WoWEstimate(operation_duration_hours=72.0, operability_pct=70.0)
        result = wow.estimate_wow_hours()
        # Base 72 * 3/7 h, design 72 * 3/7 * 1.5 h. Round only at output.
        assert result == {
            "base_wow_hours": 30.9,
            "design_wow_hours": 46.3,
            "total_operation_hours": 118.3,
            "total_operation_days": 4.9,
        }
        assert wow.screening_wow_hours() == result
        assert result["base_wow_hours"] > 0
        assert result["design_wow_hours"] > result["base_wow_hours"]

    def test_wow_100_pct_operability(self):
        """100% operability should give zero WoW."""
        wow = WoWEstimate(operability_pct=100.0)
        result = wow.estimate_wow_hours()
        assert result["base_wow_hours"] == 0.0

    def test_wow_total_duration(self):
        """Total duration should be operation + design WoW."""
        wow = WoWEstimate(operation_duration_hours=48.0, operability_pct=50.0, contingency_factor=1.0)
        result = wow.estimate_wow_hours()
        assert result["total_operation_hours"] == pytest.approx(
            wow.operation_duration_hours + result["design_wow_hours"]
        )

    def test_replay_clustered_storm(self):
        """metocean-stats WeatherWindow 1.3, waiting_time to next feasible start."""
        wow = WoWEstimate(operation_duration_hours=6, contingency_factor=1, operability_pct=50)
        # Feasible starts 0, 1, 9, 10. Censor the final step. Sum waits = 28 steps.
        hs = [1, 1, 1] + [3] * 6 + [1, 1, 1]
        result = wow.replay_wow_hours(hs, hs_limit=1, time_step_hours=3)
        assert result["base_wow_hours"] == pytest.approx(28 * 3 / 11)
        assert wow.screening_wow_hours()["base_wow_hours"] == 6

    def test_replay_no_complete_window(self):
        with pytest.raises(ValueError, match="window"):
            WoWEstimate(operation_duration_hours=2).replay_wow_hours(
                [1, np.nan, 1], hs_limit=1, time_step_hours=1
            )

    def test_replay_first_window_and_censored_tail(self):
        # Two full samples required. Only index 2 works, so waits are 2, 1, 0.
        wow = WoWEstimate(operation_duration_hours=1.5, contingency_factor=1.5)
        result = wow.replay_wow_hours([1.1, np.nan, 0.9, 1, 2, 2], hs_limit=1)
        assert result == {
            "base_wow_hours": 1,
            "design_wow_hours": 1.5,
            "total_operation_hours": 3,
            "total_operation_days": 3 / 24,
        }

    @pytest.mark.parametrize("series", [[-99], [np.inf], [[1]]])
    def test_replay_invalid_heights(self, series):
        with pytest.raises(ValueError, match="Hs"):
            WoWEstimate().replay_wow_hours(series, hs_limit=1)

    @pytest.mark.parametrize("value", [0, -1, np.inf, np.nan])
    def test_replay_invalid_limit_or_step(self, value):
        with pytest.raises(ValueError, match="hs_limit"):
            WoWEstimate().replay_wow_hours([1], hs_limit=value)
        with pytest.raises(ValueError, match="time_step_hours"):
            WoWEstimate().replay_wow_hours([1], hs_limit=1, time_step_hours=value)


class TestReplayInputDomain:
    """#7823: refuse a step count, duration or Hs record outside the domain."""

    HS = [1, 3, 1, 1, 1, 3, 1, 1]

    @pytest.mark.parametrize("step", [5e-324, 10**400])
    def test_step_out_of_float_range(self, step):
        with pytest.raises(ValueError, match="step count|time_step_hours"):
            WoWEstimate(operation_duration_hours=2).replay_wow_hours(self.HS, 2.0, step)

    def test_step_count_underflows_to_zero(self):
        wow = WoWEstimate(operation_duration_hours=5e-324)
        with pytest.raises(ValueError, match="step count"):
            wow.replay_wow_hours(self.HS, 2.0, time_step_hours=1e300)

    @pytest.mark.parametrize(
        "value", [float("inf"), float("nan"), True, np.bool_(True), "2", None, 1j, 0, -1]
    )
    def test_duration_refused(self, value):
        with pytest.raises(ValueError, match="operation_duration_hours"):
            WoWEstimate(operation_duration_hours=value)

    @pytest.mark.parametrize("field", ["contingency_factor", "operability_pct"])
    @pytest.mark.parametrize("value", [True, "1.5", None, 1j, float("nan")])
    def test_other_fields_refused(self, field, value):
        with pytest.raises(ValueError, match=field):
            WoWEstimate(**{field: value})

    @pytest.mark.parametrize("value", [True, np.bool_(True), "1", None, 1j])
    def test_limit_and_step_refused(self, value):
        with pytest.raises((TypeError, ValueError), match="hs_limit"):
            WoWEstimate(operation_duration_hours=2).replay_wow_hours(self.HS, value)
        with pytest.raises((TypeError, ValueError), match="time_step_hours"):
            WoWEstimate(operation_duration_hours=2).replay_wow_hours(self.HS, 2.0, value)

    @pytest.mark.parametrize(
        "series",
        [
            bytearray(b"\x01\x01\x01"),
            b"\x01\x01\x01",
            memoryview(b"\x01\x01\x01"),
            "111",
            [True, True, True],
            [1.0, 1j, 1.0],
            np.ma.masked_array([1.0, 9.0, 1.0], mask=[0, 1, 0]),
            np.array([1, 2, 3], dtype="timedelta64[s]"),
            [1.0, None, 1.0],
        ],
    )
    def test_hs_record_refused(self, series):
        with pytest.raises(ValueError, match="Hs"):
            WoWEstimate(operation_duration_hours=1).replay_wow_hours(series, 2.0)

    def test_numpy_integer_inputs(self):
        # Starts 2, 3, 6 are feasible; waits over starts 0..6 sum to 6 steps.
        wow = WoWEstimate(operation_duration_hours=np.int32(2), contingency_factor=np.int64(1))
        hs = np.array(self.HS, dtype=np.int32)
        result = wow.replay_wow_hours(hs, np.int32(2), np.int32(1))
        assert result["base_wow_hours"] == pytest.approx(6 / 7)

    def test_all_nan_record_has_no_window(self):
        with pytest.raises(ValueError, match="window"):
            WoWEstimate(operation_duration_hours=1).replay_wow_hours([np.nan] * 4, 2.0)

    def test_duration_on_a_step_boundary(self):
        # 3 * 0.1 / 0.1 is 3.0000000000000004: three steps, not four.
        wow = WoWEstimate(operation_duration_hours=3 * 0.1, contingency_factor=1)
        assert wow.replay_wow_hours([1, 1, 1, 3], 2.0, 0.1)["base_wow_hours"] == 0
        # Off the boundary the count still rounds up: 2.001 h needs 3 steps.
        wow = WoWEstimate(operation_duration_hours=2.001)
        with pytest.raises(ValueError, match="window"):
            wow.replay_wow_hours([1, 1, 3, 1, 1], 2.0, 1.0)

    def test_hs_on_the_limit_counts(self):
        wow = WoWEstimate(operation_duration_hours=1, contingency_factor=1)
        # 0.1 * 3 is 0.30000000000000004: on the limit, so both samples are calm.
        assert wow.replay_wow_hours([0.1 * 3, 1], 0.3, 1.0)["base_wow_hours"] == 0

    def test_more_steps_than_samples(self):
        with pytest.raises(ValueError, match="window"):
            WoWEstimate(operation_duration_hours=1e300).replay_wow_hours(self.HS, 2.0)

    def test_first_last_and_single_sample(self):
        wow = WoWEstimate(operation_duration_hours=1, contingency_factor=1)
        assert wow.replay_wow_hours([1], 2.0)["base_wow_hours"] == 0
        # Only the last sample is calm: waits 1, 0.
        assert wow.replay_wow_hours([3, 1], 2.0)["base_wow_hours"] == pytest.approx(0.5)
