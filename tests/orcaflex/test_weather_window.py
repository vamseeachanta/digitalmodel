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
        """Waits to the next feasible start, censored tail charged its lower bound."""
        wow = WoWEstimate(operation_duration_hours=6, contingency_factor=1, operability_pct=50)
        # Feasible starts 0, 1, 9, 10. Starts 2..8 wait 7..1 steps = 28.
        # Start 11 is censored; its one remaining sample is calm, so its
        # lower-bound wait is 0. Mean over 12 starts: 28 * 3 / 12 = 7.0 h.
        hs = [1, 1, 1] + [3] * 6 + [1, 1, 1]
        result = wow.replay_wow_hours(hs, hs_limit=1, time_step_hours=3)
        assert result["base_wow_hours"] == pytest.approx(28 * 3 / 12)
        assert result["censored_starts"] == 1
        assert wow.screening_wow_hours()["base_wow_hours"] == 6

    def test_replay_no_complete_window(self):
        with pytest.raises(ValueError, match="window"):
            WoWEstimate(operation_duration_hours=2).replay_wow_hours(
                [1, np.nan, 1], hs_limit=1, time_step_hours=1
            )

    def test_replay_first_window_and_censored_tail(self):
        # Two full samples required. Only index 2 works, so waits are 2, 1, 0;
        # starts 3, 4, 5 wait at least 3, 2, 1 h to the record end. 9 / 6 h.
        wow = WoWEstimate(operation_duration_hours=1.5, contingency_factor=1.5)
        result = wow.replay_wow_hours([1.1, np.nan, 0.9, 1, 2, 2], hs_limit=1)
        assert result == {
            "base_wow_hours": 1.5,
            "design_wow_hours": 2.25,
            "total_operation_hours": 3.75,
            "total_operation_days": 3.75 / 24,
            "censored_starts": 3,
            "censored_share": 0.5,
        }

    ISSUE_6410_HS = [1, 1, 1, 1, 3, 3, 3, 3, 3, 3, 1, 1, 3, 3]

    def test_replay_issue_6410_longer_operation_never_shorter_wait(self):
        # 2 h: feasible 0, 1, 2, 10; waits 0,0,0,7..1,0 = 28, censored 3+2+1.
        # 4 h: feasible 0 only; waits 0 then 13..1 = 91. Both over 14 starts.
        replay = lambda d: WoWEstimate(operation_duration_hours=d).replay_wow_hours(
            self.ISSUE_6410_HS, 1.5, 1.0
        )["base_wow_hours"]
        assert replay(2) == pytest.approx(34 / 14)
        assert replay(4) == pytest.approx(91 / 14)

    def test_replay_wait_monotone_in_duration_and_limit(self):
        # Seeded storm-clustered record; the old estimator breaks on it.
        rng = np.random.default_rng(1)
        hs = np.convolve(rng.gamma(2.0, 0.6, 240), np.ones(6) / 6, "same")
        waits = [
            [WoWEstimate(operation_duration_hours=d).replay_wow_hours(hs, lim)["base_wow_hours"]
             for d in (1, 2, 3, 6, 9, 12)]
            for lim in (1.0, 1.25, 1.5, 2.0)
        ]
        for row in waits:
            assert row == sorted(row)
        for col in zip(*waits):
            assert list(col) == sorted(col, reverse=True)

    def test_replay_accepts_numpy_integers(self):
        hs = np.array(self.ISSUE_6410_HS, dtype=np.int32)
        result = WoWEstimate(operation_duration_hours=np.int32(2)).replay_wow_hours(
            hs, np.int32(2), np.int64(1)
        )
        assert result["base_wow_hours"] == pytest.approx(34 / 14)

    def test_replay_all_nan_series_has_no_window(self):
        with pytest.raises(ValueError, match="window"):
            WoWEstimate(operation_duration_hours=1).replay_wow_hours([np.nan] * 4, 1)

    @pytest.mark.parametrize(
        "series",
        [
            [True, False],
            ["1", "2"],
            [1, None],
            np.array([True]),
            np.array([1, 2], dtype="timedelta64[h]"),
            np.array(["2020-01-01", "2020-01-02"], dtype="datetime64[D]"),
            np.array([1 + 2j, 1 + 0j]),
        ],
    )
    def test_replay_refuses_non_numeric_heights(self, series):
        with pytest.raises(ValueError, match="Hs"):
            WoWEstimate(operation_duration_hours=1).replay_wow_hours(series, hs_limit=1)

    @pytest.mark.parametrize(
        "value",
        [
            True,
            np.bool_(True),
            "1",
            None,
            np.timedelta64(2, "h"),
            np.datetime64("NaT"),
            1 + 0j,
            np.array([2.0]),
            pytest.param(10**400, id="1e400-int"),
        ],
    )
    def test_replay_refuses_non_numeric_limit_or_step(self, value):
        # np.timedelta64 subclasses np.signedinteger; it raised a NumPy
        # UFuncTypeError before validate.positive refused it.
        with pytest.raises(ValueError, match="hs_limit"):
            WoWEstimate().replay_wow_hours([1], hs_limit=value)
        with pytest.raises(ValueError, match="time_step_hours"):
            WoWEstimate().replay_wow_hours([1], hs_limit=1, time_step_hours=value)

    @pytest.mark.parametrize("value", [np.int32(2), np.float32(2), np.array(2.0)])
    def test_replay_reads_numpy_scalar_limit_as_float(self, value):
        # [1,3,1,1,1,3,1,1], 2 h job, limit 2: waits 2,1,0,0,2,1,0,0 = 6; 6/8.
        result = WoWEstimate(operation_duration_hours=2).replay_wow_hours(
            [1, 3, 1, 1, 1, 3, 1, 1], hs_limit=value
        )
        assert result["base_wow_hours"] == pytest.approx(0.75)

    @pytest.mark.parametrize(
        "series, duration",
        [([1.0] * 100, 72), ([1.0] * 8760, 72), ([2.0] * 4, 2), ([1.0] * 8, 2)],
    )
    def test_replay_calm_record_has_no_wait(self, series, duration):
        # Hs at or below the limit throughout (2.0 is the inclusive limit):
        # every start can begin at once, so the lower-bound wait is 0.
        result = WoWEstimate(operation_duration_hours=duration).replay_wow_hours(series, 2.0)
        assert result["base_wow_hours"] == 0
        assert result["design_wow_hours"] == 0
        assert result["censored_starts"] == duration - 1

    def test_replay_censored_wait_is_lower_bound_for_any_continuation(self):
        # Extending the record can only lengthen the mean over the same starts.
        rng = np.random.default_rng(7)
        for _ in range(200):
            n = int(rng.integers(4, 30))
            hs = list(rng.choice([1.0, 3.0, np.nan], n, p=[0.6, 0.3, 0.1]))
            ext = list(rng.choice([1.0, 3.0], int(rng.integers(1, 12))))
            for dur in (1, 2, 3, 5):
                wow = WoWEstimate(operation_duration_hours=dur)
                try:
                    short = wow.replay_wow_hours(hs, 2.0)["base_wow_hours"]
                except ValueError:
                    continue
                full = hs + ext + [1.0] * dur  # a window always exists at the end
                waits = _wait_steps(full, 2.0, dur, n)
                assert short <= sum(waits) / n + 1e-12, (hs, ext, dur)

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


def _wait_steps(hs, limit, steps, n_starts):
    """Brute-force wait, in steps, from each of the first starts to the next full window."""
    ok = [t + steps <= len(hs) and all(h <= limit for h in hs[t:t + steps])
          for t in range(len(hs))]
    return [next(s for s in range(t, len(hs)) if ok[s]) - t for t in range(n_starts)]
