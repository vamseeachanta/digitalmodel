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

    @pytest.mark.parametrize("pct", [1e-310, 5e-324])
    def test_wow_subnormal_operability_refused(self, pct):
        """#8420: 1e-310 % overflowed to inf; 5e-324 % raised ZeroDivisionError."""
        with pytest.raises(ValueError, match="operability_pct"):
            WoWEstimate(operability_pct=pct).estimate_wow_hours()

    def test_wow_small_operability_stays_finite(self):
        """(1 / 1e-5 - 1) * 72 h = 7,199,928 h at 0.001 % operability."""
        wow = WoWEstimate(operation_duration_hours=72.0, operability_pct=1e-3, contingency_factor=1.0)
        assert wow.estimate_wow_hours()["base_wow_hours"] == pytest.approx(7_199_928.0)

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


class TestScatterOccurrenceValidation:
    """ScatterDiagram refuses occurrence arrays it cannot read safely (#6411).

    Accepted domain: a rectangular [len(hs_bins) x len(tp_bins)] array of
    finite, non-negative real numbers (int, float or NumPy integer/floating
    scalars). None means "use the default synthetic scatter".
    """

    HS = [1.0, 2.0]
    TP = [6.0, 8.0]

    def _sd(self, occ):
        return ScatterDiagram(hs_bins=self.HS, tp_bins=self.TP, occurrences=occ)

    def test_negative_occurrence_refused(self):
        # Issue reproduction: the -3 cancelled an inoperable row.
        with pytest.raises(ValueError, match="non-negative"):
            self._sd([[5.0, 0.0], [-3.0, 0.0]])

    def test_fewer_rows_than_hs_bins_refused(self):
        # Issue reproduction: the missing Hs row was read as zero -> 100 %.
        with pytest.raises(ValueError, match="shape"):
            self._sd([[0.5, 0.5]])

    def test_fewer_columns_than_tp_bins_refused(self):
        with pytest.raises(ValueError, match="shape"):
            self._sd([[0.5], [0.5]])

    def test_more_rows_than_hs_bins_refused(self):
        with pytest.raises(ValueError, match="shape"):
            self._sd([[0.25, 0.25], [0.25, 0.0], [0.25, 0.0]])

    def test_ragged_rows_refused(self):
        with pytest.raises(ValueError, match="shape"):
            self._sd([[0.5], [0.25, 0.25]])

    @pytest.mark.parametrize("bad", [float("nan"), float("inf"), -float("inf")])
    def test_non_finite_refused(self, bad):
        with pytest.raises(ValueError, match="finite"):
            self._sd([[bad, 0.0], [0.0, 0.0]])

    @pytest.mark.parametrize("bad", [True, np.bool_(False), "0.5", None])
    def test_non_numeric_cell_refused(self, bad):
        with pytest.raises(ValueError):
            self._sd([[bad, 0.5], [0.0, 0.5]])

    def test_structured_time_fields_are_not_occurrence_rows(self):
        # .tolist() turns each record into a pair of integer ticks.
        records = np.array([(1, 2), (3, 4)], dtype=[("a", "m8[ns]"), ("b", "M8[ns]")])
        with pytest.raises(ValueError, match="real numbers"):
            self._sd(records)
        sd = ScatterDiagram.model_construct(hs_bins=self.HS, tp_bins=self.TP, occurrences=records)
        with pytest.raises(ValueError, match="real numbers"):
            sd.get_occurrences()

    def test_object_array_preserves_cell_types(self):
        # A numeric object array is valid, but a numeric string is not a count.
        counts = np.array([[np.int32(1), 2], [3, 4]], dtype=object)
        assert self._sd(counts).total_probability_below(1.0) == 0.3
        counts[1, 1] = "4"
        with pytest.raises(ValueError, match="real numbers"):
            self._sd(counts)

    def test_numpy_scalars_and_array_accepted(self):
        sd = self._sd(np.array([[np.int32(1), 0], [0, 3]], dtype=np.int32))
        assert sd.get_occurrences().tolist() == [[1.0, 0.0], [0.0, 3.0]]
        sd = self._sd([[np.float32(0.25), np.int64(0)], [0.25, 0.5]])
        assert sd.get_occurrences().dtype == np.float64

    def test_valid_probabilities_unchanged(self):
        # Hs <= 1.5 keeps the hs=1.0 row only: 0.1 + 0.2 = 0.3 (hand sum).
        sd = self._sd([[0.1, 0.2], [0.3, 0.4]])
        assert sd.total_probability_below(1.5) == pytest.approx(0.3)

    def test_assignment_after_construction_refused_at_use(self):
        sd = self._sd([[0.5, 0.0], [0.5, 0.0]])
        sd.occurrences = [[5.0, 0.0], [-3.0, 0.0]]
        with pytest.raises(ValueError, match="non-negative"):
            OperabilityInput(hs_limit=1.5, scatter=sd).calculate_operability()

    def test_model_construct_bypass_refused_at_use(self):
        sd = ScatterDiagram.model_construct(
            hs_bins=self.HS, tp_bins=self.TP, occurrences=[[0.5, 0.5]]
        )
        with pytest.raises(ValueError, match="shape"):
            sd.total_probability_below(1.5)

    @pytest.mark.parametrize("bad", [[0.5, 0.5], "0.5", 0.5])
    def test_not_two_dimensional_refused(self, bad):
        with pytest.raises(ValueError):
            self._sd(bad)

    def test_int_too_large_for_float_refused_as_value_error(self):
        # 10**400 exceeds the float range (~1.8e308); float() raised
        # OverflowError, which escaped pydantic as a non-ValueError.
        with pytest.raises(ValueError):
            self._sd([[10**400, 0.0], [0.0, 1.0]])
        sd = ScatterDiagram.model_construct(
            hs_bins=self.HS, tp_bins=self.TP, occurrences=[[10**400, 0.0], [0.0, 1.0]]
        )
        with pytest.raises(ValueError, match="finite"):
            sd.get_occurrences()

    @pytest.mark.parametrize(
        "bad", [np.timedelta64(1, "s"), np.timedelta64("NaT"), np.datetime64("2020-01-01")]
    )
    def test_time_scalar_refused_via_model_construct(self, bad):
        # np.timedelta64 subclasses np.signedinteger; it is not a count.
        sd = ScatterDiagram.model_construct(
            hs_bins=self.HS, tp_bins=self.TP, occurrences=[[bad, 0.5], [0.0, 0.5]]
        )
        with pytest.raises(ValueError, match="real numbers"):
            sd.get_occurrences()

    @pytest.mark.parametrize(
        "dtype", ["timedelta64[ns]", "timedelta64[ps]", "timedelta64", "datetime64[ns]"]
    )
    @pytest.mark.parametrize("path", ["constructor", "assignment", "model_construct"])
    def test_time_dtype_array_refused(self, dtype, path):
        # For these dtypes .tolist() gives int ticks, which were read as
        # counts: 0.3 at Hs <= 1 (second reader, round 4, CHANGES 1).
        occ = np.array([[1, 2], [3, 4]], dtype=dtype)
        with pytest.raises(ValueError, match="real numbers"):
            if path == "constructor":
                sd = self._sd(occ)
            elif path == "assignment":
                sd = self._sd([[1.0, 0.0], [0.0, 1.0]])
                sd.occurrences = occ
            else:
                sd = ScatterDiagram.model_construct(
                    hs_bins=self.HS, tp_bins=self.TP, occurrences=occ
                )
            sd.total_probability_below(1.0)

    @pytest.mark.parametrize(
        "bad",
        [b"1", np.timedelta64(1)]
        + [np.timedelta64(5, u) for u in ("ns", "ps", "fs", "as", "Y", "M")]
        + [np.datetime64(5, u) for u in ("ns", "ps", "fs", "as")]
        + [np.datetime64("2020-01-01T00:00:00", "ns")],
    )
    def test_cells_main_accepted_now_refused(self, bad):
        # Main read a bytes cell b"1" and a generic np.timedelta64(1) as 1
        # (second-reader round-3 NOTE 3); neither is a count. Main also read
        # these time cells as their ticks or unit counts: in [[5, 1], [2, 3]]
        # a 5 gave (5 + 1) / (5 + 1 + 2 + 3) = 6/11 = 0.5455 at Hs <= 1.
        with pytest.raises(ValueError):
            self._sd([[bad, 1.0], [2.0, 3.0]])

    @pytest.mark.parametrize("bad", ["0.5", None, True, float("nan"), -1.0])
    def test_bad_cell_by_assignment_refused_at_use(self, bad):
        sd = self._sd([[0.5, 0.0], [0.5, 0.0]])
        sd.occurrences = [[bad, 0.0], [0.5, 0.0]]
        with pytest.raises(ValueError):
            sd.total_probability_below(1.5)

    @pytest.mark.parametrize(
        "rows",
        [
            [{1: 9, 2: 9}, {3: 9, 4: 9}],  # dict rows: keys were read as cells
            [{0.1, 0.2}, {0.3, 0.4}],  # set rows: order is not defined
            [bytearray(b"\x01\x02"), bytearray(b"\x03\x04")],
            {0: [0.1, 0.2], 1: [0.3, 0.4]},  # dict as the outer container
        ],
    )
    def test_unordered_or_byte_rows_refused(self, rows):
        # Set, dict and bytes-like rows are refused (second-reader round-2
        # NOTE 1); the previous head read dict keys as cells on assignment.
        sd = self._sd([[0.5, 0.0], [0.5, 0.0]])
        sd.occurrences = rows
        with pytest.raises(ValueError, match="2D array"):
            sd.total_probability_below(1.5)
        sd = ScatterDiagram.model_construct(
            hs_bins=self.HS, tp_bins=self.TP, occurrences=rows
        )
        with pytest.raises(ValueError, match="2D array"):
            sd.get_occurrences()

    def test_zero_d_array_row_refused_as_value_error(self):
        # Iterating a 0-d array raised TypeError (round-2 NOTE 3).
        with pytest.raises(ValueError, match="2D array"):
            self._sd([np.array(0.5), np.array(0.5)])

    def test_range_int32_and_series_rows_accepted(self):
        sd = self._sd([range(0, 2), np.array([1, 2], dtype=np.int32)])
        # Hs <= 1.5 keeps the first row: (0 + 1) / (0 + 1 + 1 + 2) = 0.25.
        assert sd.total_probability_below(1.5) == pytest.approx(0.25)
        pd = pytest.importorskip("pandas")
        df = pd.DataFrame([[0.1, 0.2], [0.3, 0.4]])
        sd = self._sd([df.iloc[0], df.iloc[1]])
        # (0.1 + 0.2) / 1.0 = 0.3, as before this check.
        assert sd.total_probability_below(1.5) == pytest.approx(0.3)

    def test_explicit_none_uses_default_scatter(self):
        sd = ScatterDiagram(occurrences=None)
        assert sd.get_occurrences().shape == (len(sd.hs_bins), len(sd.tp_bins))
