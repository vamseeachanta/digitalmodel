"""Tests for operability calculator and weather window analysis."""
from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.go_no_go import (
    CriterionState,
    DecisionState,
    evaluate_go_no_go,
)
from digitalmodel.marine_ops.installation.operability import (
    compute_operability,
    hs_limit_for_criterion,
    weather_window_operability,
)
from digitalmodel.marine_ops.installation.models import (
    CraneCurve,
    InstallationCriteria,
    OperabilityResult,
)


class TestHsLimitForCriterion:
    """Binary search for Hs limit."""

    def test_always_feasible(self, vessel):
        """If criterion is always within allowable, return max Hs."""
        result = hs_limit_for_criterion(
            vessel, 0.0,
            criterion_fn=lambda hs: 0.0,  # Always zero
            allowable=10.0,
        )
        assert result > 0

    def test_never_feasible(self, vessel):
        """If criterion is never within allowable, return 0."""
        result = hs_limit_for_criterion(
            vessel, 0.0,
            criterion_fn=lambda hs: 100.0,  # Always exceeds
            allowable=1.0,
        )
        assert result == pytest.approx(0.0)

    def test_linear_criterion(self, vessel):
        """Linear response: response = 2 * Hs. Allowable = 3.0 → Hs_limit ≈ 1.5."""
        result = hs_limit_for_criterion(
            vessel, 0.0,
            criterion_fn=lambda hs: 2.0 * hs,
            allowable=3.0,
            hs_range=np.arange(0.1, 5.05, 0.1),
        )
        assert result == pytest.approx(1.5, abs=0.1)


class TestComputeOperability:
    """Operability assessment for vessel/structure pair."""

    def test_returns_operability_result(self, vessel, structure, criteria, tp_range):
        result = compute_operability(vessel, structure, criteria, tp_range)
        assert isinstance(result, OperabilityResult)

    def test_hs_limit_positive(self, vessel, structure, criteria, tp_range):
        result = compute_operability(vessel, structure, criteria, tp_range)
        assert result.hs_limit_m > 0

    def test_governing_criterion_is_valid(self, vessel, structure, criteria, tp_range):
        result = compute_operability(vessel, structure, criteria, tp_range)
        assert result.governing_criterion in ("crane_tip_heave", "crane_tip_velocity")

    def test_stricter_criteria_lowers_hs_limit(self, vessel, structure, tp_range):
        relaxed = InstallationCriteria(max_crane_tip_heave_m=5.0, max_crane_tip_velocity_m_s=2.0)
        strict = InstallationCriteria(max_crane_tip_heave_m=0.5, max_crane_tip_velocity_m_s=0.1)
        r_relaxed = compute_operability(vessel, structure, relaxed, tp_range)
        r_strict = compute_operability(vessel, structure, strict, tp_range)
        assert r_strict.hs_limit_m <= r_relaxed.hs_limit_m

    def test_details_contain_breakdown(self, vessel, structure, criteria, tp_range):
        result = compute_operability(vessel, structure, criteria, tp_range)
        assert "hs_limits_heave" in result.details
        assert "hs_limits_velocity" in result.details
        assert "tp_range_s" in result.details


class TestWeatherWindowOperability:
    """Operability percentage from scatter diagram."""

    def test_weighted_availability_at_wave_limit(self, wave_limit_case):
        envelope, hs_m, tp_s, counts = wave_limit_case
        # At 6 s, two observations at 1 m count and one at 1.5 m exceeds the limit.
        # At 8 s, one at 2 m counts. By hand, (2 + 1) / 4 = 75%.
        assert counts.sum() == 4
        assert weather_window_operability(envelope, hs_m, tp_s, counts) == 75.0

    @pytest.mark.parametrize(
        "radius_m, expected_state, expected_failures",
        [
            (10.0, DecisionState.MARGINAL, []),
            (20.0, DecisionState.NO_GO, ["Crane dynamic capacity utilisation (SZ)"]),
        ],
    )
    def test_crane_overload_vetoes_lift_at_wave_limit(
        self, wave_limit_case, radius_m, expected_state, expected_failures
    ):
        envelope, hs_m, _, _ = wave_limit_case
        # At the 6 s wave limit the weather gives a warning. The dynamic load
        # of 40 × 1.6 = 64 t exceeds only the 20 m rating from test_models.py.
        curve = CraneCurve(
            radii_m=np.array([10.0, 20.0]),
            capacities_te=np.array([100.0, 60.0]),
            max_hook_load_te=100.0,
        )
        decision = evaluate_go_no_go(
            "Synthetic lift",
            {"weight_check": {"grand_total_kg": 40_000.0},
             "pipe_properties": {"od_m": .3, "bend_radius_m": 1.5}},
            sling_static_load_te=40.0,
            conditions={"hs_m": hs_m[0]},
            splash_zone_hs_limit_m=envelope.tp_limits_s[0],
            sz_crane_swl_te=curve.capacity_at_radius(radius_m),
            dz_crane_swl_te=100.0,
            dynamic_factor=1.6,
            daf_min=1.6,
            sling_mbl_te=400.0,
        )
        assert decision.overall_state is expected_state
        failures = [c.name for c in decision.criteria if c.state is CriterionState.FAIL]
        assert failures == expected_failures

    def test_all_operable_gives_100(self, vessel, structure, tp_range, scatter_diagram):
        hs, tp, counts = scatter_diagram
        # Use very relaxed criteria so everything passes
        criteria = InstallationCriteria(max_crane_tip_heave_m=100.0, max_crane_tip_velocity_m_s=100.0)
        op = compute_operability(vessel, structure, criteria, tp_range)
        # Override Hs limit to very large
        op_modified = OperabilityResult(
            hs_limit_m=99.0,
            tp_limits_s=np.full_like(tp_range, 99.0),
            governing_criterion="crane_tip_heave",
            operability_pct=0.0,
            details={"tp_range_s": tp_range},
        )
        pct = weather_window_operability(op_modified, hs, tp, counts)
        assert pct == pytest.approx(100.0, abs=0.1)

    def test_none_operable_gives_zero(self, tp_range, scatter_diagram):
        hs, tp, counts = scatter_diagram
        # Hs limit of 0 — nothing passes
        op = OperabilityResult(
            hs_limit_m=0.0,
            tp_limits_s=np.full_like(tp_range, 0.0),
            governing_criterion="crane_tip_heave",
            operability_pct=0.0,
            details={"tp_range_s": tp_range},
        )
        pct = weather_window_operability(op, hs, tp, counts)
        assert pct == pytest.approx(0.0)

    def test_partial_operability(self, tp_range, scatter_diagram):
        hs, tp, counts = scatter_diagram
        # Hs limit of 1.5m — some bins pass, some don't
        op = OperabilityResult(
            hs_limit_m=1.5,
            tp_limits_s=np.full_like(tp_range, 1.5),
            governing_criterion="crane_tip_heave",
            operability_pct=0.0,
            details={"tp_range_s": tp_range},
        )
        pct = weather_window_operability(op, hs, tp, counts)
        assert 0.0 < pct < 100.0

    def test_empty_scatter_gives_zero(self, tp_range):
        hs = np.array([1.0, 2.0])
        tp = np.array([6.0, 8.0])
        counts = np.zeros((2, 2))
        op = OperabilityResult(
            hs_limit_m=5.0,
            tp_limits_s=np.full_like(tp_range, 5.0),
            governing_criterion="crane_tip_heave",
            operability_pct=0.0,
            details={"tp_range_s": tp_range},
        )
        pct = weather_window_operability(op, hs, tp, counts)
        assert pct == pytest.approx(0.0)


class TestWeatherWindowCountValidation:
    """Occurrence counts are finite, non-negative and match the bins (#6013)."""

    @staticmethod
    def _limit_2m() -> OperabilityResult:
        return OperabilityResult(
            hs_limit_m=2.0,
            tp_limits_s=np.array([2.0]),
            governing_criterion="crane_tip_heave",
            operability_pct=0.0,
            details={},
        )

    def test_nan_count_is_refused(self):
        counts = np.array([[10.0, np.nan], [5.0, 10.0]])
        with pytest.raises(ValueError, match="finite"):
            weather_window_operability(
                self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
            )

    def test_inf_count_is_refused(self):
        counts = np.array([[10.0, np.inf], [5.0, 10.0]])
        with pytest.raises(ValueError, match="finite"):
            weather_window_operability(
                self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
            )

    def test_negative_count_is_refused(self):
        # Without the check the -5 cancels the 3 m row: 20 / 20 = 100 %.
        counts = np.array([[10, 10], [-5, 5]])
        with pytest.raises(ValueError, match="non-negative"):
            weather_window_operability(
                self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
            )

    @pytest.mark.parametrize("shape", [(2, 3), (3, 2), (4,), (0, 0)])
    def test_count_shape_must_match_bins(self, shape):
        counts = np.ones(shape)
        with pytest.raises(ValueError, match="shape"):
            weather_window_operability(
                self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
            )

    @pytest.mark.parametrize("dtype", [np.int32, np.int64, np.float32])
    def test_numpy_count_dtypes_accepted(self, dtype):
        # 1 m row operable, 3 m row not: 20 / 30 = 66.67 %.
        counts = np.array([[10, 10], [5, 5]], dtype=dtype)
        pct = weather_window_operability(
            self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
        )
        assert pct == pytest.approx(200.0 / 3.0)

    def test_nested_list_counts_accepted(self):
        pct = weather_window_operability(
            self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), [[10, 10], [5, 5]]
        )
        assert pct == pytest.approx(200.0 / 3.0)

    def test_masked_count_is_refused(self):
        # asarray drops the mask: the hidden 9999 would give
        # 100 * 9999 / 10009 = 99.90 % although all ten known counts fail.
        counts = np.ma.array([[9999, 0], [5, 5]], mask=[[1, 0], [0, 0]])
        with pytest.raises(ValueError, match="masked"):
            weather_window_operability(
                self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
            )

    def test_masked_array_without_active_mask_is_accepted(self):
        counts = np.ma.array([[10, 10], [5, 5]], mask=False)
        pct = weather_window_operability(
            self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
        )
        assert pct == pytest.approx(200.0 / 3.0)

    @pytest.mark.parametrize(
        "counts",
        [
            np.array([[complex(10, np.nan), 10], [0, 0]]),
            np.array([[10 + 0j, 10], [5, 5]]),
            [[complex(10, np.nan), 10], [0, 0]],
        ],
    )
    def test_complex_count_is_refused(self, counts):
        # The complex-to-real cast drops the imaginary NaN: 20 / 20 = 100 %.
        with pytest.raises(ValueError, match="real"):
            weather_window_operability(
                self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
            )

    @pytest.mark.parametrize(
        "counts",
        [
            [[10, None], [5, None]],  # a fully missing column
            np.array([["10", "10"], ["5", "5"]]),
            np.array([[True, False], [True, True]]),
        ],
    )
    def test_non_numeric_count_is_refused(self, counts):
        with pytest.raises(ValueError, match="real"):
            weather_window_operability(
                self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
            )

    def test_nan_column_is_refused(self):
        counts = np.array([[10.0, np.nan], [5.0, np.nan]])
        with pytest.raises(ValueError, match="finite"):
            weather_window_operability(
                self._limit_2m(), np.array([1.0, 3.0]), np.array([6.0, 8.0]), counts
            )


class TestWeatherWindowAllOperableEndpoint:
    """Fractional weights must not push workability past 100 % (#6409)."""

    @staticmethod
    def _hs_limit(hs_m: float) -> OperabilityResult:
        return OperabilityResult(hs_m, np.array([]), "given", 0.0, {})

    def test_default_scatter_all_operable_is_exactly_100(self):
        from digitalmodel.orcaflex.weather_window import ScatterDiagram

        sd = ScatterDiagram()  # largest Hs bin is 6.0 m, inside a 6.0 m limit
        pct = weather_window_operability(
            self._hs_limit(6.0),
            np.array(sd.hs_bins, float),
            np.array(sd.tp_bins, float),
            sd.get_occurrences(),
        )
        assert pct == 100.0

    def test_small_fractional_scatter_all_operable_is_exactly_100(self):
        # Summed column by column, (0.1 + 0.3) + 0.7 + 0.1 rounds above
        # np.sum of the same four weights, so the raw ratio is 100.00000000000001.
        counts = np.array([[0.1, 0.7], [0.3, 0.1]])
        pct = weather_window_operability(
            self._hs_limit(2.0), np.array([1.0, 2.0]), np.array([6.0, 8.0]), counts
        )
        assert pct == 100.0

    def test_zero_weight_above_limit_still_all_operable(self):
        # The bin above the limit holds no weight, so every observation counts.
        counts = np.array([[0.1, 0.7], [0.3, 0.1], [0.0, 0.0]])
        pct = weather_window_operability(
            self._hs_limit(2.0), np.array([1.0, 2.0, 3.0]), np.array([6.0, 8.0]), counts
        )
        assert pct == 100.0

    def test_tiny_inoperable_weight_stays_within_100(self):
        # 1e-18 of the weight is above the limit: the result is just under
        # 100 % in exact arithmetic and must not round above it.
        counts = np.array([[0.1, 0.7], [0.3, 0.1], [1e-18, 0.0]])
        pct = weather_window_operability(
            self._hs_limit(2.0), np.array([1.0, 2.0, 3.0]), np.array([6.0, 8.0]), counts
        )
        assert 0.0 <= pct <= 100.0


    # Very large weights (#6562 after-merge read): 100 * operable and the
    # sums overflowed to inf, and min(100.0, inf or nan) read as 100 %.
    @pytest.mark.parametrize(
        "counts, limit_m, expected",
        [
            ([[1e307], [1e307]], 1.0, 50.0),
            ([[9e306], [1e306]], 1.0, 90.0),
            ([[1.8e306], [1.8e306]], 1.0, 50.0),
            ([[1e308], [1e308], [1e308], [1e308]], 2.0, 50.0),
            ([[1.7976931348623157e308], [1.7976931348623157e308]], 1.0, 50.0),
            ([[5e-324], [5e-324]], 1.0, 50.0),  # subnormal weights
            ([[1e-310], [3e-310]], 1.0, 25.0),
        ],
    )
    def test_extreme_magnitude_weights_give_true_share(self, counts, limit_m, expected):
        hs = np.arange(1.0, len(counts) + 1.0)
        pct = weather_window_operability(
            self._hs_limit(limit_m), hs, np.array([6.0]), np.array(counts)
        )
        assert np.isfinite(pct)
        assert pct == pytest.approx(expected, rel=1e-14)
        assert pct <= 100.0

    def test_overflow_is_raised_not_reported_as_100(self, monkeypatch):
        # Without the power-of-two scaling the sums overflow; the guard must
        # raise instead of letting min(100.0, inf or nan) return 100 %.
        monkeypatch.setattr(np, "ldexp", lambda x, e: x)
        with np.errstate(all="ignore"), pytest.raises(ArithmeticError):
            weather_window_operability(
                self._hs_limit(1.0), np.array([1.0, 2.0]), np.array([6.0]),
                np.array([[1e307], [1e307]]),
            )

    def test_huge_all_operable_still_exactly_100(self):
        counts = np.array([[1e308, 1e308], [1e308, 1e308]])
        pct = weather_window_operability(
            self._hs_limit(2.0), np.array([1.0, 2.0]), np.array([6.0, 8.0]), counts
        )
        assert pct == 100.0

    @pytest.mark.parametrize("dtype", [np.int64, np.int32, np.uint8, np.uint64, np.float32])
    def test_hand_case_20_of_25_any_dtype(self, dtype):
        # Hs rows 1, 2, 3 m; limit 2.0 m keeps rows 1-2: (10+5+3+2)/25 = 80 %.
        counts = np.array([[10, 5], [3, 2], [1, 4]], dtype=dtype)
        pct = weather_window_operability(
            self._hs_limit(np.int64(2)), np.array([1, 2, 3]), np.array([6, 8]), counts
        )
        assert pct == 80.0

    def test_uint64_counts_near_type_max(self):
        big = np.iinfo(np.uint64).max
        counts = np.array([[big], [big]], dtype=np.uint64)
        pct = weather_window_operability(
            self._hs_limit(1.0), np.array([1.0, 2.0]), np.array([6.0]), counts
        )
        assert pct == 50.0

    def test_nan_count_still_refused(self):
        with pytest.raises(ValueError):
            weather_window_operability(
                self._hs_limit(1.0), np.array([1.0, 2.0]), np.array([6.0]),
                np.array([[1e307], [np.nan]]),
            )

    def test_missing_tp_column_still_refused(self):
        with pytest.raises(ValueError):
            weather_window_operability(
                self._hs_limit(1.0), np.array([1.0, 2.0]), np.array([6.0, 8.0]),
                np.array([[1e307], [1e307]]),
            )


class TestWeatherWindowLimitAndBinValidation:
    """Hs limit, Tp-limit curve and bin centres are finite real numbers (#6412)."""

    COUNTS = np.array([[12.0, 3.0], [1.0, 7.0]])

    @staticmethod
    def _flat(hs_limit) -> OperabilityResult:
        return OperabilityResult(hs_limit, np.array([]), "g", 0.0, {})

    @staticmethod
    def _curve(hs_curve, tp_curve=(5.0, 10.0)) -> OperabilityResult:
        return OperabilityResult(
            1.5, np.array(hs_curve), "g", 0.0, {"tp_range_s": np.array(tp_curve)}
        )

    @pytest.mark.parametrize(
        "hs_limit",
        [
            np.nan, np.inf, None, True, np.bool_(False), "1.5", np.float32(np.nan),
            np.timedelta64(100, "s"),  # a NumPy integer subclass, but a duration
        ],
    )
    def test_bad_hs_limit_is_refused(self, hs_limit):
        # A NaN limit made every comparison false and returned 0 %.
        with pytest.raises(ValueError, match="hs_limit_m"):
            weather_window_operability(
                self._flat(hs_limit), np.array([1.0, 2.0]), np.array([6.0, 8.0]), self.COUNTS
            )

    @pytest.mark.parametrize("hs_curve", [[1.5, np.nan], [np.inf, 1.5], [True, False]])
    def test_bad_hs_limit_curve_is_refused(self, hs_curve):
        with pytest.raises(ValueError, match="tp_limits_s"):
            weather_window_operability(
                self._curve(hs_curve), np.array([1.0, 2.0]), np.array([6.0, 8.0]), self.COUNTS
            )

    def test_missing_tp_curve_is_refused(self):
        # details["tp_range_s"] = None is missing data, not an empty curve.
        result = OperabilityResult(1.5, np.array([1.5, 1.5]), "g", 0.0, {"tp_range_s": None})
        with pytest.raises(ValueError, match="tp_range_s"):
            weather_window_operability(
                result, np.array([1.0, 2.0]), np.array([6.0, 8.0]), self.COUNTS
            )

    def test_missing_details_is_refused(self):
        result = OperabilityResult(1.5, np.array([]), "g", 0.0, None)
        with pytest.raises(ValueError, match="details"):
            weather_window_operability(
                result, np.array([1.0, 2.0]), np.array([6.0, 8.0]), self.COUNTS
            )

    def test_bad_tp_curve_is_refused(self):
        with pytest.raises(ValueError, match="tp_range_s"):
            weather_window_operability(
                self._curve([1.5, 1.5], [5.0, np.nan]),
                np.array([1.0, 2.0]), np.array([6.0, 8.0]), self.COUNTS,
            )

    @pytest.mark.parametrize(
        "hs_bins",
        [
            np.array([1.0, np.nan]),
            np.array([1.0, np.inf]),
            [1.0, None],
            np.array([True, False]),
            np.array(["1.0", "2.0"]),
            np.array([[1.0, 2.0]]),
        ],
    )
    def test_bad_hs_bin_centre_is_refused(self, hs_bins):
        # A NaN bin is never counted as operable but stays in the total, so
        # [1, NaN] at a 1.5 m limit returned 15 / 23 = 65.2 % for an unknown row.
        with pytest.raises(ValueError, match="scatter_hs"):
            weather_window_operability(
                self._flat(1.5), hs_bins, np.array([6.0, 8.0]), self.COUNTS
            )

    @pytest.mark.parametrize("tp_bins", [np.array([6.0, np.nan]), np.array([6.0, -np.inf])])
    def test_bad_tp_bin_centre_is_refused(self, tp_bins):
        with pytest.raises(ValueError, match="scatter_tp"):
            weather_window_operability(
                self._curve([1.5, 1.5]), np.array([1.0, 2.0]), tp_bins, self.COUNTS
            )

    @pytest.mark.parametrize("hs_limit", [1.5, np.float32(1.5), np.int32(1), 2])
    def test_numpy_scalar_limit_accepted(self, hs_limit):
        # By hand: a 2 m limit passes both rows (100 %); a 1 m or 1.5 m limit
        # passes only the 1 m row, 12 + 3 = 15 of 23 = 65.2 %.
        pct = weather_window_operability(
            self._flat(hs_limit), np.array([1, 2], dtype=np.int32), np.array([6.0, 8.0]),
            self.COUNTS,
        )
        expected = 100.0 if float(hs_limit) >= 2.0 else 100.0 * 15.0 / 23.0
        assert pct == pytest.approx(expected)


class TestWeatherWindowMaskedAndOrderedCurve:
    """Masked bins or curve nodes and a descending Tp curve are refused (#6563 read)."""

    COUNTS = np.array([[12.0, 3.0], [1.0, 7.0]])  # total 23
    HS = np.array([1.0, 2.0])
    TP = np.array([6.0, 8.0])

    @staticmethod
    def _flat(hs_limit=1.5) -> OperabilityResult:
        return OperabilityResult(hs_limit, np.array([]), "g", 0.0, {})

    def test_masked_curve_node_is_refused(self):
        # The fill 9.96921e36 under the mask set the limit near 1e36 m at both
        # Tp bins, so 23 / 23 passed and the result was 100 % for an unknown limit.
        result = OperabilityResult(
            1.5,
            np.ma.array([1.5, 9.96921e36], mask=[False, True]),
            "g", 0.0, {"tp_range_s": np.array([5.0, 10.0])},
        )
        with pytest.raises(ValueError, match="tp_limits_s.*masked"):
            weather_window_operability(result, self.HS, self.TP, self.COUNTS)

    def test_masked_tp_curve_node_is_refused(self):
        result = OperabilityResult(
            1.5, np.array([1.5, 1.5]), "g", 0.0,
            {"tp_range_s": np.ma.array([5.0, 10.0], mask=[False, True])},
        )
        with pytest.raises(ValueError, match="tp_range_s.*masked"):
            weather_window_operability(result, self.HS, self.TP, self.COUNTS)

    @pytest.mark.parametrize("fill", [0.0, 9.97e36])
    def test_masked_hs_bin_is_refused(self, fill):
        # A 0.0 placeholder passed the 1.5 m limit (100 %); a 9.97e36 fill
        # failed it but stayed in the total (15 / 23 = 65.2 %).
        hs = np.ma.array([1.0, fill], mask=[False, True])
        with pytest.raises(ValueError, match="scatter_hs.*masked"):
            weather_window_operability(self._flat(), hs, self.TP, self.COUNTS)

    def test_masked_tp_bin_is_refused(self):
        # The fill lay past the curve end and took the end limit (2.0 m), 95.7 %.
        result = OperabilityResult(
            1.5, np.array([1.0, 2.0]), "g", 0.0, {"tp_range_s": np.array([5.0, 10.0])}
        )
        tp = np.ma.array([6.0, 9.97e36], mask=[False, True])
        with pytest.raises(ValueError, match="scatter_tp.*masked"):
            weather_window_operability(result, self.HS, tp, self.COUNTS)

    def test_masked_array_without_masked_entries_is_accepted(self):
        # By hand: a 1.5 m limit passes the 1 m row only, 12 + 3 = 15 / 23.
        hs = np.ma.array([1, 2], mask=[False, False], dtype=np.int64)
        pct = weather_window_operability(self._flat(np.int32(1)), hs, self.TP, self.COUNTS)
        assert pct == pytest.approx(100.0 * 15.0 / 23.0)

    @pytest.mark.parametrize(
        "tp_curve, hs_curve",
        [([12.0, 8.0, 4.0], [1.0, 2.0, 3.0]), ([4.0, 8.0, 8.0], [3.0, 2.0, 1.0])],
    )
    def test_tp_curve_not_strictly_ascending_is_refused(self, tp_curve, hs_curve):
        # np.interp(t, [12, 8, 4], [1, 2, 3]) returned 3.0 at 6 s and 10 s,
        # so 23 / 23 passed (100 %) instead of 16 / 23 = 69.6 %.
        result = OperabilityResult(
            1.0, np.array(hs_curve), "g", 0.0, {"tp_range_s": np.array(tp_curve)}
        )
        with pytest.raises(ValueError, match="ascending"):
            weather_window_operability(result, self.HS, np.array([6.0, 10.0]), self.COUNTS)

    @pytest.mark.parametrize("dtype", [np.float64, np.int64, np.int32])
    def test_ascending_tp_curve_hand_value(self, dtype):
        # Limits 2.5 m at 6 s and 1.5 m at 10 s: 6 s column passes both rows
        # (12 + 1 = 13), 10 s column the 1 m row only (3): 16 / 23 = 69.565 %.
        result = OperabilityResult(
            1.0, np.array([3.0, 2.0, 1.0]), "g", 0.0,
            {"tp_range_s": np.array([4, 8, 12], dtype=dtype)},
        )
        pct = weather_window_operability(result, self.HS, np.array([6.0, 10.0]), self.COUNTS)
        assert pct == pytest.approx(100.0 * 16.0 / 23.0)
        assert pct == pytest.approx(69.565, abs=1e-3)

    def test_single_node_curve_is_accepted(self):
        # A single node establishes the limit only at its assessed period.
        result = OperabilityResult(
            1.0, np.array([1.5]), "g", 0.0, {"tp_range_s": np.array([8.0])}
        )
        with pytest.raises(ValueError, match="outside"):
            weather_window_operability(result, self.HS, self.TP, self.COUNTS)
        pct = weather_window_operability(result, self.HS, [8.0], self.COUNTS.sum(axis=1, keepdims=True))
        assert pct == pytest.approx(100.0 * 15.0 / 23.0)
