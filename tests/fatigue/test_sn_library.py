"""Tests for sn_library — 221 S-N curves from 17 international standards."""

import math

import numpy as np
import pytest

from digitalmodel.fatigue.sn_library import (
    get_catalog,
    get_library_curve,
    search_curves,
    list_standards,
    curve_count,
    summary_table,
    SNCurveRecord,
)


class TestSNLibraryCatalog:
    """Test the catalogue and registry functions."""

    def test_total_curve_count_is_224(self):
        """The library must expose exactly 224 S-N curves (API WJ #4265, X and X' #6021)."""
        assert curve_count() == 224

    def test_17_standards_present(self):
        """All 17 international standards must be represented."""
        stds = list_standards()
        assert len(stds) == 17
        # Spot-check a few
        assert "DNV-RP-C203" in stds
        assert "API RP 2A" in stds
        assert "IIW" in stds
        assert "Eurocode 3" in stds
        assert "JIS B 8266" in stds

    def test_catalog_filter_by_standard(self):
        """Filter should return only curves from the requested standard."""
        cat = get_catalog()
        dnv = cat.filter(standard="DNV-RP-C203")
        # DNV: 14 classes × 3 envs = 42
        assert len(dnv) == 42
        for c in dnv:
            assert c.standard == "DNV-RP-C203"

    def test_catalog_filter_by_environment(self):
        """Filter by environment returns only matching curves."""
        cat = get_catalog()
        air = cat.filter(environment="air")
        assert all(c.environment == "air" for c in air)
        assert len(air) > 100  # most standards have air curves

    def test_catalog_filter_by_class(self):
        """Filter by curve class works across standards."""
        cat = get_catalog()
        d_curves = cat.filter(curve_class="D")
        # D class exists in DNV, BS 7608, PD 5500, AWS, etc.
        assert len(d_curves) >= 4


class TestSNLibraryLookup:
    """Test individual curve lookup."""

    def test_get_dnv_d_air(self):
        """Look up DNV D-curve in air — verify slope and intercept."""
        curve = get_library_curve("DNV-RP-C203:D:air")
        assert curve.standard == "DNV-RP-C203"
        assert curve.curve_class == "D"
        assert curve.m1 == 3.0
        assert abs(curve.log_a1 - 12.164) < 0.001

    def test_get_iiw_fat90(self):
        """Look up IIW FAT90 curve — verify it exists and has m1=3."""
        curve = get_library_curve("IIW:FAT90:air")
        assert curve.m1 == 3.0
        assert "IIW" in curve.standard

    def test_get_nonexistent_raises_keyerror(self):
        """Looking up a non-existent curve_id raises KeyError."""
        with pytest.raises(KeyError):
            get_library_curve("NONEXISTENT:X:air")


class TestSNLibraryCycleCalculation:
    """Test that SNCurveRecord.cycles() produces realistic results."""

    def test_dnv_d_air_at_100mpa(self):
        """DNV D in air at 100 MPa: N ≈ 10^12.164 / 100^3 = ~1.46e6."""
        curve = get_library_curve("DNV-RP-C203:D:air")
        N = curve.cycles(100.0)
        assert 1e6 < N < 2e6

    def test_dnv_d_air_below_endurance(self):
        """Below endurance limit, bilinear curve gives more cycles."""
        curve = get_library_curve("DNV-RP-C203:D:air")
        N_above = curve.cycles(curve.endurance_limit + 5.0)
        N_below = curve.cycles(curve.endurance_limit - 5.0)
        assert N_below > N_above

    def test_free_corrosion_no_endurance(self):
        """Free corrosion curves have no endurance limit — always finite N."""
        curve = get_library_curve("DNV-RP-C203:D:free_corrosion")
        assert curve.endurance_limit is None
        N = curve.cycles(10.0)
        assert math.isfinite(N)
        assert N > 0

    def test_summary_table_is_list_of_dicts(self):
        """summary_table() returns a list of dicts with expected keys."""
        table = summary_table()
        assert len(table) == 224
        assert "curve_id" in table[0]
        assert "m1" in table[0]
        assert "log_a1" in table[0]


_BAD_STRESS = [
    float("nan"),
    np.float32("nan"),
    [100.0, float("nan")],
    np.full(3, np.nan),
    None,
    [100.0, None],
    True,
    np.bool_(False),
    "100",
    "abc",
]


class TestStressRangeDomain:
    """#6489: NaN or non-numeric stress must be refused, not read as infinite life."""

    @pytest.mark.parametrize("bad", _BAD_STRESS)
    def test_record_cycles_refuses(self, bad):
        curve = get_library_curve("DNV-RP-C203:F:air")
        with pytest.raises((TypeError, ValueError), match="stress_range"):
            curve.cycles(bad)

    @pytest.mark.parametrize("bad", _BAD_STRESS)
    def test_calculate_endurance_refuses(self, bad):
        from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve

        with pytest.raises((TypeError, ValueError), match="stress_range"):
            calculate_endurance(get_curve("DNV-RP-C203:F:air"), bad)

    @pytest.mark.parametrize("value", [np.int32(100), np.int64(100), np.float32(100.0), 100])
    def test_numpy_and_int_scalars_match_float(self, value):
        curve = get_library_curve("DNV-RP-C203:F:air")
        assert curve.cycles(value) == pytest.approx(curve.cycles(100.0), rel=1e-12)

    def test_zero_stress_keeps_infinite_life(self):
        curve = get_library_curve("DNV-RP-C203:F:air")
        with pytest.raises(ValueError, match="stress_range"):
            curve.cycles(np.array([0.0, -5.0], dtype=np.float64))
        n = curve.cycles(np.array([0.0], dtype=np.float64))
        assert np.all(np.isinf(n))

    # --- #6602 after-merge read: object dtype holding real numbers ----------
    # DNV-RP-C203 F in air: log a1 11.855, m1 3, switch at 41.527 MPa.
    # 100 MPa: 10**11.855 / 100**3 = 7.16143e11 / 1e6 = 716,143.4 cycles.
    # 50 MPa (above the switch, m1): 7.16143e11 / 125,000 = 5,729,147.3 cycles.

    @staticmethod
    def _both_entry_points(value):
        from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve

        rec = get_library_curve("DNV-RP-C203:F:air").cycles(value)
        api = calculate_endurance(get_curve("DNV-RP-C203:F:air"), value)
        return rec, api

    @pytest.mark.parametrize(
        "value",
        [
            np.array([100.0, 50.0], dtype=object),
            np.array([100, 50], dtype=object),
            np.array([np.float32(100.0), np.int64(50)], dtype=object),
            np.array([[100.0], [50.0]], dtype=object),
        ],
        ids=["obj-floats", "obj-ints", "obj-numpy-scalars", "obj-2d"],
    )
    def test_object_array_of_reals_matches_float64(self, value):
        expected = np.array([716143.4, 5729147.3]).reshape(np.shape(value))
        for n in self._both_entry_points(value):
            assert n.dtype == np.float64
            np.testing.assert_allclose(n, expected, rtol=1e-6)

    def test_pandas_object_series_of_floats(self):
        pd = pytest.importorskip("pandas")
        # A column that once held None/text keeps object dtype after dropna().
        s = pd.Series([100.0, None, 50.0], dtype=object).dropna()
        assert s.dtype == object
        for n in self._both_entry_points(s):
            np.testing.assert_allclose(n, [716143.4, 5729147.3], rtol=1e-6)

    def test_python_int_beyond_int64(self):
        # 2**70 = 1.1806e21 MPa; N = 7.16143e11 / (1.1806e21)**3 = 4.352e-52.
        for n in self._both_entry_points(2**70):
            assert isinstance(n, float)
            assert n == pytest.approx(4.352e-52, rel=1e-3)
            assert n == get_library_curve("DNV-RP-C203:F:air").cycles(float(2**70))

    def test_empty_object_array_gives_empty_float_array(self):
        for n in self._both_entry_points(np.array([], dtype=object)):
            assert n.dtype == np.float64 and n.shape == (0,)

    @pytest.mark.parametrize(
        "bad",
        [
            np.array([100.0, None], dtype=object),
            np.array([None, None], dtype=object),
            np.array([100.0, True], dtype=object),
            np.array([100.0, np.bool_(False)], dtype=object),
            np.array([100.0, "50"], dtype=object),
            np.array([100.0, b"50"], dtype=object),
            np.array([100.0, np.datetime64("2026-12-24")], dtype=object),
            np.array([100.0, 100 + 0j], dtype=object),
            # np.timedelta64 subclasses np.signedinteger, so numbers.Real
            # accepts it; astype(float) would read 100 s as 100 MPa and NaT
            # as -9.2e18 (N = inf, zero damage).
            np.array([100.0, np.timedelta64(100, "s")], dtype=object),
            np.array([100.0, np.timedelta64("NaT")], dtype=object),
            np.array([np.timedelta64("NaT")], dtype=object),
        ],
        ids=[
            "none", "all-none", "bool", "np-bool", "str", "bytes", "datetime64", "complex",
            "timedelta64", "timedelta64-nat", "timedelta64-nat-only",
        ],
    )
    def test_object_array_with_non_real_still_refused(self, bad):
        from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve

        with pytest.raises(TypeError, match="stress_range"):
            get_library_curve("DNV-RP-C203:F:air").cycles(bad)
        with pytest.raises(TypeError, match="stress_range"):
            calculate_endurance(get_curve("DNV-RP-C203:F:air"), bad)

    def test_object_series_with_timedelta64_refused(self):
        pd = pytest.importorskip("pandas")
        curve = get_library_curve("DNV-RP-C203:F:air")
        for td in (np.timedelta64(100, "s"), np.timedelta64("NaT")):
            with pytest.raises(TypeError, match="stress_range"):
                curve.cycles(pd.Series([100.0, td], dtype=object))

    def test_object_array_with_nan_raises_value_error(self):
        with pytest.raises(ValueError, match="NaN"):
            get_library_curve("DNV-RP-C203:F:air").cycles(
                np.array([100.0, float("nan")], dtype=object)
            )

    def test_fully_missing_pandas_column_refused(self):
        pd = pytest.importorskip("pandas")
        curve = get_library_curve("DNV-RP-C203:F:air")
        with pytest.raises(TypeError, match="stress_range"):
            curve.cycles(pd.Series([None, None], dtype=object))
        with pytest.raises(TypeError, match="stress_range"):
            curve.cycles(pd.Series([pd.NA, pd.NA], dtype=object))
        with pytest.raises(ValueError, match="NaN"):
            curve.cycles(pd.Series([np.nan, np.nan]))

    def test_int_beyond_float_range_names_stress_range(self):
        # 2**1100 > float max (about 1.8e308): no float N exists.
        with pytest.raises(OverflowError, match="stress_range"):
            get_library_curve("DNV-RP-C203:F:air").cycles(2**1100)
