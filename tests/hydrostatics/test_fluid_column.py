"""Tests for fluid-column hydrostatics.

Oracle values are the computed cells of a generic "Fluid Column and
Pressure" design spreadsheet (seabed-pressure worksheet). All inputs
are generic round numbers — no project- or client-specific data.
The worksheet rounds psi to 6894.744825 Pa, 1.8 ppm below the exact
6894.757293; psi checks against it use rel=3e-6.

Worksheet scenario (generic):
    density        = 18.0 ppg          -> 2156.875679 kg/m^3
    water depth    = 10000 ft          -> 3048 m
    seabed pressure= 20000 psi         -> 137894896.5 Pa
    surface press. = seabed - rho*g*h  -> 73402415.65 Pa = 10646.13956 psi
"""

import warnings
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrostatics.fluid_column import (
    PPG_TO_KG_M3,
    ppg_to_kg_m3,
    ft_to_m,
    psi_to_pa,
    pa_to_psi,
    bar_to_psi,
    psi_to_bar,
    hydrostatic_pressure,
    seabed_pressure,
)


def _nested_object(value):
    """An object array whose only cell is a 0-d object array holding value."""
    outer = np.empty(1, dtype=object)
    outer[0] = np.array(value, dtype=object)
    return outer


class TestUnitConversions:
    def test_ppg_to_kg_m3(self):
        assert ppg_to_kg_m3(18.0) == pytest.approx(2156.875679, rel=1e-6)

    def test_ppg_factor_exact_definition(self):
        # #6147: 1 lb = 0.45359237 kg, 1 US gal = 231 in^3, 1 in = 0.0254 m (exact)
        exact = 0.45359237 / (231 * 0.0254**3)
        assert PPG_TO_KG_M3 == pytest.approx(exact, rel=1e-12)
        assert ppg_to_kg_m3(12.5) == pytest.approx(1497.830341461, rel=1e-12)

    def test_ppg_to_kg_m3_numpy_inputs(self):
        exact = 0.45359237 / (231 * 0.0254**3)
        assert ppg_to_kg_m3(np.int32(10)) == pytest.approx(10 * exact, rel=1e-12)
        arr = ppg_to_kg_m3(np.array([0, 8, 18], dtype=np.int32))
        np.testing.assert_allclose(arr, np.array([0, 8, 18]) * exact, rtol=1e-12)

    def test_ppg_to_kg_m3_refuses_nan(self):
        with pytest.raises(ValueError, match="density_ppg"):
            ppg_to_kg_m3(float("nan"))
        with pytest.raises(ValueError, match="density_ppg"):
            ppg_to_kg_m3(np.array([8.0, np.nan]))

    @pytest.mark.parametrize("empty", [[], np.empty((2, 0))])
    def test_ppg_refuses_empty_density(self, empty):
        with pytest.raises(ValueError, match="density_ppg"):
            ppg_to_kg_m3(empty)

    @pytest.mark.parametrize("large", [1e308, np.array([8.0, 1e308])])
    def test_ppg_refuses_overflow(self, large):
        with pytest.raises(ValueError, match="density_ppg"):
            ppg_to_kg_m3(large)

    def test_ppg_widens_before_multiplication(self):
        # 600 lb / 3.785411784 L exceeds the float16 output range in kg/m^3.
        got = ppg_to_kg_m3(np.array([600], dtype=np.float16))
        np.testing.assert_allclose(got, [71895.856390138], rtol=1e-12)

    def test_ft_to_m(self):
        assert ft_to_m(10000.0) == pytest.approx(3048.0, rel=1e-9)

    def test_psi_to_pa(self):
        assert psi_to_pa(20000.0) == pytest.approx(20000 * 6894.757293168361, rel=1e-12)

    def test_pa_to_psi_roundtrip(self):
        assert pa_to_psi(137894896.5) == pytest.approx(20000.0, rel=3e-6)

    def test_surface_pressure_pa_to_psi(self):
        # 73402415.65 Pa -> 10646.13956 psi (worksheet)
        assert pa_to_psi(73402415.65) == pytest.approx(10646.13956, rel=3e-6)

    def test_bar_psi_roundtrip(self):
        # 1 bar = 1e5 Pa / 6894.757293168 Pa = 14.503773773 psi
        assert bar_to_psi(1.0) == pytest.approx(14.503773773020923, rel=1e-12)
        # round-trip must be exact regardless of the constant chosen
        assert psi_to_bar(bar_to_psi(1.0)) == pytest.approx(1.0, rel=1e-12)


class TestHydrostaticPressure:
    def test_rho_g_h(self):
        rho = 2156.875679       # kg/m^3 (18 ppg)
        h = 3048.0              # m (10000 ft)
        # worksheet: seabed - surface = rho*g*h
        expected = 137894896.5 - 73402415.65
        assert hydrostatic_pressure(rho, h, gravity=9.81) == pytest.approx(
            expected, rel=1e-4
        )

    def test_vectorised(self):
        rho = 1025.0
        h = np.array([0.0, 100.0, 1000.0])
        got = hydrostatic_pressure(rho, h)
        expected = rho * 9.80665 * h  # default is g_n (#6179)
        np.testing.assert_allclose(got, expected, rtol=1e-12)


class TestSeabedPressure:
    def test_matches_worksheet(self):
        # surface + rho*g*h -> seabed pressure (all in Pa)
        rho = ppg_to_kg_m3(18.0)
        h = ft_to_m(10000.0)
        surface_pa = 73402415.65
        got = seabed_pressure(rho, h, surface_pressure=surface_pa, gravity=9.81)
        assert got == pytest.approx(137894896.5, rel=1e-4)
        # and in psi -> 20000 psi
        assert pa_to_psi(got) == pytest.approx(20000.0, rel=1e-3)

    def test_zero_surface_is_gauge(self):
        rho, h = 1025.0, 50.0
        assert seabed_pressure(rho, h) == pytest.approx(
            hydrostatic_pressure(rho, h), rel=1e-12
        )

    # Issue #6029: surface pressure was never checked, so NaN passed through.
    @pytest.mark.parametrize(
        "surface",
        [
            float("nan"),
            float("inf"),
            -float("inf"),
            np.float32("nan"),
            np.array([101325.0, np.nan]),
            "abc",
            None,
            np.array([np.nan, None], dtype=object),
            _nested_object(101325.0),  # review round 4: nested cells refused
            # Issue #6674: text and time dtypes are not real numbers.
            "100",
            np.array([101325], dtype="timedelta64[s]"),
            np.array([np.timedelta64("NaT", "s")]),
        ],
        ids=[
            "nan", "inf", "-inf", "float32-nan", "array-with-nan",
            "nonnumeric-text", "none", "object-nan-none", "nested-object-real",
            "numeric-text", "timedelta64", "nat",
        ],
    )
    def test_non_finite_surface_pressure_refused(self, surface):
        with pytest.raises(ValueError, match="surface_pressure"):
            seabed_pressure(1025.0, 100.0, surface_pressure=surface)

    # Review round 2: a float cast drops the imaginary part, so a NaN or
    # infinity hidden there used to pass the check and reach the result.
    @pytest.mark.parametrize(
        "surface",
        [
            np.array([complex(101325.0, np.nan)]),
            np.complex128(complex(101325.0, np.inf)),
            complex(101325.0, 0.0),
            [complex(101325.0, np.nan)],
            # Review round 3: an object array hides the complex dtype.
            np.array([np.complex128(complex(101325.0, np.nan))], dtype=object),
            np.array([np.complex128(complex(101325.0, np.inf))], dtype=object),
            np.array([101325.0, complex(0.0, 1.0)], dtype=object),
            # Review round 4: a 0-d object array nested in an object cell.
            _nested_object(np.complex128(complex(101325.0, np.nan))),
            _nested_object(np.complex128(complex(101325.0, np.inf))),
            # Review round 5: a single-field record hides the complex dtype.
            np.array([(complex(101325.0, np.nan),)], dtype=[("pa", np.complex128)]),
            np.array([(complex(101325.0, np.inf),)], dtype=[("pa", np.complex128)]),
            np.array([(complex(101325.0, np.nan),)], dtype=[("pa", np.complex128)])[0],
            np.array(
                [np.array([(complex(101325.0, np.nan),)], dtype=[("pa", np.complex128)])[0]],
                dtype=object,
            ),
        ],
        ids=[
            "array-nan-imag",
            "complex128-inf-imag",
            "python-complex",
            "list-complex",
            "object-nan-imag",
            "object-inf-imag",
            "object-mixed-complex",
            "nested-object-nan-imag",
            "nested-object-inf-imag",
            "record-nan-imag",
            "record-inf-imag",
            "record-scalar-nan-imag",
            "object-record-nan-imag",
        ],
    )
    def test_complex_surface_pressure_refused(self, surface):
        with warnings.catch_warnings():
            warnings.simplefilter("error")  # no ComplexWarning may be raised
            with pytest.raises(ValueError, match="surface_pressure"):
                seabed_pressure(1025.0, 100.0, surface_pressure=surface)

    def test_negative_gauge_surface_pressure_allowed(self):
        # A negative gauge surface pressure is physically meaningful.
        got = seabed_pressure(1025.0, 100.0, surface_pressure=-5000.0)
        assert got == pytest.approx(-5000.0 + 1025.0 * 9.80665 * 100.0, rel=1e-12)

    def test_numpy_integer_surface_pressure_accepted(self):
        got = seabed_pressure(1025.0, 1000.0, np.int32(101325), gravity=9.80665)
        assert got == pytest.approx(10_153_141.25, rel=1e-12)

    def test_object_array_of_real_numbers_accepted(self):
        surface = np.array([np.int32(0), 101325.0], dtype=object)
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            got = seabed_pressure(1025.0, 100.0, surface)
        np.testing.assert_allclose(
            np.asarray(got, dtype=float), [1_005_181.625, 1_106_506.625], rtol=1e-12
        )

    def test_array_surface_pressure_kept_elementwise(self):
        got = seabed_pressure(1025.0, 100.0, np.array([0.0, 101325.0]))
        np.testing.assert_allclose(
            got, np.array([0.0, 101325.0]) + 1025.0 * 9.80665 * 100.0, rtol=1e-12
        )

    @pytest.mark.parametrize(
        "surface", [[101325.0], (101325.0,), [np.int32(101325)]]
    )
    def test_list_surface_pressure_accepted_9695(self, surface):
        # 101325 + 1025 * 9.80665 * 100 = 101325 + 1005181.625 (#9695).
        got = seabed_pressure(1025, 100, surface_pressure=surface)
        np.testing.assert_allclose(got, [1_106_506.625], rtol=1e-12)

    def test_list_surface_pressure_elementwise_9695(self):
        got = seabed_pressure(1025.0, [0.0, 100.0], surface_pressure=[0.0, 101325.0])
        np.testing.assert_allclose(got, [0.0, 1_106_506.625], rtol=1e-12)

    @pytest.mark.parametrize("surface", [[], (), np.array([])])
    def test_empty_surface_pressure_refused_9695(self, surface):
        with pytest.raises(ValueError, match="surface_pressure"):
            seabed_pressure(1025.0, 100.0, surface_pressure=surface)

    @pytest.mark.parametrize(
        "surface", [[float("nan")], [None], ["1"], [True], [1j], [np.timedelta64(1)]]
    )
    def test_bad_list_surface_pressure_refused_9695(self, surface):
        with pytest.raises(ValueError, match="surface_pressure"):
            seabed_pressure(1025.0, 100.0, surface_pressure=surface)

    @pytest.mark.parametrize("name", ["density", "height"])
    def test_list_density_and_height_accepted_9695(self, name):
        kwargs = {"density": 1025.0, "height": 100.0}
        kwargs[name] = [kwargs[name]]
        got = seabed_pressure(surface_pressure=101325.0, **kwargs)
        np.testing.assert_allclose(got, [1_106_506.625], rtol=1e-12)


class TestPipelinePressureBasis:
    """Independent arithmetic from the synthetic inputs in the basis note.

    Source: docs/examples/pipeline-hydrostatic-pressure-basis.md, Synthetic
    basis. A unit-area column has mass 1000 * 75 = 75000 kg and weight
    75000 * 10 = 750000 N. Its head is 750000 Pa; adding the supplied
    120000 Pa absolute surface pressure gives 870000 Pa absolute.
    """

    def test_synthetic_gauge_and_absolute_pressure(self):
        # Inputs and exact expected values: synthetic basis cited above.
        density, gravity, height, surface_pa = 1000.0, 10.0, 75.0, 120000.0
        assert hydrostatic_pressure(density, height, gravity=gravity) == 750000.0
        assert seabed_pressure(
            density, height, surface_pressure=surface_pa, gravity=gravity
        ) == 870000.0

    @pytest.mark.parametrize(
        "datum_shift_m",
        [0.0, 250.0, -400.0],
        ids=["original-datum", "raised-datum", "lowered-datum"],
    )
    def test_height_datum_invariance(self, datum_shift_m):
        # Source: basis note, Datum convention; elevations increase upward.
        top_m = 20.0 + datum_shift_m
        bottom_m = -55.0 + datum_shift_m
        height_m = top_m - bottom_m
        assert height_m == 75.0
        assert hydrostatic_pressure(1000.0, height_m, gravity=10.0) == 750000.0
        assert seabed_pressure(
            1000.0, height_m, surface_pressure=120000.0, gravity=10.0
        ) == 870000.0

    def test_documented_example_executes(self):
        note = Path("docs/examples/pipeline-hydrostatic-pressure-basis.md")
        text = (Path(__file__).resolve().parents[2] / note).read_text(
            encoding="utf-8"
        )
        _, opening, remainder = text.partition("```python\n")
        assert opening, "The executable pressure-basis example is missing"
        snippet, closing, tail = remainder.partition("```")
        assert closing, "The example fence is not closed"
        assert "```python" not in tail, "Keep one executable basis example"
        namespace = {"__name__": "__main__"}
        exec(compile(snippet, note.as_posix(), "exec"), namespace)
        # Expected values come from the unit-area hand calculation above.
        assert namespace["height_m"] == 75.0
        assert namespace["gauge_pa"] == 750000.0
        assert namespace["absolute_pa"] == 870000.0


class TestSeabedPressureObjectInput9871:
    # 1025 * 9.80665 * 100 = 1_005_181.625; + 101_325 = 1_106_506.625 (#9871).
    @pytest.mark.parametrize(
        "value", [Decimal("101325"), Fraction(101325), np.int32(101325), 101325]
    )
    def test_object_array_surface_returns_float64(self, value):
        surface = np.array([value], dtype=object)
        got = seabed_pressure(1025, 100, surface_pressure=surface)
        assert got.dtype == np.float64
        np.testing.assert_allclose(got, [1_106_506.625], rtol=1e-12)

    def test_object_array_large_int_surface_returns_float64(self):
        got = seabed_pressure(1025, 100, surface_pressure=np.array([10**30], dtype=object))
        assert got.dtype == np.float64
        np.testing.assert_allclose(got, [1e30], rtol=1e-12)

    @pytest.mark.parametrize("value", [Decimal("101325"), Fraction(101325)])
    def test_scalar_decimal_and_fraction_surface(self, value):
        got = seabed_pressure(1025, 100, surface_pressure=value)
        assert type(got) is float
        assert got == pytest.approx(1_106_506.625, rel=1e-12)

    @pytest.mark.parametrize("name", ["density", "height", "gravity"])
    @pytest.mark.parametrize("wrap", [lambda v: Decimal(str(v)),
                                      lambda v: np.array([Decimal(str(v))], dtype=object)])
    def test_decimal_density_and_height(self, name, wrap):
        kwargs = {"density": 1025, "height": 100, "gravity": 9.80665}
        kwargs[name] = wrap(kwargs[name])
        got = seabed_pressure(surface_pressure=101325, **kwargs)
        assert np.asarray(got).dtype == np.float64
        np.testing.assert_allclose(got, 1_106_506.625, rtol=1e-12)

    @pytest.mark.parametrize(
        "bad",
        [np.array([Decimal("NaN")], dtype=object), np.array([None], dtype=object),
         np.array([True], dtype=object), np.array([10**400], dtype=object),
         Decimal("Infinity"), np.array([Decimal("-1")], dtype=object)],
    )
    @pytest.mark.parametrize("name", ["density", "height", "gravity"])
    def test_bad_object_density_and_height_refused(self, name, bad):
        kwargs = {"density": 1025, "height": 100}
        kwargs[name] = bad
        with pytest.raises(ValueError, match=name):
            seabed_pressure(surface_pressure=101325, **kwargs)

    @pytest.mark.parametrize(
        "bad",
        [np.array([Decimal("NaN")], dtype=object), np.array([None], dtype=object),
         np.array([np.bool_(True)], dtype=object), np.array([10**400], dtype=object),
         Decimal("Infinity"), np.array([np.datetime64("2026-01-01")], dtype=object)],
    )
    def test_bad_object_surface_refused(self, bad):
        with pytest.raises(ValueError, match="surface_pressure"):
            seabed_pressure(1025, 100, surface_pressure=bad)

    def test_object_series_keeps_labels(self):
        # A = 1025 * 9.80665 * 100 = 1_005_181.625; B = 1000 * 9.80665 * 10 = 98_066.5.
        pd = pytest.importorskip("pandas")
        height = pd.Series([100.0, 10.0], index=["A", "B"])
        density = pd.Series([1000.0, 1025.0], index=["B", "A"], dtype=object)
        got = seabed_pressure(density, height)
        assert isinstance(got, pd.Series)
        assert got["A"] == pytest.approx(1_005_181.625, rel=1e-12)
        assert got["B"] == pytest.approx(98_066.5, rel=1e-12)

    def test_object_series_with_scalar_stays_series(self):
        pd = pytest.importorskip("pandas")
        density = pd.Series([Decimal("1025")], index=["A"], dtype=object)
        got = seabed_pressure(density, 100.0, surface_pressure=101325)
        assert isinstance(got, pd.Series)
        assert got.dtype == np.float64
        assert list(got.index) == ["A"]
        assert got["A"] == pytest.approx(1_106_506.625, rel=1e-12)

    @pytest.mark.parametrize("name", ["density", "height", "gravity"])
    @pytest.mark.parametrize(
        "empty", [[], np.array([]), np.array([], dtype=object)]
    )
    def test_empty_density_height_gravity_give_empty_result(self, name, empty):
        kwargs = {"density": 1025, "height": 100, "gravity": 9.80665}
        kwargs[name] = empty
        got = seabed_pressure(surface_pressure=101325, **kwargs)
        assert isinstance(got, np.ndarray)
        assert got.shape == (0,)
