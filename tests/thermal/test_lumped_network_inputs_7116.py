"""lumped_network refuses booleans and non-finite results (#7116 revision C, #7323 read)."""

import datetime
import itertools
import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.thermal import lumped_network as net


@pytest.mark.parametrize(
    "call",
    [
        lambda: net.plane_wall_resistance(True, 1.0, 1.0),
        lambda: net.plane_wall_resistance(0.01, np.bool_(True), 1.0),
        lambda: net.cylinder_resistance(0.5, True, 1.0, 1.0),
        lambda: net.series_resistance(True, False),
        lambda: net.parallel_resistance(1.0, True),
        lambda: net.node_temperature(True, 1.0, 1.0),
        lambda: net.node_temperature(25.0, True, 1.0),
        lambda: net.fin_efficiency(0.025, 0.2, 0.001, 200.0, True),
        lambda: net.fin_array_resistance(0, True, 0.025, 0.2, 0.001, 200.0, 50.0),
        lambda: net.dittus_boelter(2e4, 0.7, 0.026, True, 20.0, fluid_mode="heating"),
        lambda: net.gnielinski(2e4, True, 0.026, 0.01, 1.0),
        lambda: net.flat_plate_laminar(1e4, 0.7, True, 1.0),
        lambda: net.flat_plate_turbulent(1e6, 0.7, 0.026, True),
    ],
)
def test_boolean_physical_inputs_are_refused(call):
    # plane_wall_resistance(True, 1, 1) returned 1.0 K/W: a flag read as 1 m.
    with pytest.raises(ValueError, match="real number"):
        call()


@pytest.mark.parametrize(
    "call",
    [
        # 1e308 C + 1e308 W x 10 K/W overflowed to inf.
        lambda: net.node_temperature(1e308, 1e308, 10.0),
        # h = Nu k / L overflowed to inf for k = 1e308 W/(m K), L = 1e-308 m.
        lambda: net.flat_plate_turbulent(1e6, 0.7, 1e308, 1e-308),
        # L/(k A) with k A underflowing to 0 raised ZeroDivisionError.
        lambda: net.plane_wall_resistance(1e200, 1e-200, 1e-200),
    ],
)
def test_finite_inputs_with_non_finite_result_are_refused(call):
    with pytest.raises(ValueError, match="finite"):
        call()


def test_fixed_width_numbers_still_pass():
    assert net.node_temperature(25, np.int8(50), np.float32(3)) == 175
    assert net.plane_wall_resistance(0.02, np.uint8(200), np.uint8(2)) == pytest.approx(
        5e-5
    )


# --- #7323 after-merge read: every function keeps the finite-result claim ---

DUCT = (0.026, 0.008333, 0.2)
BASELINES = {
    "series_resistance": (net.series_resistance, (1.0, 2.0), {}),
    "parallel_resistance": (net.parallel_resistance, (1.0, 2.0), {}),
    "plane_wall_resistance": (net.plane_wall_resistance, (0.02, 200.0, 2.0), {}),
    "cylinder_resistance": (net.cylinder_resistance, (0.05, 0.1, 4.0, 0.5), {}),
    "fin_efficiency": (net.fin_efficiency, (0.025, 0.2, 0.001, 200.0, 171.69), {}),
    "fin_array_resistance": (
        net.fin_array_resistance,
        (10, 0.011, 0.025, 0.2, 0.001, 200.0, 171.69),
        {},
    ),
    "fin_array_resistance_bare": (
        net.fin_array_resistance,
        (0, 0.011, 0.025, 0.2, 0.001, 200.0, 171.69),
        {},
    ),
    "node_temperature": (net.node_temperature, (25.0, 100.0, 0.2), {}),
    "dittus_boelter": (
        net.dittus_boelter,
        (2e4, 0.7, *DUCT),
        {"fluid_mode": "heating"},
    ),
    "gnielinski": (net.gnielinski, (2e4, 0.7, *DUCT), {}),
    "flat_plate_laminar": (net.flat_plate_laminar, (1e4, 0.7, 0.026, 0.1), {}),
    "flat_plate_turbulent": (net.flat_plate_turbulent, (1e6, 0.7, 0.026, 1.0), {}),
}
REFUSED = {
    "bool": True,
    "np.bool_": np.bool_(False),
    "masked": np.ma.masked,
    "masked 0-d array": np.ma.array(1.0, mask=True),
    "nan": math.nan,
    "np.float64 nan": np.float64("nan"),
    "inf": math.inf,
    "None": None,
    "np.timedelta64": np.timedelta64(3),
    "timedelta": datetime.timedelta(seconds=1),
    "datetime": datetime.datetime(2026, 12, 26),
    "np.datetime64": np.datetime64("2026-12-26"),
    "complex": 1 + 0j,
    "np.complex128": np.complex128(1),
    "numeric text": "1",
    "malformed text": "1,0",
    "int beyond float": 10**400,
}
POSITIONS = [
    (key, index) for key, (_, args, _) in BASELINES.items() for index in range(len(args))
]


@pytest.mark.parametrize("bad", list(REFUSED.values()), ids=list(REFUSED))
@pytest.mark.parametrize(("key", "index"), POSITIONS, ids=[f"{k}[{i}]" for k, i in POSITIONS])
def test_every_input_refuses_non_real_values(key, index, bad):
    # On main np.timedelta64(3) was read as 3 (plane wall 3.0 K/W), 10**400
    # raised OverflowError, and unused fin geometry with N = 0 took None.
    func, args, kwargs = BASELINES[key]
    args = list(args)
    args[index] = bad
    with pytest.raises(ValueError):
        func(*args, **kwargs)


@pytest.mark.parametrize("bad", [None, "x", np.timedelta64(1), True])
@pytest.mark.parametrize("field", [1, 2])
def test_convection_result_refuses_non_real_values(field, bad):
    # On main ConvectionResult("x", None, 1.0, ()) raised TypeError (N3).
    args = ["x", 1.0, 1.0, ()]
    args[field] = bad
    with pytest.raises(ValueError):
        net.ConvectionResult(*args)


@pytest.mark.parametrize(
    "convert",
    [np.int64, np.float32, np.float64, Fraction, Decimal, np.array],
    ids=["np.int64", "np.float32", "np.float64", "Fraction", "Decimal", "0-d array"],
)
def test_real_scalar_types_give_the_float_result(convert):
    assert net.plane_wall_resistance(convert(4), convert(2), convert(1)) == 2.0
    assert net.node_temperature(convert(25), convert(50), convert(3)) == 175.0
    assert net.series_resistance(convert(1), convert(2)) == 3.0


@pytest.mark.parametrize("count", [np.int8(10), np.uint8(10), np.int64(10)])
def test_numpy_integer_fin_counts(count):
    geometry = (0.011, 0.025, 0.2, 0.001, 200.0, 171.69)
    expected = net.fin_array_resistance(10, *geometry)
    assert net.fin_array_resistance(count, *geometry) == expected
    assert expected == pytest.approx(0.067551, rel=2e-5)


@pytest.mark.parametrize(
    "call",
    [
        # inf on main: ln(1e600) overflows inside log1p.
        lambda: net.cylinder_resistance(1e-300, 1e300, 1.0, 1.0),
        # ZeroDivisionError on main: 2 pi k L underflows to 0.
        lambda: net.cylinder_resistance(1.0, 2.0, 1e-200, 1e-200),
        # ZeroDivisionError on main: h A_b underflows to 0.
        lambda: net.fin_array_resistance(0, 1e-200, 0.025, 0.2, 0.001, 200.0, 1e-200),
        # 0.0 on main: h A_b overflows to inf; the true value is 1e-616 K/W.
        lambda: net.fin_array_resistance(0, 1e308, 0.025, 0.2, 0.001, 200.0, 1e308),
        # 0.0 on main: k A overflows to inf; the true value is 1e-100 K/W.
        lambda: net.plane_wall_resistance(1e300, 1e200, 1e200),
        # OverflowError on main from fsum.
        lambda: net.series_resistance(1e308, 1e308),
    ],
)
def test_after_merge_read_repros_raise_value_error(call):
    with pytest.raises(ValueError):
        call()


EXTREMES = (5e-324, 1e-300, 1e-150, 1.0, 1e150, 1e300, 1.7976931348623157e308)
SPARSE = (1e-300, 1.0, 1e300)
SWEEPS = {
    "series_resistance": (net.series_resistance, [(0.0,) + EXTREMES] * 2, {}),
    "parallel_resistance": (net.parallel_resistance, [(0.0,) + EXTREMES] * 2, {}),
    "plane_wall_resistance": (net.plane_wall_resistance, [EXTREMES] * 3, {}),
    "cylinder_resistance": (net.cylinder_resistance, [EXTREMES] * 4, {}),
    "fin_efficiency": (net.fin_efficiency, [EXTREMES] * 5, {}),
    "fin_array_resistance": (
        net.fin_array_resistance,
        [(0, 1, 10**6), (0.0,) + SPARSE] + [SPARSE] * 5,
        {},
    ),
    "node_temperature": (
        net.node_temperature,
        [(-1.7e308, -1e300, 0.0, 1e300, 1.7e308)] * 2 + [(0.0,) + EXTREMES],
        {},
    ),
    "dittus_boelter": (
        net.dittus_boelter,
        [(1e4, 1e300), (0.6, 160.0)] + [EXTREMES] * 3,
        {"fluid_mode": "cooling"},
    ),
    "gnielinski": (
        net.gnielinski,
        [(3000.0, 5e6), (0.5, 2000.0)] + [EXTREMES] * 3,
        {},
    ),
    "flat_plate_laminar": (
        net.flat_plate_laminar,
        [(100.0001, 5e5), (0.6, 1e300)] + [EXTREMES] * 2,
        {},
    ),
    "flat_plate_turbulent": (
        net.flat_plate_turbulent,
        [(5e5, 1e8), (0.6, 60.0)] + [EXTREMES] * 2,
        {},
    ),
}
NONZERO = {"plane_wall_resistance", "cylinder_resistance", "fin_array_resistance"}


@pytest.mark.parametrize("key", list(SWEEPS))
def test_finite_inputs_give_a_finite_result_or_value_error(key):
    # The changelog claim, tested for every public function: finite inputs at
    # about 1e+-300 give a finite (and, for a resistance from positive inputs,
    # nonzero) result or a ValueError, never inf, 0 K/W or another exception.
    func, axes, kwargs = SWEEPS[key]
    for args in itertools.product(*axes):
        try:
            result = func(*args, **kwargs)
        except ValueError:
            continue
        values = (
            (result.nusselt, result.h_w_m2k)
            if isinstance(result, net.ConvectionResult)
            else (result,)
        )
        for value in values:
            assert math.isfinite(value), (key, args, value)
            if key in NONZERO or isinstance(result, net.ConvectionResult):
                assert value > 0, (key, args, value)


def test_convection_result_keeps_checked_values_when_input_arrays_change():
    nu, h = np.array(55.0), np.array(171.69)
    result = net.ConvectionResult("duct", nu, h, ())
    nu[...] = np.nan
    h[...] = -1.0
    assert result.nusselt == 55.0
    assert result.h_w_m2k == 171.69
    assert type(result.nusselt) is type(result.h_w_m2k) is float
