"""Hand-worked checks of the gravity anchor sliding and bearing terms."""
import math

import pytest

from digitalmodel.geotechnical import gravity_anchor_sliding as G


def test_weight_and_line_load():
    assert G.submerged_weight(100.0, 40.0, 1.025) == pytest.approx(59.0)
    assert G.submerged_weight(100.0, 40.0, 1.025, 9.81) == pytest.approx(59.0 * 9.81)
    h, u = G.line_load_components(1000.0, 30.0)
    assert (h, u) == pytest.approx((1000 * math.sqrt(3) / 2, 500.0))


def test_drained_terms():
    assert G.base_friction_resistance(1000.0, 200.0, 45.0) == pytest.approx(800.0)
    assert G.base_friction_resistance(100.0, 200.0, 45.0) == 0.0
    assert G.passive_earth_coefficient(30.0) == pytest.approx(3.0)
    assert G.drained_reaction_factor(30.0) == pytest.approx(3 - 1 / 3)
    assert G.drained_front_resistance(8 / 3, 9.0, 2.0, 5.0) == pytest.approx(0.5 * 8 / 3 * 9 * 4 * 5)
    with pytest.raises(ValueError):
        G.passive_earth_coefficient(95.0)


def test_undrained_terms_and_fos():
    assert G.undrained_sliding_resistance(10.0, 20.0) == 200.0
    assert G.undrained_bearing_capacity(10.0, 5.14, 1.2, 20.0) == pytest.approx(1233.6)
    assert G.factor_of_safety(150.0, 100.0) == 1.5


# Issue #5996: NaN and negative inputs must be refused, not turned into a number.
BAD = [float("nan"), float("inf"), -1.0]


@pytest.mark.parametrize("bad", BAD)
def test_base_friction_refuses_bad_weight_or_uplift(bad):
    with pytest.raises(ValueError):
        G.base_friction_resistance(bad, 100.0, 30.0)
    with pytest.raises(ValueError):
        G.base_friction_resistance(1000.0, bad, 30.0)


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("position", range(4))
def test_undrained_bearing_refuses_bad_input(bad, position):
    args = [10.0, 5.14, 1.0, 10.0]
    args[position] = bad
    with pytest.raises(ValueError):
        G.undrained_bearing_capacity(*args)


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_undrained_sliding_refuses_nan(bad):
    with pytest.raises(ValueError):
        G.undrained_sliding_resistance(bad, 20.0)
    with pytest.raises(ValueError):
        G.undrained_sliding_resistance(10.0, bad)


def test_numpy_scalars_and_zero_inputs_accepted():
    np = pytest.importorskip("numpy")
    assert G.base_friction_resistance(np.int32(1000), np.int32(200), 45.0) == pytest.approx(800.0)
    assert G.base_friction_resistance(np.float64(0.0), 0.0, 30.0) == 0.0
    assert G.undrained_bearing_capacity(np.int32(10), 5.14, np.int64(1), 10.0) == pytest.approx(514.0)
    assert G.undrained_sliding_resistance(np.float32(10.0), np.int32(20)) == pytest.approx(200.0)


# After-merge read of #6122: fixed-width NumPy integers must not wrap.
def test_unsigned_uplift_above_weight_gives_zero_not_wraparound():
    # max(0, (100 - 200) tan 45) = 0; uint32 subtraction would give 2**32 - 100 = 4,294,967,196.
    np = pytest.importorskip("numpy")
    r = G.base_friction_resistance(np.uint32(100), np.uint32(200), 45.0)
    assert r == 0.0
    assert G.factor_of_safety(r, 1000.0) == 0.0
    assert G.base_friction_resistance(np.uint8(250), np.uint8(50), 45.0) == pytest.approx(200.0)


def test_int16_products_do_not_overflow():
    # 300 x 300 = 90,000 kN; int16 would wrap to 90,000 - 65,536 = 24,464.
    np = pytest.importorskip("numpy")
    assert G.undrained_sliding_resistance(np.int16(300), np.int16(300)) == 90000.0
    # 300 x 1 x 1 x 300 = 90,000
    assert G.undrained_bearing_capacity(np.int16(300), np.int16(1), np.int16(1), np.int16(300)) == 90000.0
    # 0.5 x 1 x 1 x 300^2 x 1 = 45,000 (int16 300**2 wraps to 24,464 under NumPy 2 promotion)
    assert G.drained_front_resistance(1.0, 1.0, np.int16(300), 1.0) == 45000.0


def test_guarded_results_are_python_floats():
    np = pytest.importorskip("numpy")
    for value in (G.base_friction_resistance(np.int32(1000), np.int32(200), 45.0),
                  G.undrained_sliding_resistance(np.int64(10), np.int64(20)),
                  G.undrained_bearing_capacity(np.int32(10), 5.14, np.int64(1), 10.0),
                  G.drained_front_resistance(np.float32(2.0), np.int8(9), np.int8(2), np.int8(5))):
        assert type(value) is float


@pytest.mark.parametrize("bad", [float("nan"), float("-inf")])
def test_numpy_nan_and_negative_infinity_still_refused(bad):
    np = pytest.importorskip("numpy")
    with pytest.raises(ValueError):
        G.base_friction_resistance(np.float64(bad), np.uint32(1), 30.0)
    with pytest.raises(ValueError):
        G.undrained_sliding_resistance(np.int16(1), np.float32(bad))


# Second-reader round 2: integral loads must be subtracted exactly, not rounded to binary64 first.
@pytest.mark.parametrize("kind", ["int", "int64", "uint64", "ndarray0d"])
def test_large_integral_loads_subtracted_exactly(kind):
    # W' = 2**53 + 2 = 9,007,199,254,740,994 and V = 2**53 + 1 = 9,007,199,254,740,993; W' - V = 1.
    # float(V) rounds down to 2**53, so a float subtraction gives 2 and doubles the friction.
    np = pytest.importorskip("numpy")
    cast = {"int": int, "int64": np.int64, "uint64": np.uint64, "ndarray0d": np.array}[kind]
    w, v = cast(2**53 + 2), cast(2**53 + 1)
    r = G.base_friction_resistance(w, v, 45.0)
    assert r == pytest.approx(1.0)  # 1 x tan 45 = 1
    assert G.factor_of_safety(r, 1.5) == pytest.approx(2 / 3)  # 1 / 1.5 = 0.6667, below unity
    assert type(r) is float


def test_large_integral_weight_minus_float_uplift_exact():
    # Exact: (2**53 + 1) - 1.0 = 2**53 = 9,007,199,254,740,992.
    # Rounding first: float(2**53 + 1) = 2**53, then - 1.0 = 2**53 - 1.
    # math.tan(radians(45)) = 1 - 2**-53, so the exact path gives 2**53 - 1 and the rounded path 2**53 - 2.
    tan45 = math.tan(math.radians(45.0))
    r = G.base_friction_resistance(2**53 + 1, 1.0, 45.0)
    assert r == float(2**53) * tan45 == 9007199254740991.0


def test_zero_dim_arrays_accepted_and_numpy_bool_refused():
    # (1000 - 200) tan 45 = 800; 0-d arrays take the float path.
    # #7103 F37: a NumPy bool, like a Python bool, is refused rather than read as 1.
    np = pytest.importorskip("numpy")
    assert G.base_friction_resistance(np.array(1000.0), 200, 45.0) == pytest.approx(800.0)
    assert G.base_friction_resistance(np.array(1000), np.array(200), 45.0) == pytest.approx(800.0)
    with pytest.raises(ValueError):
        G.base_friction_resistance(np.bool_(True), 0, 45.0)


@pytest.mark.parametrize("value, error", [
    (True, ValueError), ("9", TypeError), (complex(9, math.nan), TypeError),
])
def test_zero_dim_object_resistance_checks_stored_scalar(value, error):
    np = pytest.importorskip("numpy")
    if isinstance(value, complex):
        value = np.complex128(value)
    resistance = np.array(value, dtype=object)
    with pytest.raises(error, match="resistance"):
        G.factor_of_safety(resistance, 2.0)


def test_zero_dim_integer_arrays_of_each_width_subtracted_exactly():
    # Second-reader round 3: 0-d integer arrays are not numbers.Integral but support __index__.
    # int32/uint32 hold at most 2**32 - 1, which float holds exactly: (1000 - 200) tan 45 = 800.
    np = pytest.importorskip("numpy")
    for dtype in (np.int32, np.uint32, np.int64, np.uint64):
        r = G.base_friction_resistance(np.array(1000, dtype=dtype), np.array(200, dtype=dtype), 45.0)
        assert r == pytest.approx(800.0) and type(r) is float
    # uint64 near 2**64: W' = 2**64 - 1, V = 2**64 - 2; float rounds both to 2**64, exact difference is 1.
    r = G.base_friction_resistance(np.array(2**64 - 1, dtype=np.uint64), np.array(2**64 - 2, dtype=np.uint64), 45.0)
    assert r == pytest.approx(1.0)
    # A uint64 below an int64 still gives zero, not a wrapped value: max(0, 100 - 200) = 0.
    assert G.base_friction_resistance(np.array(100, dtype=np.uint64), np.array(200, dtype=np.int64), 45.0) == 0.0


# Second-reader round 4: complex inputs must be refused. float() keeps only the real part,
# so a NaN imaginary part was dropped: 0.5 x (8/3) x 9 x 2^2 x 5 = 240 passed FoS 240 / 100 >= 1.5.
def _complex_cases():
    np = pytest.importorskip("numpy")
    nan = float("nan")
    return [np.complex128(complex(9, nan)), np.complex64(9 + 3j), 9 + 0j, np.array(9 + 3j)]


@pytest.mark.parametrize("case", range(4))
def test_complex_inputs_refused_in_every_guarded_argument(case):
    bad = _complex_cases()[case]
    calls = [
        lambda: G.base_friction_resistance(bad, 200.0, 30.0),
        lambda: G.base_friction_resistance(1000.0, bad, 30.0),
        lambda: G.drained_front_resistance(bad, 9.0, 2.0, 5.0),
        lambda: G.drained_front_resistance(8 / 3, bad, 2.0, 5.0),
        lambda: G.drained_front_resistance(8 / 3, 9.0, bad, 5.0),
        lambda: G.drained_front_resistance(8 / 3, 9.0, 2.0, bad),
        lambda: G.undrained_sliding_resistance(bad, 20.0),
        lambda: G.undrained_sliding_resistance(10.0, bad),
    ] + [
        (lambda i=i: G.undrained_bearing_capacity(*[bad if j == i else a
                                                    for j, a in enumerate([10.0, 5.14, 1.0, 10.0])]))
        for i in range(4)
    ]
    for call in calls:
        with pytest.raises(TypeError):
            call()


def test_text_reaction_factor_refused():
    # main raised TypeError for 0.5 * "5"; float("5") must not turn text into 450.
    with pytest.raises(TypeError):
        G.drained_front_resistance("5", 9.0, 2.0, 5.0)
