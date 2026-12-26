"""Input checks of the drilling_riser.integrity screens (#7102, F37 and F38).

F37: a boolean was read as 1 (or 0) and gave a tension, a moment or a factor,
and text raised TypeError instead of ValueError. F38: inputs whose product
overflows returned an infinite tension or moment. Each now raises ValueError.
"""

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser import integrity as I


def test_hand_values_unchanged():
    # 1000 kN less 2 kN/m over 300 m; 1.2 x (2 kN/m x 300 m + 50 kN); 500 kN x 2 m
    assert I.riser_effective_tension(1.0e6, 2.0e3, 300.0) == pytest.approx(4.0e5, rel=1e-15)
    assert I.minimum_top_tension(2.0e3, 300.0, 5.0e4, 1.2) == pytest.approx(7.8e5, rel=1e-15)
    assert I.bending_moment_from_offset(5.0e5, 2.0) == pytest.approx(1.0e6, rel=1e-15)


@pytest.mark.parametrize("number", [np.int16, lambda n: np.array(n, dtype=np.int16)])
def test_f38_narrow_integers_preserve_static_loads(number):
    # Vertical equilibrium and moment about the offset section, synthetic SI inputs.
    weight, length = number(2000), number(300)
    assert I.riser_effective_tension(500_000.0, weight, length) == -100_000
    assert I.minimum_top_tension(weight, length, 50_000.0, 1.2) == 780_000
    assert I.bending_moment_from_offset(number(30_000), number(3)) == 90_000


def test_numpy_scalars_accepted():
    got = I.riser_effective_tension(np.float64(1.0e6), np.float32(2.0e3), np.int64(300))
    assert got == pytest.approx(4.0e5, rel=1e-6)


CALLS = {
    "riser_effective_tension": (I.riser_effective_tension, {"t_top": 1.0e6, "w_sub": 2.0e3, "z": 300.0}),
    "minimum_top_tension": (I.minimum_top_tension,
                            {"w_sub": 2.0e3, "L": 300.0, "bop_weight": 5.0e4, "safety_factor": 1.2}),
    "bending_moment_from_offset": (I.bending_moment_from_offset, {"t_eff": 5.0e5, "delta": 2.0}),
    "riser_collapse_pressure": (I.riser_collapse_pressure,
                                {"E": 2.07e11, "t": 0.02, "D": 0.5, "nu": 0.3}),
}
CASES = [(fn, arg) for fn, (_, kw) in CALLS.items() for arg in kw]


@pytest.mark.parametrize("fn,arg", CASES)
@pytest.mark.parametrize("bad", [True, np.bool_(True), "1.0"])
def test_f37_refuses_boolean_and_text(fn, arg, bad):
    func, kw = CALLS[fn]
    with pytest.raises(ValueError, match=arg):
        func(**{**kw, arg: bad})


@pytest.mark.parametrize("call", [
    lambda: I.riser_effective_tension(0.0, 1e300, 1e300),
    lambda: I.minimum_top_tension(1e300, 1e300, 0.0, 1.0),
    lambda: I.minimum_top_tension(1e308, 1.0, 1e308, 1.0),
    lambda: I.bending_moment_from_offset(1e300, 1e300),
])
def test_f38_overflow_refused(call):
    with pytest.raises(ValueError):
        call()
