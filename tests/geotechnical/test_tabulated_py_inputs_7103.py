"""Issue #7103 revision U: tabulated_py by hand and its input refusals (F39, F40).

The inputs are synthetic; no soil table or project data is used.
"""

import pytest

from digitalmodel.geotechnical.tabulated_py import TabulatedPYInputs, tabulated_py_curve

BASE = dict(
    reference_displacement_m=0.05,
    reference_resistance_kn_m=200.0,
    displacement_ratios=(0.0, 1.0, 3.0, 8.0, 15.0),
    resistance_ratios=(0.0, 0.5, 0.72, 1.0, 0.6),
)


def make(**changes):
    values = dict(BASE)
    values.update(changes)
    return TabulatedPYInputs(**values)


def test_hand_scaled_knots_and_interpolation():
    # y_i = 0.05 r_yi; p_i = 200 r_pi.
    curve = tabulated_py_curve(make())
    assert curve.displacements_m == pytest.approx((0.0, 0.05, 0.15, 0.40, 0.75), rel=1e-12)
    assert curve.resistances == pytest.approx((0.0, 100.0, 144.0, 200.0, 120.0), rel=1e-12)
    # Between 0.05 and 0.15 m: 100 + 44 (0.1 - 0.05) / 0.1 = 122 kN/m; odd reflection.
    assert curve.resistance_at(0.1) == pytest.approx(122.0, rel=1e-12)
    assert curve.resistance_at(-0.1) == pytest.approx(-122.0, rel=1e-12)
    # Falling branch: 200 - 80 (0.5 - 0.4) / 0.35 = 177.142857 kN/m; tail 120 kN/m.
    assert curve.resistance_at(0.5) == pytest.approx(200.0 - 80.0 * 0.1 / 0.35, rel=1e-12)
    assert curve.resistance_at(1.0) == pytest.approx(120.0, rel=1e-12)


@pytest.mark.parametrize("name", ["displacement_ratios", "resistance_ratios"])
@pytest.mark.parametrize("value", [5.0, None, 1, True])
def test_ratio_argument_that_is_not_an_array_is_value_error(name, value):
    # F39: a number or None raised TypeError ("object is not iterable").
    with pytest.raises(ValueError, match=name):
        make(**{name: value})


def test_resistance_that_underflows_to_zero_is_refused():
    # F40: nonzero ratios scaled by a tiny reference gave an all-zero curve.
    with pytest.raises(ValueError, match="underflow"):
        make(reference_resistance_kn_m=1e-10,
             resistance_ratios=(0.0, 1e-320, 1e-320, 1e-320, 1e-320))


def test_displacement_that_underflows_is_refused_with_its_cause():
    # F40: the scaled knots collapsed to zero and were reported as "not increasing".
    with pytest.raises(ValueError, match="underflow"):
        make(reference_displacement_m=1e-10, displacement_ratios=(0.0, 1e-320, 2e-320, 3e-320, 4e-320))


def test_scaled_overflow_is_refused():
    with pytest.raises(ValueError, match="finite"):
        make(reference_resistance_kn_m=1e200, resistance_ratios=(0.0, 1e200, 1e200, 1e200, 1e200))


def test_list_and_generator_ratios_are_kept_as_tuples():
    # The F39 check accepts any iterable of numbers and freezes it.
    inputs = make(displacement_ratios=[0.0, 1.0, 3.0, 8.0, 15.0],
                  resistance_ratios=(r for r in (0.0, 0.5, 0.72, 1.0, 0.6)))
    assert inputs.displacement_ratios == (0.0, 1.0, 3.0, 8.0, 15.0)
    assert inputs.resistance_ratios == (0.0, 0.5, 0.72, 1.0, 0.6)
