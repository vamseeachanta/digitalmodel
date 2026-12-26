"""Issue #7103 revision V: tabulated_py_curves by hand and its input refusals (F41, F42).

The inputs are synthetic; no soil table, site data or published case is used.
"""

import pytest

from digitalmodel.geotechnical.tabulated_py_curves import (
    ForceCurve,
    PressureCurve,
    SpringGeometry,
    SpringPoint,
    force_from_line_resistance,
    force_from_pressure,
    interpolate_depth,
    interpolate_force,
    pressure_from_force,
    round_force_up,
    symmetric_spring_points,
)

FORCE = ForceCurve(5, (0, 0.01, 0.05, 0.2), (0, 2000, 6000, 5000))
GEOMETRY = SpringGeometry(1, 2)
SHALLOW = PressureCurve(5, (0, 0.05, 0.2), (0, 3000, 2500))
DEEP = PressureCurve(10, (0, 0.05, 0.2), (0, 5000, 4000))


def test_hand_force_interpolation_and_conversions():
    # Rising branch: 2000 + (6000 - 2000) (0.03 - 0.01) / (0.05 - 0.01) = 4000 N.
    assert interpolate_force(FORCE, 0.03) == pytest.approx(4000, rel=1e-12)
    # Softening branch: 6000 - 1000 (0.125 - 0.05) / 0.15 = 5500 N.
    assert interpolate_force(FORCE, 0.125) == pytest.approx(5500, rel=1e-12)
    # Area 1 m x 2 m = 2 m^2: 4000 N / 2 m^2 = 2000 Pa, and back.
    assert pressure_from_force(4000, GEOMETRY) == 2000
    assert force_from_pressure(2000, GEOMETRY) == 4000
    # 1500 N/m over 2 m = 3000 N; 4001 N up to a 500 N quantum = 4500 N.
    assert force_from_line_resistance(1500, 2) == 3000
    assert round_force_up(4001, 500) == 4500.0


def test_hand_depth_interpolation_and_symmetric_springs():
    # At 6 m, one fifth of the way from 5 m to 10 m.
    mid = interpolate_depth((SHALLOW, DEEP), 6)
    assert mid.pressure_pa == (0, 3400, 2800)
    # F = p D L (1 + s) = p x 2 m^2 x 1.25.
    springs = symmetric_spring_points(mid, GEOMETRY, sensitivity_ratio=0.25)
    assert [(p.displacement_m, p.force_n) for p in springs] == [
        (-0.2, -7000), (-0.05, -8500), (0.0, 0.0), (0.05, 8500), (0.2, 7000)]


@pytest.mark.parametrize("value", [5.0, None, 1, True])
@pytest.mark.parametrize("field", ["displacement_m", "force_n"])
def test_force_curve_array_that_is_not_an_array_is_value_error(field, value):
    # F41: a number or None raised TypeError ("object is not iterable").
    values = {"depth_m": 5, "displacement_m": (0, 0.1), "force_n": (0, 10)}
    values[field] = value
    with pytest.raises(ValueError, match=field):
        ForceCurve(**values)


@pytest.mark.parametrize("value", [5.0, None, 1, True])
@pytest.mark.parametrize("field", ["displacement_m", "pressure_pa"])
def test_pressure_curve_array_that_is_not_an_array_is_value_error(field, value):
    # F41: a number or None raised TypeError ("object is not iterable").
    values = {"depth_m": 5, "displacement_m": (0, 0.1), "pressure_pa": (0, 10)}
    values[field] = value
    with pytest.raises(ValueError, match=field):
        PressureCurve(**values)


def test_list_and_generator_arrays_are_kept_as_tuples():
    curve = ForceCurve(5, [0, 0.1], (f for f in (0, 10)))
    assert curve.displacement_m == (0, 0.1)
    assert curve.force_n == (0, 10)


@pytest.mark.parametrize(
    "call",
    [
        lambda: interpolate_force(None, 0.03),
        lambda: interpolate_force(SHALLOW, 0.03),
        lambda: interpolate_depth((SHALLOW, 5), 6),
        lambda: interpolate_depth(FORCE, 6),
        lambda: interpolate_depth(5, 6),
        lambda: symmetric_spring_points(None, GEOMETRY),
        lambda: symmetric_spring_points(SHALLOW, (1, 2)),
        lambda: force_from_pressure(2000, (1, 2)),
        lambda: pressure_from_force(4000, None),
    ],
    ids=["force None", "force PressureCurve", "depth int element", "depth ForceCurve",
         "depth int", "springs None", "springs tuple geometry", "pressure tuple geometry",
         "force None geometry"],
)
def test_wrong_object_type_is_value_error(call):
    # F42: a wrong object raised AttributeError or TypeError, or was read as a curve.
    with pytest.raises(ValueError):
        call()


def test_spring_point_keeps_sign_check():
    with pytest.raises(ValueError, match="same sign"):
        SpringPoint(-0.1, 10)
