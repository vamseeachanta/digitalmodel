"""bollard_pull and escort_force refuse non-finite and meaningless inputs (#7113 F1).

Before the fix, NaN power gave a NaN bollard pull, a negative factor a
negative pull, True a pull of 0.0145 t, and NaN or inf speed or area a NaN
or inf escort force flagged as exceeding the bollard pull.
"""

import math

import pytest

from digitalmodel.tug.bollard_pull import bollard_pull, escort_force


@pytest.mark.parametrize("power", [math.nan, math.inf, True, "3000", None])
def test_bollard_pull_refuses_bad_power(power):
    with pytest.raises(ValueError):
        bollard_pull(power, "asd")


@pytest.mark.parametrize("factor", [math.nan, math.inf, -0.01, 0.0, True])
def test_bollard_pull_refuses_bad_factor(factor):
    with pytest.raises(ValueError):
        bollard_pull(3000.0, "asd", factor_t_per_kw=factor)


@pytest.mark.parametrize("field, value", [
    ("speed_kn", math.nan), ("speed_kn", math.inf), ("speed_kn", True),
    ("lateral_area_m2", math.nan), ("lateral_area_m2", math.inf),
    ("bp_ahead_t", math.nan), ("bp_ahead_t", math.inf), ("bp_ahead_t", -1.0),
])
def test_escort_force_refuses_bad_inputs(field, value):
    args = {"speed_kn": 10.0, "lateral_area_m2": 100.0, "bp_ahead_t": 50.0}
    args[field] = value
    with pytest.raises(ValueError):
        escort_force(**args)


def test_valid_inputs_unchanged():
    # Hand: 0.0145 t/kW x 3000 kW = 43.5 t; astern 0.95 x 43.5 = 41.325 t.
    r = bollard_pull(3000, "asd")
    assert r.bp_ahead_t == pytest.approx(43.5, rel=1e-12)
    assert r.bp_astern_t == pytest.approx(41.325, rel=1e-12)
    # Hand: q = 0.5 x 1025 x (10 x 0.514444)^2 Pa; steering = q x 100 x 1.6 / 9806.65.
    q = 0.5 * 1025.0 * (10 * 0.514444) ** 2
    e = escort_force(10, 100, 50)
    assert e.steering_force_t == pytest.approx(q * 160 / 9806.65, rel=1e-12)
    assert e.exceeds_bollard_pull is True


@pytest.mark.parametrize("field", ["lift_coefficient", "drag_coefficient"])
@pytest.mark.parametrize("value", [False, "1.6"])
def test_escort_coefficient_type(field, value):
    with pytest.raises(ValueError, match=field):
        escort_force(10, 100, 43.5, **{field: value})


@pytest.mark.parametrize("index", range(4))
def test_line_inputs_reject_flags(index):
    from digitalmodel.tug.towline import bridle_forces, snapback_recoil_energy

    for function, args in [(bridle_forces, [50, 10, 20, 0]),
                           (snapback_recoil_energy, [50, 100, 100, 0.2])]:
        args[index] = bool(index)
        with pytest.raises(ValueError, match="boolean"):
            function(*args)


def test_recoil_uses_float_precision():
    import numpy as np
    from digitalmodel.tug.towline import snapback_recoil_energy

    # The same 50 t load must give the same spring energy in kJ.
    energy = snapback_recoil_energy(50.0, 100, 100, 0.2)
    assert math.isfinite(energy)
    half = snapback_recoil_energy(np.float16(50), 100, 100, 0.2)
    assert type(half) is float
    assert half == pytest.approx(energy)


@pytest.mark.parametrize("low,high,step", [
    (1, 2, 0), (1, 2, -0.05), (1, 2, math.inf), (2, 1, 0.05),
    (1, 1, 0.05), (1, math.inf, 0.05),
])
def test_fender_search_domain(low, high, step):
    from digitalmodel.tug.fendering import AssistedVessel, optimize_fender_height

    best = optimize_fender_height([AssistedVessel("A", 1, 2)], 1)
    assert (best.fender_height_m, best.mean_overlap_fraction) == (1.5, 1.0)
    with pytest.raises(ValueError):
        optimize_fender_height([AssistedVessel("A", low, high)], 1, step)
