"""check_fenders_in_contact accepts NumPy integers like Python ints (issue #6246, item 5)."""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.hydrodynamics import fender_design as fd


@pytest.mark.parametrize("value", [np.int64(2), np.int32(2), np.int8(2), np.uint16(2)])
def test_numpy_integer_count_is_accepted_as_plain_int(value):
    n = fd.check_fenders_in_contact(value)
    assert n == 2
    assert type(n) is int


@pytest.mark.parametrize("value", [1, 2, 7])
def test_python_int_count_is_unchanged(value):
    n = fd.check_fenders_in_contact(value)
    assert n == value
    assert type(n) is int


@pytest.mark.parametrize(
    "value",
    [0, -1, np.int64(0), np.int32(-3), True, False, np.bool_(True),
     2.0, np.float64(2.0), float("nan"), np.nan, None, "2"],
)
def test_non_count_values_are_refused(value):
    with pytest.raises(ValueError, match="whole number >= 1"):
        fd.check_fenders_in_contact(value)


def test_numpy_count_gives_the_same_sweep_as_a_python_count():
    # fictional fender and energy function, as in test_performance_and_sweeps.py
    fender = fd.FenderRating(
        fender_id="GEN-PN-3", manufacturer="generic", fender_type="pneumatic",
        diameter_mm=2200, length_mm=4000, internal_pressure_kpa=50,
        rated_energy_knm=400.0, reaction_kn=1100.0, hull_pressure_kpa=135.0,
        rated_deflection_pct=60.0, source="fictional test row",
    )

    def sweep(n):
        return fd.parameter_sweep(
            "velocity_m_s", "berthing velocity", "m/s", 0.10, [0.05, 0.10, 0.15],
            lambda v: 2000.0 * v, fender, range_low=0.08, range_high=0.15,
            range_basis="test range", fenders_in_contact=n,
        )

    a, b = sweep(2), sweep(np.int32(2))
    assert [p.utilisation for p in b.points] == [p.utilisation for p in a.points]
    # 2000 x 0.10 / 2 fenders / 400 kNm rated = 0.25 at the base value
    assert [p.utilisation for p in a.points if p.value == 0.10] == [pytest.approx(0.25)]
