"""lumped_network refuses booleans and non-finite results (#7116, report revision C)."""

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
