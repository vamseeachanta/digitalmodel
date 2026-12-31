"""oilfield_weight_buildup worked by hand and its input refusals (#7102).

Groundwork for the drilling_riser module report revision F. Synthetic inputs
chosen for clean hand arithmetic; not a design.
"""

import math

import pytest

from digitalmodel.drilling_riser import oilfield_weight_buildup as ow


def test_hand_values():
    # Steel 490 lb/ft3: w = A / 144 x 490 = 3.4028 A; A = 10 in2 -> 34.028 lb/ft.
    assert ow.steel_weight_per_foot(10.0) == pytest.approx(10.0 / 144.0 * 490.0, rel=1e-12)
    # 12 in bore, 100 ft, 10 ppg: V = pi/4 x 1 ft2 x 100 ft = 78.540 ft3;
    # 78.540 / 5.614583 x 42 x 10 = 5875.2 lb.
    v = math.pi / 4.0 * 100.0
    assert ow.fluid_column_weight(12.0, 0.0, 100.0, 10.0) == pytest.approx(
        v / (42 * 231 / 1728) * 42 * 10.0, rel=1e-12)
    # Seawater 64 lb/ft3 = 8.5556 ppg = 0.44444 psi/ft.
    assert ow.SEAWATER_PPG == pytest.approx(64.0 * 231.0 / 1728.0, rel=1e-12)
    assert ow.SEAWATER_GRADIENT_PSI_FT == pytest.approx(64.0 / 144.0, rel=1e-12)
    # Closed-end 12 in pipe, 100 ft: displaces 78.540 ft3 x 64 lb/ft3 = 5026.5 lb.
    assert ow.displaced_seawater_weight(12.0, 10.0, 100.0) == pytest.approx(-v * 64.0, rel=1e-12)
    # 5000 psi reservoir, 10,000 ft TVD, 0.1 psi/ft gas: 4000 psi at surface.
    assert ow.shut_in_surface_pressure(5000.0, 10000.0, 0.1) == pytest.approx(4000.0)


NAN, INF = float("nan"), float("inf")


@pytest.mark.parametrize("call", [
    lambda: ow.annulus_area(NAN, 0.0),
    lambda: ow.annulus_area(12.0, NAN),
    lambda: ow.annulus_area(INF, 0.0),
    lambda: ow.fluid_column_weight(12.0, 0.0, NAN, 10.0),
    lambda: ow.fluid_column_weight(12.0, 0.0, -100.0, 10.0),
    lambda: ow.fluid_column_weight(12.0, 0.0, 100.0, NAN),
    lambda: ow.fluid_column_weight(12.0, 0.0, 100.0, -10.0),
    lambda: ow.displaced_seawater_weight(12.0, 0.0, -100.0),
    lambda: ow.buoyancy_module_net_upthrust(40.0, 21.0, -10.0, 30.0),
    lambda: ow.buoyancy_module_net_upthrust(40.0, 21.0, 10.0, NAN),
    lambda: ow.buoyancy_module_net_upthrust(40.0, 21.0, 10.0, 30.0, count=-1.0),
    lambda: ow.buoyancy_module_weight(40.0, 21.0, 10.0, -30.0),
    lambda: ow.steel_weight_per_foot(NAN),
    lambda: ow.steel_weight_per_foot(-10.0),
])
def test_non_finite_or_negative_inputs_are_refused(call):
    # Before the fix these returned NaN, inf or a negative weight with no error.
    with pytest.raises(ValueError):
        call()
