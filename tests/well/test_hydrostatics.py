"""Hand calculations for static, liquid-filled well columns."""

import math

import pytest

from digitalmodel.well.hydrostatics import (
    PA_PER_PSI,
    FluidLayer,
    UTube,
    stack_pressure_pa,
)


def displaced_stack():
    # Seawater, spacer, then mud. Vertical lengths sum to 200 m.
    return (FluidLayer(1025, 100), FluidLayer(1200, 20), FluidLayer(1500, 80))


def test_si_stack():
    # (102500 + 24000 + 120000) kg/m2 times 9.80665 m/s2
    assert stack_pressure_pa(displaced_stack()) == pytest.approx(2417339.225)


def test_zero_height():
    assert stack_pressure_pa([FluidLayer(1025, 0)]) == 0
    assert stack_pressure_pa([]) == 0


def test_field_units_and_stack():
    layer = FluidLayer.from_oilfield(10, 100)
    assert layer.density_kg_m3 == pytest.approx(1198.26427317)
    assert layer.vertical_length_m == pytest.approx(30.48)
    assert PA_PER_PSI == pytest.approx(6894.75729317, rel=1e-10)
    # At standard gravity, 1 ppg over 1 ft gives 12/231 psi.
    stack = [
        FluidLayer.from_oilfield(d, h) for d, h in [(8, 500), (10, 100), (12, 400)]
    ]
    assert stack_pressure_pa(stack) / PA_PER_PSI == pytest.approx(9800 * 12 / 231)


def test_field_u_tube_and_negative_test():
    # A 10 ppg x 770 ft column gives 400 psi, and 9 ppg gives 360 psi.
    tube = UTube(
        [FluidLayer.from_oilfield(10, 770)], [FluidLayer.from_oilfield(9, 770)]
    )
    result = tube.negative_pressure_test(formation_pressure_pa=500 * PA_PER_PSI)
    assert result.sound.drill_pipe_pa == 0
    assert result.sound.kill_line_pa / PA_PER_PSI == pytest.approx(40)
    assert result.leaking.drill_pipe_pa / PA_PER_PSI == pytest.approx(100)
    assert result.leaking.kill_line_pa / PA_PER_PSI == pytest.approx(140)
    assert result.pressure_buildup_pa / PA_PER_PSI == pytest.approx(100)


def test_displaced_stack_and_nonzero_bleed_pressure():
    # The common bottom 80 m of mud appears once in each full gauge path.
    # The upper 120 m of the return line contains seawater: head difference
    # = (1200 - 1025) * 20 * 9.80665 = 34323.275 Pa.
    tube = UTube(displaced_stack(), [FluidLayer(1025, 120), FluidLayer(1500, 80)])
    result = tube.negative_pressure_test(
        formation_pressure_pa=2617339.225, initial_drill_pipe_pa=50000
    )
    assert result.sound.drill_pipe_pa == 50000
    assert result.sound.kill_line_pa == pytest.approx(84323.275)
    assert result.pressure_buildup_pa == pytest.approx(150000)
    assert result.leaking.drill_pipe_pa == pytest.approx(200000)
    assert result.leaking.kill_line_pa == pytest.approx(234323.275)
    for state in (result.sound, result.leaking):
        assert tube.lines_agree(state.drill_pipe_pa, state.kill_line_pa, tolerance_pa=1)
    assert not tube.lines_agree(50000, 50000, tolerance_pa=1)


def test_equal_heads_give_equal_readings_in_both_states():
    tube = UTube(displaced_stack(), displaced_stack())
    result = tube.negative_pressure_test(formation_pressure_pa=2517339.225)
    assert result.sound.drill_pipe_pa == result.sound.kill_line_pa == 0
    assert result.leaking.drill_pipe_pa == result.leaking.kill_line_pa
    assert result.leaking.kill_line_pa == pytest.approx(100000)


def test_balance_sign_and_inclusive_absolute_tolerance():
    tube = UTube([FluidLayer(1000, 100)], [FluidLayer(1010, 100)])
    # The heavier return column needs 9806.65 Pa less surface pressure.
    expected = tube.return_pressure_pa(12000)
    assert expected == pytest.approx(2193.35)
    assert tube.lines_agree(12000, expected + 2, tolerance_pa=2)
    assert not tube.lines_agree(12000, expected - 3, tolerance_pa=2)


@pytest.mark.parametrize(
    "density,height", [(0, 1), (-1, 1), (1, -1), (math.nan, 1), (1, math.inf)]
)
def test_invalid_layer(density, height):
    with pytest.raises(ValueError):
        FluidLayer(density, height)


@pytest.mark.parametrize("formation_pa", [0, -1, math.nan, math.inf])
def test_requires_finite_positive_underbalance(formation_pa):
    tube = UTube([], [])
    with pytest.raises(ValueError):
        tube.negative_pressure_test(formation_pressure_pa=formation_pa)


@pytest.mark.parametrize(
    "dp,kill,tol", [(math.inf, 0, 1), (0, math.nan, 1), (0, 0, -1), (0, 0, math.inf)]
)
def test_invalid_gauge_comparison(dp, kill, tol):
    with pytest.raises(ValueError):
        UTube([], []).lines_agree(dp, kill, tolerance_pa=tol)


def test_same_layer_iterator_for_both_lines():
    layers = iter(displaced_stack())
    assert UTube(layers, layers).return_pressure_pa(0) == 0
