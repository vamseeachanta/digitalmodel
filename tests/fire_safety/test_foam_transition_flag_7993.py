"""Fix F6 of the foam_system module report (#7993).

F6: ``darcy_weisbach_headloss_m`` applies the turbulent Swamee-Jain factor from
Re = 2300 upwards, so a run in the transition range (2300 <= Re < 4000) was
screened with no flag. The loss itself is unchanged (no transition correlation
is held); the network result now names the regime of every run and warns for a
Darcy-Weisbach run in the transition range.

Hand values, water-like fluid nu = 1.0e-6 m2/s in a 100 mm bore,
Re = 4 Q / (pi D nu) with Q in m3/s:
10 L/min -> Re = 2122.1 (laminar); 15 L/min -> Re = 3183.1 (transitional);
20 L/min -> Re = 4244.1 (turbulent). The limits 2300 and 4000 are those of
``process_piping.hydraulics`` (LAMINAR_LIMIT_RE, TURBULENT_LIMIT_RE).
"""
import math

import pytest

from digitalmodel.foam_system.sizing import (
    PipeRun, Pump, Terminal, darcy_weisbach_regime, solve_tree_network,
)

PUMP = Pump(node="P", rated_flow_lpm=100.0, rated_head_m=50.0)


def reynolds(flow_lpm, d_mm=100.0, nu=1.0e-6):
    return 4.0 * (flow_lpm / 60000.0) / (math.pi * d_mm / 1000.0 * nu)


@pytest.mark.parametrize(
    ("flow_lpm", "regime"),
    [(10.0, "laminar"), (15.0, "transitional"), (20.0, "turbulent"), (0.0, "no flow")],
)
def test_regime_by_reynolds_number(flow_lpm, regime):
    assert darcy_weisbach_regime(flow_lpm, 100.0) == regime


def test_hand_reynolds_numbers():
    assert reynolds(10.0) == pytest.approx(2122.0659, rel=1e-6)
    assert reynolds(15.0) == pytest.approx(3183.0989, rel=1e-6)
    assert reynolds(20.0) == pytest.approx(4244.1318, rel=1e-6)


def test_transitional_run_is_flagged_in_darcy_network():
    runs = [PipeRun("P", "A", 50.0, 100.0), PipeRun("A", "B", 50.0, 100.0)]
    terminals = [Terminal("A", 5.0, 1.0), Terminal("B", 15.0, 1.0)]
    r = solve_tree_network(PUMP, runs, terminals, method="darcy_weisbach")
    by_node = {run.to_node: run for run in r.runs}
    assert by_node["A"].regime == "turbulent"      # 20 L/min
    assert by_node["B"].regime == "transitional"   # 15 L/min
    assert len(r.warnings) == 1
    assert "A->B" in r.warnings[0]
    assert "transition" in r.warnings[0]


def test_no_flag_when_all_runs_turbulent_or_laminar():
    runs = [PipeRun("P", "A", 50.0, 100.0), PipeRun("A", "B", 50.0, 100.0)]
    terminals = [Terminal("A", 30.0, 1.0), Terminal("B", 10.0, 1.0)]
    r = solve_tree_network(PUMP, runs, terminals, method="darcy_weisbach")
    assert [run.regime for run in r.runs] == ["turbulent", "laminar"]
    assert r.warnings == ()


def test_hazen_williams_network_is_not_flagged_for_darcy_transition():
    runs = [PipeRun("P", "A", 50.0, 100.0)]
    terminals = [Terminal("A", 15.0, 1.0)]
    r = solve_tree_network(PUMP, runs, terminals, method="hazen_williams")
    assert r.runs[0].regime == "transitional"
    assert r.warnings == ()


@pytest.mark.parametrize("limit, below, at", [
    (2300, "laminar", "transitional"),
    (4000, "transitional", "turbulent"),
])
@pytest.mark.parametrize("direction", [-1, 0, 1])
def test_darcy_boundary_and_adjacent_flows(limit, below, at, direction):
    # Invert Re = 4Q/(pi D nu) and convert m³/s to L/min.
    flow = math.pi * 0.201 * 1e-6 * limit * 15000
    if direction:
        flow = math.nextafter(flow, math.copysign(math.inf, direction))
    result = solve_tree_network(PUMP, [PipeRun("P", "A", 50, 201)],
                                [Terminal("A", flow, 1)], method="darcy_weisbach")
    expected = below if direction < 0 else at
    assert result.runs[0].regime == expected
    assert bool(result.warnings) == (expected == "transitional")
    re = reynolds(flow, 201)
    friction = (64 / re if expected == "laminar" else
                0.25 / math.log10(0.045 / 201 / 3.7 + 5.74 / re**0.9)**2)
    velocity = re * 1e-6 / 0.201
    loss = friction * (50 / 0.201) * velocity**2 / (2 * 9.80665)
    assert result.runs[0].headloss_m == pytest.approx(loss, rel=1e-12, abs=0)


@pytest.mark.parametrize("equivalent", [0, 10])
def test_transition_warning_for_zero_physical_length(equivalent):
    result = solve_tree_network(PUMP, [PipeRun("P", "A", 0, 100, equivalent)],
                                [Terminal("A", 15, 1)], method="darcy_weisbach")
    assert result.runs[0].regime == "transitional"
    assert (result.runs[0].headloss_m > 0) == bool(equivalent)
    warning, = result.warnings
    assert ("Swamee-Jain" in warning) == bool(equivalent)
    if not equivalent:
        assert "zero effective length" in warning
