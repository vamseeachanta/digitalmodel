"""Looped pipe-network hydraulics (#5826): closed-form and cross-module checks.

Sources of each expected value:
- Fully rough Colebrook-White asymptote 1/sqrt(f) = -2 log10(k/(3.7 D)).
- Laminar Hagen-Poiseuille h = 32 nu L V / (g D^2) and f = 64/Re.
- Parallel pipes sharing one head loss: Q_i proportional to 1/sqrt(r_i), the
  closed form already in ``thermal.liquid_cooling.parallel_branch_split``.
- Quadratic system curve against a linear pump curve: root of
  r Q^2 + b Q - (H0 - Hs) = 0.
- Heat balance Q = P / (rho cp dT).
"""

from __future__ import annotations

import importlib.util
import math
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.process_piping.hydraulics import (
    GRAVITY_M_S2,
    Pipe,
    friction_factor,
    minor_loss_head,
    network_system_curve,
    pipe_head_loss,
    solve_network,
)
from digitalmodel.thermal.liquid_cooling import branch_resistance, parallel_branch_split
from digitalmodel.water_pipelines.rising_main import (
    WATER_20C,
    darcy_weisbach_head_loss,
    pump_duty_point,
)

NU = WATER_20C.kinematic_viscosity


# ---------------------------------------------------------------- friction


def test_colebrook_fully_rough_asymptote():
    eps = 1e-2
    expected = (-2.0 * math.log10(eps / 3.7)) ** -2
    assert friction_factor(1e12, eps) == pytest.approx(expected, rel=1e-7)


@pytest.mark.parametrize("method", ["colebrook", "swamee_jain"])
def test_laminar_is_64_over_re(method):
    assert friction_factor(1000.0, 1e-3, method) == pytest.approx(0.064, rel=1e-15)


def test_swamee_jain_within_three_percent_of_colebrook():
    worst = (0.0, None, None)
    for re in np.logspace(math.log10(5e3), 8, 25):
        for eps in np.logspace(-6, -2, 15):
            a = friction_factor(re, eps, "colebrook")
            b = friction_factor(re, eps, "swamee_jain")
            worst = max(worst, (abs(b / a - 1.0), float(re), float(eps)))
    assert worst[0] < 0.03
    # worst pair, as the friction_factor docstring states: Re = 5e3, k/D = 1e-2
    assert worst[1] == pytest.approx(5e3, rel=1e-12)
    assert worst[2] == pytest.approx(1e-2, rel=1e-12)
    # Colebrook 0.047259079, Swamee-Jain 0.048595532: 2.82793 %
    assert worst[0] == pytest.approx(0.0282793, abs=1e-7)
    # the endpoint the docstring used to cite is only 1.21244 %
    lo = friction_factor(5e3, 1e-6, "swamee_jain") / friction_factor(5e3, 1e-6) - 1.0
    assert abs(lo) == pytest.approx(0.0121244, abs=1e-7)


def test_friction_factor_docstring_names_the_worst_roughness():
    doc = friction_factor.__doc__
    assert "k/D = 1e-2" in doc and "k/D = 1e-6;" not in doc


def test_colebrook_satisfies_its_equation():
    re, eps = 1e5, 1e-4
    f = friction_factor(re, eps)
    rhs = -2.0 * math.log10(eps / 3.7 + 2.51 / (re * math.sqrt(f)))
    assert 1.0 / math.sqrt(f) == pytest.approx(rhs, rel=1e-12)


def test_friction_factor_accepts_numpy_and_rejects_bad_input():
    assert friction_factor(np.int64(100_000), np.float32(0.0)) == friction_factor(1e5, 0.0)
    for bad in (math.nan, math.inf, 0.0, -1.0, True, "1e5"):
        with pytest.raises(ValueError):
            friction_factor(bad, 1e-4)
    with pytest.raises(ValueError):
        friction_factor(1e5, math.nan)
    with pytest.raises(ValueError):
        friction_factor(1e5, 1e-4, "haaland")


def test_minor_loss_head_closed_form():
    assert minor_loss_head(2.0, 0.5) == pytest.approx(0.5 * 4.0 / (2.0 * GRAVITY_M_S2), rel=1e-15)
    assert minor_loss_head(0.0, 10.0) == 0.0
    assert minor_loss_head(np.int64(2), np.int32(1)) == pytest.approx(4.0 / (2 * GRAVITY_M_S2))
    for v, k in ((math.nan, 1.0), (1.0, -0.1), (1.0, math.nan)):
        with pytest.raises(ValueError):
            minor_loss_head(v, k)


# ---------------------------------------------------------------- one pipe


def test_fixed_f_pipe_matches_branch_resistance():
    pipe = Pipe("a", "b", 50.0, 0.1, minor_loss_k=3.0, friction_factor=0.02)
    r = branch_resistance(50.0, 0.1, 0.02, 3.0)
    assert pipe.resistance(0.02) == pytest.approx(r, rel=1e-14)
    q = 0.012
    assert pipe_head_loss(pipe, q).head_loss_m == pytest.approx(r * q * q, rel=1e-13)
    assert pipe_head_loss(pipe, -q).head_loss_m == pytest.approx(-r * q * q, rel=1e-13)


def test_colebrook_pipe_matches_rising_main():
    pipe = Pipe("a", "b", 120.0, 0.2, 0.05e-3, minor_loss_k=4.5)
    mine = pipe_head_loss(pipe, 0.04)
    ref = darcy_weisbach_head_loss(0.04, 0.2, 120.0, 0.05e-3, minor_loss_k=4.5)
    assert mine.head_loss_m == pytest.approx(ref.total_head_m, rel=1e-13)
    assert mine.friction_factor == pytest.approx(ref.friction_factor, rel=1e-13)


def test_laminar_pipe_is_hagen_poiseuille():
    pipe = Pipe("a", "b", 10.0, 0.01)
    q = 1e-6  # Re about 127
    v = q / pipe.area_m2
    expected = 32.0 * NU * 10.0 * v / (GRAVITY_M_S2 * 0.01**2)
    got = pipe_head_loss(pipe, q)
    assert got.reynolds < 2300
    assert got.head_loss_m == pytest.approx(expected, rel=1e-12)
    assert got.slope_s_m2 == pytest.approx(expected / q, rel=1e-12)


def test_zero_flow_gives_zero_loss_and_poiseuille_slope():
    pipe = Pipe("a", "b", 10.0, 0.01, 1e-4, minor_loss_k=5.0)
    got = pipe_head_loss(pipe, 0)
    assert got.head_loss_m == 0.0 and got.velocity_m_s == 0.0
    assert got.slope_s_m2 == pytest.approx(128 * NU * 10.0 / (GRAVITY_M_S2 * math.pi * 1e-8))


def test_slope_is_the_hardy_cross_correction_slope_not_the_derivative():
    # turbulent Colebrook pipe: slope = 2 h / Q with f held constant
    pipe = Pipe("a", "b", 120.0, 0.2, 0.05e-3, minor_loss_k=4.5)
    got = pipe_head_loss(pipe, 0.04)
    assert got.head_loss_m == pytest.approx(1.211547, abs=1e-6)
    assert got.slope_s_m2 == pytest.approx(2 * got.head_loss_m / 0.04, rel=1e-14)
    assert got.slope_s_m2 == pytest.approx(60.57736, abs=1e-5)
    # centred derivative is smaller: df/dQ < 0 is omitted
    dq = 1e-8
    deriv = (pipe_head_loss(pipe, 0.04 + dq).head_loss_m
             - pipe_head_loss(pipe, 0.04 - dq).head_loss_m) / (2 * dq)
    assert deriv == pytest.approx(58.2068, abs=1e-3)
    # laminar friction with fittings: (hf + 2 hm) / Q
    lam = pipe_head_loss(Pipe("a", "b", 10.0, 0.01, minor_loss_k=5.0), 1e-6)
    assert lam.reynolds < 2300
    expected = (lam.friction_head_m + 2 * lam.minor_head_m) / 1e-6
    assert lam.slope_s_m2 == pytest.approx(expected, rel=1e-14)
    # zero flow on a fixed-f pipe: Poiseuille stand-in, true derivative is 0
    fixed = pipe_head_loss(Pipe("a", "b", 10, 0.01, friction_factor=0.02), 0)
    assert fixed.slope_s_m2 == pytest.approx(4171.3164, abs=1e-4)
    doc = pipe_head_loss.__doc__
    assert "not the" in doc and "exact derivative" in doc and "stand-in" in doc


@pytest.mark.parametrize(
    "kwargs",
    [
        {"length_m": math.nan},
        {"length_m": 0.0},
        {"diameter_m": -0.1},
        {"roughness_m": -1e-5},
        {"minor_loss_k": math.inf},
        {"friction_factor": 0.0},
        {"length_m": True},
    ],
)
def test_pipe_rejects_bad_input(kwargs):
    base = {"start": "a", "end": "b", "length_m": 10.0, "diameter_m": 0.1}
    with pytest.raises(ValueError):
        Pipe(**{**base, **kwargs})


def test_pipe_rejects_self_loop_and_accepts_numpy_types():
    with pytest.raises(ValueError):
        Pipe("a", "a", 10.0, 0.1)
    p = Pipe("a", "b", np.int64(10), np.float32(0.25), np.int32(0), np.uint8(2))
    assert isinstance(p.length_m, float) and p.length_m == 10.0
    assert p.minor_loss_k == 2.0


# ---------------------------------------------------------------- networks


def test_two_parallel_pipes_match_closed_form_split():
    pipes = [
        Pipe("A", "B", 100.0, 0.2, friction_factor=0.02, name="big"),
        Pipe("A", "B", 100.0, 0.1, friction_factor=0.02, name="small"),
    ]
    res = solve_network(pipes, {"A": -0.05, "B": 0.05})
    split = parallel_branch_split(
        0.05, [branch_resistance(100.0, 0.2, 0.02, 0.0), branch_resistance(100.0, 0.1, 0.02, 0.0)]
    )
    assert res.flows_m3_s == pytest.approx(split.branch_flows_m3_s, rel=1e-8)
    # same f and L: Q_big / Q_small = (D_big / D_small)^2.5
    assert res.flow("big") / res.flow("small") == pytest.approx(2.0**2.5, rel=1e-8)
    assert res.node_heads_m["A"] - res.node_heads_m["B"] == pytest.approx(split.head_loss_m, rel=1e-8)


def test_three_parallel_pipes_two_loops_closed_form():
    diameters = (0.1, 0.15, 0.2)
    pipes = [Pipe("A", "B", 80.0, d, friction_factor=0.018, minor_loss_k=2.0) for d in diameters]
    res = solve_network(pipes, {"A": -0.08, "B": 0.08})
    assert len(res.loops) == 2
    c = [1.0 / math.sqrt(p.resistance(0.018)) for p in pipes]
    expected = [0.08 * ci / sum(c) for ci in c]
    assert res.flows_m3_s == pytest.approx(expected, rel=1e-8)


def test_series_parallel_head_closed_form():
    r1 = Pipe("A", "B", 200.0, 0.25, friction_factor=0.015)
    b1 = Pipe("B", "C", 150.0, 0.15, friction_factor=0.02)
    b2 = Pipe("C", "B", 150.0, 0.2, friction_factor=0.02)  # stated against the flow
    q = 0.06
    res = solve_network([r1, b1, b2], {"A": -q, "C": q})
    ra = r1.resistance(0.015)
    rp = (1 / math.sqrt(b1.resistance(0.02)) + 1 / math.sqrt(b2.resistance(0.02))) ** -2
    drop = res.node_heads_m["A"] - res.node_heads_m["C"]
    assert drop == pytest.approx((ra + rp) * q * q, rel=1e-8)
    assert res.flows_m3_s[2] < 0  # reversed pipe carries negative flow


def test_symmetric_bridge_carries_no_flow_and_balances():
    pipes = [
        Pipe("A", "B", 100, 0.2, 1e-4),
        Pipe("A", "C", 100, 0.2, 1e-4),
        Pipe("B", "C", 100, 0.15, 1e-4, name="bridge"),
        Pipe("B", "D", 100, 0.2, 1e-4),
        Pipe("C", "D", 100, 0.2, 1e-4),
    ]
    res = solve_network(pipes, {"A": -0.1, "D": 0.1})
    assert abs(res.flow("bridge")) < 1e-8
    assert res.flows_m3_s[0] == pytest.approx(0.05, rel=1e-7)


def test_flow_lookup_rejects_shared_labels():
    diameters = (0.1, 0.15, 0.2)
    pipes = [Pipe("A", "B", 80.0, d, friction_factor=0.018, minor_loss_k=2.0) for d in diameters]
    res = solve_network(pipes, {"A": -0.08, "B": 0.08})
    # all three carry the label A->B: no lookup may pick one silently
    with pytest.raises(ValueError, match="shared by pipes"):
        res.flow(pipes[2].label)
    with pytest.raises(KeyError):
        res.flow("nope")
    # indexed access stays unambiguous
    assert res.flows_m3_s[2] == pytest.approx(0.04738809375, rel=1e-9)
    assert res.flows_m3_s[0] == pytest.approx(0.008873219753, rel=1e-9)
    # naming one pipe makes its own label unique
    named = pipes[:2] + [Pipe("A", "B", 80.0, 0.2, friction_factor=0.018,
                              minor_loss_k=2.0, name="wide")]
    res2 = solve_network(named, {"A": -0.08, "B": 0.08})
    assert res2.flow("wide") == pytest.approx(0.04738809375, rel=1e-9)


def test_asymmetric_two_loop_network_satisfies_energy_and_continuity():
    pipes = [
        Pipe("1", "2", 300, 0.30, 0.26e-3, 2.0),
        Pipe("1", "3", 250, 0.25, 0.26e-3),
        Pipe("2", "3", 200, 0.15, 0.26e-3, 1.0),
        Pipe("2", "4", 350, 0.20, 0.26e-3),
        Pipe("3", "4", 300, 0.20, 0.26e-3, 3.0),
    ]
    demands = {"1": -0.20, "2": 0.03, "3": 0.05, "4": 0.12}
    res = solve_network(pipes, demands, method="swamee_jain", reference_head_m=50.0)
    assert res.max_continuity_error_m3_s < 1e-15
    assert res.max_loop_residual_m <= 1e-9
    heads = res.node_heads_m
    assert heads["1"] == 50.0
    for p, h in zip(pipes, res.head_losses_m):  # every pipe, chords included
        assert heads[p.start] - heads[p.end] == pytest.approx(h, abs=1e-8)


def test_tree_network_flows_equal_downstream_demand():
    pipes = [Pipe("S", "A", 100, 0.2, 1e-4), Pipe("A", "B", 50, 0.1, 1e-4), Pipe("A", "C", 50, 0.1, 1e-4)]
    res = solve_network(pipes, {"S": -0.05, "B": 0.02, "C": 0.03})
    assert res.loops == () and res.iterations == 0
    assert res.flows_m3_s == (0.05, 0.02, 0.03)


def test_zero_demand_gives_zero_flow():
    pipes = [Pipe("A", "B", 100, 0.2, 1e-4), Pipe("A", "B", 100, 0.1, 1e-4)]
    res = solve_network(pipes, {"A": 0, "B": 0})
    assert res.flows_m3_s == (0.0, 0.0)
    assert res.node_heads_m == {"A": 0.0, "B": 0.0}


def test_numpy_demands_match_python_floats():
    pipes = [Pipe("A", "B", 100, 0.2, 1e-4), Pipe("A", "B", np.int64(100), 0.1, 1e-4)]
    a = solve_network(pipes, {"A": -0.05, "B": 0.05})
    b = solve_network(pipes, {"A": np.float64(-0.05), "B": np.float64(0.05)},
                      max_iterations=np.int64(500))
    assert a.flows_m3_s == pytest.approx(b.flows_m3_s, rel=1e-12)
    c = solve_network([Pipe("A", "B", 10, 0.1)], {"A": np.int64(-1), "B": np.int64(1)})
    assert c.flows_m3_s == (1.0,)


def test_transitional_flow_is_warned():
    pipes = [Pipe("A", "B", 10, 0.05, 0.0)]
    q = 3000 * NU * math.pi * 0.05 / 4  # Re = 3000
    res = solve_network(pipes, {"A": -q, "B": q})
    assert any("transitional" in w for w in res.warnings)
    assert res.warnings[0].startswith("pipe 0 (A->B)")


@pytest.mark.parametrize(
    "demands, match",
    [
        ({"A": math.nan, "B": 0.0}, "finite"),
        ({"A": -0.05, "B": 0.04}, "sum to zero"),
        ({"A": -0.05, "Z": 0.05}, "no pipe connects"),
        ({"A": "x", "B": 0.0}, "real number"),
    ],
)
def test_solve_network_rejects_bad_demands(demands, match):
    pipes = [Pipe("A", "B", 100, 0.2, 1e-4), Pipe("A", "B", 100, 0.1, 1e-4)]
    with pytest.raises(ValueError, match=match):
        solve_network(pipes, demands)


def test_solve_network_rejects_bad_topology_and_settings():
    with pytest.raises(ValueError, match="not connected"):
        solve_network([Pipe("A", "B", 1, 0.1), Pipe("C", "D", 1, 0.1)], {})
    with pytest.raises(ValueError):
        solve_network([], {})
    pipes = [Pipe("A", "B", 100, 0.2, 1e-4), Pipe("A", "B", 100, 0.1, 1e-4)]
    with pytest.raises(ValueError):
        solve_network(pipes, {}, reference_node="Q")
    for bad in (0, 1.5, True, math.nan):
        with pytest.raises(ValueError):
            solve_network(pipes, {}, max_iterations=bad)
    with pytest.raises(ValueError):
        solve_network(pipes, {}, tolerance_m=math.nan)


def test_non_convergence_raises():
    pipes = [Pipe("A", "B", 100, 0.2, 1e-4), Pipe("A", "B", 100, 0.1, 1e-4)]
    with pytest.raises(RuntimeError, match="did not converge"):
        solve_network(pipes, {"A": -0.05, "B": 0.05}, max_iterations=1, tolerance_m=1e-15)


# ---------------------------------------------------------------- pump and system curve


def test_network_duty_point_matches_quadratic_root():
    pipes = [
        Pipe("P", "A", 100, 0.15, friction_factor=0.02),
        Pipe("A", "S", 80, 0.10, friction_factor=0.02),
        Pipe("A", "S", 80, 0.12, friction_factor=0.02),
    ]
    hs = 5.0
    curve = network_system_curve(pipes, "P", "S", static_head_m=hs)
    rp = (sum(1 / math.sqrt(p.resistance(0.02)) for p in pipes[1:])) ** -2
    r = pipes[0].resistance(0.02) + rp
    assert curve.head(0.0) == hs
    assert curve.head(0.02) == pytest.approx(hs + r * 0.02**2, rel=1e-8)
    h0, b = 30.0, 500.0  # linear pump curve H = h0 - b Q
    pump = [(0.0, h0), (0.06, h0 - b * 0.06)]
    q, h = pump_duty_point(curve, pump)
    q_exact = (-b + math.sqrt(b * b + 4 * r * (h0 - hs))) / (2 * r)
    assert q == pytest.approx(q_exact, rel=1e-6)
    assert h == pytest.approx(h0 - b * q_exact, rel=1e-6)


def test_system_curve_rejects_bad_input():
    pipes = [Pipe("A", "B", 10, 0.1)]
    with pytest.raises(ValueError):
        network_system_curve(pipes, "A", "A")
    with pytest.raises(ValueError):
        network_system_curve(pipes, "A", "B", static_head_m=math.nan)
    curve = network_system_curve(pipes, "A", "B")
    with pytest.raises(ValueError):
        curve.head(-0.01)
    with pytest.raises(ValueError):
        curve.head(math.nan)


# ---------------------------------------------------------------- CDU example


def _load_example():
    path = Path(__file__).resolve().parents[2] / "examples" / "process_piping" / "cdu_secondary_loop.py"
    spec = importlib.util.spec_from_file_location("cdu_secondary_loop", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_cdu_secondary_loop_example():
    ex = _load_example()
    r = ex.run()
    # Q = P / (rho cp dT): 400 kW, 10 K rise
    q_design = 400e3 / (ex.RHO * ex.CP * 10.0)
    assert r["design_flow_m3_s"] == pytest.approx(q_design, rel=1e-12)
    assert sum(r["rack_flows_m3_s"]) == pytest.approx(q_design, rel=1e-9)
    # direct return: the rack nearest the CDU gets the most flow
    flows = r["rack_flows_m3_s"]
    assert flows == sorted(flows, reverse=True)
    assert 1.0 < r["rack_imbalance_ratio"] < 1.05
    # duty point lies on the pump curve and above the design flow
    assert r["duty_flow_m3_s"] > q_design
    assert r["duty_head_m"] > r["design_head_m"]
    assert r["npsh"].acceptable
    assert r["warnings"] == ()


def test_laminar_network_refuses_hazen_williams():
    pipe = Pipe("a", "b", 100, .006, hazen_williams_c=140)
    # Re 634. Hagen-Poiseuille gives 0.96558 m against 0.44305 m.
    assert 128 * NU * 100 * 3e-6 / (GRAVITY_M_S2 * math.pi * .006**4) == pytest.approx(.96558, abs=1e-5)
    with pytest.raises(ValueError, match="laminar"):
        solve_network([pipe], {"a": -3e-6, "b": 3e-6})


@pytest.mark.parametrize("node", [np.nan, None, 1, " "])
def test_missing_junction(node):
    with pytest.raises(ValueError, match="node"):
        Pipe("A", node, 100, .1)


@pytest.mark.parametrize("factor", [-.02, 0, True, np.nan])
def test_passive_pipe_resistance(factor):
    pipe = Pipe("A", "B", 100, .1)
    assert pipe.resistance(.02) == pytest.approx(16531.02)
    with pytest.raises(ValueError, match="friction"):
        pipe.resistance(factor)


def test_hazen_williams_tree_preserves_cancellation_and_small_demands():
    pipes = [Pipe(a, b, 100, .2, hazen_williams_c=140) for a, b in ("AB", "BC", "BD", "BE", "AF")]
    demands = dict(A=-.04, B=-.04, C=.04, D=.02, E=-.02, F=.04)
    # Continuity at the B subtree gives zero regardless of the reference.
    # Flows within the accepted demand imbalance, 1e-12 x 0.04 = 4e-14 m3/s,
    # are numerical zero.
    for root in ("A", "B"):
        result = solve_network(pipes, demands, reference_node=root)
        assert result.flows_m3_s == pytest.approx((0, .04, .02, -.02, .04), abs=4e-14)

    # A prescribed increment above that resolution is real laminar duty.
    demands["C"] += 1e-13
    demands["F"] -= 1e-13
    for root in ("A", "B"):
        with pytest.raises(ValueError, match="A->B: laminar"):
            solve_network(pipes, demands, reference_node=root)


@pytest.mark.parametrize("reference_node", ["A", "B"])
def test_idle_hazen_williams_pipe_with_decimal_demands(reference_node):
    pipes = [Pipe(a, b, 100, .2, hazen_williams_c=140) for a, b in ("AB", "BC", "BD")]
    demands = dict(A=0, B=-.03, C=.02, D=.01)
    # A has no demand and one pipe, so A-B is idle. The binary error of
    # -0.03 + 0.02 + 0.01 is 1.7e-18 m3/s, inside 1e-12 x 0.03 = 3e-14 m3/s.
    result = solve_network(pipes, demands, reference_node=reference_node)
    assert result.flows_m3_s == pytest.approx((0, .02, .01), abs=3e-14)


@pytest.mark.parametrize("root", ["A", "B"])
def test_six_node_tree_with_exact_float_balance(root):
    pipes = [Pipe(a, b, 100, .2, hazen_williams_c=140) for a, b in ("AB", "BC", "BD", "AE", "AF")]
    demands = dict(A=-.04, B=-.03, C=.01, D=.02, E=.01, F=.03)
    # Each branch balances in decimal, so A-B is idle. Their binary errors
    # are +1.7e-18 and -1.7e-18 m3/s and cancel exactly in the total.
    assert math.fsum(demands.values()) == 0
    result = solve_network(pipes, demands, reference_node=root)
    assert result.flows_m3_s == pytest.approx((0, .01, .02, .01, .03), abs=4e-14)


@pytest.mark.parametrize("reference_node", ["A", "D"])
@pytest.mark.parametrize(("bridge", "downstream"), [(100, 50), (5, 5)])
def test_hazen_williams_bridge_with_shorter_downstream_legs(reference_node, bridge, downstream):
    pipes = [
        Pipe(a, b, length, d, hazen_williams_c=140)
        for a, b, length, d in [
            ("A", "B", 100, .2), ("A", "C", 100, .2), ("B", "C", bridge, .15),
            ("B", "D", downstream, .2), ("C", "D", downstream, .2),
        ]
    ]
    supply = .1
    result = solve_network(pipes, {"A": -supply, "D": supply}, reference_node=reference_node)
    # Identical outer paths share the supply equally and leave the bridge idle.
    half = supply / 2
    assert result.flows_m3_s == pytest.approx((half, half, 0, half, half), abs=supply * 1e-12)
    assert result.max_loop_residual_m <= 1e-9
    assert result.max_continuity_error_m3_s <= supply * 1e-12

    # A real difference in path resistance drives a nonzero bridge flow.
    pipes[0] = replace(pipes[0], length_m=100.001)
    with pytest.raises(ValueError, match="B->C: laminar"):
        solve_network(pipes, {"A": -supply, "D": supply}, reference_node=reference_node)


def test_hazen_williams_bridge_resolves_zero_and_rejects_laminar_flow():
    pipes = [Pipe(a, b, 100, d, hazen_williams_c=140) for a, b, d in [
        ("A", "B", .2), ("A", "C", .2), ("B", "C", .15),
        ("B", "D", .2), ("C", "D", .2),
    ]]
    demands = {"A": -.1, "D": .1}
    result = solve_network(pipes, demands, max_iterations=np.int32(500))
    # Equal paths split the supply in half. B and C have the same head.
    assert result.flows_m3_s == pytest.approx((.05, .05, 0, .05, .05), abs=1e-12)
    assert result.max_loop_residual_m <= 1e-9
    assert result.max_continuity_error_m3_s < 1e-12
    # Breaking symmetry drives a small but real flow through the bridge.
    pipes[0] = Pipe("A", "B", 100.001, .2, hazen_williams_c=140)
    with pytest.raises(ValueError, match="B->C: laminar"):
        solve_network(pipes, demands)
    # A prescribed flow is never a loop residual, even at a smaller magnitude.
    with pytest.raises(ValueError, match="laminar"):
        solve_network([pipes[0]], {"A": -1e-12, "B": 1e-12})


def test_network_rejects_invalid_settings_even_without_loop_iterations():
    pipes = [Pipe("A", "B", 100, .2, hazen_williams_c=140)]
    for bad in (np.timedelta64(500, "D"), np.datetime64("2022-01-01"), None, True,
                np.bool_(True), np.ma.masked, np.nan, np.inf, 500+0j, "bad"):
        for key in ("max_iterations", "reference_head_m", "tolerance_m", "method",
                    "reference_node", "fluid"):
            with pytest.raises((TypeError, ValueError)):
                solve_network(pipes, {}, **{key: bad})
        with pytest.raises((TypeError, ValueError)):
            solve_network(pipes, {"A": bad})


def test_network_accepts_incompressible_limit_but_refuses_invalid_fluid_properties():
    pipes = [Pipe("A", "B", 100, .2)]
    # The fire-water ring uses infinite bulk modulus for incompressible water.
    fluid = replace(WATER_20C, bulk_modulus=math.inf)
    assert solve_network(pipes, {}, fluid=fluid).flows_m3_s == (0.0,)
    for field in ("density", "bulk_modulus", "kinematic_viscosity"):
        for bad in (None, np.nan, -math.inf, 0, True, np.bool_(True), np.ma.masked,
                    np.timedelta64(1, "D"), np.datetime64("2022-01-01"), 1+0j, "bad"):
            with pytest.raises((TypeError, ValueError), match=field):
                solve_network(pipes, {}, fluid=replace(fluid, **{field: bad}))


def test_hazen_williams_reynolds_boundary():
    pipe = Pipe("A", "B", 100, .15, hazen_williams_c=140)
    # From Re = 4 Q / (pi D nu). Recovering Re through the velocity rounds down.
    q = 2300 * NU * math.pi * pipe.diameter_m / 4
    result = solve_network([pipe], {"A": -q, "B": q})
    assert result.reynolds[0] == pytest.approx(2300, abs=1e-12)
    below = 2299 * NU * math.pi * pipe.diameter_m / 4
    with pytest.raises(ValueError, match="laminar"):
        solve_network([pipe], {"A": -below, "B": below})


def test_symmetric_network_with_two_idle_paths_between_equal_heads():
    pipes = [
        Pipe(a, b, 100, d, hazen_williams_c=140)
        for a, b, d in [("A", "B", .2), ("A", "C", .2), ("B", "C", .15), ("B", "D", .2),
                        ("C", "D", .2), ("B", "E", .15), ("E", "C", .15)]
    ]
    # Symmetry splits 0.1 m3/s into two 0.05 m3/s paths; B and C share a
    # head, so B-C, B-E and E-C are idle. The zero scale is the demand
    # resolution, 1e-12 x 0.1 = 1e-13 m3/s, whatever the idle loop's own flow.
    result = solve_network(pipes, {"A": -.1, "D": .1}, reference_node="B")
    assert result.flows_m3_s == pytest.approx((.05, .05, 0, .05, .05, 0, 0), abs=1e-13)
    assert result.max_loop_residual_m <= 1e-9


@pytest.mark.parametrize(("nodes", "upstream", "length", "diameter"), [
    ("BC", 131, 10, .2),
    ("BCEFGH", 49, 5, .1),
])
def test_idle_cross_connections_at_default_sweep_limit(nodes, upstream, length, diameter):
    pipes = (
        [Pipe("A", x, upstream, .2, hazen_williams_c=140) for x in nodes]
        + [Pipe(x, y, length, diameter, hazen_williams_c=140) for x, y in zip(nodes, nodes[1:])]
        + [Pipe(x, "D", 5, .2, hazen_williams_c=140) for x in nodes]
    )
    supply = .1
    result = solve_network(pipes, {"A": -supply, "D": supply})
    # Equal paths split the supply equally. Every intermediate head is
    # identical, so no cross-connection can carry flow.
    n = len(nodes)
    branch = [supply / n] * n
    expected = branch + [0.0] * (n - 1) + branch
    assert result.iterations <= 500
    assert result.flows_m3_s == pytest.approx(expected, rel=0, abs=1e-13)
    assert result.max_continuity_error_m3_s <= 1e-13
    residual = max(abs(math.fsum(s * result.head_losses_m[i] for i, s in loop))
                   for loop in result.loops)
    assert result.max_loop_residual_m == residual <= 1e-9
    for pipe, flow, loss in zip(pipes, result.flows_m3_s, result.head_losses_m):
        assert loss == pipe_head_loss(pipe, flow).head_loss_m

    # One millimetre of extra length breaks the head symmetry. The
    # resulting small cross-flow is real and outside the model's range.
    pipes[0] = replace(pipes[0], length_m=upstream + .001)
    with pytest.raises(ValueError, match="laminar"):
        solve_network(pipes, {"A": -supply, "D": supply})
