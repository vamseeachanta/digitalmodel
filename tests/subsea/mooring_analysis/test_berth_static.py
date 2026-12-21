"""Static berth solver against hand-worked equilibria and the linearised stiffness of berth_stiffness."""

import numpy as np
import pytest

from digitalmodel.subsea.mooring_analysis.berth_static import (
    ExternalLoad,
    LoadStrain,
    SolverFender,
    SolverLine,
    StaticSolveError,
    solve_berth,
)
from digitalmodel.subsea.mooring_analysis.berth_stiffness import Fender, StiffLine, berth_stiffness

EA = 20000.0
T0 = 50.0
# Unstressed length of a 20 m line pretensioned to 50 kN: L0 = 20 / (1 + 50/20000) = 19.950125 m.
L0_20 = 20.0 / (1 + T0 / EA)
L0_10 = 10.0 / (1 + T0 / EA)


def surge_pair():
    law = LoadStrain.linear(EA)
    return [
        SolverLine("fwd", (50, 0, 0), (70, 0, 0), law, T0, mbl_kn=300),
        SolverLine("aft", (-50, 0, 0), (-70, 0, 0), law, T0, mbl_kn=300),
    ]


def breast_pair():
    law = LoadStrain.linear(EA)
    return [
        SolverLine("b_fwd", (20, 0, 0), (20, 10, 0), law, T0),
        SolverLine("b_aft", (-20, 0, 0), (-20, 10, 0), law, T0),
    ]


FENDER = SolverFender("f1", 0.0, ((0, 0), (1, 1000)), initial_deflection_m=0.1)  # 1000 kN/m, 100 kN at start


def test_zero_load_returns_the_pretension_state():
    # Breast lines pull 2 x 50 = 100 kN toward the berth; the fender at 0.1 m deflection pushes back 100 kN.
    got = solve_berth(breast_pair() + surge_pair(), [FENDER], ExternalLoad(), ship_side_y_m=0.0)
    assert (got.surge_m, got.sway_m, got.yaw_deg) == pytest.approx((0, 0, 0), abs=1e-9)
    assert got.line_tension_kn["b_fwd"] == pytest.approx(50.0)
    assert got.fender_reaction_kn["f1"] == pytest.approx(100.0)
    assert got.initial_imbalance == pytest.approx((0, 0, 0), abs=1e-9)


def test_surge_by_hand_and_slack_line():
    # Surge lines only. fwd length 20 - u, aft 20 + u: T_f - T_a = -2 EA u / L0 = -Fx, so u = Fx L0 / 2EA
    # and T_f = 50 - Fx/2, T_a = 50 + Fx/2. Fx = 60: u = 60 x 19.950125 / 40000 = 0.0299252, T = 20 and 80.
    got = solve_berth(surge_pair(), [], ExternalLoad(fx_kn=60.0), ship_side_y_m=0.0)
    assert got.surge_m == pytest.approx(60 * L0_20 / (2 * EA), rel=1e-6)
    assert got.line_tension_kn["fwd"] == pytest.approx(20.0, abs=1e-5)
    assert got.line_tension_kn["aft"] == pytest.approx(80.0, abs=1e-5)
    assert got.line_utilisation["aft"] == pytest.approx(80 / 300, rel=1e-6)
    # Fx = 120 would need T_f = -10: the forward line goes slack, T_f = 0 and T_a = 120. From
    # EA ((20 + u) / L0 - 1) = 120: u = L0 x 1.006 - 20 = 0.069826 m.
    slack = solve_berth(surge_pair(), [], ExternalLoad(fx_kn=120.0), ship_side_y_m=0.0)
    assert slack.line_tension_kn["fwd"] == 0.0
    assert slack.line_tension_kn["aft"] == pytest.approx(120.0, abs=1e-5)
    assert slack.surge_m == pytest.approx(L0_20 * 1.006 - 20.0, rel=1e-5)
    # The berth feels the aft pull on the aft bitt: 120 kN toward the ship, i.e. +x on the bitt at -70.
    assert slack.berth_load_total_kn == pytest.approx((120.0, 0.0), abs=1e-4)


def test_sway_with_fender_by_hand():
    # Breast lines run along y: length 10 - v. Fender deflection 0.1 + v. Balance (kN, loads toward the berth):
    #   Fy + 2 T - R = 0, 2 T = 2 EA ((10 - v) / L0 - 1) = 100 - 4010 v, R = 1000 (0.1 + v).
    # Taut lines with the fender in contact: Fy = -300 gives v = -300 / 5010 = -0.0598802.
    lines = breast_pair()
    got = solve_berth(lines, [FENDER], ExternalLoad(fy_kn=-300.0), ship_side_y_m=0.0)
    assert got.sway_m == pytest.approx(-300 / 5010, rel=1e-6)
    assert got.fender_reaction_kn["f1"] == pytest.approx(1000 * (0.1 - 300 / 5010), rel=1e-6)  # 40.120 kN
    assert 2 * got.line_tension_kn["b_fwd"] == pytest.approx(340.1198, abs=1e-3)
    # Pushed toward the berth by 501 kN the lines slack (they would need -301 kN): the fender takes it all,
    # R = 501 kN at deflection 0.501 m, sway 0.401 m.
    slack = solve_berth(lines, [FENDER], ExternalLoad(fy_kn=501.0), ship_side_y_m=0.0)
    assert slack.line_tension_kn["b_fwd"] == 0.0 and slack.line_tension_kn["b_aft"] == 0.0
    assert slack.fender_reaction_kn["f1"] == pytest.approx(501.0, rel=1e-6)
    assert slack.sway_m == pytest.approx(0.401, rel=1e-5)
    assert slack.berth_load_total_kn[1] == pytest.approx(501.0, rel=1e-6)


def test_open_fender_carries_nothing():
    # Pulled off the berth by 1002 kN the fender opens (deflection -0.125 m) and R = 0:
    # 2 T = 100 - 4010 v = 1002 gives v = -902 / 4010 = -0.224938 m.
    got = solve_berth(breast_pair(), [FENDER], ExternalLoad(fy_kn=-1002.0), ship_side_y_m=0.0)
    assert got.fender_reaction_kn["f1"] == 0.0
    assert got.sway_m == pytest.approx(-902 / 4010, rel=1e-6)
    assert got.fender_deflection_m["f1"] == pytest.approx(0.1 - 0.224938, abs=1e-5)


def test_small_loads_match_the_linearised_stiffness():
    # An uneven plan with a yaw load: the offsets for a small load must equal K^-1 F from berth_stiffness
    # built on the same stiffness (EA / L0) and pretension. Loads are small, so the geometry barely moves.
    law = LoadStrain.linear(EA)
    ends = {
        "a": ((45, 0, 5), (62, 12, 1)),
        "b": ((30, 0, 5), (28, 14, 1)),
        "c": ((-30, 0, 5), (-24, 13, 1)),
        "d": ((-48, 0, 5), (-70, 6, 1)),
    }
    lines = [SolverLine(n, f, b, law, T0) for n, (f, b) in ends.items()]
    # The same pretension must hold at the design position, or the comparison is of different states.
    stiff = []
    for ln in lines:
        length = float(np.linalg.norm(np.subtract(ln.bitt, ln.fairlead)))
        rest = length / (1 + T0 / EA)
        stiff.append(StiffLine(ln.name, ln.fairlead, ln.bitt, EA / rest, T0))
    fender = SolverFender("f", 5.0, ((0, 0), (1, 800)), initial_deflection_m=0.2)
    load = ExternalLoad(fx_kn=1.0, fy_kn=-0.5, mz_knm=20.0)
    got = solve_berth(lines, [fender], load, ship_side_y_m=0.0)
    base = solve_berth(lines, [fender], ExternalLoad(), ship_side_y_m=0.0)
    k = berth_stiffness(stiff, [Fender(5.0, 800.0, compression_m=0.2)]).matrix
    # The design position is not balanced for this plan, so compare the change from the zero-load state.
    delta = np.array(
        [got.surge_m - base.surge_m, got.sway_m - base.sway_m, np.radians(got.yaw_deg - base.yaw_deg)]
    )
    expected = np.linalg.solve(k, [1.0, -0.5, 20.0])
    assert delta == pytest.approx(expected, rel=2e-2, abs=1e-6)


def test_nonlinear_law_and_inverse():
    # Strain-tension points: tension 0, 100 kN at 1 %, 400 kN at 3 %. Strain at 250 kN = 0.01 + 0.02 x 150/300.
    law = LoadStrain(((0, 0), (0.01, 100.0), (0.03, 400.0)))
    assert law.strain(250.0) == pytest.approx(0.02)
    assert law.tension(0.02) == pytest.approx(250.0)
    assert law.tension(-0.01) == 0.0
    assert law.tension(0.04) == pytest.approx(550.0)  # last slope 15000 kN continues
    # A pretensioned surge pair on this law, loaded by hand: both lines 20 m long at 250 kN, L0 = 20 / 1.02.
    lines = [
        SolverLine("fwd", (50, 0, 0), (70, 0, 0), law, 250.0),
        SolverLine("aft", (-50, 0, 0), (-70, 0, 0), law, 250.0),
    ]
    got = solve_berth(lines, [], ExternalLoad(fx_kn=100.0), ship_side_y_m=0.0)
    # Both stay on the 15000 kN/unit-strain branch above 100 kN: T = 250 +- 50. Strain moves by 50 / 15000 =
    # 0.003333, so u = L0 x 0.003333 = 19.607843 x 0.003333 = 0.065359 m.
    assert got.line_tension_kn["aft"] == pytest.approx(300.0, abs=1e-4)
    assert got.line_tension_kn["fwd"] == pytest.approx(200.0, abs=1e-4)
    assert got.surge_m == pytest.approx(0.0653595, rel=1e-4)


def test_mbl_flag_and_inputs_and_non_convergence():
    got = solve_berth(surge_pair(), [], ExternalLoad(fx_kn=600.0), ship_side_y_m=0.0)
    assert got.line_over_mbl == ("aft",)
    with pytest.raises(StaticSolveError):
        solve_berth([], [], ExternalLoad(fx_kn=10.0), ship_side_y_m=0.0)
    with pytest.raises(ValueError, match="start at"):
        LoadStrain(((0.1, 5.0), (0.2, 9.0)))
    with pytest.raises(ValueError, match="strictly"):
        SolverFender("f", 0.0, ((0, 0), (1, 5), (1, 6)))
    with pytest.raises(ValueError, match="unique"):
        solve_berth(surge_pair() + surge_pair(), [], ExternalLoad(), ship_side_y_m=0.0)
