"""Required wall from the regime of the wall being solved for (#5376, PRO-66).

Units are consistent but arbitrary (psi and in). Each case puts the required
wall back into the burst pressure of the same class.
"""

import math

import pytest

from digitalmodel.asset_integrity.custom.PipeCapacity import PipeCapacity

PIPE = "Outer_Pipe"
OD = 12.0
CODE = "TEST"


def _capacity(differential, design_wt, *, transition):
    cfg = {
        PIPE: {
            "Geometry": {"Nominal_OD": OD, "Design_WT": design_wt},
            "Material": {"SMYS": 60_000.0, "SMUS": 75_000.0,
                         "WeldFactor": {"Seamless": 1.0}},
        },
        "Design": [{
            "Load Condition": {PIPE: "internal_pressure"},
            "InternalPressure": {PIPE: differential + 100.0},
            "ExternalPressure": {PIPE: 100.0},
            "Material": {"temperature_derating": {PIPE: {CODE: 1.0}}},
        }],
        # Barlow reads a scalar design factor, RP 1111 an Fd block; the test
        # gives each method its own configuration.
        "DesignFactors": {CODE: {"D_over_T_Trasition_Ratio": transition}},
    }
    return PipeCapacity(cfg)


# ---- modified Barlow: S = 60,000 x 0.72 = 43,200 psi; thin for D/t >= 20 (t <= 0.6 in) ----


def _barlow(differential, design_wt):
    pc = _capacity(differential, design_wt, transition=20.0)
    pc.cfg["DesignFactors"][CODE]["internal_pressure"] = 0.72
    wall = pc.evaluate_burst_minimum_thickness_modified_burlow_equation(PIPE, CODE, 0)
    burst = pc.evaluate_burst_pressure_modified_burlow_equation(PIPE, CODE, 0, wall)
    return wall, burst


def test_barlow_thin_side_with_a_thick_nominal_wall():
    # 2,160 x 12 / (2 x 43,200) = 0.300 in, D/t 40. Main used the thick form
    # because Design_WT 1.0 in has D/t 12, giving 25,920 / 88,560 = 0.292683 in.
    wall, burst = _barlow(2_160.0, design_wt=1.0)
    assert wall == pytest.approx(0.300, rel=1e-12)
    assert burst == pytest.approx(2_260.0, rel=1e-12)  # differential + external


def test_barlow_thick_side_with_a_thin_nominal_wall():
    # 7,200 x 12 / (86,400 + 7,200) = 0.923077 in, D/t 13. Main used the thin
    # form for Design_WT 0.5 in and gave 1.000 in.
    wall, burst = _barlow(7_200.0, design_wt=0.5)
    assert wall == pytest.approx(86_400 / 93_600, rel=1e-12)
    assert burst == pytest.approx(7_300.0, rel=1e-12)


def test_barlow_thin_solution_exactly_at_the_transition():
    # 4,320 x 12 / 86,400 = 0.600 in, D/t 20: thin form, exact. Main gave the
    # thick-form 0.585366 in for Design_WT 1.0 in.
    wall, burst = _barlow(4_320.0, design_wt=1.0)
    assert wall == pytest.approx(0.600, rel=1e-12)
    assert burst == pytest.approx(4_420.0, rel=1e-12)


def test_barlow_jump_at_the_transition_gives_the_first_thick_wall():
    # Thin form 0.611111 in (D/t 19.6, thick regime) and thick form 0.581498 in
    # (D/t 20.6, thin regime) both lie outside their regimes. The answer is the
    # first wall of the thick regime, just above 0.600 in, where the capacity is
    # 2 x 0.6 x 43,200 / 11.4 = 4,547.37 psi >= 4,400 psi. Main returned
    # 0.581498 in, whose own (thin) capacity is 4,186.77 psi < 4,400 psi.
    wall, burst = _barlow(4_400.0, design_wt=1.0)
    assert wall == pytest.approx(0.600, rel=1e-12) and wall > 0.6
    assert burst - 100.0 == pytest.approx(2 * 0.6 * 43_200 / 11.4, rel=1e-9)
    assert burst - 100.0 >= 4_400.0


# ---- API RP 1111: Fd (SMYS + SMUS) = 0.9 x 135,000 = 121,500 psi; thick for D/t <= 15 ----


def _rp1111(differential, design_wt):
    pc = _capacity(differential, design_wt, transition=15.0)
    pc.cfg["DesignFactors"][CODE]["internal_pressure"] = {"Fd": 0.9}
    wall = pc.evaluate_burst_minimum_thickness_API_RP_1111(PIPE, CODE, 0)
    burst = pc.evaluate_burst_pressure_API_RP_1111(PIPE, CODE, 0, wall)
    return wall, burst


def test_rp1111_thin_side_with_a_thick_nominal_wall():
    # Thin form at t = 0.400 in: 0.90 x 121,500 x 0.4 / 11.6 = 3,770.69 psi.
    differential = 0.90 * 121_500 * 0.4 / 11.6
    wall, burst = _rp1111(differential, design_wt=1.0)
    assert wall == pytest.approx(0.400, rel=1e-12)
    assert burst == pytest.approx(differential, rel=1e-12)


def test_rp1111_thick_side_with_a_thin_nominal_wall():
    # Thick form at t = 1.200 in: 0.45 x 121,500 x ln(12 / 9.6) = 12,200.38 psi.
    # Main used the thin form for Design_WT 0.5 in and gave 1.204545 in.
    differential = 0.45 * 121_500 * math.log(12 / 9.6)
    wall, burst = _rp1111(differential, design_wt=0.5)
    assert wall == pytest.approx(1.200, rel=1e-12)
    assert burst == pytest.approx(differential, rel=1e-12)


def test_rp1111_jump_at_the_transition_gives_the_transition_wall():
    # 7,815 psi: thin form 0.800410 in (D/t 14.99, thick regime), thick form
    # 0.799118 in (D/t 15.02, thin regime). The answer is t = 12 / 15 = 0.800 in,
    # the first thick wall: 0.45 x 121,500 x ln(12 / 10.4) = 7,824.06 psi.
    # Main returned 0.799118 in, whose own (thin) capacity is 7,801.5 psi.
    wall, burst = _rp1111(7_815.0, design_wt=1.0)
    assert wall == pytest.approx(0.800, rel=1e-12)
    assert burst == pytest.approx(0.45 * 121_500 * math.log(12 / 10.4), rel=1e-9)
    assert burst >= 7_815.0


def test_no_net_internal_pressure_needs_no_burst_wall():
    pc = _capacity(-100.0, design_wt=0.5, transition=20.0)
    pc.cfg["DesignFactors"][CODE]["internal_pressure"] = 0.72
    assert pc.evaluate_burst_minimum_thickness_modified_burlow_equation(PIPE, CODE, 0) == 0.0
