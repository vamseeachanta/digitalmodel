"""Required wall from the regime of the wall solved for, structural copies (#5381, PRO-67).

The two ``structural/pipe_capacity`` copies chose the thin- or thick-wall
formula from Design_WT, as asset_integrity did before #5380. They now call the
same calculation (``structural.pipe_capacity.burst_regime``). The hand cases
are those of ``tests/asset_integrity/test_required_wall_regime_5376.py``; each
runs on both copies and puts the required wall back into the burst pressure of
the same class. On main the burst pressure took its regime from Design_WT
too, so a wall from the wrong formula still returned the design pressure;
the values quoted below as "main" are those of the copies on main.
Units are consistent but arbitrary (psi and in).
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.pipe_capacity.common.PipeCapacity import (
    PipeCapacity as CommonPipeCapacity,
)
from digitalmodel.structural.pipe_capacity.custom.PipeCapacity import (
    PipeCapacity as CustomPipeCapacity,
)

PIPE = "Outer_Pipe"
OD = 12.0
CODE = "TEST"


@pytest.fixture(
    params=[CommonPipeCapacity, CustomPipeCapacity], ids=["common", "custom"]
)
def cls(request):
    return request.param


def _capacity(cls, differential, design_wt, *, transition):
    cfg = {
        PIPE: {
            "Geometry": {"Nominal_OD": OD, "Design_WT": design_wt},
            "Material": {
                "SMYS": 60_000.0,
                "SMUS": 75_000.0,
                "WeldFactor": {"Seamless": 1.0},
            },
        },
        "Design": [
            {
                "Load Condition": {PIPE: "internal_pressure"},
                "InternalPressure": {PIPE: differential + 100.0},
                "ExternalPressure": {PIPE: 100.0},
                "Material": {"temperature_derating": {PIPE: {CODE: 1.0}}},
            }
        ],
        # Barlow reads a scalar design factor, RP 1111 an Fd block; the test
        # gives each method its own configuration.
        "DesignFactors": {CODE: {"D_over_T_Trasition_Ratio": transition}},
    }
    return cls(cfg)


# ---- modified Barlow: S = 60,000 x 0.72 = 43,200 psi; thin for D/t >= 20 (t <= 0.6 in) ----


def _barlow(cls, differential, design_wt):
    pc = _capacity(cls, differential, design_wt, transition=20.0)
    pc.cfg["DesignFactors"][CODE]["internal_pressure"] = 0.72
    wall = pc.evaluate_burst_minimum_thickness_modified_burlow_equation(PIPE, CODE, 0)
    burst = pc.evaluate_burst_pressure_modified_burlow_equation(PIPE, CODE, 0, wall)
    return wall, burst


def test_barlow_thin_side_with_a_thick_nominal_wall(cls):
    # 2,160 x 12 / (2 x 43,200) = 0.300 in, D/t 40. Main used the thick form
    # because Design_WT 1.0 in has D/t 12, giving 25,920 / 88,560 = 0.292683 in.
    wall, burst = _barlow(cls, 2_160.0, design_wt=1.0)
    assert wall == pytest.approx(0.300, rel=1e-12)
    assert burst == pytest.approx(2_260.0, rel=1e-12)  # differential + external


def test_barlow_thick_side_with_a_thin_nominal_wall(cls):
    # 7,200 x 12 / (86,400 + 7,200) = 0.923077 in, D/t 13. Main used the thin
    # form for Design_WT 0.5 in and gave 1.000 in.
    wall, burst = _barlow(cls, 7_200.0, design_wt=0.5)
    assert wall == pytest.approx(86_400 / 93_600, rel=1e-12)
    assert burst == pytest.approx(7_300.0, rel=1e-12)


def test_barlow_thin_solution_exactly_at_the_transition(cls):
    # 4,320 x 12 / 86,400 = 0.600 in, D/t 20: thin form, exact. Main gave the
    # thick-form 4,320 x 12 / 90,720 = 0.571429 in for Design_WT 1.0 in.
    wall, burst = _barlow(cls, 4_320.0, design_wt=1.0)
    assert wall == pytest.approx(0.600, rel=1e-12)
    assert burst == pytest.approx(4_420.0, rel=1e-12)


def test_barlow_jump_at_the_transition_gives_the_first_thick_wall(cls):
    # Thin form 0.611111 in (D/t 19.6, thick regime) and thick form 0.581498 in
    # (D/t 20.6, thin regime) both lie outside their regimes. The answer is the
    # first wall of the thick regime, just above 0.600 in, where the capacity is
    # 2 x 0.6 x 43,200 / 11.4 = 4,547.37 psi >= 4,400 psi. Main returned
    # 0.581498 in, whose own (thin) capacity is 4,186.77 psi < 4,400 psi.
    wall, burst = _barlow(cls, 4_400.0, design_wt=1.0)
    assert wall == pytest.approx(0.600, rel=1e-12) and wall > 0.6
    assert burst - 100.0 == pytest.approx(2 * 0.6 * 43_200 / 11.4, rel=1e-9)
    assert burst - 100.0 >= 4_400.0


def test_barlow_thin_candidate_beyond_od_half_does_not_block_a_thick_answer(cls):
    # 50,000 x 12 / 86,400 = 6.944 in is above OD/2 = 6 in, so it is outside
    # the thin regime; the thick form gives 600,000 / 136,400 = 4.398827 in
    # (D/t 2.73). Codex review on #5380: both candidates were checked, so the
    # solvable input raised ValueError.
    wall, burst = _barlow(cls, 50_000.0, design_wt=1.0)
    assert wall == pytest.approx(600_000 / 136_400, rel=1e-12)
    assert burst == pytest.approx(50_100.0, rel=1e-9)


# ---- API RP 1111: Fd (SMYS + SMUS) = 0.9 x 135,000 = 121,500 psi; thick for D/t <= 15 ----


def _rp1111(cls, differential, design_wt):
    pc = _capacity(cls, differential, design_wt, transition=15.0)
    pc.cfg["DesignFactors"][CODE]["internal_pressure"] = {"Fd": 0.9}
    wall = pc.evaluate_burst_minimum_thickness_API_RP_1111(PIPE, CODE, 0)
    burst = pc.evaluate_burst_pressure_API_RP_1111(PIPE, CODE, 0, wall)
    return wall, burst


def test_rp1111_thin_side_with_a_thick_nominal_wall(cls):
    # Thin form at t = 0.400 in: 0.90 x 121,500 x 0.4 / 11.6 = 3,770.69 psi.
    # Main: the common copy gave the thick-form 0.399847 in for Design_WT 1.0 in;
    # the custom copy already gave 0.400 in (#4277 item 31).
    differential = 0.90 * 121_500 * 0.4 / 11.6
    wall, burst = _rp1111(cls, differential, design_wt=1.0)
    assert wall == pytest.approx(0.400, rel=1e-12)
    assert burst == pytest.approx(differential, rel=1e-12)


def test_rp1111_thick_side_with_a_thin_nominal_wall(cls):
    # Thick form at t = 1.200 in: 0.45 x 121,500 x ln(12 / 9.6) = 12,200.38 psi.
    # Main: the common copy used the thin form for Design_WT 0.5 in and gave
    # 1.204476 in; the custom copy already gave 1.200 in.
    differential = 0.45 * 121_500 * math.log(12 / 9.6)
    wall, burst = _rp1111(cls, differential, design_wt=0.5)
    assert wall == pytest.approx(1.200, rel=1e-12)
    assert burst == pytest.approx(differential, rel=1e-12)


def test_rp1111_jump_at_the_transition_gives_the_transition_wall(cls):
    # 7,815 psi: thin form 0.800410 in (D/t 14.99, thick regime), thick form
    # 0.799118 in (D/t 15.02, thin regime). The answer is t = 12 / 15 = 0.800 in,
    # the first thick wall: 0.45 x 121,500 x ln(12 / 10.4) = 7,824.06 psi.
    # Main: the common copy returned the thick-form 0.799140 in, which lies in the
    # thin regime; the custom copy returned the thin-form 0.800410 in, a
    # thicker wall than needed (capacity 7,828.35 psi).
    wall, burst = _rp1111(cls, 7_815.0, design_wt=1.0)
    assert wall == pytest.approx(0.800, rel=1e-12)
    assert burst == pytest.approx(0.45 * 121_500 * math.log(12 / 10.4), rel=1e-9)
    assert burst >= 7_815.0


def test_no_net_internal_pressure_needs_no_burst_wall(cls):
    pc = _capacity(cls, -100.0, design_wt=0.5, transition=20.0)
    pc.cfg["DesignFactors"][CODE]["internal_pressure"] = 0.72
    assert (
        pc.evaluate_burst_minimum_thickness_modified_burlow_equation(PIPE, CODE, 0)
        == 0.0
    )


@pytest.mark.parametrize("side", ["InternalPressure", "ExternalPressure"])
def test_riser_fluid_column(cls, side):
    capacity = _capacity(cls, 0, 1, transition=30)
    cfg = capacity.cfg
    cfg[PIPE]["Geometry"]["Nominal_OD"] = 10
    cfg[PIPE]["Material"].update(SMYS=80000, SMUS=100000)
    cfg["DesignFactors"][CODE]["internal_pressure"] = {"Fd": 0.67}
    case = cfg["Design"][0]
    case["InternalPressure"][PIPE] = 5000
    case["ExternalPressure"][PIPE] = 0
    case[side][PIPE] = {"fluid_density": 0.037, "fluid_column": 1000}
    net = 444 if side == "InternalPressure" else 5000 - 444
    # RP 1111 inverse, D/t > 30 for 444 psi, log branch for 4556 psi.
    expected = 10 * net / (0.90 * 120600 + net) if net == 444 else 5 * (1 - math.exp(-net / 54270))
    assert capacity.evaluate_burst_minimum_thickness_API_RP_1111(
        PIPE, CODE, 0
    ) == pytest.approx(expected)


RISER = "API RP 1111-2009 Risers"
PIPELINE = "API RP 1111-2009 Pipelines"


def _indexed_config(targets):
    code = RISER
    return {
        "basename": "Result",
        PIPE: {
            "Geometry": {"Nominal_OD": 300, "Design_WT": 25, "Corrosion_Allowance": 1},
            "Material": {"SMYS": 450, "SMUS": 535},
        },
        "DesignFactors": {code: {"internal_pressure": {"Fd": 0.9}, "D_over_T_Trasition_Ratio": 15}},
        "Design": [
            {"Code": [{PIPE: code}], "Load Condition": {PIPE: "internal_pressure"},
             "InternalPressure": {PIPE: target}, "ExternalPressure": {PIPE: 0}}
            for target in targets
        ],
    }


@pytest.mark.parametrize("targets", [(60, 30), (30, 60)])
def test_indexed_wall_results(cls, targets):
    cfg = _indexed_config(targets)
    cfg["Result"] = {PIPE: None, "Inner_Pipe": None}
    cls(cfg).evaluate_load_conditions(PIPE)
    assert cfg["Result"]["Inner_Pipe"] is None
    result = cfg["Result"][PIPE]["internal_pressure"][RISER]
    # Module report H2, one root on each side of D/t = 15.
    walls = {60: 150 * (1 - math.exp(-60 / 398.925)), 30: 300 * 30 / (797.85 + 30)}
    assert result["governing_load_index"]["Zero Corrosion Allowance"] == targets.index(60)
    for index, target in enumerate(targets):
        row = result["by_load_index"][index]["minimum_thickness"]
        assert row["Zero Corrosion Allowance"] == pytest.approx(walls[target])
        assert row["With Corrosion Allowance"] == pytest.approx(walls[target] + 1)


@pytest.mark.parametrize("targets", [(60, 30), (60, 30, 30)])
def test_recalculate_governing_pressure_case(cls, targets):
    cfg = _indexed_config(targets)
    engine = cls(cfg)
    engine.evaluate_load_conditions(PIPE)
    result = cfg["Result"][PIPE]["internal_pressure"][RISER]
    cfg["Design"][0]["InternalPressure"][PIPE] = np.int32(10)
    engine.internal_pressure(PIPE, RISER, np.int32(0))

    # Report H2, thin branch at both pressures. The last equal maximum wins.
    strength = 0.90 * 0.9 * (450 + 535)
    for tag, allowance in (("Zero Corrosion Allowance", 0), ("With Corrosion Allowance", 1)):
        assert result["governing_load_index"][tag] == len(targets) - 1
        for i, pressure in enumerate((10, *targets[1:])):
            wall = 300 * pressure / (strength + pressure) + allowance
            assert result["by_load_index"][i]["minimum_thickness"][tag] == pytest.approx(wall)
        assert result["minimum_thickness"][tag] == result["by_load_index"][0]["minimum_thickness"][tag]


def test_recalculate_only_compares_cases_with_the_same_tag(cls):
    cfg = {"basename": "Result"}
    engine = cls(cfg)
    for i, tag, wall in [(0, "a", 4), (1, "a", 3), (2, "b", 5), (0, "a", 2)]:
        engine.update_pressure_results(wall, PIPE, 30, RISER, 25, "internal_pressure", tag, i)
    result = cfg["Result"][PIPE]["internal_pressure"][RISER]
    assert result["governing_load_index"] == {"a": 1, "b": 2}


@pytest.mark.parametrize("initial", [None, {PIPE: None}, {PIPE: {"internal_pressure": {RISER: None}}}])
def test_null_result_mappings(cls, initial):
    cfg = _indexed_config([np.int32(30)])
    cfg["Result"] = initial
    cls(cfg).evaluate_load_conditions(PIPE)
    row = cfg["Result"][PIPE]["internal_pressure"][RISER]["by_load_index"][0]
    assert row["minimum_thickness"]["Zero Corrosion Allowance"] == pytest.approx(9000 / 827.85)


def test_repeated_sweep_discards_absent_codes_and_empty_design(cls):
    cfg = _indexed_config([60, 30])
    cfg["DesignFactors"][PIPELINE] = cfg["DesignFactors"][RISER]
    cfg["Design"][0]["Code"][0][PIPE] = PIPELINE
    other = {"internal_pressure": {RISER: {"governing_load_index": {"tag": 3}}}}
    cfg["Result"] = {"Inner_Pipe": other, PIPE: {"internal_pressure": {RISER: {"note": "keep"}}}}
    engine = cls(cfg)
    engine.evaluate_load_conditions(PIPE)
    results = cfg["Result"][PIPE]["internal_pressure"]
    tag = "Zero Corrosion Allowance"
    assert results[RISER]["governing_load_index"][tag] == 1
    cfg["Design"].pop()
    engine.evaluate_load_conditions(PIPE)
    assert not results[RISER].get("by_load_index")
    assert not results[RISER].get("governing_load_index")
    assert results[RISER]["note"] == "keep"
    assert results[PIPELINE]["governing_load_index"][tag] == 0
    cfg["Design"].clear()
    cls(cfg).evaluate_load_conditions(PIPE)
    for code in (PIPELINE, RISER):
        assert not results[code].get("by_load_index")
        assert not results[code].get("governing_load_index")
    assert cfg["Result"]["Inner_Pipe"]["internal_pressure"][RISER]["governing_load_index"] == {"tag": 3}


@pytest.mark.parametrize("field", ["minimum_thickness", "pressure", "thickness", "load_condition_index"])
def test_pressure_result_numeric_domain(cls, field):
    cfg = {"basename": "Result"}
    engine = cls(cfg)
    values = dict(minimum_thickness=np.int32(1), pipe_flag=PIPE, pressure=np.int32(30),
                  specification_code=RISER, thickness=np.int32(25), load_condition="internal_pressure",
                  custom_tag="tag", load_condition_index=np.int32(0))
    for bad in (True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), math.nan,
                math.inf, -1, None, np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j, "bad"):
        with pytest.raises((TypeError, ValueError), match=field):
            engine.update_pressure_results(**{**values, field: bad})
    assert "Result" not in cfg
    engine.update_pressure_results(**values)
    result = cfg["Result"][PIPE]["internal_pressure"][RISER]
    assert result["by_load_index"][0]["minimum_thickness"]["tag"] == 1
