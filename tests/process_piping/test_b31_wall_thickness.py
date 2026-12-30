"""Independent SI hand checks for the four-code ASME B31 wall comparison.

Reference pipe: NPS 12 (OD 323.9 mm), 10 MPa internal gauge pressure, design
temperature 100 C, Grade B carbon steel (SMYS 241 MPa, SMTS 414 MPa), 3 mm
corrosion allowance, 12.5 % negative mill tolerance, seamless (all joint
factors 1). Allowable stresses are the tensile basis values below SMTS/3.5
(B31.1, 118 MPa) and SMTS/3 (B31.3, 138 MPa); they are test inputs, not
values read from a code table.
"""

from dataclasses import fields, replace
import math

import pytest

from digitalmodel.process_piping import (
    B31WallCase,
    GasPipeline,
    LiquidPipeline,
    PowerPiping,
    ProcessPiping,
    compare_b31_wall_thickness,
    pressure_thickness,
    PressureDesign,
)


@pytest.fixture
def case():
    return B31WallCase(
        pressure_pa=10e6,
        outside_diameter_m=0.3239,
        corrosion_allowance_m=0.003,
        mill_tolerance_fraction=0.125,
        smys_pa=241e6,
        smts_pa=414e6,
        b31_1=PowerPiping(118e6, 1, 1, 0.4),
        b31_3=ProcessPiping(138e6, 1, 1, 0.4),
        b31_4=LiquidPipeline(0.72, 1),
        b31_8=GasPipeline(0.72, 1, 1),
    )


def by_code(result):
    return {r.code: r for r in result.results}


def test_reference_case_by_hand(case):
    r = by_code(compare_b31_wall_thickness(case))
    # B31.1: 10e6*0.3239/[2*(118e6+0.4*10e6)] = 3.239e6/244e6
    assert r["ASME B31.1"].pressure_design_thickness_m == pytest.approx(0.01327459016, rel=1e-9)
    assert r["ASME B31.1"].minimum_thickness_m == pytest.approx(0.01627459016, rel=1e-9)
    assert r["ASME B31.1"].nominal_thickness_m == pytest.approx(0.01859953161, rel=1e-9)
    # B31.3: 3.239e6/284e6, then +0.003 and /0.875
    assert r["ASME B31.3"].pressure_design_thickness_m == pytest.approx(0.01140492958, rel=1e-9)
    assert r["ASME B31.3"].nominal_thickness_m == pytest.approx(0.01646277666, rel=1e-9)
    # B31.4 and B31.8 at F=0.72, E=T=1: 3.239e6/(2*0.72*241e6) = 3.239e6/347.04e6
    for code in ("ASME B31.4", "ASME B31.8"):
        assert r[code].pressure_design_thickness_m == pytest.approx(0.009333218073, rel=1e-9)
        assert r[code].nominal_thickness_m == pytest.approx(0.01233321807, rel=1e-9)
        assert r[code].stress_basis_pa == pytest.approx(173.52e6)
        assert not r[code].mill_tolerance_applied
    assert r["ASME B31.1"].mill_tolerance_applied
    assert r["ASME B31.1"].stress_basis_pa == 118e6


def test_mcp_worked_case_5051(case):
    """The case the website port checks against, in mm as stated in #5051."""
    r = by_code(compare_b31_wall_thickness(case))
    expected_mm = {  # pressure design, minimum, nominal
        "ASME B31.1": (13.275, 16.275, 18.600),
        "ASME B31.3": (11.405, 14.405, 16.463),
        "ASME B31.4": (9.333, 12.333, 12.333),
        "ASME B31.8": (9.333, 12.333, 12.333),
    }
    assert set(r) == set(expected_mm)
    for code, (design, minimum, nominal) in expected_mm.items():
        assert r[code].pressure_design_thickness_m * 1e3 == pytest.approx(design, abs=5.1e-4)
        assert r[code].minimum_thickness_m * 1e3 == pytest.approx(minimum, abs=5.1e-4)
        assert r[code].nominal_thickness_m * 1e3 == pytest.approx(nominal, abs=5.1e-4)


def test_input_names_are_stable():
    """The website port maps these names one to one."""
    names = {c.__name__: [f.name for f in fields(c)] for c in (
        B31WallCase, PowerPiping, ProcessPiping, LiquidPipeline, GasPipeline)}
    assert names == {
        "B31WallCase": [
            "pressure_pa", "outside_diameter_m", "corrosion_allowance_m",
            "mill_tolerance_fraction", "smys_pa", "smts_pa",
            "b31_1", "b31_3", "b31_4", "b31_8"],
        "PowerPiping": [
            "allowable_stress_pa", "joint_efficiency", "weld_strength_factor", "y"],
        "ProcessPiping": [
            "allowable_stress_pa", "quality_factor", "weld_strength_factor", "y"],
        "LiquidPipeline": ["design_factor", "joint_factor"],
        "GasPipeline": [
            "design_factor", "joint_factor", "temperature_derating_factor"],
    }


BAD_VALUES = (math.nan, math.inf, -1.0, None, True)


@pytest.mark.parametrize("value", BAD_VALUES)
@pytest.mark.parametrize("name", [
    "pressure_pa", "outside_diameter_m", "corrosion_allowance_m",
    "mill_tolerance_fraction", "smys_pa", "smts_pa"])
def test_bad_pipe_input_is_named(case, name, value):
    with pytest.raises(ValueError, match=name):
        compare_b31_wall_thickness(replace(case, **{name: value}))


@pytest.mark.parametrize("value", BAD_VALUES)
@pytest.mark.parametrize("block, name", [
    (b, f.name) for b, c in (
        ("b31_1", PowerPiping), ("b31_3", ProcessPiping),
        ("b31_4", LiquidPipeline), ("b31_8", GasPipeline)) for f in fields(c)])
def test_bad_code_block_input_is_named_with_its_block(case, block, name, value):
    bad = replace(getattr(case, block), **{name: value})
    with pytest.raises(ValueError, match=rf"{block}\.{name}\b"):
        compare_b31_wall_thickness(replace(case, **{block: bad}))


def test_unused_strength_is_still_checked(case):
    """A bad SMYS used to pass when only B31.1 or B31.3 was requested."""
    only_piping = replace(case, b31_4=None, b31_8=None)
    for value in (math.nan, 500e6):
        with pytest.raises(ValueError, match="smys_pa"):
            compare_b31_wall_thickness(replace(only_piping, smys_pa=value))


def test_governing_and_order(case):
    result = compare_b31_wall_thickness(case)
    assert [x.code for x in result.results] == [
        "ASME B31.1", "ASME B31.3", "ASME B31.4", "ASME B31.8"]
    assert result.governing_code == "ASME B31.1"
    assert result.governing_nominal_thickness_m == result.results[0].nominal_thickness_m
    assert result.thinnest_nominal_thickness_m == result.results[2].nominal_thickness_m
    # Tie between B31.4 and B31.8 goes to the first in code order.
    only_pipelines = replace(case, b31_1=None, b31_3=None)
    assert compare_b31_wall_thickness(only_pipelines).governing_code == "ASME B31.4"


def test_b31_3_matches_pressure_thickness(case):
    direct = pressure_thickness(PressureDesign(
        10e6, 0.3239, 138e6, 1, 1, 0.4, 0.003, 0, 0.125))
    r = by_code(compare_b31_wall_thickness(case))["ASME B31.3"]
    assert r.nominal_thickness_m == direct.minimum_nominal_thickness_m
    assert r.citations == direct.citations


def test_factors_move_the_wall(case):
    base = by_code(compare_b31_wall_thickness(case))
    class3 = by_code(compare_b31_wall_thickness(
        replace(case, b31_8=GasPipeline(0.5, 1, 1))))["ASME B31.8"]
    # 3.239e6/(2*0.5*241e6) = 0.01343983402 m
    assert class3.pressure_design_thickness_m == pytest.approx(0.01343983402, rel=1e-9)
    derated = by_code(compare_b31_wall_thickness(
        replace(case, b31_8=GasPipeline(0.72, 1, 0.9))))["ASME B31.8"]
    assert derated.pressure_design_thickness_m == pytest.approx(
        base["ASME B31.8"].pressure_design_thickness_m / 0.9, rel=1e-12)
    erw = by_code(compare_b31_wall_thickness(
        replace(case, b31_1=PowerPiping(118e6, 0.85, 1, 0.4))))["ASME B31.1"]
    assert erw.pressure_design_thickness_m > base["ASME B31.1"].pressure_design_thickness_m
    no_mill = by_code(compare_b31_wall_thickness(
        replace(case, mill_tolerance_fraction=0)))
    assert no_mill["ASME B31.1"].nominal_thickness_m == no_mill["ASME B31.1"].minimum_thickness_m
    assert no_mill["ASME B31.4"].nominal_thickness_m == base["ASME B31.4"].nominal_thickness_m


def test_single_code_blocks(case):
    for keep in ("b31_1", "b31_3", "b31_4", "b31_8"):
        blocks = {k: None for k in ("b31_1", "b31_3", "b31_4", "b31_8") if k != keep}
        result = compare_b31_wall_thickness(replace(case, **blocks))
        assert len(result.results) == 1


@pytest.mark.parametrize(
    "changes,match",
    [
        (dict(pressure_pa=-1), "pressure_pa"),
        (dict(pressure_pa=math.nan), "pressure_pa"),
        (dict(outside_diameter_m=0), "outside_diameter_m"),
        (dict(corrosion_allowance_m=-0.001), "corrosion"),
        (dict(mill_tolerance_fraction=1), "mill"),
        (dict(b31_1=None, b31_3=None, b31_4=None, b31_8=None), "at least one"),
        (dict(smts_pa=None), "smts_pa is required"),
        (dict(smys_pa=None), "smys_pa is required"),
        (dict(smys_pa=500e6), "SMYS must not exceed SMTS"),
        (dict(b31_1=PowerPiping(120e6, 1, 1, 0.4)), "SMTS/3.5"),
        (dict(b31_3=ProcessPiping(139e6, 1, 1, 0.4)), "SMTS/3"),
        (dict(b31_1=PowerPiping(118e6, 1.1, 1, 0.4)), "joint_efficiency"),
        (dict(b31_1=PowerPiping(118e6, 1, 0, 0.4)), "weld_strength_factor"),
        (dict(b31_1=PowerPiping(118e6, 1, 1, 1.2)), "y must"),
        (dict(b31_3=ProcessPiping(138e6, 1, 1, -0.1)), "y must"),
        (dict(b31_4=LiquidPipeline(0.8, 1)), "0.72"),
        (dict(b31_4=LiquidPipeline(0.72, 0)), "joint_factor"),
        (dict(b31_8=GasPipeline(0.9, 1, 1)), "0.80"),
        (dict(b31_8=GasPipeline(0.72, 1, 1.1)), "temperature_derating_factor"),
        (dict(b31_8=GasPipeline(0.72, 1, math.inf)), "temperature_derating_factor"),
        (dict(b31_8=GasPipeline(True, 1, 1)), "design_factor"),
    ],
)
def test_refused_input(case, changes, match):
    with pytest.raises(ValueError, match=match):
        compare_b31_wall_thickness(replace(case, **changes))


def test_outside_thin_wall_scope(case):
    with pytest.raises(ValueError, match="0.385"):
        compare_b31_wall_thickness(replace(case, pressure_pa=50e6, b31_3=None))
    with pytest.raises(ValueError, match="304.1.2"):
        compare_b31_wall_thickness(replace(case, pressure_pa=60e6, b31_1=None))
    with pytest.raises(ValueError, match="D/6"):
        compare_b31_wall_thickness(replace(case, corrosion_allowance_m=0.05, b31_3=None))
    with pytest.raises(ValueError, match="B31.8: ordered wall"):
        compare_b31_wall_thickness(replace(
            case, b31_1=None, b31_3=None, b31_4=None, corrosion_allowance_m=0.045))


def test_half_precision_factor_cannot_hide_governing_gas_wall(case):
    import numpy as np

    gas = GasPipeline(np.float16(0.5), 1, 1)
    result = compare_b31_wall_thickness(replace(case, b31_1=None, b31_3=None, b31_8=gas))
    assert result.governing_code == "ASME B31.8"
    assert result.governing_nominal_thickness_m == pytest.approx(10 * .3239 / 241 + .003)
    assert type(result.governing_nominal_thickness_m) is float
