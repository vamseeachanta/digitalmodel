"""Synthetic section, load and resistance checks, dimensions in mm and MPa."""

import math

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.fatigue.scf_library import TubularJointGeometry, efthymiou_ty_axial
from digitalmodel.structural.structural_analysis.abs_panel_buckling import longitudinal_buckling
from digitalmodel.structural.structural_analysis.beam_cases import Span, beam_case
from digitalmodel.structural.structural_analysis.beam_sections import tee, wide_flange
from digitalmodel.structural.structural_analysis.buckling import (
    ColumnBucklingAnalyzer, PlateBucklingAnalyzer,
)
from digitalmodel.structural.structural_analysis.capacity import MemberCapacityChecker
from digitalmodel.structural.structural_analysis.cli import cli
from digitalmodel.structural.structural_analysis.connection_scf import (
    efthymiou_chord_saddle_axial_scf as saddle,
)
from digitalmodel.structural.structural_analysis.corrugated_bulkhead import (
    CorrugatedBulkheadGeometry, check_corrugated_bulkhead,
)
from digitalmodel.structural.structural_analysis.girder_web_frame import check_girder_tripping
from digitalmodel.structural.structural_analysis.grillage_buckling import (
    GrillageGeometry, GrillageBucklingAnalyzer,
)
from digitalmodel.structural.structural_analysis.models import (
    PlateGeometry, STEEL_GRADE_A, STEEL_S355, STEEL_S420, StressState,
)
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenerGeometry, StiffenedPanelGeometry, StiffenedPanelBucklingAnalyzer,
)

PLATE = PlateGeometry(3000, 720, 10)
COLUMN = ColumnBucklingAnalyzer(STEEL_GRADE_A)
PANEL = StiffenedPanelBucklingAnalyzer(STEEL_S355)
LONG = StiffenerGeometry(200, 8, 100, 12, 600)
TRANS = StiffenerGeometry(400, 10, 150, 15, 3000)
GRILLAGE = GrillageBucklingAnalyzer(STEEL_S355)


def test_plate_no_tension_credit():
    with pytest.raises(ValueError, match="sigma_x"):
        PlateBucklingAnalyzer(STEEL_GRADE_A).check_plate_buckling(PLATE, -150, tau=140)


def test_abs_column():
    panel = StiffenedPanelGeometry(np.int32(9000), 10, StiffenerGeometry(180, 9, 80, 12, 720), 3000)
    result = longitudinal_buckling(panel, STEEL_GRADE_A, compression_mpa=120)
    # ABS 3-2-A4/3.3.1 with parallel-axis section properties.
    assert result.column.allowable == pytest.approx(10 * 206000 * 42457482.699 / (9780 * 9000**2 * 1.1))


@pytest.mark.parametrize("compression", [0, 30])
def test_interaction_multiplier(compression):
    check = PlateBucklingAnalyzer(STEEL_GRADE_A).check_plate_buckling
    factor = check(PLATE, compression, tau=-50).safety_factor
    if not compression:
        assert factor == pytest.approx(97.9775 / 50, rel=1e-5)
    assert check(PLATE, compression * factor, tau=-50 * factor).utilization == pytest.approx(1)


def test_tee_contact():
    section = tee(100, 200, 10, 10)
    assert section.ix == pytest.approx(12275891, rel=1e-6)
    with pytest.raises(ValueError, match="overlap"):
        section.with_plate(30, 10, offset=30)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "D"),
    np.datetime64("2026-01-01"), 1 + 0j, "1", "invalid",
])
def test_beam_inputs_before_conversion(bad):
    section = tee(100, 200, 10, 10)
    with pytest.raises((TypeError, ValueError)):
        tee(100, 200, bad, 10)
    with pytest.raises((TypeError, ValueError)):
        section.with_plate(30, 10, offset=bad)
    with pytest.raises((TypeError, ValueError)):
        Span(bad, 20000)


def test_unsigned_section_clearance():
    # The web cannot exceed the flange width, even for unsigned readings.
    with pytest.raises(ValueError):
        tee(np.uint16(8), 20, np.uint16(10), 2)


def test_rectangle_subtraction():
    section = wide_flange(*map(np.int32, (300, 800, 12, 20)))
    assert section.ix == (300 * 800**3 - 288 * 760**3) / 12


def test_euler():
    assert COLUMN.euler_buckling_load(12e9, np.int32(50000)) == pytest.approx(
        math.pi**2 * 206000 * 12e9 / 50000**2
    )
    with pytest.raises(ValueError, match="L_eff"):
        COLUMN.euler_buckling_load(12e9, 0)


@pytest.mark.parametrize("force", [False, -math.inf])
def test_column_force(force):
    with pytest.raises((ValueError, TypeError), match="axial_force"):
        COLUMN.check_column_buckling(force, 3000, 12e6, 3000)


@pytest.mark.parametrize("load", [True, np.bool_(False)])
def test_boolean_beam(load):
    with pytest.raises((ValueError, TypeError)):
        beam_case("simple.center", 8, 20000, load)


def test_zero_net_area():
    result = CliRunner().invoke(cli, "capacity --tension --axial-force 300000 --area-gross 1000 --area-net 0")
    assert result.exit_code and "area-net" in result.output


@pytest.mark.parametrize("invalid", [
    dict(area_net=math.nan), dict(area_net=1100), dict(axial_force=-5e5),
    dict(gamma_m2=0), dict(gamma_m0=True), dict(area_gross=0),
])
def test_tension_domain(invalid):
    check = MemberCapacityChecker(STEEL_S355).check_tension_member
    args = dict(axial_force=340000, area_gross=1000, area_net=800)
    assert check(**args).capacity == 293760
    with pytest.raises((TypeError, ValueError), match=next(iter(invalid))):
        check(**(args | invalid))


def plate_cli(stress, shear):
    return CliRunner().invoke(cli, f"buckling-plate --length 2000 --width 1000 --thickness 10 --sigma-x {stress} --tau {shear}")


def test_cli_tension():
    result = plate_cli(-300, 150)
    assert result.exit_code and "sigma-x" in result.output


def test_cli_multiplier():
    assert "2.05" in plate_cli(0, 50).output  # 102.334 / 50


def test_saddle_scope():
    geom = TubularJointGeometry(D=1000, T=25, d=500, t=15, L=6000, theta=20)
    assert efthymiou_ty_axial(geom).scf_chord == round(20**0.2 * 0.6 * 2.7625, 3)
    assert saddle(0.5, 20, 0.6, 20, 12) == pytest.approx(2.2716, abs=5e-5)
    assert "crown" in saddle.__doc__ and "efthymiou_ty_axial" in saddle.__doc__


def test_shared_ratio_check_scope():
    # The shared T/Y ratio check resolves ``_v`` from scf_library's module
    # globals, not from an import local to another validator.
    import inspect

    from digitalmodel.common import validate
    from digitalmodel.fatigue import scf_library

    assert scf_library._check_ty_ratios.__globals__["_v"] is validate
    assert "import" not in inspect.getsource(scf_library._check_ty_ratios)
    assert scf_library._check_ty_ratios(0.5, 20, 0.6, 12, 20) == (0.5, 20, 0.6, 12, 20)


@pytest.mark.parametrize("angle", [10, -30, math.nan])
def test_saddle_angle(angle):
    with pytest.raises(ValueError, match="theta"):
        saddle(0.5, 20, 0.6, angle, 12)


def test_bracket_spacing():
    girder = StiffenedPanelGeometry(6000, 12, StiffenerGeometry(600, 10, 200, 20, 700))
    with pytest.raises((ValueError, TypeError)):
        check_girder_tripping(girder, STEEL_S355, 250, bracket_spacing_mm=True)


def test_corrugation_column_source():
    geom = CorrugatedBulkheadGeometry(300, 400, 12, 60, 12000)
    r = check_corrugated_bulkhead(geom, STEEL_S355, axial_stress_mpa=120)
    assert r.column_buckling_util == pytest.approx(120 * 1.15 / (355 * 0.504603), rel=2e-6)
    assert "EN 1993-1-1" in r.code_reference


def test_panel_shear():
    st = StiffenerGeometry(*map(np.int32, (100, 8, 0, 0, 600)), "flatbar")
    panel = StiffenedPanelGeometry(np.int32(4000), np.int32(12), st)
    result = PANEL.check_panel(panel, 0, tau=125)
    resistance = 36 * 210000 * (95119.27 * 3010986.67**3)**0.25 / (600 * 12 * 4000**2 * 1.15)
    assert result.utilization == pytest.approx((125 / resistance)**2)
    assert not result.passes


def test_wide_frame_tripping():
    flat = StiffenerGeometry(250, 10, 0, 0, 3000, "flatbar")
    r = GRILLAGE.check_grillage(GrillageGeometry(12000, 2400, 12, LONG, flat), 0, 150)
    assert not r.passes
    assert r.utilization == pytest.approx(150 * 1.15 / 110.360, rel=1e-5)


@pytest.mark.parametrize("name", ["tau", "z_star"])
def test_missing_interaction(name):
    with pytest.raises(ValueError, match=name):
        PANEL.stiffener_interaction(StiffenedPanelGeometry(3000, 12, LONG), 150, **{name: math.nan})


@pytest.mark.parametrize("length,stress,factor", [(-24000, 100, 1.15), (24000, math.nan, 1.15), (24000, 100, -1)])
def test_overall_domain(length, stress, factor):
    with pytest.raises(ValueError):
        GRILLAGE.overall_buckling(GrillageGeometry(length, 24000, 12, LONG, TRANS), stress, factor)


def test_stress_invariants():
    assert StressState(tau_xy=np.int16(275)).von_mises() == pytest.approx(math.sqrt(3) * 275)
    with pytest.raises(ValueError, match="sigma_x"):
        StressState(sigma_x=math.nan).max_shear()


def test_governing_frame_resistance():
    r = GRILLAGE.check_grillage(GrillageGeometry(12000, 6000, 12, LONG, TRANS), 0, 100)
    assert r.critical_stress == pytest.approx(93.787 / 1.15, rel=1e-5)
    assert r.utilization == pytest.approx(100 / r.critical_stress)


def test_zero_exponent_tripping():
    panel = StiffenedPanelGeometry(600, 12, StiffenerGeometry(200, 8, 100, 12, 1200))
    r = PANEL.torsional_buckling(panel, 80)
    assert r["beta"] == 1 and r["utilization"] == pytest.approx(80 * 1.15 / 355)
    assert "assumed" in r["beta_basis"] and "Sec. 7.5.2" not in r["beta_basis"]


def test_s420_source():
    # ArcelorMittal Constructalia S420, normalized plate up to 16 mm.
    assert "S420N" in STEEL_S420.name and "EN 10025-3" in STEEL_S420.name
    assert "16 mm" in STEEL_S420.name
