"""digitalmodel counterparts of the assetutilities defects #317 to #333.

digitalmodel does not import the assetutilities calculations; it has its own
versions of the same formulas. Each expected number below is a hand calculation
written in the comment next to it. The refusals cover input that used to give a
plausible number.
"""

import importlib.util
import math
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

ROOT = Path(__file__).resolve().parents[2]
NAN = float("nan")


# --- #317: beam frequency in Hz --------------------------------------------

def test_beam_frequency_is_in_hz():
    """E I chosen as 1e8 N.m2: f1 = pi/2 (1/100)^2 sqrt(1e8/200) = 0.11107 Hz."""
    from digitalmodel.orcaflex.viv_screening import BeamProperties

    inertia = math.pi / 64 * (0.5**4 - 0.4**4)
    beam = BeamProperties(length=100.0, outer_diameter=0.5, inner_diameter=0.4,
                          youngs_modulus=1e8 / inertia, mass_per_length=200.0,
                          effective_tension=0.0)
    assert beam.natural_frequency(1) == pytest.approx(0.1110720735, rel=1e-9)


# --- #319, #322 and #323: coefficient input --------------------------------

def test_ovality_factor_and_refusal():
    """g = 1 / (1 + 20 x 0.01) = 0.83333; a negative ovality gave g = 1.25."""
    from digitalmodel.subsea.pipeline.pipeline_pressure import api_ovality_reduction_factor

    assert api_ovality_reduction_factor(0.01) == pytest.approx(1 / 1.2)
    for ovality in (-0.01, NAN):
        with pytest.raises(ValueError, match="ovality"):
            api_ovality_reduction_factor(ovality)


@pytest.mark.parametrize("name", ["p_e", "p_i", "epsilon"])
def test_combined_external_check_refuses_nan(name):
    """max(0, NaN) is 0, so an unknown external pressure used to add no demand."""
    from digitalmodel.subsea.pipeline.pipeline_pressure import api_combined_loading_external_check

    inputs = dict(epsilon=0.0005, p_e=10.0, p_i=0.0, D=0.3239, t=0.0206, SMYS=450.0)
    inputs[name] = NAN
    with pytest.raises(ValueError, match=name):
        api_combined_loading_external_check(**inputs)


def test_current_density_lookup_refuses_nan():
    from digitalmodel.cathodic_protection.b401_tables import climate_from_temperature, depth_band

    with pytest.raises(ValueError, match="surface_temperature_c"):
        climate_from_temperature(NAN)
    with pytest.raises(ValueError, match="depth_m"):
        depth_band(NAN)


def test_anode_retrofit_refuses_unknown_mass():
    """max(0, NaN) is 0: an unknown anode mass used to report no shortfall."""
    from digitalmodel.cathodic_protection.marine_structure_cp import retrofit_assessment

    with pytest.raises(ValueError, match="original_anode_mass_kg"):
        retrofit_assessment(original_anode_mass_kg=NAN, elapsed_years=10.0,
                            design_life_years=25.0, mean_current_A=50.0)


@pytest.mark.parametrize("position", [0, 1, 2])
def test_vme_stress_refuses_nan(position):
    """sa = 3, st = 4: sqrt(9 + 16 - 12) = 3.6056; NaN used to give 0 psi."""
    from digitalmodel.well.tubulars.design_envelope import compute_vme_stress

    assert compute_vme_stress(3.0, 4.0) == pytest.approx(math.sqrt(13.0))
    stress = [3.0, 4.0, 0.0]
    stress[position] = NAN
    with pytest.raises(ValueError, match="must be finite"):
        compute_vme_stress(*stress)


# --- #320: Miner sums -------------------------------------------------------

def _histogram(ranges, counts):
    return pd.DataFrame({"range": ranges, "mean": [0.0] * len(ranges), "count": counts})


def _linear(ranges, counts):
    from digitalmodel.structural.fatigue import LinearDamageAccumulation, PowerLawSNCurve

    curve = PowerLawSNCurve("power", A=1e12, m=3.0)
    return LinearDamageAccumulation().calculate_damage(_histogram(ranges, counts), curve)["total_damage"]


def _modified(ranges, counts):
    from digitalmodel.structural.fatigue import ModifiedMinersRule, PowerLawSNCurve

    curve = PowerLawSNCurve("power", A=1e12, m=3.0)
    return ModifiedMinersRule().calculate_damage(_histogram(ranges, counts), curve)["total_damage"]


def _signal(ranges, counts):
    from digitalmodel.signal_processing.signal_analysis.fatigue import FatigueDamageCalculator

    return FatigueDamageCalculator().calculate_damage(
        _histogram(ranges, counts), {"type": "power_law", "A": 1e12, "m": 3.0})["total_damage"]


def _ansys(ranges, counts):
    from digitalmodel.ansys.fatigue_postprocessor import (
        FatigueConfig, FatigueLoadCase, FatiguePostprocessor, SNcurve)

    cases = [FatigueLoadCase(str(i), s, n) for i, (s, n) in enumerate(zip(ranges, counts))]
    curve = SNcurve(log_a1=12.0, m1=3.0)
    return FatiguePostprocessor().calculate_fatigue_damage(
        FatigueConfig(sn_curve=curve, load_cases=cases)).total_damage


MINER = [_linear, _modified, _signal, _ansys]


@pytest.mark.parametrize("miner", MINER)
def test_miner_sum_by_hand(miner):
    """N = 1e12 / 100^3 = 1e6, so 1e5 cycles of 100 MPa use 0.1."""
    assert miner([100.0], [1e5]) == pytest.approx(0.1, rel=1e-9)


@pytest.mark.parametrize("miner", MINER)
@pytest.mark.parametrize("ranges, counts", [
    ([100.0, 100.0], [1e5, -1e5]), ([100.0, 100.0], [1e5, NAN]),
    ([100.0, NAN], [1e5, 1e5]), ([100.0, -100.0], [1e5, 1e5]),
])
def test_miner_sum_refuses_bins_that_hide_damage(miner, ranges, counts):
    with pytest.raises(ValueError):
        miner(ranges, counts)


def test_strut_fatigue_life_refuses_negative_damage(tmp_path):
    """Life = 1 / (0.01 x 2) = 50 years; a negative sum used to give infinite life."""
    from digitalmodel.structural.fatigue_apps.fatigue_damage import FatigueDamageCalculator

    calculator = FatigueDamageCalculator(safety_factor=2.0, output_dir=str(tmp_path))
    assert calculator.calculate_fatigue_life(0.01) == pytest.approx(50.0)
    for damage in (-0.01, NAN):
        with pytest.raises(ValueError, match="annual_damage"):
            calculator.calculate_fatigue_life(damage)
    with pytest.raises(ValueError, match="cycle_counts"):
        calculator.calculate_damage(np.array([100.0]), np.array([-1.0]))


def test_mooring_history_refuses_negative_counts():
    from digitalmodel.marine_ops.marine_engineering import calm_buoy_fatigue as calm

    with pytest.raises(ValueError, match="counts"):
        calm.history_damage(None, 1000.0, np.array([10.0]), np.array([-1.0]))


# --- #325: axial load and natural frequency --------------------------------

def test_buckled_span_has_no_frequency():
    """f / f0 = sqrt(1 - 0.75) = 0.5 at 75 % of the Euler load; none beyond it."""
    from dataclasses import replace

    from digitalmodel.subsea.pipeline.free_span.models import BoundaryConditionF105, PipeSpanInput
    from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import SpanNaturalFrequency

    span = PipeSpanInput(
        od_m=0.2731, wt_m=0.0127, span_length_m=34.0, e_modulus_pa=207e9,
        steel_density_kgm3=7850.0, content_density_kgm3=900.0, water_density_kgm3=1025.0,
        current_velocity_ms=0.8, wave_velocity_ms=0.0, seabed_gap_m=0.5,
        bc=BoundaryConditionF105.PINNED_PINNED, sag_m=0.0)
    inertia = math.pi / 64 * (0.2731**4 - 0.2477**4)
    euler = math.pi**2 * 207e9 * inertia / 34.0**2  # 156.0 kN
    base = SpanNaturalFrequency(span).fn_CF()
    reduced = SpanNaturalFrequency(replace(span, effective_axial_force_N=-0.75 * euler))
    assert reduced.fn_CF() == pytest.approx(0.5 * base, rel=1e-9)
    buckled = SpanNaturalFrequency(replace(span, effective_axial_force_N=-1.1 * euler))
    with pytest.raises(ValueError, match="axial stability limit"):
        buckled.compute()


def _viv_cfg(**changes):
    """Pinned steel tube in inches and pounds; weights are per inch of length."""
    v = dict(e=3.0e7, i=1000.0, empty=10.0, flooded=15.0, span_ft=100.0) | changes
    return {
        "pipeline": {
            "crossection": [{"Nominal_OD": 12.0,
                             "external_fluid": {"unit": "lb/inch^3", "density": 0.037}}],
            "pipe_properties": [{"material": {"E": v["e"]}, "section": {"I": v["i"]}}],
            "system_properties": {"mass": {"air": {"without_internal_fluid": v["empty"],
                                                   "with_internal_fluid": v["flooded"]}}},
            "span_length": [v["span_ft"]],
        },
        "viv": {},
        "modes": {"analysis": {"simply_supported": True, "clamped_clamped": False,
                               "free_free": False}},
    }


def test_tubular_member_frequency_needs_stiffness_weight_and_span():
    """f = pi / (2 L^2) sqrt(E I g / (w + w_a)), L = 1200 in, g = 386.4 in/s^2 (rounded),
    w_a = 0.037 pi 12^2 / 4 = 4.1846 lb/in: f = 0.9861 Hz with w = 10 lb/in.
    E or I = 0 returned 0 Hz; w = 0 returned 1.8156 Hz, the added mass alone."""
    from digitalmodel.subsea.viv_analysis.viv_tubular_members import VIVTubularMembers

    route = VIVTubularMembers()
    result = route.get_natural_frequencies(_viv_cfg())
    assert result.loc[0, "mode 1"] == pytest.approx(0.9861, rel=1e-3)
    for name in ("e", "i", "empty", "flooded", "span_ft"):
        for bad in (0.0, -10.0, NAN):
            with pytest.raises(ValueError, match="positive|finite"):
                route.get_natural_frequencies(_viv_cfg(**{name: bad}))


def test_hung_riser_period_refuses_bad_input():
    """x tan x = 800 * 1500 / 3e5 = 4 gives x = 1.26459; T = 2 pi L / (x sqrt(EA / m))
    = 2 pi 1500 / (1.26459 * 3535.53) = 2.1080 s. L = 0 returned 0 s and a negative
    end mass returned 2.7e9 s."""
    from dataclasses import replace

    from digitalmodel.drilling_riser.operations_events import HungRiser

    riser = HungRiser(length_m=1500.0, axial_stiffness_n=1e10, moving_mass_kg_m=800.0,
                      weight_in_water_n_m=3000.0, end_mass_kg=3e5, end_weight_n=2e6)
    assert riser.natural_period_s() == pytest.approx(2.1080, rel=1e-4)
    for name in ("length_m", "axial_stiffness_n", "moving_mass_kg_m", "end_mass_kg"):
        for bad in (0.0, -1.0, NAN):
            with pytest.raises(ValueError, match=name):
                replace(riser, **{name: bad}).natural_period_s()


def test_other_frequencies_refuse_bad_input():
    from digitalmodel.drilling_riser.global_model.hand_checks import (
        BeamSegment, tensioned_beam_periods)
    from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.kinematics import (
        natural_frequency, taper_adjusted_natural_frequency)
    from digitalmodel.solvers.openfoam.gravity_conduit import (
        ConduitGeometry, utube_natural_frequency)

    # sqrt(2 * 9.81 * 1 / (5 * 50)) = 0.28014 rad/s; g = 0 returned 0 rad/s.
    conduit = ConduitGeometry(area=1.0, effective_length=5.0)
    assert utube_natural_frequency(conduit, 50.0, g=9.81) == pytest.approx(0.28014, rel=1e-4)
    for area, g in ((50.0, 0.0), (50.0, -9.81), (50.0, NAN), (NAN, 9.81)):
        with pytest.raises(ValueError, match="positive|finite"):
            utube_natural_frequency(conduit, area, g=g)

    # 245,000 / 5000 = 49 SPM, times a taper factor of 1.1.
    assert taper_adjusted_natural_frequency(natural_frequency(5000.0), 1.1) == pytest.approx(53.9)
    for bad in (0.0, -49.0, NAN):
        with pytest.raises(ValueError, match="natural frequency"):
            taper_adjusted_natural_frequency(bad)
        with pytest.raises(ValueError, match="sonic velocity"):
            natural_frequency(5000.0, bad, check_agreement=False)
    with pytest.raises(ValueError, match="rod length"):
        natural_frequency(NAN)

    # Short string, T = 2 L sqrt(m / Te) = 2 * 300 * sqrt(800 / 2e6) = 12.0 s (EI shortens it).
    def segments(**changes):
        values = dict(length_m=50.0, ei_nm2=1e8, te_top_n=2e6, te_bottom_n=2e6, mass_per_m_kg=800.0)
        return [BeamSegment(**(values | changes))] * 6
    assert tensioned_beam_periods(segments(), 1)[0] == pytest.approx(12.0, rel=5e-3)
    for changes in ({"mass_per_m_kg": 0.0}, {"mass_per_m_kg": -800.0}, {"ei_nm2": -1e6},
                    {"length_m": 0.0}):
        with pytest.raises(ValueError, match="mass|finite"):
            tensioned_beam_periods(segments(**changes), 1)


def test_rao_period_of_zero_is_not_the_zero_frequency_row():
    """2 pi / 10 s = 0.62832 rad/s; an infinite period is the 0 rad/s limit."""
    from digitalmodel.marine_ops.marine_analysis.orcaflex_reader import OrcaFlexReader
    from digitalmodel.marine_ops.marine_analysis.parsers.orcaflex_yml_parser import (
        OrcaFlexYMLParser)

    for reader in (OrcaFlexReader(), OrcaFlexYMLParser()):
        assert reader._extract_frequencies({"Periods": [10.0, math.inf]}) == pytest.approx(
            [0.0, 0.62832], abs=1e-5)
        row = "RAOPeriodOrFreq, RAOSurgeAmp"
        for bad in (0.0, -10.0, NAN):
            with pytest.raises(ValueError, match="RAO period"):
                reader._extract_frequencies({"Periods": [bad, 10.0]})
            with pytest.raises(ValueError, match="RAO period"):
                reader._extract_frequencies({"RAOs": [{row: [[bad, 1.0], [10.0, 1.0]]}]})


# --- #326: catenary ---------------------------------------------------------

def test_scr_model_follows_the_catenary():
    """h = 1490 m, 10 deg from vertical: a = 1490 x 0.173648 / 0.826352 = 313.11 m,
    S = a / tan 10 = 1775.7 m, X = a asinh(1 / tan 10) = 762.8 m; 15 % more pipe."""
    from digitalmodel.orcaflex import build_scr_model

    line = build_scr_model(water_depth=1500.0, hang_off_angle=10.0)["objects"]["line"]
    length = sum(section["Length"] for section in line["Sections"])
    assert length == pytest.approx(1775.7 * 1.15, abs=0.1)
    assert line["EndBX"] - line["EndAX"] == pytest.approx(762.8 + 0.15 * 1775.7, abs=0.1)
    assert line["EndBY"] == line["EndAY"]
    for angle in (0.0, 90.0, NAN):
        with pytest.raises(ValueError, match="hang_off_angle"):
            build_scr_model(hang_off_angle=angle)
    with pytest.raises(ValueError, match="above the seabed"):
        build_scr_model(water_depth=5.0)


def test_hang_off_angle_is_the_catenary_angle():
    """At 10 deg, X / h = 0.173648 / 0.826352 x asinh(5.67128) = 0.511922.

    The straight line gave atan(0.511922) = 27.1 deg.
    """
    from digitalmodel.orcaflex.riser_config import estimate_scr_hang_off_angle

    assert estimate_scr_hang_off_angle(1000.0, 511.922) == pytest.approx(10.0, abs=1e-3)
    # Suspended length S / h = 0.984808 / 0.826352 = 1.19175.
    assert estimate_scr_hang_off_angle(1000.0, 511.922, 1200.0) == pytest.approx(10.0, abs=1e-3)
    with pytest.raises(ValueError, match="shorter than the suspended length"):
        estimate_scr_hang_off_angle(1000.0, 511.922, 1100.0)
    for depth, offset in ((-1000.0, 500.0), (1000.0, -500.0), (NAN, 500.0), (1000.0, NAN)):
        with pytest.raises(ValueError):
            estimate_scr_hang_off_angle(depth, offset)


def test_pipelay_example_uses_the_horizontal_tension():
    """w h = 850 x 1970 = 1674.5 kN. At 2000 kN, H = 325.5 kN, R = H / w = 382.94 m and
    stress = 210e3 x 0.254 / 382.94 = 139.3 MPa; the top tension as H gave 22.7 MPa."""
    path = ROOT / "examples/domains/workflows/04_pipeline_installation.py"
    spec = importlib.util.spec_from_file_location("pipeline_installation_example", path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    saved_path = list(sys.path)
    try:
        spec.loader.exec_module(module)
    finally:
        sys.path[:] = saved_path
        del sys.modules[spec.name]
    pipe, vessel = module.PipelineData(), module.InstallationVessel()
    result = module.analyze_installation_catenary(pipe, vessel, 2000.0)
    assert result["horizontal_tension"] == pytest.approx(325.5)
    assert result["min_bend_radius"] == pytest.approx(382.94, abs=0.01)
    assert result["bending_stress_mpa"] == pytest.approx(139.3, abs=0.05)
    with pytest.raises(ValueError, match="1674.5 kN"):
        module.analyze_installation_catenary(pipe, vessel, 450.0)


# --- #328: durations ---------------------------------------------------------

def test_uptime_refuses_a_negative_duration():
    """2 events x 36.5 days in 1 well x 10 years: 73 / 3650 = 0.02, so U = 0.95 x 0.98."""
    from digitalmodel.well_access.models import (
        AccessClass, EventExpectation, InterventionType, WellProgram)
    from digitalmodel.well_access.uptime_rollup import rollup_uptime

    program = WellProgram(1, 10, next(iter(AccessClass)), facility_availability=0.95)
    events = [EventExpectation("workover", 2.0, 2.0, 0.0)]

    def uptime(days, loss=0.0):
        return rollup_uptime(events, [InterventionType("workover", [], days, "rig")], program, loss)

    assert uptime(36.5).field_uptime == pytest.approx(0.931)
    for days, loss in ((-36.5, 0.0), (NAN, 0.0), (36.5, -1.0)):
        with pytest.raises(ValueError):
            uptime(days, loss)


# --- #329 and #330: pressure and pipe geometry -----------------------------

def test_containment_refuses_negative_pressure():
    """t1 = 20.6 mm: p_b = 2 x 20.6 / 303.3 x 432 x 2 / sqrt 3 = 67.76 MPa; f_cb = 432 MPa
    (0.96 x 450 against 0.96 x 535 / 1.15 = 446.6). Allowable = p_b / (1.15 x 1.138)."""
    from digitalmodel.subsea.pipeline.pipeline_pressure import (
        PipeMaterial, dnv_burst_resistance, dnv_pressure_containment_check)

    steel = PipeMaterial("X65", 450.0, 535.0)
    burst = 2 * 20.6 / 303.3 * 432.0 * 2 / math.sqrt(3)
    result = dnv_pressure_containment_check(30.0, 0.3239, 0.0206, steel)
    assert result["p_b"] == pytest.approx(burst, rel=1e-12)
    assert result["utilization"] == pytest.approx(30.0 * 1.15 * 1.138 / burst, rel=1e-12)
    for pressure in (-30.0, NAN):
        with pytest.raises(ValueError, match="p_li"):
            dnv_pressure_containment_check(pressure, 0.3239, 0.0206, steel)
    for wrong in (dict(t_nom=0.2), dict(t_nom=-0.02), dict(t_corr=-0.001), dict(t_fab_neg=-12.5)):
        with pytest.raises(ValueError):
            dnv_burst_resistance(**{"D": 0.3239, "t_nom": 0.0206, "mat": steel, **wrong})


def test_casing_geometry_is_checked():
    """9.625 x 0.472 in, 80 ksi: A = pi (9.625 - 0.472) 0.472 = 13.5725 in2, 1 085 800 lbf."""
    from digitalmodel.well.tubulars.casing import (
        collapse_pressure, internal_yield_pressure, pipe_body_yield_strength)

    area = math.pi * (9.625 - 0.472) * 0.472
    assert pipe_body_yield_strength(9.625, 0.472, 80_000.0) == pytest.approx(80_000 * area)
    for od, wall in ((9.625, 6.0), (9.625, -0.5), (-9.625, 0.472), (NAN, 0.472), (9.625, NAN)):
        for formula in (pipe_body_yield_strength, internal_yield_pressure, collapse_pressure):
            with pytest.raises(ValueError):
                formula(od, wall, 80_000.0)


def test_riser_wall_must_leave_a_bore():
    from digitalmodel.orcaflex.riser_config import RiserPipeProperties

    with pytest.raises(ValueError, match="wall_thickness"):
        RiserPipeProperties(outer_diameter=0.2731, wall_thickness=0.15)


# --- #332: psi ----------------------------------------------------------------

def test_psi_factor_is_exact():
    """0.45359237 x 9.80665 / 0.0254^2 = 6894.757293168 Pa, so 1 MPa = 145.037737730 psi."""
    from digitalmodel.asset_integrity import riser_joint_ffs
    from digitalmodel.common import units
    from digitalmodel.hydrostatics import fluid_column
    from digitalmodel.subsea.capping_stack import PSI_TO_PA
    from digitalmodel.well.hydrostatics import PA_PER_PSI

    for factor in (units.PA_PER_PSI, fluid_column.PSI_TO_PA, PSI_TO_PA, PA_PER_PSI):
        assert factor == pytest.approx(6894.757293168361, rel=1e-14)
    assert riser_joint_ffs.PSI_PER_MPA == pytest.approx(145.03773773020923, rel=1e-14)


# --- #333: depth ----------------------------------------------------------------

@pytest.mark.parametrize("height", [-100.0, NAN, np.array([10.0, -1.0])])
def test_column_pressure_refuses_invalid_height(height):
    """1025 x 9.80665 x 100 = 1 005 181.625 Pa (g_n, #6179)."""
    from digitalmodel.hydrostatics.fluid_column import hydrostatic_pressure

    assert hydrostatic_pressure(1025.0, 100.0) == pytest.approx(1_005_181.625)
    with pytest.raises(ValueError, match="height"):
        hydrostatic_pressure(1025.0, height)
