# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

import json

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.marine_ops.artificial_lift.dynacard.cli import cli
from digitalmodel.marine_ops.artificial_lift.dynacard.data_loader import parse_legacy_json
from digitalmodel.marine_ops.artificial_lift.dynacard.models import (
    CalculationParameters, DynacardAnalysisContext, CardData, RodSection, PumpProperties, SurfaceUnit
)
from digitalmodel.marine_ops.artificial_lift.dynacard.solver import DynacardWorkflow
from digitalmodel.marine_ops.artificial_lift.dynacard.physics import DynacardPhysicsSolver

from digitalmodel.marine_ops.artificial_lift.dynacard.models import AnalysisResults
from digitalmodel.marine_ops.artificial_lift.dynacard.solver import perform_well_troubleshooting
from digitalmodel.marine_ops.artificial_lift.dynacard.exceptions import PhysicsError
from digitalmodel.marine_ops.artificial_lift.dynacard.finite_difference import FiniteDifferenceSolver

@pytest.fixture
def sample_context():
    """Provides a standard well context for testing."""
    t = np.linspace(0, 2 * np.pi, 100)
    pos = 100 * (1 - np.cos(t))
    # Increased base load to 25000 to ensure downhole load stays in 'NORMAL' range after buoyant weight subtraction
    load = 25000 + 5000 * np.sin(t)
    
    return DynacardAnalysisContext(
        api14="TEST-WELL-001",
        surface_card=CardData(position=pos.tolist(), load=load.tolist()),
        rod_string=[RodSection(diameter=1.0, length=5000)],
        pump=PumpProperties(diameter=1.75, depth=5000),
        surface_unit=SurfaceUnit(
            manufacturer="TestMfg", unit_type="TestUnit", 
            stroke_length=144, gear_box_rating=640000
        ),
        spm=10.0
    )

def test_physics_solver_attenuation(sample_context):
    """Verifies that the downhole card reflects expected stroke attenuation."""
    solver = DynacardPhysicsSolver(sample_context)
    results = solver.solve_wave_equation()
    
    surf_stroke = max(sample_context.surface_card.position)
    dh_stroke = max(results.downhole_card.position)
    
    # This boundary has a shorter pump stroke; exact analytical values are
    # independently checked in test_gibbs_transfer.py, without fitted scaling.
    assert dh_stroke < surf_stroke

def test_buckling_detection(sample_context):
    """Ensures buckling is detected when loads are sufficiently negative."""
    # Modify load to simulate extreme compression
    sample_context.surface_card.load = [L - 25000 for L in sample_context.surface_card.load]
    
    workflow = DynacardWorkflow(sample_context)
    results = workflow.run_full_analysis()
    
    assert results.buckling_detected is True

def test_ai_classification_produces_valid_result(sample_context):
    """Verifies that ML classifier produces a valid classification for a standard card."""
    workflow = DynacardWorkflow(sample_context)
    results = workflow.run_full_analysis()

    assert "Classification:" in results.diagnostic_message
    # The ML model should produce a valid failure mode
    from digitalmodel.marine_ops.artificial_lift.dynacard import PumpDiagnostics
    classified_mode = results.diagnostic_message.split("Classification: ")[1].split(".")[0]
    assert classified_mode in PumpDiagnostics.FAILURE_MODES

def test_invalid_config_validation():
    """Ensures Pydantic catches missing required fields."""
    with pytest.raises(ValueError):
        # Missing required surface_card
        DynacardAnalysisContext(api14="FAIL", spm=10.0)

def test_full_workflow_integration(sample_context):
    """End-to-end test of the dynacard workflow."""
    workflow = DynacardWorkflow(sample_context)
    results = workflow.run_full_analysis()

    assert results.downhole_card is not None
    assert len(results.downhole_card.position) == len(sample_context.surface_card.position)
    assert results.ctx.api14 == "TEST-WELL-001"


# --- Additional solver.py coverage tests ---

def test_workflow_init_without_context():
    """Init DynacardWorkflow with no context, verify solver is None.

    The default remains everitt_jennings. The coupled Gibbs implementation
    is tested analytically and remains unqualified for field diagnosis.
    """
    workflow = DynacardWorkflow()
    assert workflow.ctx is None
    assert workflow.solver is None
    assert workflow.solver_method == 'everitt_jennings'


def test_workflow_init_with_finite_difference(sample_context):
    """Init with solver_method='finite_difference', verify solver type."""
    workflow = DynacardWorkflow(sample_context, solver_method='finite_difference')
    assert isinstance(workflow.solver, FiniteDifferenceSolver)
    assert workflow.solver_method == 'finite_difference'


def test_router_with_well_data(sample_context):
    """Build cfg dict with 'well_data' key containing serialized context, call router(), verify results key is populated."""
    context_dict = sample_context.model_dump()
    cfg = {'well_data': context_dict}
    workflow = DynacardWorkflow()
    result_cfg = workflow.router(cfg)
    assert 'results' in result_cfg
    assert result_cfg['results'] is not None
    assert isinstance(result_cfg['results'], dict)


def test_router_with_solver_method_override(sample_context):
    """Router with solver_method='finite_difference' in cfg."""
    context_dict = sample_context.model_dump()
    cfg = {
        'well_data': context_dict,
        'solver_method': 'finite_difference',
    }
    workflow = DynacardWorkflow()
    result_cfg = workflow.router(cfg)
    assert 'results' in result_cfg
    assert result_cfg['results']['solver_method'] == 'finite_difference'


def test_compare_solvers(sample_context):
    """Check both comparison solvers against the unchanged load envelope."""
    sample_context.calc_params = CalculationParameters(fd_sampling="endpoint_inclusive")
    comparison = DynacardWorkflow(sample_context).compare_solvers()
    assert comparison['reference_solver'] == 'everitt_jennings'
    assert comparison['reference_results'].downhole_card is not None
    assert set(comparison['comparisons']) == {'gibbs', 'finite_difference'}
    assert comparison['within_threshold'] is True
    for metrics in comparison['comparisons'].values():
        assert np.isfinite(metrics['stroke_error_pct'])
        assert np.isfinite(metrics['load_nrmse_pct'])
    assert comparison['threshold_load_nrmse_pct'] == pytest.approx(4.4)
    assert comparison['comparisons']['gibbs']['stroke_error_pct'] < 20.0
    gibbs = comparison['comparisons']['gibbs']
    # The coupled solution now passes this synthetic comparison envelope.
    assert gibbs['load_nrmse_pct'] < comparison['threshold_load_nrmse_pct']
    # Independent uniform lossless rod solution: Applied Mechanics of Solids,
    # undated online edition, section 4.3.3, 1-D Bar subjected to end loading:
    # https://solidmechanics.org/Text/Chapter4_3/Chapter4_3.php
    # For u_s=100-100*cos(theta), F_s=25000+5000*sin(theta), k=omega/a,
    # u_p=-100*cos(kL)*cos(theta)-5000*sin(kL)/(EA*k)*sin(theta),
    # F_p=25000-W+5000*cos(kL)*sin(theta)-100*EA*k*sin(kL)*cos(theta).
    # W=(rho_rod-rho_fluid)*A*L/144; the input has bare-body derived weight.
    section = sample_context.rod_string[0]
    theta = np.linspace(0, 2 * np.pi, 100)[:-1]
    area = np.pi * section.diameter**2 / 4
    k = (2 * np.pi * sample_context.spm / 60) / (12 * section.speed_of_sound)
    q = k * (12 * section.length)
    ea_k = section.modulus_of_elasticity * area * k
    weight = (section.density - sample_context.fluid_density) * area * section.length / 144
    hand_position = -100 * np.cos(q) * np.cos(theta) - 5000 * np.sin(q) / ea_k * np.sin(theta)
    hand_load = 25000 - weight + 5000 * np.cos(q) * np.sin(theta) - 100 * ea_k * np.sin(q) * np.cos(theta)
    hand_card = CardData(
        position=(hand_position - hand_position.min()).tolist(),
        load=hand_load.tolist(),
    )
    assert comparison['solver_results']['gibbs'].downhole_load_basis.closing_sample_dropped is True
    actual = comparison['solver_results']['gibbs'].downhole_card
    # 50000 lb bounds the mean, surface amplitude and EA*k*100 contribution.
    # For 99 samples, N*epsilon*50000 lb < 1.1e-9 lb; 1e-8 lb allows
    # trigonometric/FFT roundoff. These absolute budgets qualify arithmetic only.
    np.testing.assert_allclose(actual.load, hand_card.load, rtol=0, atol=1e-8)
    np.testing.assert_allclose(actual.position, hand_card.position, rtol=0, atol=1e-10)
    from digitalmodel.marine_ops.artificial_lift.dynacard.comparison import compare_cards

    reference = comparison['reference_results'].downhole_card
    assert len(reference.load) == len(hand_load) + 1
    reference = reference.model_copy(update={
        'position': reference.position[:-1], 'load': reference.load[:-1],
    })
    # compare_cards is separately tested; its expected input here is solved
    # without the Gibbs implementation. 1e-9 percentage point covers the
    # propagated 100*1e-8/reference_load_range percentage-point budget.
    assert np.ptp(reference.load) >= 1000
    expected_metric = compare_cards(hand_card, reference).load_nrmse_pct
    assert gibbs['load_nrmse_pct'] == pytest.approx(expected_metric, rel=0, abs=1e-9)
    assert gibbs['within_threshold'] is True
    fd = comparison['comparisons']['finite_difference']
    assert fd['within_threshold'] is True
    assert fd['load_nrmse_pct'] == pytest.approx(0.665, abs=0.001)


def test_perform_well_troubleshooting(sample_context):
    """Call perform_well_troubleshooting with context dict, verify returns AnalysisResults."""
    context_dict = sample_context.model_dump()
    results = perform_well_troubleshooting(context_dict)
    assert isinstance(results, AnalysisResults)
    assert results.downhole_card is not None
    assert results.ctx is not None


def test_full_workflow_with_finite_difference(sample_context):
    """Run full analysis with FD solver, verify results."""
    workflow = DynacardWorkflow(sample_context, solver_method='finite_difference')
    results = workflow.run_full_analysis()
    assert results.downhole_card is not None
    assert results.solver_method == 'finite_difference'
    assert len(results.downhole_card.position) > 0
    assert len(results.downhole_card.load) > 0


def test_workflow_p1_results_populated(sample_context):
    """Verify fluid_load, cpip, fillage, production are populated after run_full_analysis."""
    workflow = DynacardWorkflow(sample_context)
    results = workflow.run_full_analysis()
    assert results.fluid_load is not None
    assert results.cpip is not None
    assert results.fillage is not None
    assert results.production is not None
    assert results.pump_fillage == pytest.approx(results.fillage.fillage)
    assert results.inferred_production == pytest.approx(results.production.theoretical_production)


@pytest.mark.parametrize(
    "samples, closed, nodes", [(48, False, 100), (48, True, 401), (96, False, 100)]
)
def test_fd_compression_at_eighth_harmonic(sample_context, samples, closed, nodes):
    """Uniform bar, Applied Mechanics of Solids §4.3.3, as in test_compare_solvers."""
    theta = 2 * np.pi * (np.arange(samples + closed) % samples) / samples
    ctx = sample_context
    ctx.spm = 12
    ctx.fluid_density = 60
    ctx.rod_string = [RodSection(diameter=1, length=3000, modulus_of_elasticity=30e6)]
    ctx.pump.depth = 3000
    ctx.calc_params = CalculationParameters(
        num_finite_difference_nodes=nodes,
        fd_sampling="endpoint_inclusive" if closed else "endpoint_exclusive",
    )
    ctx.surface_card = CardData(
        position=60 * (1 - np.cos(theta)),
        load=9350 + 1800 * np.sin(theta) + 1300 * np.sin(8 * theta),
    )

    # Superpose the first and eighth modes of the continuous bar at the sample times.
    k = (2 * np.pi / 5) / np.sqrt(30e6 * 386.088 * 1728 / 490)
    phase = k * 36000
    reference = (
        9350 - (490 - 60) * np.pi * 3000 / 576
        + 1800 * np.sin(theta) * np.cos(phase)
        + 1300 * np.sin(8 * theta) * np.cos(8 * phase)
        - 60 * 30e6 * np.pi / 4 * k * np.sin(phase) * np.cos(theta)
    )
    if samples == 48:
        assert min(reference) == pytest.approx(-547.86, abs=0.01)
    workflow = DynacardWorkflow(ctx, solver_method="finite_difference")
    result = workflow.run_full_analysis()
    np.testing.assert_allclose(result.downhole_card.load, reference, rtol=0, atol=1e-6)
    assert result.buckling_detected

    # A filter can hide the excursion. Reusing the solver must clear a prior warning.
    fd = workflow.solver
    fd.savgol_window = 21
    assert min(fd.solve().downhole_card.load) > -500
    assert fd.detect_buckling()
    ctx.surface_card.load = (np.asarray(ctx.surface_card.load) + 100).tolist()
    fd.solve()
    assert not fd.detect_buckling()


@pytest.mark.parametrize("samples,length,spm,mean,mode,minimum", [
    (100, 5000, 15, 16130, 4, -536.601160),
    (100, 5000, 15, 16800, 11, -549.202819),
    (49, 7000, 14, 22120, 8, -530.250232),
])
def test_fd_roundoff_closure(sample_context, samples, length, spm, mean, mode, minimum):
    """Sample both ends of the cycle and check the continuous bar (Bower §4.3.3)."""
    ctx = sample_context
    ctx.spm = spm
    ctx.fluid_density = 60
    ctx.rod_string = [RodSection(diameter=1, length=length, modulus_of_elasticity=30e6)]
    ctx.pump.depth = length
    ctx.calc_params = CalculationParameters(fd_sampling="endpoint_inclusive")
    theta = np.linspace(0, 2 * np.pi, samples)
    first = 1800 * np.sin(theta)
    higher = 1300 * np.sin(mode * theta)
    ctx.surface_card = CardData(
        position=60 * (1 - np.cos(theta)), load=mean + first + higher,
    )
    assert ctx.surface_card.load[-1] != ctx.surface_card.load[0]

    area = np.pi / 4
    weight = (490 - 60) * area * length / 144
    k = (2 * np.pi * spm / 60) / np.sqrt(30e6 * 386.088 * 1728 / 490)
    phase = k * length * 12
    force = (
        mean - weight + first * np.cos(phase) + higher * np.cos(mode * phase)
        - 60 * 30e6 * area * k * np.sin(phase) * np.cos(theta)
    )
    assert min(force) == pytest.approx(minimum, rel=0, abs=1e-6)
    result = DynacardWorkflow(ctx, solver_method="finite_difference").run_full_analysis()
    card = result.downhole_card
    assert min(card.load) == pytest.approx(minimum, rel=0, abs=1e-6)
    assert result.buckling_detected
    np.testing.assert_allclose(card.load, force, rtol=0, atol=1e-6)
    assert card.load[-1] == card.load[0]
    assert card.position[-1] == card.position[0]

    # Rotate only the unique phases, then close the new cycle.
    for values in (ctx.surface_card.position, ctx.surface_card.load):
        values[:] = [values[-2], *values[:-1]]
    shifted = DynacardWorkflow(ctx, solver_method="finite_difference").run_full_analysis()
    assert shifted.buckling_detected
    np.testing.assert_allclose(shifted.downhole_card.load, np.r_[force[-2], force[:-1]],
                               rtol=0, atol=1e-6)


def test_fd_rounded_cycle_retains_equal_readings_at_distinct_phases(sample_context):
    """Direct Fourier sum of the full-length bar response (Bower §4.3.3)."""
    ctx = sample_context
    ctx.spm = np.int32(12)
    ctx.fluid_density = 60
    ctx.rod_string = [RodSection(diameter=1, length=6000, modulus_of_elasticity=30e6)]
    ctx.pump.depth = 6000
    theta = 2 * np.pi * (np.arange(96) + 0.5) / 96
    position = np.round(60 * (1 - np.cos(theta)), 2)
    load = np.rint(17745 + 1800 * np.sin(theta)**3 - 1300 * np.cos(10 * theta))
    assert position[0] == position[-1] and load[0] == load[-1]

    # Sum signed modes directly. Each bin, including Nyquist, appears once.
    modes = np.arange(-48, 48)
    basis = np.exp(1j * np.outer(theta, modes))
    k = modes * (2 * np.pi / 5) / np.sqrt(30e6 * 386.088 * 1728 / 490)
    phase = k * 72000
    area = np.pi / 4
    force_modes = (
        (basis.conj().T @ load) * np.cos(phase)
        + (basis.conj().T @ position) * 30e6 * area * k * np.sin(phase)
    ) / len(theta)
    force = (basis @ force_modes).real - (490 - 60) * area * 6000 / 144
    assert np.argmin(force) == 91
    assert min(force) == pytest.approx(-537.051592, abs=1e-6, rel=0)
    for shift in (0, 1):
        ctx.surface_card = CardData(position=np.roll(position, shift), load=np.roll(load, shift))
        result = DynacardWorkflow(ctx, solver_method="finite_difference").run_full_analysis()
        assert min(result.downhole_card.load) == pytest.approx(min(force), abs=1e-6, rel=0)
        assert result.buckling_detected
        np.testing.assert_allclose(result.downhole_card.load, np.roll(force, shift),
                                   rtol=0, atol=1e-6)


def test_fd_cli_legacy_sampling(tmp_path):
    """The same 48 phases must warn with or without a closing pair."""
    theta = np.linspace(0, 2 * np.pi, 49)
    position = 60 * (1 - np.cos(theta))
    load = 22030 + 1800 * np.sin(theta) + 1300 * np.sin(8 * theta)
    load[-1] = load[0]
    source = tmp_path / "cycle.json"
    for sampling in ("endpoint_inclusive", "endpoint_exclusive", None):
        n = 49 if sampling == "endpoint_inclusive" else 48
        data = {
            "cardData": {"Position": position[:n].tolist(), "Load": load[:n].tolist()},
            "InputParameters": {"StrokesPerMinute": 14},
            "equipmentData": {
                "Rods": [{"TotalLength": 7000, "Diameter": 1, "Weight": 490 * np.pi / 576,
                          "ModulusOfElasticity": 30e6}],
                "Pump": {"Depth": 7000},
            },
        }
        if sampling is not None:
            data["calc_params"] = {"fd_sampling": sampling}
        source.write_text(json.dumps(data), encoding="utf-8")
        result = CliRunner().invoke(cli, [str(source), "--solver", "finite_difference"])
        assert result.exit_code == 0, result.output
        assert "Buckling Detected: True" in " ".join(result.output.split())

        # Full-length bar as in test_fd_roundoff_closure, with legacy water at 62.4 lb/ft³.
        card = FiniteDifferenceSolver(parse_legacy_json(data)).solve().downhole_card
        assert min(card.load) == pytest.approx(-528.620447, abs=1e-6, rel=0)


def test_legacy_sampling_rejects_invalid_settings():
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.int32(1),
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "auto"):
        with pytest.raises(ValueError, match="fd_sampling"):
            parse_legacy_json({"calc_params": {"fd_sampling": bad}})
    for bad in (None, [], "endpoint_inclusive"):
        with pytest.raises(ValueError, match="calc_params"):
            parse_legacy_json({"calc_params": bad})


def test_fd_sampling_validates_closing_pair_and_phase_count(sample_context):
    ctx = sample_context
    ctx.calc_params = CalculationParameters(fd_sampling="endpoint_inclusive")
    ctx.surface_card = CardData(position=[0, 1, 0], load=[2, 3, 4])
    with pytest.raises(PhysicsError, match="three samples"):
        FiniteDifferenceSolver(ctx).solve()
    ctx.surface_card = CardData(position=[0, 1, 2, 0], load=[2, 3, 4, 2])
    assert len(FiniteDifferenceSolver(ctx).solve().downhole_card.load) == 4
    for column in ("position", "load"):
        values = getattr(ctx.surface_card, column)
        values[-1] = np.nan
        with pytest.raises(ValueError, match=column):
            FiniteDifferenceSolver(ctx).solve()
        values[-1] = values[0]


def test_fd_rejects_invalid_sampling(sample_context):
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "auto"):
        with pytest.raises(ValueError, match="fd_sampling"):
            CalculationParameters(fd_sampling=bad)
        sample_context.calc_params.fd_sampling = bad
        with pytest.raises(ValueError, match="fd_sampling"):
            FiniteDifferenceSolver(sample_context).solve()


def test_fd_refuses_unresolved_spatial_grid(sample_context):
    solver = FiniteDifferenceSolver(sample_context)
    solver.num_nodes = 4
    with pytest.raises(PhysicsError, match="num_nodes") as caught:
        solver.solve()
    assert caught.value.solver == "finite_difference"


@pytest.mark.parametrize("samples,nodes,mean,amplitude,mode,minimum", [
    (200, 100, 17875, 300, 72, -517.661987),
    (48, 12, 17925, 1300, 10, -516.074241),
])
def test_fd_long_rod_compression(sample_context, samples, nodes, mean, amplitude, mode, minimum):
    """Superpose two continuous bar modes over the full length (Bower §4.3.3)."""
    ctx = sample_context
    ctx.spm = np.int32(12)
    ctx.fluid_density = 60
    ctx.rod_string = [RodSection(diameter=1, length=6000, modulus_of_elasticity=30e6)]
    ctx.pump.depth = 6000
    ctx.calc_params.num_finite_difference_nodes = np.int32(nodes)
    theta = 2 * np.pi * np.arange(samples) / samples
    first = 1800 * np.sin(theta)
    higher = amplitude * np.sin(mode * theta)
    ctx.surface_card = CardData(position=60 * (1 - np.cos(theta)), load=mean + first + higher)

    area = np.pi / 4
    weight = (490 - 60) * area * 6000 / 144
    k = (2 * np.pi / 5) / np.sqrt(30e6 * 386.088 * 1728 / 490)
    phase = k * 72000
    stiffness = 30e6 * area * k
    force = (
        mean - weight + first * np.cos(phase) + higher * np.cos(mode * phase)
        - 60 * stiffness * np.sin(phase) * np.cos(theta)
    )
    position = (
        -60 * np.cos(phase) * np.cos(theta)
        - (first * np.sin(phase) + higher * np.sin(mode * phase) / mode) / stiffness
    )
    assert min(force) == pytest.approx(minimum, abs=1e-6, rel=0)
    result = FiniteDifferenceSolver(ctx).solve()
    assert result.buckling_detected
    np.testing.assert_allclose(result.downhole_card.load, force, atol=1e-6, rtol=0)
    np.testing.assert_allclose(result.downhole_card.position, position - position.min(),
                               atol=1e-9, rtol=0)


@pytest.mark.parametrize("nodes,samples", [(4, 100), (100, 1024)])
def test_fd_unresolved_grid_keeps_comparison(sample_context, nodes, samples):
    ctx = sample_context
    ctx.calc_params.num_finite_difference_nodes = nodes
    if samples == 1024:
        ctx.rod_string = [RodSection(diameter=1, length=6000, modulus_of_elasticity=30e6)]
        ctx.pump.depth = 6000
        ctx.spm = 12
        theta = 2 * np.pi * np.arange(samples) / samples
        ctx.surface_card = CardData(position=60 * (1 - np.cos(theta)),
                                    load=25000 + 1800 * np.sin(theta))
    workflow = DynacardWorkflow(ctx)
    report = workflow.compare_solvers(allow_divergence=True)
    assert not report["within_threshold"]
    assert report["reference_results"].downhole_card is not None
    assert set(report["solver_results"]) == {"gibbs"}
    assert np.isfinite(report["comparisons"]["gibbs"]["load_nrmse_pct"])
    failed = report["comparisons"]["finite_difference"]
    assert not failed["within_threshold"]
    assert "num_nodes" in failed["error"]
    assert failed["details"]["num_nodes"] == nodes
    assert failed["details"]["max_k_dx"] >= 2
    assert "load_nrmse_pct" not in failed
    with pytest.raises(PhysicsError, match="solver disagreement") as caught:
        workflow.compare_solvers()
    assert caught.value.details["comparisons"] == report["comparisons"]


@pytest.mark.parametrize("column", ["position", "load"])
def test_fd_rejects_invalid_measurements_before_conversion(sample_context, column):
    card = sample_context.surface_card
    values = getattr(card, column)
    solver = FiniteDifferenceSolver(sample_context)
    for bad in (True, np.bool_(False), np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "bad"):
        setattr(card, column, [bad, *values[1:]])
        with pytest.raises(ValueError, match=column):
            solver.solve()
    for missing in (None, [None] * len(values), np.ma.array(values, mask=True)):
        setattr(card, column, missing)
        with pytest.raises(ValueError, match=column):
            solver.solve()


@pytest.mark.parametrize("field", ["damping_factor", "fluid_damping", "savgol_window",
                                   "savgol_polyorder"])
def test_fd_refuses_invalid_damping_and_filter_settings(sample_context, field):
    solver = FiniteDifferenceSolver(sample_context)
    solver.savgol_window = 21
    for bad in (False, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(0, "s"),
                np.datetime64("2026-01-01"), 0j, "bad"):
        if field == "damping_factor":
            sample_context.rod_string[0].damping_factor = bad
        elif field == "fluid_damping":
            solver.fluid_damping = (0, bad)
        else:
            setattr(solver, field, bad)
        with pytest.raises((TypeError, ValueError), match=field):
            solver.solve()
