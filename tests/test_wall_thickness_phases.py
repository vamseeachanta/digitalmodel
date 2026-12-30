# ABOUTME: TDD tests for pipeline operational phases with multi-code utilisation analysis
# ABOUTME: Covers PipeDefinition, PipelinePhase, PhaseAnalysisRunner, and visualisation

"""Tests for wall_thickness_phases module — operational phases, multi-code comparison."""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    FabricationType,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
)
from digitalmodel.structural.analysis.wall_thickness_phases import (
    PipeDefinition,
    PipelinePhase,
    PhaseResult,
    PhaseComparisonResult,
    PhaseAnalysisRunner,
    compute_hydrostatic_pressure,
    create_standard_phases,
    plot_phase_utilisation_comparison,
    plot_phase_tm_interaction,
    generate_phase_summary_table,
    generate_phase_report,
)


# ---------------------------------------------------------------------------
# Fixtures / helpers
# ---------------------------------------------------------------------------

def make_pipe():
    """10.75" OD, 21.4mm WT, X65 steel — standard test pipe."""
    return PipeDefinition(
        outer_diameter=0.27305,
        wall_thickness=0.0214,
        grade="X65",
        smys=448e6,
        smts=531e6,
    )


def make_thick_pipe():
    """12.75" OD, 25.4mm WT, X65 — thicker pipe for deep water."""
    return PipeDefinition(
        outer_diameter=0.32385,
        wall_thickness=0.0254,
        grade="X65",
        smys=448e6,
        smts=531e6,
    )


# ===================================================================
# Step 1 — Data models + hydrostatic pressure
# ===================================================================


class TestComputeHydrostaticPressure:
    def test_zero_depth_gives_zero_pressure(self):
        assert compute_hydrostatic_pressure(0.0) == 0.0

    def test_500m_depth_default_seawater(self):
        # Pe = rho * g * d = 1025 * 9.80665 * 500
        expected = 1025.0 * 9.80665 * 500.0
        result = compute_hydrostatic_pressure(500.0)
        assert result == pytest.approx(expected, rel=1e-6)

    def test_custom_density_and_gravity(self):
        result = compute_hydrostatic_pressure(100.0, rho=1000.0, g=10.0)
        assert result == pytest.approx(1_000_000.0, rel=1e-9)

    def test_negative_depth_raises(self):
        with pytest.raises(ValueError, match="depth"):
            compute_hydrostatic_pressure(-10.0)


class TestPipeDefinition:
    def test_valid_construction(self):
        p = make_pipe()
        assert p.outer_diameter == 0.27305
        assert p.wall_thickness == 0.0214
        assert p.grade == "X65"
        assert p.smys == 448e6
        assert p.smts == 531e6

    def test_default_optional_fields(self):
        p = make_pipe()
        assert p.corrosion_allowance == 0.0
        assert p.fabrication_tolerance == 0.125
        assert p.fabrication_type == FabricationType.SEAMLESS

    def test_to_geometry_returns_pipe_geometry(self):
        p = make_pipe()
        g = p.to_geometry()
        assert isinstance(g, PipeGeometry)
        assert g.outer_diameter == p.outer_diameter
        assert g.wall_thickness == p.wall_thickness
        assert g.corrosion_allowance == p.corrosion_allowance
        assert g.fabrication_tolerance == p.fabrication_tolerance

    def test_to_material_returns_pipe_material(self):
        p = make_pipe()
        m = p.to_material()
        assert isinstance(m, PipeMaterial)
        assert m.grade == "X65"
        assert m.smys == 448e6
        assert m.smts == 531e6
        assert m.fabrication_type == FabricationType.SEAMLESS

    def test_custom_corrosion_allowance(self):
        p = PipeDefinition(
            outer_diameter=0.27305,
            wall_thickness=0.0214,
            grade="X65",
            smys=448e6,
            smts=531e6,
            corrosion_allowance=0.003,
        )
        g = p.to_geometry()
        assert g.corrosion_allowance == 0.003

    def test_invalid_od_raises(self):
        with pytest.raises(ValueError):
            PipeDefinition(
                outer_diameter=-0.1,
                wall_thickness=0.02,
                grade="X65",
                smys=448e6,
                smts=531e6,
            )

    def test_wt_exceeds_half_od_raises(self):
        with pytest.raises(ValueError):
            PipeDefinition(
                outer_diameter=0.1,
                wall_thickness=0.06,
                grade="X65",
                smys=448e6,
                smts=531e6,
            )


class TestPipelinePhase:
    def test_frozen_dataclass(self):
        phase = PipelinePhase(
            name="Installation (empty)",
            internal_pressure=0.0,
            external_pressure=5e6,
            bending_moment=100e3,
            effective_tension=50e3,
            description="Empty pipe during installation",
        )
        with pytest.raises(AttributeError):
            phase.name = "changed"

    def test_to_design_loads(self):
        phase = PipelinePhase(
            name="Test",
            internal_pressure=10e6,
            external_pressure=5e6,
            bending_moment=200e3,
            effective_tension=80e3,
        )
        loads = phase.to_design_loads()
        assert loads.internal_pressure == 10e6
        assert loads.external_pressure == 5e6
        assert loads.bending_moment == 200e3
        assert loads.effective_tension == 80e3

    def test_default_description(self):
        phase = PipelinePhase(
            name="Op",
            internal_pressure=0.0,
            external_pressure=0.0,
            bending_moment=0.0,
            effective_tension=0.0,
        )
        assert phase.description == ""


# ===================================================================
# Step 2 — Phase factory
# ===================================================================


class TestCreateStandardPhases:
    def test_returns_five_phases(self):
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        assert len(phases) == 5

    def test_phase_names(self):
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        names = [p.name for p in phases]
        assert "Installation (empty)" in names
        assert "Installation (water-filled)" in names
        assert "Hydrotest" in names
        assert "Operation" in names
        assert "Shutdown" in names

    def test_external_pressure_matches_hydrostatic(self):
        depth = 500.0
        phases = create_standard_phases(water_depth=depth, design_pressure=10e6)
        pe_expected = compute_hydrostatic_pressure(depth)
        for phase in phases:
            assert phase.external_pressure == pytest.approx(pe_expected, rel=1e-6)

    def test_installation_empty_has_zero_internal_pressure(self):
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        install_empty = [p for p in phases if p.name == "Installation (empty)"][0]
        assert install_empty.internal_pressure == 0.0

    def test_installation_water_filled_pi_approx_pe(self):
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        install_wf = [p for p in phases if p.name == "Installation (water-filled)"][0]
        pe = compute_hydrostatic_pressure(500.0)
        # Water-filled: Pi ≈ Pe (flooded pipe)
        assert install_wf.internal_pressure == pytest.approx(pe, rel=1e-6)

    def test_hydrotest_pressure_is_125_percent_maop(self):
        dp = 10e6
        phases = create_standard_phases(water_depth=500.0, design_pressure=dp)
        hydrotest = [p for p in phases if p.name == "Hydrotest"][0]
        assert hydrotest.internal_pressure == pytest.approx(1.25 * dp, rel=1e-6)

    def test_operation_has_design_pressure(self):
        dp = 10e6
        phases = create_standard_phases(water_depth=500.0, design_pressure=dp)
        operation = [p for p in phases if p.name == "Operation"][0]
        assert operation.internal_pressure == pytest.approx(dp, rel=1e-6)

    def test_shutdown_has_zero_internal_pressure(self):
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        shutdown = [p for p in phases if p.name == "Shutdown"][0]
        assert shutdown.internal_pressure == 0.0
        assert shutdown.bending_moment == 0.0
        assert shutdown.effective_tension == 0.0

    def test_custom_installation_loads(self):
        phases = create_standard_phases(
            water_depth=500.0,
            design_pressure=10e6,
            install_bending_moment=150e3,
            install_effective_tension=60e3,
        )
        install_empty = [p for p in phases if p.name == "Installation (empty)"][0]
        assert install_empty.bending_moment == 150e3
        assert install_empty.effective_tension == 60e3

    def test_custom_operational_loads(self):
        phases = create_standard_phases(
            water_depth=500.0,
            design_pressure=10e6,
            oper_bending_moment=80e3,
            oper_effective_tension=40e3,
        )
        operation = [p for p in phases if p.name == "Operation"][0]
        assert operation.bending_moment == 80e3
        assert operation.effective_tension == 40e3


# ===================================================================
# Step 3 — PhaseAnalysisRunner
# ===================================================================


class TestPhaseAnalysisRunner:
    def test_single_code_returns_correct_result_count(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        runner = PhaseAnalysisRunner(
            pipe=pipe,
            phases=phases,
            codes=[DesignCode.DNV_ST_F101],
        )
        comparison = runner.run()
        # 5 phases × 1 code = 5 results
        assert len(comparison.results) == 5

    def test_multi_code_returns_correct_result_count(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        runner = PhaseAnalysisRunner(
            pipe=pipe,
            phases=phases,
            codes=[DesignCode.DNV_ST_F101, DesignCode.API_RP_1111],
        )
        comparison = runner.run()
        # 5 phases × 2 codes = 10 results
        assert len(comparison.results) == 10

    def test_result_contains_phase_names(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        runner = PhaseAnalysisRunner(
            pipe=pipe,
            phases=phases,
            codes=[DesignCode.DNV_ST_F101],
        )
        comparison = runner.run()
        result_phases = {r.phase_name for r in comparison.results}
        assert "Installation (empty)" in result_phases
        assert "Operation" in result_phases

    def test_result_contains_correct_codes(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        runner = PhaseAnalysisRunner(
            pipe=pipe,
            phases=phases,
            codes=[DesignCode.DNV_ST_F101, DesignCode.API_RP_1111],
        )
        comparison = runner.run()
        result_codes = {r.code for r in comparison.results}
        assert DesignCode.DNV_ST_F101 in result_codes
        assert DesignCode.API_RP_1111 in result_codes

    def test_each_result_has_wall_thickness_result(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        runner = PhaseAnalysisRunner(
            pipe=pipe,
            phases=phases,
            codes=[DesignCode.DNV_ST_F101],
        )
        comparison = runner.run()
        for r in comparison.results:
            assert r.wt_result is not None
            assert r.wt_result.max_utilisation >= 0.0

    def test_custom_safety_class(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        runner = PhaseAnalysisRunner(
            pipe=pipe,
            phases=phases,
            codes=[DesignCode.DNV_ST_F101],
            safety_class=SafetyClass.HIGH,
        )
        comparison = runner.run()
        # Higher safety class → higher utilisation
        assert len(comparison.results) == 5


class TestPhaseComparisonResult:
    def test_to_dataframe_shape(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        runner = PhaseAnalysisRunner(
            pipe=pipe,
            phases=phases,
            codes=[DesignCode.DNV_ST_F101, DesignCode.API_RP_1111],
        )
        comparison = runner.run()
        df = comparison.to_dataframe()
        assert isinstance(df, pd.DataFrame)
        assert len(df) > 0
        # Must have phase, code, check, utilisation columns
        assert "phase" in df.columns
        assert "code" in df.columns
        assert "check" in df.columns
        assert "utilisation" in df.columns

    def test_to_dataframe_has_all_phases_and_codes(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        runner = PhaseAnalysisRunner(
            pipe=pipe,
            phases=phases,
            codes=[DesignCode.DNV_ST_F101, DesignCode.API_RP_1111],
        )
        comparison = runner.run()
        df = comparison.to_dataframe()
        assert set(df["phase"].unique()) == {p.name for p in phases}
        assert len(df["code"].unique()) == 2

    def test_summary_dataframe_one_row_per_phase_code(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        summary = comparison.summary_dataframe()
        assert isinstance(summary, pd.DataFrame)
        # 5 phases × 2 codes = 10 rows
        assert len(summary) == 10
        assert "max_utilisation" in summary.columns
        assert "governing_check" in summary.columns
        assert "is_safe" in summary.columns


# ===================================================================
# Step 4 — Visualisation + report
# ===================================================================


class TestPlotPhaseUtilisationComparison:
    def test_returns_plotly_figure(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        import plotly.graph_objects as go

        fig = plot_phase_utilisation_comparison(comparison)
        assert isinstance(fig, go.Figure)

    def test_has_subplot_per_code(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        fig = plot_phase_utilisation_comparison(comparison)
        # Figure should have traces — at least one per code
        assert len(fig.data) > 0

    def test_single_code_works(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        import plotly.graph_objects as go

        fig = plot_phase_utilisation_comparison(comparison)
        assert isinstance(fig, go.Figure)


class TestPlotPhaseTMInteraction:
    def test_returns_plotly_figure(self):
        pipe = make_pipe()
        phases = create_standard_phases(
            water_depth=500.0,
            design_pressure=10e6,
            install_bending_moment=100e3,
            oper_bending_moment=50e3,
        )
        codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111]
        import plotly.graph_objects as go

        fig = plot_phase_tm_interaction(pipe, phases, codes)
        assert isinstance(fig, go.Figure)

    def test_single_code_works(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.API_RP_1111]
        import plotly.graph_objects as go

        fig = plot_phase_tm_interaction(pipe, phases, codes)
        assert isinstance(fig, go.Figure)

    @pytest.mark.parametrize(
        "other", [DesignCode.API_STD_2RD, DesignCode.DNV_ST_F201]
    )
    def test_unsupported_code_cell_is_not_given_f101_grid(self, other):
        """#4277 item 37: a cell headed API STD 2RD (or F201) showed the
        DNV-ST-F101 combined-loading grid. Only the F101 cells carry traces
        now (contour, unity line, operating point: 3 per cell); the other
        cells carry a note naming the code."""
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        fig = plot_phase_tm_interaction(
            pipe, phases, [DesignCode.DNV_ST_F101, other], n_points=20
        )
        assert len(fig.data) == 3 * len(phases)
        notes = [
            a.text for a in fig.layout.annotations
            if "No T-M envelope" in (a.text or "")
        ]
        assert len(notes) == len(phases)
        assert all(other.value in text for text in notes)

    def test_custom_n_points(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101]
        import plotly.graph_objects as go

        fig = plot_phase_tm_interaction(pipe, phases, codes, n_points=50)
        assert isinstance(fig, go.Figure)


class TestGeneratePhaseSummaryTable:
    def test_returns_dataframe(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        df = generate_phase_summary_table(comparison)
        assert isinstance(df, pd.DataFrame)
        assert len(df) == 10  # 5 phases × 2 codes

    def test_columns_present(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        df = generate_phase_summary_table(comparison)
        for col in ["phase", "code", "max_utilisation", "governing_check", "is_safe"]:
            assert col in df.columns


class TestGeneratePhaseReport:
    def test_returns_html_string(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        html = generate_phase_report(comparison)
        assert isinstance(html, str)
        assert "<html" in html.lower()

    def test_contains_summary_table(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        html = generate_phase_report(comparison)
        assert "Installation (empty)" in html
        assert "Operation" in html

    def test_writes_to_file(self, tmp_path):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        out = tmp_path / "report.html"
        html = generate_phase_report(comparison, output_path=str(out))
        assert out.exists()
        content = out.read_text()
        assert "<html" in content.lower()

    def test_contains_chart_divs(self):
        pipe = make_pipe()
        phases = create_standard_phases(water_depth=500.0, design_pressure=10e6)
        codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111]
        runner = PhaseAnalysisRunner(pipe=pipe, phases=phases, codes=codes)
        comparison = runner.run()
        html = generate_phase_report(comparison)
        # Plotly charts produce div elements
        assert "plotly" in html.lower()


def test_report_keeps_high_safety_class(monkeypatch):
    from digitalmodel.structural.analysis import wall_thickness_phases as phases

    pipe = PipeDefinition(.5, .02, "steel", 400e6, 500e6)
    # Cell [40, 65] of the report's 80 x 80 grid at zero pressure.
    phase = PipelinePhase("Test", 0, 0, 26846.919831223622, 8956163.6844415)
    comparison = PhaseAnalysisRunner(
        pipe, [phase], [DesignCode.DNV_ST_F101], SafetyClass.HIGH,
    ).run()
    plotted = []

    def capture(*args, **kwargs):
        fig = plot_phase_tm_interaction(*args, **kwargs)
        plotted.append(fig.data[0].z[40, 65])
        return fig

    monkeypatch.setattr(phases, "plot_phase_tm_interaction", capture)
    generate_phase_report(comparison)
    # Hand check of the high-class combined screen at the plotted loads.
    mp = 400e6 * .48**2 * .02
    sp = 400e6 * math.pi * .48 * .02
    expected = 1.15 * 1.26 * math.hypot(phase.bending_moment / mp, phase.effective_tension / sp)
    assert comparison.results[0].wt_result.max_utilisation == pytest.approx(expected)
    assert plotted == pytest.approx([expected])


def test_phase_api_grid_converts_effective_to_wall_tension():
    pipe = PipeDefinition(.5, .02, "steel", 400e6, 500e6)
    area = math.pi * .48 * .02
    phase = PipelinePhase("Test", 10e6, 0, 0, 276e6 * area)
    fig = plot_phase_tm_interaction(pipe, [phase], [DesignCode.API_RP_1111], n_points=11)
    # Closed ends, MPa. At M=0 both fibres have the same stress.
    axial = 276 + 10 * .46**2 / (.5**2 - .46**2)
    hoop = 10 * .46 / .04
    expected = math.sqrt(axial**2 - axial * hoop + hoop**2) / 288
    assert fig.data[0].x[8] == pytest.approx(fig.data[2].x[0])
    assert fig.data[0].z[5, 8] == pytest.approx(expected)


def test_phase_unsigned_external_pressure():
    pipe = PipeDefinition(.5, .02, "steel", 400e6, 500e6)
    phase = PipelinePhase("Test", np.uint32(0), np.uint32(1_000_000), 0, 0)
    result = PhaseAnalysisRunner(pipe, [phase], [DesignCode.DNV_ST_F101]).run()
    resistance = 35 * .96 * 400e6 * (.02 / .5)**2.5 / (1.15 * 1.14)
    assert result.results[0].wt_result.max_utilisation == pytest.approx(1e6 / resistance)


def test_hydrostatic_pressure_promotes_integer_inputs():
    assert compute_hydrostatic_pressure(np.int16(500), np.int16(1025), np.int16(10)) == 5_125_000


@pytest.mark.parametrize("name,value", [
    ("water_depth", True), ("water_depth", None), ("rho", True), ("rho", "1025"),
    ("rho", None), ("g", True), ("g", []),
])
def test_hydrostatic_requires_real_scalars(name, value):
    args = {"water_depth": 500, name: value}
    with pytest.raises((ValueError, TypeError), match=name):
        compute_hydrostatic_pressure(**args)


@pytest.mark.parametrize("bad", [True, None, -1, float("nan")])
def test_invalid_hydrotest_pressure(bad):
    with pytest.raises((ValueError, TypeError), match="design_pressure"):
        create_standard_phases(0, bad)


@pytest.mark.parametrize("name,value", [
    ("outer_diameter", True), ("smys", -400e6), ("wall_thickness", np.nan),
    ("corrosion_allowance", -1), ("fabrication_tolerance", True),
    ("fabrication_type", "bad"),
])
def test_phase_section_rejects_invalid_input(name, value):
    with pytest.raises((ValueError, TypeError), match=name):
        PipeDefinition(**{**vars(make_pipe()), name: value})


@pytest.mark.parametrize("name,value", [
    ("internal_pressure", -1e6), ("external_pressure", None),
    ("bending_moment", np.nan), ("effective_tension", True),
])
def test_phase_loads_checked_before_plotting(name, value):
    with pytest.raises((ValueError, TypeError), match=name):
        PipelinePhase(**{**vars(PipelinePhase("Test", 0, 0, 0, 0)), name: value})


@pytest.mark.parametrize("name,value", [
    ("phases", True), ("codes", True),
    ("phases", []), ("codes", []), ("codes", ["bad"]), ("safety_class", "high"),
])
def test_phase_request_requires_valid_cases(name, value):
    args = dict(pipe=make_pipe(), phases=[PipelinePhase("Test", 0, 0, 0, 0)],
                codes=[DesignCode.DNV_ST_F101])
    args[name] = value
    with pytest.raises((ValueError, TypeError), match=name):
        PhaseAnalysisRunner(**args).run()


def test_phase_grid_needs_multiple_samples():
    with pytest.raises(ValueError, match="n_points"):
        plot_phase_tm_interaction(make_pipe(), [PipelinePhase("Test", 0, 0, 0, 0)],
                                  [DesignCode.API_RP_1111], n_points=0)


def test_api_phase_uses_remaining_section():
    pipe = PipeDefinition(.5, .02, "steel", 400e6, 500e6, corrosion_allowance=.004)
    phase = PipelinePhase("Axial", 0, 0, 0, 276e6 * math.pi * .48 * .02)
    fig = plot_phase_tm_interaction(pipe, [phase], [DesignCode.API_RP_1111], n_points=11)
    # Pure axial stress T/A on t2=16 mm, A=pi*(D-t2)*t2. Allowable=288 MPa.
    assert fig.data[0].x[8] == pytest.approx(phase.effective_tension / 1000)
    assert fig.data[0].z[5, 8] == pytest.approx(1.18801652892562)
    pipe.corrosion_allowance = .02
    with pytest.raises(ValueError, match="wall"):
        plot_phase_tm_interaction(pipe, [phase], [DesignCode.API_RP_1111], n_points=3)


def test_phase_table_cannot_pass_above_unity():
    pipe = PipeDefinition(.5, .02, "X65", 448e6, 531e6)
    phase = PipelinePhase("Pressure", 60e6, 0, 0, 0)
    result = PhaseAnalysisRunner(pipe, [phase], [DesignCode.DNV_ST_F101]).run()
    assert result.results[0].wt_result.max_utilisation > 1
    result.results[0].wt_result.is_safe = "False"
    assert ">FAIL<" in generate_phase_report(result)


def test_missing_phase_pipe():
    args = (None, [PipelinePhase("Test", 0, 0, 0, 0)], [DesignCode.DNV_ST_F101])
    with pytest.raises(TypeError, match="pipe"):
        PhaseAnalysisRunner(*args).run()
    with pytest.raises(TypeError, match="pipe"):
        plot_phase_tm_interaction(*args)


def test_phase_report_keys():
    with pytest.raises(ValueError, match="name"):
        PipelinePhase([], 0, 0, 0, 0)
    with pytest.raises(ValueError, match="codes"):
        PhaseAnalysisRunner(make_pipe(), [PipelinePhase("Test", 0, 0, 0, 0)],
                            [DesignCode.API_RP_1111] * 2).run()


def test_eighteen_phase_rows():
    phases = [PipelinePhase(str(i), 0, 0, 0, 0) for i in range(18)]
    fig = plot_phase_tm_interaction(make_pipe(), phases, [DesignCode.API_RP_1111], n_points=3)
    # At zero demand the central cell of each of the 18 envelopes is zero.
    assert [trace.z[1, 1] for trace in fig.data[::3]] == [0.] * 18
