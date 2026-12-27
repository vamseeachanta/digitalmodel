"""Tests for RAOPlotter (WRK-030)."""
from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DiffractionResults,
    DOF,
    RAOSet,
)
from digitalmodel.hydrodynamics.diffraction.rao_plotter import DOF_ORDER, RAOPlotter


class TestPlotAmplitude:
    """Test amplitude plot generation."""

    def test_creates_html_file(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_amplitude()
        assert path.exists()
        assert path.suffix == ".html"

    def test_contains_plotly(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_amplitude()
        content = path.read_text()
        assert "plotly" in content.lower()

    def test_heading_filter(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_amplitude(headings=[0.0, 90.0])
        assert path.exists()


class TestPlotPhase:
    """Test phase plot generation."""

    def test_creates_html_file(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_phase()
        assert path.exists()
        assert path.suffix == ".html"


class TestPlotCombined:
    """Test combined amplitude+phase plot."""

    def test_creates_html_file(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_combined()
        assert path.exists()
        assert path.suffix == ".html"


class TestPlotSingleDof:
    """Test single-DOF plot."""

    def test_creates_html_for_heave(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_single_dof(DOF.HEAVE)
        assert path.exists()

    def test_creates_html_for_roll(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_single_dof(DOF.ROLL)
        assert path.exists()


class TestPlotAll:
    """Test plot_all generates multiple files."""

    def test_returns_list_of_paths(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        paths = plotter.plot_all()
        assert len(paths) == 3  # amplitude, phase, combined
        for p in paths:
            assert p.exists()


class TestXAxisSwitching:
    """Test period vs frequency x-axis."""

    def test_frequency_axis(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path, x_axis="frequency")
        path = plotter.plot_amplitude()
        content = path.read_text()
        assert "Frequency" in content

    def test_period_axis(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path, x_axis="period")
        path = plotter.plot_amplitude()
        content = path.read_text()
        assert "Period" in content


class TestDofOrder:
    """Test DOF ordering constant."""

    def test_dof_order_has_six_entries(self) -> None:
        assert len(DOF_ORDER) == 6

    def test_dof_order_starts_surge_ends_yaw(self) -> None:
        assert DOF_ORDER[0] == DOF.SURGE
        assert DOF_ORDER[-1] == DOF.YAW


class TestLayoutCorrectness:
    """Test plot layout properties."""

    def test_amplitude_contains_all_dof_names(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_amplitude()
        content = path.read_text()
        for dof in DOF_ORDER:
            assert dof.name in content.upper() or dof.name.capitalize() in content

    def test_combined_has_twelve_subplots_hint(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ) -> None:
        plotter = RAOPlotter(mock_diffraction_results, tmp_path)
        path = plotter.plot_combined()
        # Combined should have content for all 6 DOFs in both amp and phase
        content = path.read_text()
        assert "Surge" in content or "SURGE" in content
        assert "Yaw" in content or "YAW" in content


def test_radian_roll_amplitude(mock_diffraction_results, tmp_path):
    import math

    roll = mock_diffraction_results.raos.roll
    roll.unit = "rad/m"
    roll.magnitude[:] = 0.1
    plotter = RAOPlotter(mock_diffraction_results, tmp_path)
    fig = plotter._create_amplitude_figure(None)
    trace = next(trace for trace in fig.data if trace.yaxis == "y4")
    assert trace.y[0] == pytest.approx(math.degrees(0.1))
    assert roll.magnitude[0, 0] == 0.1


def test_heading_axis_filters_both_views(mock_diffraction_results, tmp_path, monkeypatch):
    import numpy as np

    for dof in DOF_ORDER:
        comp = mock_diffraction_results.raos.get_component(dof)
        comp.frequencies.values = np.array([0.5])
        comp.headings.values = np.array([0., 90.])
        comp.headings.count = 2
        comp.magnitude = np.array([[0.1, 0.8]])
        comp.phase = np.array([[20., 50.]])
    plotter = RAOPlotter(mock_diffraction_results, tmp_path)
    monkeypatch.setattr(plotter, "_save_figure", lambda fig, name: fig)
    for fig in (plotter.plot_single_dof(DOF.SURGE, [0.]), plotter._create_combined_figure([0.])):
        assert list(fig.data[0].x) == [0.]
        assert list(fig.data[0].y) == [0.1]
        assert list(fig.data[1].y) == [20.]
