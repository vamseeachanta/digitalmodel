"""Regression tests for plotting partially known axial stiffness results."""

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.visualization import MooringVisualization


def test_stiffness_figure_with_unknown_vertical_sign(tmp_path):
    detail = pd.DataFrame({
        "ObjectName": ["Line1", "Line2", "Line3"],
        "Fx": [3., 3., 6.], "Fy": [0., 0., 0.], "Fz": [np.nan, 4., 8.],
        "k_x": [36., 36., 72.], "k_y": [0., 0., 0.], "k_z": [64., 64., 128.],
        "k_axial": [100., 100., 200.],
    })
    # The line calculation builds these columns incrementally with object dtype.
    stiffness = ["k_x", "k_y", "k_z", "k_axial"]
    detail = detail.astype(dict.fromkeys(stiffness, object))
    summary = pd.DataFrame([dict(K_xx_total=144., K_yy_total=0., K_zz_total=256.,
                                 K_xy_total=0., K_xz_total=np.nan, K_yz_total=0.)])
    fig = MooringVisualization(tmp_path).plot_stiffness_characteristics(detail, summary)
    try:
        assert (tmp_path / "mooring_stiffness.png").read_bytes().startswith(b"\x89PNG")
        axes = {ax.get_title(): ax for ax in fig.axes}
        coupling = axes["Stiffness Cross-Coupling Terms"]
        assert np.isnan(coupling.patches[1].get_height())
        assert any("unknown" in t.get_text().lower() for t in coupling.texts)
        correlation = axes["Stiffness vs Force Correlation"]
        np.testing.assert_allclose(correlation.collections[0].get_offsets(),
                                   [[5., 100.], [10., 200.]])
        trend, = correlation.lines
        np.testing.assert_allclose(trend.get_ydata(), 20 * trend.get_xdata())
    finally:
        plt.close(fig)


@pytest.mark.parametrize("vertical", [[np.nan, np.nan], [4., np.nan], [4., 4.]])
def test_correlation_requires_two_distinct_known_forces(tmp_path, vertical):
    data = pd.DataFrame({"Fx": [3., 3.], "Fy": [0., 0.], "Fz": vertical,
                         "k_axial": [100., 200.]})
    fig, ax = plt.subplots()
    try:
        MooringVisualization(tmp_path)._plot_stiffness_force_correlation(ax, data)
        assert len(ax.lines) == 0
        assert len(ax.collections[0].get_offsets()) == np.isfinite(vertical).sum()
    finally:
        plt.close(fig)


def test_stiffness_figure_with_unavailable_projection(tmp_path):
    detail = pd.DataFrame([dict(ObjectName="Line1", Fx=3., Fy=0., Fz=0., k_axial=100.,
                                k_x=np.nan, k_y=np.nan, k_z=np.nan)])
    summary = pd.DataFrame([dict.fromkeys(
        ("K_xx_total", "K_yy_total", "K_zz_total", "K_xy_total", "K_xz_total", "K_yz_total"),
        np.nan,
    )])
    fig = MooringVisualization(tmp_path).plot_stiffness_characteristics(detail, summary)
    try:
        assert (tmp_path / "mooring_stiffness.png").read_bytes().startswith(b"\x89PNG")
        assert np.isnan(fig.axes[0].patches[0].get_height())
    finally:
        plt.close(fig)


def test_force_figure_with_missing_vertical_component(tmp_path):
    data = pd.DataFrame({"ObjectName": ["Line1", "Line2"], "end_Gx_force": [3., 2.],
                         "end_Gy_force": [4., -2.], "end_Gz_force": [np.nan, -4.]})
    fig = MooringVisualization(tmp_path).plot_mooring_forces(data)
    try:
        assert (tmp_path / "mooring_forces.png").read_bytes().startswith(b"\x89PNG")
        summary = next(ax for ax in fig.axes if ax.get_title() == "Directional Force Summary")
        assert np.isnan(summary.patches[-1].get_height())
    finally:
        plt.close(fig)


@pytest.mark.parametrize("panel", ["_plot_line_stiffness", "_plot_x_stiffness_components"])
def test_x_stiffness_net_is_unknown_with_unknown_line(tmp_path, panel):
    # Finding 5: a NaN contribution makes the signed X sums unknown, not 0.0.
    data = pd.DataFrame({"ObjectName": ["Line1", "Line2", "Line3"],
                         "k_x_signed": [36., -36., np.nan], "k_y": [0., 0., 0.]})
    fig, ax = plt.subplots()
    try:
        getattr(MooringVisualization(tmp_path), panel)(ax, data)
        text = next(t.get_text() for t in ax.texts if "net" in t.get_text().lower())
        net = next(line for line in text.splitlines() if "net" in line.lower())
        assert "unknown" in net.lower()
        assert "0.0" not in net
    finally:
        plt.close(fig)
