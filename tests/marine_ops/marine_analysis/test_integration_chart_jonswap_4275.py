"""Regression tests for issue 4275 item 34 (wave-to-motion validation chart).

The chart labels its input as a JONSWAP sea with Hs = 3 m, Tp = 12 s and
gamma = 3.3 on 50 nodes from 0.1 to 2.0 rad/s. The plotted spectrum must
recover that Hs (m0 = Hs**2/16) and use sigma = 0.07 below and 0.09 above the
peak. The former expression gave m0 = 0.000532612 m**2 and one width.
"""

import importlib.util
from pathlib import Path

import matplotlib

matplotlib.use("Agg")

import numpy as np
import pytest

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

_REPO = Path(__file__).resolve().parents[3]
_CHARTS = {
    "package": _REPO
    / "src/digitalmodel/marine_ops/marine_analysis/visualization/integration_charts.py",
    "legacy": _REPO / "scripts/python/digitalmodel/legacy/generate_integration_charts.py",
}


def _load(name):
    spec = importlib.util.spec_from_file_location(f"_chart_4275_{name}", _CHARTS[name])
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _independent_spectrum(frequencies, hs=3.0, tp=12.0, gamma=3.3):
    # Stated JONSWAP shape, sigma 0.07/0.09, scaled on the same grid to Hs**2/16.
    wp = 2 * np.pi / tp
    sigma = np.where(frequencies <= wp, 0.07, 0.09)
    shape = (
        frequencies**-5
        * np.exp(-1.25 * (wp / frequencies) ** 4)
        * gamma ** np.exp(-((frequencies - wp) ** 2) / (2 * sigma**2 * wp**2))
    )
    return shape * (hs**2 / 16) / _trapezoid(shape, frequencies)


@pytest.mark.parametrize("name", sorted(_CHARTS))
def test_chart_spectrum_recovers_labelled_height(name, tmp_path, monkeypatch):
    module = _load(name)
    captured = {}
    monkeypatch.setattr(
        module.IntegrationChartGenerator,
        "_save_chart",
        lambda self, fig, chart, start: captured.setdefault("fig", fig),
    )
    module.IntegrationChartGenerator(output_dir=str(tmp_path)).generate_wave_spectrum_to_motion_validation()
    fig = captured["fig"]
    try:
        spectrum_axis, _, response_axis = fig.axes[:3]
        frequencies, s_wave = (np.asarray(a, float) for a in spectrum_axis.lines[0].get_data())

        assert 4 * np.sqrt(_trapezoid(s_wave, frequencies)) == pytest.approx(3.0, rel=1e-9)
        np.testing.assert_allclose(s_wave, _independent_spectrum(frequencies), rtol=1e-9)
        # Heave RMS from the same RAO on the normalized spectrum: 2.41114 m.
        assert "σ_heave = 2.411 m" in [t.get_text() for t in response_axis.texts]
    finally:
        import matplotlib.pyplot as plt

        plt.close(fig)
