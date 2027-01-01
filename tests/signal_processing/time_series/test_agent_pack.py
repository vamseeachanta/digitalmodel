"""Check the time-series pack against its synthetic examples and source limits."""

from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)
from digitalmodel.signal_processing.time_series.time_series_components_bop import (
    TimeSeriesComponents as BopComponents,
)

ROOT = Path(__file__).resolve().parents[3]
PACK = (ROOT / "src/digitalmodel/signal_processing/time_series/docs/agent-pack.md").read_text(
    encoding="utf-8"
)


def test_example_retains_selected_peak():
    time = np.arange(0, 20, 0.02)
    noise = np.random.RandomState(1234).randn(time.size)
    spectrum = np.fft.fft(np.sin(2 * np.pi * time / 5) + 0.5 * noise)
    freq = np.fft.fftfreq(time.size, 0.02)
    peak = freq[freq > 0][np.abs(spectrum[freq > 0]).argmax()]
    assert peak == pytest.approx(0.20)
    spectrum[np.abs(freq) > peak] = 0
    assert abs(spectrum[4]) ** 2 == pytest.approx(259121.644847, abs=1e-6)
    assert spectrum[5] == 0  # 0.25 Hz
    row = next(line for line in PACK.splitlines() if line.startswith("| S55 |"))
    assert "strictly above" in row and "retains" in row


@pytest.mark.parametrize("component", [TimeSeriesComponents, BopComponents])
def test_irregular_integration_step_in_pack(component):
    series = component({"default": {"analysis": {"integration": {"solver": "trapz"}}}})
    samples = pd.DataFrame({"time": pd.to_timedelta([0, 0.9, 2], unit="s"),
                            "signal": [1, 1, 1]})
    series.integration_for_df(samples, {"label": "samples"})
    assert samples["single_integration_signal"].tolist() == pytest.approx([0, 0.9, 1.8])
    row = next(line for line in PACK.splitlines() if line.startswith("| S25 |"))
    assert "microsecond component of the minimum timedelta" in row


def test_unverified_gate_and_review_mappings_are_assumed():
    mappings = [line for line in PACK.splitlines() if "AQG r0" in line]
    for section in (9, 10, 11):
        assert any(f"section {section}" in line for line in mappings)
    assert all("assumed" in line.lower() for line in mappings)
