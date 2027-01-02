"""Elastic spectra written by the response_spectrum workflow (#1182)."""

from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.seismic.response_spectrum.workflow import router
from digitalmodel.seismic.spectrum import elastic_response_spectrum

# 0.1 s steps built the way callers build them: 1.0 - 0.9 is not exactly 0.1.
_ROWS = "\n".join(f"{0.1 * i:.1f} {np.sin(2.0 * np.pi * 0.1 * i):.6f}" for i in range(41))


def _cfg(tmp_path: Path, spectrum) -> dict:
    record_path = tmp_path / "motion.txt"
    record_path.write_text(_ROWS + "\n", encoding="utf-8")
    settings = {
        "record": {"file": str(record_path), "units": "m_s2"},
        "baseline": {"method": "none"},
        "filter": {"enabled": False},
        "output_dir": "results",
        "generated_label": "pytest deterministic label",
    }
    if spectrum is not None:
        settings["spectrum"] = spectrum
    return {
        "basename": "response_spectrum",
        "_config_file_path": str(tmp_path / "input.yml"),
        "response_spectrum": settings,
    }


def test_router_writes_elastic_spectrum_for_each_damping(tmp_path):
    periods = [1.0, 2.0, 4.0]  # 1.0 s is exactly on the T/10 = dt limit
    routed = router(_cfg(tmp_path, {"periods_s": periods, "damping_ratios": [0.0, 0.05]}))

    path = tmp_path / "results" / "input_response_spectrum.csv"
    assert routed["response_spectrum"]["spectrum_csv"].endswith("input_response_spectrum.csv")
    assert routed["outputs"]["response_spectrum_csv"] == routed["response_spectrum"]["spectrum_csv"]
    assert routed["response_spectrum"]["spectrum"]["damping_ratios"] == [0.0, 0.05]
    table = pd.read_csv(path)
    assert list(table.columns) == [
        "period_s", "damping_ratio", "sd_m", "psv_m_s", "psa_m_s2", "sa_m_s2",
    ]
    assert len(table) == 6
    time = np.array([float(f"{0.1 * i:.1f}") for i in range(41)])
    acc = np.array([float(f"{np.sin(2.0 * np.pi * t):.6f}") for t in time])
    for zeta in (0.0, 0.05):
        expected = elastic_response_spectrum(time, acc, periods, damping_ratio=zeta)
        rows = table[table["damping_ratio"] == zeta]
        np.testing.assert_allclose(rows["period_s"], periods)
        np.testing.assert_allclose(rows["sd_m"], expected.sd_m, rtol=1e-9)
        np.testing.assert_allclose(rows["sa_m_s2"], expected.sa_m_s2, rtol=1e-9)
    # Damping lowers the resonant (T = 1 s) ordinate.
    sd = table.set_index(["damping_ratio", "period_s"])["sd_m"]
    assert sd[(0.05, 1.0)] < sd[(0.0, 1.0)]


def test_router_defaults_to_five_percent_damping(tmp_path):
    routed = router(_cfg(tmp_path, {"periods_s": [2.0]}))
    assert routed["response_spectrum"]["spectrum"]["damping_ratios"] == [0.05]


@pytest.mark.parametrize("spectrum", [None, {}])
def test_no_spectrum_block_writes_no_spectrum(tmp_path, spectrum):
    routed = router(_cfg(tmp_path, spectrum))
    assert "spectrum_csv" not in routed["response_spectrum"]
    assert "response_spectrum_csv" not in routed["outputs"]
    assert not (tmp_path / "results" / "input_response_spectrum.csv").exists()


@pytest.mark.parametrize(
    "spectrum",
    [
        {"periods_s": []},
        {"periods_s": [0.5]},  # dt = 0.1 s exceeds T/10
        {"periods_s": [float("nan")]},
        {"periods_s": [True]},
        {"periods_s": ["2.0"]},
        {"periods_s": [1 + 2j]},
        {"periods_s": [None]},
        {"periods_s": [2.0], "damping_ratios": []},
        {"periods_s": [2.0], "damping_ratios": [-0.01]},
        {"periods_s": [2.0], "damping_ratios": [float("nan")]},
        {"periods_s": [2.0], "damping_ratios": [np.True_]},
        {"periods_s": [2.0], "damping_ratios": ["0.05"]},
        {"periods_s": [2.0], "damping_ratios": [None]},
        {"periods_s": [2.0], "damping_ratios": 0.05},
        {"damping_ratios": [0.05]},
        {"periods_s": [2.0], "damping": [0.05]},
        [2.0],
    ],
)
def test_bad_spectrum_settings_are_refused(tmp_path, spectrum):
    with pytest.raises((TypeError, ValueError)):
        router(_cfg(tmp_path, spectrum))


def test_numpy_integer_periods_are_accepted(tmp_path):
    routed = router(_cfg(tmp_path, {"periods_s": np.array([2, 4], dtype=np.int32)}))
    assert routed["response_spectrum"]["spectrum"]["periods_s"] == [2.0, 4.0]
