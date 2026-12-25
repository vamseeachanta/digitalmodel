"""VIV digital twin worked example (#5831, step 4): examples/subsea/viv_digital_twin_worked_example.py.

Hand case (no noise): pinned tube, D = 0.5 m, L = 50 m, E = 207 000 MPa, r = D/2.
Crown stress range of mode 1 at amplitude A: S = 2 E r A (pi/L)^2.
A/D = 0.3 -> S = 61.290 MPa; A/D = 0.4 -> S = 81.720 MPa. Curve D in air,
m = 3 branch (N < 1e7 for both): N = 10^(12.164 - 3 log10 S).
Damage per hour = f_n * 3600 / N, so measured / predicted = (0.3/0.4)^3 = 27/64.
"""

import importlib.util
import math
import re
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[3]
SCRIPT = ROOT / "examples" / "subsea" / "viv_digital_twin_worked_example.py"
DOC = ROOT / "docs" / "domains" / "viv" / "viv-digital-twin-worked-example.md"

E_MPA, D, L = 207_000.0, 0.5, 50.0


def _s(ad):
    return 2 * E_MPA * (D / 2) * (ad * D) * (math.pi / L) ** 2


def _rate(fn, ad):
    return fn * 3600.0 / 10 ** (12.164 - 3 * math.log10(_s(ad)))


@pytest.fixture(scope="module")
def ex():
    spec = importlib.util.spec_from_file_location("viv_digital_twin_worked_example", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def test_noise_free_chain_matches_hand_values(ex):
    out = ex.compute(0.0)
    fn = out["natural_frequency_hz"]
    assert out["lock_in_status"] == "lock-in"
    assert out["current_m_s"] == pytest.approx(6.0 * fn * D, rel=1e-12)
    assert _s(0.4) == pytest.approx(81.72, rel=1e-4)
    assert _s(0.3) == pytest.approx(61.29, rel=1e-4)
    assert 10 ** (12.164 - 3 * math.log10(_s(0.3))) < 1e7  # m = 3 branch
    assert out["predicted_stress_range_mpa"] == pytest.approx(_s(0.4), rel=1e-9)
    assert out["predicted_damage_per_hour"] == pytest.approx(_rate(fn, 0.4), rel=1e-9)
    assert out["measured_damage_per_hour"] == pytest.approx(_rate(fn, 0.3), rel=1e-9)
    assert out["ratio"] == pytest.approx(27 / 64, rel=1e-9)
    assert out["governing_x_m"] == pytest.approx(25.0)
    assert out["held_out_relative_rms_error"] < 1e-12
    assert out["fatigue_life_years"] == pytest.approx(1 / (_rate(fn, 0.3) * 8766), rel=1e-3)


def test_noisy_record_states_reconstruction_error_and_spread(ex):
    clean, noisy = ex.compute(0.0), ex.compute(ex.NOISE_STRAIN)
    # Seeded noise of 1e-5 against a held-out RMS strain of about 1.0e-4.
    assert noisy["held_out_relative_rms_error"] == pytest.approx(0.14140, rel=1e-3)
    assert noisy["ratio"] == pytest.approx(0.47978, rel=1e-3)
    assert noisy["measured_damage_per_hour"] > clean["measured_damage_per_hour"]
    assert noisy["predicted_damage_per_hour"] == clean["predicted_damage_per_hour"]
    assert "over-predicts" in noisy["verdict"]


@pytest.mark.parametrize("value", [np.int32(0), np.float32(1e-5), 0])
def test_numpy_and_int_noise_accepted(ex, value):
    assert math.isfinite(ex.compute(value)["ratio"])


@pytest.mark.parametrize(
    "value",
    [float("nan"), float("inf"), -1e-6, True, np.bool_(False), None, 1e-5 + 0j, "1e-5",
     np.timedelta64(1, "s"), np.array([1e-5]), np.ma.masked],
)
def test_bad_noise_refused(ex, value):
    with pytest.raises((TypeError, ValueError)):
        ex.compute(value)


def test_page_quotes_example_values(ex):
    text = DOC.read_text(encoding="utf-8")
    clean, noisy = ex.compute(0.0), ex.compute(ex.NOISE_STRAIN)
    for key, fmt in [("natural_frequency_hz", "{:.4f}"), ("predicted_stress_range_mpa", "{:.2f}")]:
        assert fmt.format(clean[key]) in text
    for out in (clean, noisy):
        assert f"{out['measured_damage_per_hour']:.3e}" in text
        assert f"{out['ratio']:.3f}" in text
    assert f"{clean['predicted_damage_per_hour']:.3e}" in text
    assert f"{100 * noisy['held_out_relative_rms_error']:.1f} %" in text
    assert re.search(r"\bsynthetic\b", text, re.IGNORECASE)
    assert "not established" in text
