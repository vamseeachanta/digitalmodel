"""Instrument-response removal from poles and zeros (#1186)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.seismic.instrument_response import paz_response, remove_response

TWO_PI = 2.0 * math.pi
# Velocity seismometer, 1 Hz natural frequency, damping 0.707 (textbook form).
W0, H = TWO_PI * 1.0, 0.707
SEIS_ZEROS = [[0.0, 0.0], [0.0, 0.0]]
SEIS_POLES = [[-H * W0, W0 * math.sqrt(1 - H**2)], [-H * W0, -W0 * math.sqrt(1 - H**2)]]

# H(s) = (s² + a²) / (s² + 2bs + a²), with a 50 Hz notch and b = 2π rad/s.
NOTCH_A = TWO_PI * 50
NOTCH_W = math.sqrt(NOTCH_A**2 - TWO_PI**2)
NOTCH = dict(
    zeros=[[0, NOTCH_A], [0, -NOTCH_A]],
    poles=[[-TWO_PI, NOTCH_W], [-TWO_PI, -NOTCH_W]],
    a0=1, sensitivity=1, water_level_db=60,
)


def test_single_pole_matches_hand_value_at_corner():
    # a0 = a, pole -a at 1 Hz corner: H(1 Hz) = a / (i*a + a) = 1/(1+i) = 0.5 - 0.5i.
    a = TWO_PI
    h = paz_response([0.0, 1.0], [], [[-a, 0.0]], a0=a, sensitivity=1.0)
    assert h[0] == pytest.approx(1.0 + 0.0j, rel=1e-12)
    assert h[1] == pytest.approx(0.5 - 0.5j, rel=1e-12)


def test_seismometer_is_flat_above_corner_and_zero_at_dc():
    # s^2 / (s^2 + 2*h*w0*s + w0^2) -> 1 as f -> inf; times S*a0 = 1500 * 1.
    h = paz_response([0.0, 1.0, 1000.0], SEIS_ZEROS, SEIS_POLES, a0=1.0, sensitivity=1500.0)
    assert h[0] == 0.0
    # At f0: s^2 / (2*h*w0*s) = i*w0 / (2*h*w0) = i / (2*h) = 0.70721i.
    assert h[1] == pytest.approx(1500.0j / (2 * H), rel=1e-12)
    assert abs(h[2]) == pytest.approx(1500.0, rel=1e-5)


def test_round_trip_recovers_ground_motion():
    dt, n = 0.01, 1000
    t = np.arange(n) * dt
    ground = np.sin(TWO_PI * 0.5 * t) + 0.3 * np.cos(TWO_PI * 7.0 * t)
    response = paz_response(np.fft.rfftfreq(n, dt), SEIS_ZEROS, SEIS_POLES,
                            a0=1.0, sensitivity=1500.0)
    counts = np.fft.irfft(np.fft.rfft(ground) * response, n=n)
    recovered = remove_response(dt, counts, SEIS_ZEROS, SEIS_POLES,
                                a0=1.0, sensitivity=1500.0, water_level_db=60.0)
    np.testing.assert_allclose(recovered, ground, atol=1e-9)


@pytest.mark.parametrize("n", [2, 100])
def test_nyquist_round_trip(n):
    # At 50 Hz, H = 1/(1+i). NumPy irfft keeps only its real gain of 1/2.
    dt = 0.01
    a = TWO_PI * 50
    ground = np.tile([2.0, -2.0], n // 2)
    poles = [[-a, 0.0]]
    response = paz_response(np.fft.rfftfreq(n, dt), [], poles, a0=a, sensitivity=1)
    counts = np.fft.irfft(np.fft.rfft(ground) * response, n=n)
    np.testing.assert_allclose(counts, ground / 2, rtol=0, atol=1e-12)
    out = remove_response(dt, counts, [], poles, a0=a, sensitivity=1, water_level_db=60)
    np.testing.assert_allclose(out, ground, rtol=0, atol=1e-12)


def test_odd_last_bin_keeps_phase():
    # With 101 samples the last bin is below Nyquist and has a conjugate partner.
    n = 101
    angle = TWO_PI * (n // 2) * np.arange(n) / n
    # A pole at the corner gives H = (1-i)/2, so a cosine produces (cos+sin)/2.
    counts = (np.cos(angle) + np.sin(angle)) / 2
    a = TWO_PI * (n // 2)
    out = remove_response(1 / n, counts, [], [[-a, 0]], a0=a, sensitivity=1, water_level_db=60)
    np.testing.assert_allclose(out, np.cos(angle), rtol=0, atol=1e-12)


def test_nyquist_water_level_preserves_sign():
    # At 1 Hz, H = 1/(1+i)^3 = (-1-i)/4. The floor raises |-1/4| to 1/2.
    poles = [[-TWO_PI, 0]] * 3
    out = remove_response(0.5, [1, -1], [], poles, a0=TWO_PI**3, sensitivity=1,
                          water_level_db=20 * math.log10(2))
    np.testing.assert_allclose(out, [-2, 2], rtol=0, atol=1e-12)


def test_no_observable_response_at_either_endpoint():
    # H = s vanishes at DC and is purely imaginary at Nyquist.
    with pytest.raises(ValueError, match="zero at every FFT frequency"):
        remove_response(0.5, [1, -1], [[0, 0]], [], a0=1, sensitivity=1, water_level_db=60)


def test_water_level_raises_small_response_keeping_phase():
    # Single pole at 1 Hz with a0 = a: |H(0)| = 1 is the max; 6.0206 dB = 2x down.
    # Floor 0.5. At f = 2 Hz |H| = 1/sqrt(5) = 0.4472 < 0.5, so divide by 0.5 e^(i*arg H).
    dt, n = 0.125, 8  # FFT bins 0, 1, 2, 3, 4 Hz
    a = TWO_PI
    record = np.zeros(n)
    record[1] = 1.0
    out = remove_response(dt, record, [], [[-a, 0.0]], a0=a, sensitivity=1.0,
                          water_level_db=20.0 * math.log10(2.0))
    h2 = a / (TWO_PI * 2.0j + a)
    expected_bin = np.fft.rfft(record)[2] / (0.5 * h2 / abs(h2))
    assert np.fft.rfft(out)[2] == pytest.approx(expected_bin, rel=1e-12)
    # At 1 Hz |H| = 0.7071 is above the floor and is divided as is.
    h1 = a / (TWO_PI * 1.0j + a)
    assert np.fft.rfft(out)[1] == pytest.approx(np.fft.rfft(record)[1] / h1, rel=1e-12)


def test_zero_response_line_is_removed():
    # Zeros at origin make H(0) = 0; ObsPy sets that inverse to 0, so the mean goes.
    # The record 3, 2, 2, ... has mean 2.01; the 1 on the first sample is kept.
    dt, n = 0.01, 100
    record = np.full(n, 2.0)
    record[0] = 3.0
    out = remove_response(dt, record, SEIS_ZEROS, SEIS_POLES, a0=1.0,
                          sensitivity=1.0, water_level_db=40.0)
    assert abs(np.fft.rfft(out)[0]) < 1e-12
    assert out.mean() == pytest.approx(0.0, abs=1e-12)
    assert np.abs(out).max() > 0.1


@pytest.mark.parametrize("seconds", [48, 49, 50])
def test_notch_removes_tone_across_record_lengths(seconds):
    # Four samples per cycle. For 49 s the FFT grid rounds 50 Hz down one ulp.
    tone = np.tile([1, 0, -1, 0], 50 * seconds)
    out = remove_response(1 / 200, tone, **NOTCH)
    np.testing.assert_allclose(out, 0, rtol=0, atol=1e-12)


def test_notch_preserves_impulse_peak():
    record = np.zeros(9800)
    record[4900:4903] = [2, -1, -1]
    out = remove_response(1 / 200, record, **NOTCH)
    # Direct Fourier sum at sample 4900, omitting bin 2450. For f = k/49,
    # 1/H = 1 + 98ik/(2450² - k²). At Nyquist use 1/Re(H) = 1 + (200/7500)².
    assert np.max(np.abs(out)) == pytest.approx(1.97083577614005, rel=1e-12)


def test_numpy_integer_inputs_accepted():
    out = remove_response(np.int32(1), np.array([1, -1, 2, 0], dtype=np.int32),
                          np.zeros((0, 2), dtype=np.int32), np.array([[-6, 0]], dtype=np.int32),
                          a0=np.int32(6), sensitivity=np.int64(1), water_level_db=np.int32(60))
    # FFT = [2, -1+i, 4]. The inverse gains are 1, 1+i*pi/12 and 1+(pi/6)^2.
    shift = math.pi / 24
    nyquist = (math.pi / 6) ** 2
    expected = [1 - shift + nyquist, -1 + shift - nyquist, 2 + shift + nyquist, -shift - nyquist]
    np.testing.assert_allclose(out, expected, rtol=0, atol=1e-12)


@pytest.mark.parametrize("name", ["zeros", "poles"])
@pytest.mark.parametrize("rows", [[[]], np.empty((2, 0)), np.empty((0, 3))])
def test_malformed_empty_roots_refused(name, rows):
    roots = {"zeros": [], "poles": []}
    roots[name] = rows
    with pytest.raises(ValueError, match=name):
        paz_response([0, 1], **roots, a0=1, sensitivity=1)
    with pytest.raises(ValueError, match=name):
        remove_response(0.01, [1, -1], **roots, a0=1, sensitivity=1, water_level_db=60)


BAD_VALUES = [float("nan"), True, np.bool_(True), None, 1 + 2j, "1.0",
              timedelta(seconds=1), datetime(2026, 1, 1)]
BAD_ARRAYS = [[1.0, float("nan")], [1.0, True], [1.0, None], [1.0, 1j], ["1", "2"],
              np.ma.masked_array([1.0, 2.0], mask=[False, True]),
              np.array([1, 2], dtype="timedelta64[s]")]


def _call(**overrides):
    kwargs = dict(time_step_s=0.01, record=[1.0, 2.0, 0.0, -1.0], zeros=[[0.0, 0.0]],
                  poles=[[-1.0, 1.0], [-1.0, -1.0]], a0=1.0, sensitivity=1.0, water_level_db=60.0)
    kwargs.update(overrides)
    return remove_response(**kwargs)


@pytest.mark.parametrize("name", ["time_step_s", "a0", "sensitivity", "water_level_db"])
@pytest.mark.parametrize("value", BAD_VALUES + [0.0, -1.0, float("inf")])
def test_scalar_inputs_refused(name, value):
    with pytest.raises((TypeError, ValueError)):
        _call(**{name: value})


@pytest.mark.parametrize("name", ["record", "zeros", "poles"])
@pytest.mark.parametrize("value", BAD_ARRAYS)
def test_array_inputs_refused(name, value):
    if name != "record":
        value = [value]
    with pytest.raises((TypeError, ValueError)):
        _call(**{name: value})


@pytest.mark.parametrize("overrides", [
    {"poles": [[0.0, 1.0], [0.0, -1.0]]},  # on the imaginary axis (real part exactly 0)
    {"poles": [[1e-12, 0.0]]},  # unstable
    {"zeros": [[0.0, 1.0]]},  # unpaired complex zero
    {"poles": [[-1.0, 1.0], [-1.0, -1.1]]},  # pair that is not conjugate
    {"zeros": [[0.0, 0.0, 0.0]]},  # not (real, imaginary)
    {"zeros": [0.0, 0.0]},  # flat, not rows
    {"record": [1.0]},  # one sample
    {"record": [[1.0, 2.0], [3.0, 4.0]]},  # not 1-D
    {"record": [float("nan")] * 4},  # fully missing
])
def test_malformed_inputs_refused(overrides):
    with pytest.raises(ValueError):
        _call(**overrides)


def test_negative_frequency_refused():
    with pytest.raises(ValueError):
        paz_response([-1.0, 1.0], [], [[-1.0, 0.0]], a0=1.0, sensitivity=1.0)


@pytest.mark.parametrize("order", [(1, 2, 3), (1, 3, 2), (2, 3, 1), (3, 2, 1)])
def test_equivalent_pole_orders_agree_at_zero_nyquist_gain(order):
    # Poles -a, -2a, -3a with a = 2*pi*75 rad/s and a0 = 6a^3, sampled at 150 Hz.
    # At Nyquist s = i*a: H = 6 / ((1+i)(2+i)(3+i)) = 6 / (10i) = -0.6i, so the
    # real gain irfft applies is exactly zero and the line must be removed. The
    # computed real part is +-3.4e-17 depending on the order; inverting it gave
    # a 1000x gain and a peak of 14.42 instead of 1.085187.
    a = TWO_PI * 75.0
    record = [0.0] * 74 + [1.0, -1.0] + [0.0] * 74
    poles = [[-a * j, 0.0] for j in order]
    out = remove_response(1.0 / 150.0, record, [], poles, a0=6.0 * a**3,
                          sensitivity=1.0, water_level_db=60.0)
    reference = remove_response(1.0 / 150.0, record, [], [[-2 * a, 0.0], [-3 * a, 0.0], [-a, 0.0]],
                                a0=6.0 * a**3, sensitivity=1.0, water_level_db=60.0)
    np.testing.assert_allclose(out, reference, rtol=0.0, atol=1e-12)
    assert np.max(np.abs(out)) == pytest.approx(1.085187, abs=1e-6)
    # The Nyquist line, sum of (-1)^n * out[n], is removed.
    assert abs(np.dot((-1.0) ** np.arange(150), out)) < 1e-9


@pytest.mark.parametrize("damping_hz, n", [(1.0, 1558), (1.0, 1560), (1.0, 1562),
                                           (0.3, 100), (0.3, 1560)])
def test_lightly_damped_nyquist_gain_is_removed(damping_hz, n):
    # H = a² / (s² + 2bs + a²) with a = 2π·50 rad/s, b = 2π·damping_hz, dt = 0.01 s.
    # At Nyquist s = ia, so H = -ia/(2b) and the real gain irfft applies is zero.
    # For 1560 samples rfftfreq gives 50.00000000000001 Hz and Re(H)/|H| = 1.05e-14;
    # with b = 2π·0.3 it is 7.0e-15 even at exactly 50 Hz. Inverting either gave a
    # peak of 0.4254 instead of 0.4768 for b = 2π rad/s.
    a, b = TWO_PI * 50, TWO_PI * damping_hz
    w = math.sqrt(a * a - b * b)
    record = np.zeros(n)
    record[n // 2 - 1:n // 2 + 1] = [1, -1]
    out = remove_response(0.01, record, [], [[-b, w], [-b, -w]], a0=a * a,
                          sensitivity=1, water_level_db=60)
    # Independent sum: with r = f/50 = 2k/n, 1/H = 1 - r² + 2i(damping_hz/50)r,
    # omitting the Nyquist line.
    r = 2 * np.arange(n // 2 + 1) / n
    inverse = 1 - r**2 + 2j * (damping_hz / 50) * r
    inverse[-1] = 0
    expected = np.fft.irfft(np.fft.rfft(record) * inverse, n=n)
    np.testing.assert_allclose(out, expected, rtol=0, atol=1e-12)
    if damping_hz == 1.0 and n == 1560:
        assert np.max(np.abs(out)) == pytest.approx(0.4767561297, abs=1e-10)


_REPO = __import__("pathlib").Path(__file__).resolve().parents[2]
_PACK = _REPO / "src/digitalmodel/seismic/docs/agent-pack.md"
_SOURCE = _REPO / "src/digitalmodel/seismic/instrument_response.py"


@pytest.mark.parametrize("name", ["paz_response", "remove_response"])
def test_agent_pack_cites_def_to_last_return(name):
    # The agent-pack row cites the function from its ``def`` line to its last
    # top-level ``return`` line (1-based), as the neighbouring hvsr rows do.
    import re

    lines = _SOURCE.read_text(encoding="utf-8").splitlines()
    start = next(i for i, s in enumerate(lines, 1) if s.startswith(f"def {name}("))
    nxt = next((i for i, s in enumerate(lines, 1) if i > start and s.startswith("def ")), len(lines) + 1)
    end = max(i for i, s in enumerate(lines, 1) if start < i < nxt and s.startswith("    return"))
    row = next(s for s in _PACK.read_text(encoding="utf-8").splitlines() if s.startswith(f"| `{name}` |"))
    cited = re.search(r"instrument_response\.py:L(\d+)-L(\d+)", row)
    assert (int(cited[1]), int(cited[2])) == (start, end)


def test_agent_pack_does_not_list_response_removal_as_open():
    section = _PACK.read_text(encoding="utf-8").split("## 10. Coverage and open items")[1]
    text = " ".join(section.split())
    assert "instrument-response deconvolution" not in text
    assert "StationXML and miniSEED response-metadata reading (#1186)" in text
