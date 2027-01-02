"""HVSR processing (#1186): closed-form checks and a synthetic peak recovery."""

import math

import numpy as np
import pytest

from digitalmodel.seismic.hvsr import _tukey, hvsr, konno_ohmachi_smooth, konno_ohmachi_weights

DT = 0.01  # 100 Hz sampling
FREQ = np.geomspace(0.5, 20.0, 120)


def _kwargs(**overrides):
    kwargs = dict(
        window_length_s=20.0,
        taper_fraction=0.05,
        smoothing_b=40.0,
        frequency_hz=FREQ,
        horizontal_combination="geometric_mean",
        f0_band_hz=(0.5, 20.0),
    )
    kwargs.update(overrides)
    return kwargs


def _noise(seed, n=20000):
    return np.random.default_rng(seed).standard_normal(n)


def test_konno_ohmachi_weight_closed_form():
    """W = 1 at fc; first zero where b*log10(f/fc) = pi; (2/pi)**4 where it is pi/2."""
    b, fc = 40.0, 2.0
    f = fc * 10.0 ** (np.array([0.0, math.pi / (2 * b), math.pi / b, -math.pi / (2 * b)]))
    w = konno_ohmachi_weights(f, fc, b)
    assert w[0] == 1.0
    assert w[1] == pytest.approx((2.0 / math.pi) ** 4, rel=1e-12)  # 0.164255
    assert w[2] == pytest.approx(0.0, abs=1e-25)
    assert w[3] == pytest.approx(w[1], rel=1e-12)  # symmetric in log frequency
    assert konno_ohmachi_weights([0.0, -1.0], fc, b).tolist() == [0.0, 0.0]


def test_tukey_taper_closed_form():
    """Fraction 1 is the Hann window, fraction 0 is rectangular; the ends are zero."""
    np.testing.assert_allclose(_tukey(6, 1.0), np.hanning(6), atol=1e-15)
    np.testing.assert_array_equal(_tukey(20, 0.0), np.ones(20))
    w = _tukey(20, 0.05)  # span 0.95 samples: only the end samples are tapered
    assert w[0] == pytest.approx(0.0, abs=1e-15) and w[-1] == pytest.approx(0.0, abs=1e-15)
    np.testing.assert_array_equal(w[1:-1], np.ones(18))
    w = _tukey(101, 0.5)  # span 50: half-power at k = 12.5, unity from k = 25
    assert w[25] == pytest.approx(1.0) and w[24] < 1.0
    assert w[10] == pytest.approx(0.5 * (1 + math.cos(math.pi * (20 / 50 - 1))), rel=1e-12)
    np.testing.assert_allclose(w, w[::-1], atol=1e-15)


def test_smoothing_preserves_a_constant_spectrum():
    f = np.linspace(0.0, 50.0, 1001)
    smoothed = konno_ohmachi_smooth(f, np.full(f.size, 3.0), [0.5, 2.0, 10.0], 40.0)
    np.testing.assert_allclose(smoothed, 3.0, rtol=1e-12)


@pytest.mark.parametrize(
    ("method", "expected"),
    [("geometric_mean", math.sqrt(3.0 * 1.0)),  # 1.732051
     ("quadratic_mean", math.sqrt((3.0**2 + 1.0**2) / 2.0))],  # 2.236068
)
def test_scaled_horizontals_give_the_closed_form_ratio(method, expected):
    """N = 3V and E = V: the ratio is the combination of 3 and 1 at every frequency."""
    v = _noise(1)
    result = hvsr(DT, 3.0 * v, v, v, **_kwargs(horizontal_combination=method))
    assert result.n_windows == 10
    np.testing.assert_allclose(result.window_curves, expected, rtol=1e-10)
    np.testing.assert_allclose(result.median_curve, expected, rtol=1e-10)
    np.testing.assert_allclose(result.sigma_ln_curve, 0.0, atol=1e-10)


def _site_gain(f):
    """Gain 4 at 2 Hz on a unit background, lognormal-shaped in frequency."""
    return 1.0 + 3.0 * np.exp(-(np.log(f / 2.0) ** 2) / (2 * 0.15**2))


def test_synthetic_site_peak_is_recovered():
    """Horizontals are the vertical noise filtered by a known site gain.

    Comparator: the same Konno-Ohmachi smoothing applied to the known gain on the
    window's FFT grid (peak 3.8525 at 2.0174 Hz on the output grid).
    Tolerances, fixed from the method: the peak frequency within one output-grid
    step (3.1 %), the peak amplitude within 5 % of the smoothed gain.
    """
    v = _noise(2)
    f = np.fft.rfftfreq(v.size, DT)
    gain = np.ones_like(f)
    gain[1:] = _site_gain(f[1:])
    horizontal = np.fft.irfft(np.fft.rfft(v) * gain, v.size)
    result = hvsr(DT, horizontal, horizontal, v, **_kwargs())

    window_f = np.fft.rfftfreq(2000, DT)
    window_gain = np.ones_like(window_f)
    window_gain[1:] = _site_gain(window_f[1:])
    truth = konno_ohmachi_smooth(window_f, window_gain, FREQ, 40.0)
    truth_peak = FREQ[np.argmax(truth)]
    assert truth_peak == pytest.approx(2.0174, abs=1e-4)
    assert truth.max() == pytest.approx(3.8525, abs=1e-4)

    step = FREQ[1] / FREQ[0]
    assert truth_peak / step <= result.median_curve_peak_hz <= truth_peak * step
    assert truth_peak / step <= result.f0_median_hz <= truth_peak * step
    assert result.median_curve_peak_amplitude == pytest.approx(truth.max(), rel=0.05)


@pytest.mark.parametrize(
    "overrides",
    [dict(smoothing_b=0.0), dict(horizontal_combination="arithmetic"),
     dict(frequency_hz=[1.0, 60.0]), dict(frequency_hz=[2.0, 1.0]),
     dict(window_length_s=150.0), dict(window_length_s=20.005),
     dict(f0_band_hz=(30.0, 40.0)), dict(taper_fraction=1.5)],
)
def test_invalid_inputs_are_refused(overrides):
    v = _noise(5)
    with pytest.raises(ValueError):
        hvsr(DT, v, v, v, **_kwargs(**overrides))


def test_unequal_components_are_refused():
    v = _noise(6)
    with pytest.raises(ValueError):
        hvsr(DT, v, v, v[:-1], **_kwargs())


def test_nonzero_constant_channel_has_zero_spectrum_in_its_window():
    v = _noise(1, 4000)
    flat = v.copy()
    flat[2000:] = 0.1
    with pytest.raises(ValueError, match="vertical spectrum is zero in window 1"):
        hvsr(DT, v, v, flat, **_kwargs())
    with pytest.raises(ValueError, match="horizontal spectrum is zero"):
        hvsr(DT, flat, v, v, **_kwargs())
    result = hvsr(DT, flat, v, v, **_kwargs(horizontal_combination="quadratic_mean"))
    np.testing.assert_allclose(result.window_curves[1], 1 / math.sqrt(2))


# After-merge read of #8215: unconfirmed method bases are marked as assumed.
_REPO = __import__("pathlib").Path(__file__).resolve().parents[2]
_PACK = _REPO / "src/digitalmodel/seismic/docs/agent-pack.md"
_MODULE = _REPO / "src/digitalmodel/seismic/hvsr.py"


def test_agent_pack_lists_hvsr_bases_as_assumed():
    text = " ".join(_PACK.read_text(encoding="utf-8").split())
    section_10 = text.split("## 10. Coverage and open items", 1)[1]
    assert "`matching.py` and `hvsr.py` are assumed, not checked against the publications" in section_10
    assert "not taken from Cox et al. (2020)" in section_10


def test_module_docstring_marks_sources_assumed_and_ddof_as_own_choice():
    import digitalmodel.seismic.hvsr as module

    doc = " ".join(module.__doc__.split())
    assert "Konno and Ohmachi (1998) paper, not checked against the publication" in doc
    assert "This citation is assumed, not checked against the publication" in doc
    assert "(ddof = 1) is this module's choice, not taken from Cox et al. (2020)" in doc


def test_agent_pack_hvsr_locators_span_each_definition():
    import re

    lines = _MODULE.read_text(encoding="utf-8").splitlines()
    pack = _PACK.read_text(encoding="utf-8")
    spans = {
        name: (int(a), int(b))
        for name, a, b in re.findall(r"\| `(\w+)` \|[^\n]*hvsr\.py:L(\d+)-L(\d+)\]", pack)
    }
    assert set(spans) == {"HVSRResult", "konno_ohmachi_weights", "konno_ohmachi_smooth", "hvsr"}
    for name, (start, end) in spans.items():
        head = lines[start - 1]
        assert head.startswith(("@", "def ", "class ")), (name, head)
        first = next(i for i in range(start - 1, end) if lines[i].startswith(("def ", "class ")))
        assert re.match(rf"(def|class) {name}\b", lines[first]), (name, lines[first])
        # the span ends on the definition's last non-blank line
        nxt = next((i for i in range(first + 1, len(lines)) if lines[i] and (lines[i][0].isalpha() or lines[i][0] in "@_#")), len(lines))
        last = max(i for i in range(first, nxt) if lines[i].strip()) + 1
        assert end == last, (name, end, last)
