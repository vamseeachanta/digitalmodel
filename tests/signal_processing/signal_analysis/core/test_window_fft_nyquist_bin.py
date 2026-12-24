"""window_averaged_fft keeps the Nyquist bin of an even window (#6092).

An N-point real DFT has N//2 + 1 one-sided bins, 0..fs/2 inclusive for
even N (NumPy reference, ``numpy.fft.rfftfreq``). The fs/2 bin has no
negative-frequency twin, so it is scaled by 1/N, not 2/N: with a boxcar
window a record x[n] = A*(-1)**n then reads magnitude A at fs/2. The
default Hann window reads A there too, because the spectrum is divided by
the window's coherent gain sum(w)/N (#6003).
"""

import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.core.spectral import (
    SpectralAnalyzer,
)


def _wfft(signal, window_size, fs=8.0):
    return SpectralAnalyzer(sampling_rate=fs).window_averaged_fft(
        signal, window_size=window_size, overlap=0.0, window_function="boxcar"
    )


@pytest.mark.parametrize("window_size", [256, np.int32(256), np.int64(16)])
def test_even_window_has_half_plus_one_rows_up_to_nyquist(window_size):
    n = int(window_size)
    spec = _wfft(np.zeros(2 * n), window_size, fs=float(n))
    assert len(spec) == n // 2 + 1
    assert spec["frequency"].to_numpy() == pytest.approx(
        np.arange(n // 2 + 1), rel=0, abs=1e-9
    )


@pytest.mark.parametrize("dtype", [np.float64, np.int32])
def test_alternating_record_energy_is_at_nyquist(dtype):
    n = 16
    sig = (3 * (-1) ** np.arange(4 * n)).astype(dtype)
    spec = _wfft(sig, n)
    assert spec["frequency"].iloc[-1] == pytest.approx(4.0)  # +fs/2
    assert spec["magnitude"].iloc[-1] == pytest.approx(3.0, rel=1e-12, abs=0)
    # PSD (#6160): |X| = 3n = 48, 48**2 / (fs * n) = 2304 / 128 = 18.
    assert spec["power"].iloc[-1] == pytest.approx(18.0, rel=1e-12, abs=0)
    assert spec["magnitude"].iloc[1:-1].to_numpy() == pytest.approx(
        np.zeros(n // 2 - 1), rel=0, abs=1e-9
    )


def test_parseval_holds_with_nyquist_and_interior_tone():
    # mean square = 1 (Nyquist, A=1) + 4**2 / 2 (tone) = 9; DC is zero.
    n = 64
    k = np.arange(2 * n)
    sig = (-1.0) ** k + 4 * np.sin(2 * np.pi * 5 * k / n)
    spec = _wfft(sig, n, fs=float(n))
    assert np.mean(sig**2) == pytest.approx(9.0, rel=1e-12, abs=0)
    # PSD area sum(power) * df, df = fs / n = 1 Hz (#6160).
    assert spec["power"].sum() * 1.0 == pytest.approx(9.0, rel=1e-12, abs=0)
    assert spec["magnitude"].iloc[5] == pytest.approx(4.0, rel=1e-12, abs=0)


def test_odd_window_has_no_nyquist_row_and_doubles_last_bin():
    n = 15
    k = np.arange(3 * n)
    sig = 2 * np.cos(2 * np.pi * 7 * k / n)  # top bin, below fs/2
    spec = _wfft(sig, n, fs=float(n))
    assert len(spec) == (n + 1) // 2
    assert spec["frequency"].iloc[-1] == pytest.approx(7.0)
    assert spec["magnitude"].iloc[-1] == pytest.approx(2.0, rel=1e-12, abs=0)


def test_nan_sample_propagates_into_nyquist_row():
    sig = (-1.0) ** np.arange(32)
    sig[3] = np.nan
    spec = _wfft(sig, 16)
    assert len(spec) == 9
    assert np.isnan(spec["magnitude"].iloc[-1])


def test_default_hann_window_reads_amplitude_at_nyquist():
    # Periodic Hann, N = 16: sum(w) = 8. At fs/2 the signs of 3*(-1)**n and
    # the DFT kernel cancel, so |X| = 3*8 = 24. Dividing by the coherent gain
    # sum(w)/N = 0.5 gives magnitude 24/16/0.5 = 3, the same as boxcar
    # (sum 16): 48/16 = 3. PSD 24**2/(fs sum(w^2)) = 576/(8*6) = 12 (#6160);
    # boxcar gives 48**2/(8*16) = 18.
    analyzer = SpectralAnalyzer(sampling_rate=8.0)
    record = 3.0 * (-1.0) ** np.arange(64)
    default = analyzer.window_averaged_fft(record, window_size=16, overlap=0.0)
    boxcar = analyzer.window_averaged_fft(
        record, window_size=16, overlap=0.0, window_function="boxcar"
    )
    for spec, magnitude, power in ((default, 3.0, 12.0), (boxcar, 3.0, 18.0)):
        row = spec.iloc[-1]
        assert row["frequency"] == pytest.approx(4.0)
        assert row["magnitude"] == pytest.approx(magnitude, rel=1e-12)
        assert row["power"] == pytest.approx(power, rel=1e-12)
