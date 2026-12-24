"""
Spectral analysis implementation

FFT and spectral analysis tools for signal processing.
"""

import bisect

import numpy as np
import pandas as pd
import scipy.signal
import scipy.fftpack
from typing import Union, Tuple, Optional, Dict, Any
import logging
import warnings

logger = logging.getLogger(__name__)


class SpectralAnalyzer:
    """
    Spectral analysis for signal processing
    
    Provides FFT, power spectral density, and frequency domain analysis tools.
    """
    
    def __init__(self, sampling_rate: Optional[float] = None, 
                 method: str = 'fft'):
        """
        Initialize spectral analyzer
        
        Parameters
        ----------
        sampling_rate : float, optional
            Sampling rate in Hz (required for frequency calculations)
        method : str, default='fft'
            Analysis method: 'fft', 'welch', 'periodogram'
        """
        self.sampling_rate = sampling_rate
        self.method = method
        self.last_spectrum = None
        
    def compute_spectrum(self, signal: Union[list, np.ndarray],
                        sampling_rate: Optional[float] = None,
                        **kwargs) -> pd.DataFrame:
        """
        Compute frequency spectrum of signal
        
        Parameters
        ----------
        signal : array-like
            Input signal
        sampling_rate : float, optional
            Sampling rate (uses self.sampling_rate if not provided)
        **kwargs
            Additional parameters for specific methods
            
        Returns
        -------
        pd.DataFrame
            DataFrame with columns: frequency, magnitude, power, phase
        """
        # Get sampling rate
        fs = sampling_rate or self.sampling_rate
        if fs is None:
            raise ValueError("Sampling rate must be provided")
        
        # Convert to numpy array
        signal = np.asarray(signal)
        
        # Compute spectrum based on method
        if self.method == 'fft':
            spectrum = self._compute_fft(signal, fs, **kwargs)
        elif self.method == 'welch':
            spectrum = self._compute_welch(signal, fs, **kwargs)
        elif self.method == 'periodogram':
            spectrum = self._compute_periodogram(signal, fs, **kwargs)
        else:
            raise ValueError(f"Unknown method: {self.method}")
        
        self.last_spectrum = spectrum
        return spectrum
    
    def _compute_fft(self, signal: np.ndarray, fs: float,
                    detrend: str = 'linear') -> pd.DataFrame:
        """
        Compute FFT of signal
        
        Parameters
        ----------
        signal : np.ndarray
            Input signal
        fs : float
            Sampling rate
        detrend : str
            Detrending method: 'none', 'mean', 'linear'
            
        Returns
        -------
        pd.DataFrame
            Spectrum DataFrame
        """
        # Detrend signal
        if detrend == 'mean':
            signal = signal - np.mean(signal)
        elif detrend == 'linear':
            signal = scipy.signal.detrend(signal)
        
        # Compute FFT
        n = len(signal)
        fft = scipy.fftpack.fft(signal)
        freq = scipy.fftpack.fftfreq(n, d=1/fs)
        
        # Calculate magnitude and power
        magnitude = np.abs(fft)
        power = magnitude ** 2
        phase = np.angle(fft)
        
        # Create DataFrame (positive frequencies only)
        positive_freq_idx = freq >= 0
        
        spectrum_df = pd.DataFrame({
            'frequency': freq[positive_freq_idx],
            'magnitude': magnitude[positive_freq_idx],
            'power': power[positive_freq_idx],
            'phase': phase[positive_freq_idx],
            'fft_complex': fft[positive_freq_idx]
        })

        # Preserve reconstruction data without changing the displayed bins.
        spectrum_df.attrs['fft_length'] = n
        if n % 2 == 0:
            # fftfreq labels the even-length Nyquist bin negative, excluding it.
            spectrum_df.attrs['nyquist_coefficient'] = fft[n // 2]
            spectrum_df.attrs['nyquist_frequency'] = fs / 2
        
        # Normalize (one-sided): bins with a negative twin get 2/N; the DC
        # bin has none and gets 1/N, so it equals the record mean.
        scale = np.full(len(spectrum_df), 2 / n)
        scale[0] = 1 / n
        spectrum_df['power'] *= scale
        spectrum_df['magnitude'] *= scale
        
        logger.info(f"Computed FFT spectrum with {len(spectrum_df)} frequency bins")
        
        return spectrum_df
    
    def _compute_welch(self, signal: np.ndarray, fs: float,
                      nperseg: Optional[int] = None,
                      noverlap: Optional[int] = None,
                      window: str = 'hann') -> pd.DataFrame:
        """
        Compute Welch's power spectral density estimate
        
        Parameters
        ----------
        signal : np.ndarray
            Input signal
        fs : float
            Sampling rate
        nperseg : int, optional
            Length of each segment
        noverlap : int, optional
            Number of points to overlap
        window : str
            Window function
            
        Returns
        -------
        pd.DataFrame
            Spectrum DataFrame
        """
        # Set defaults
        if nperseg is None:
            nperseg = min(256, len(signal))
        if noverlap is None:
            noverlap = nperseg // 2
        
        # Compute Welch PSD
        freq, psd = scipy.signal.welch(signal, fs=fs, window=window,
                                       nperseg=nperseg, noverlap=noverlap)
        
        # Create DataFrame
        spectrum_df = pd.DataFrame({
            'frequency': freq,
            'power': psd,
            'magnitude': np.sqrt(psd),
            'phase': np.zeros_like(freq)  # Phase not available from Welch
        })
        
        logger.info(f"Computed Welch PSD with {len(spectrum_df)} frequency bins")
        
        return spectrum_df
    
    def _compute_periodogram(self, signal: np.ndarray, fs: float,
                            window: str = 'boxcar') -> pd.DataFrame:
        """
        Compute periodogram power spectral density estimate
        
        Parameters
        ----------
        signal : np.ndarray
            Input signal
        fs : float
            Sampling rate
        window : str
            Window function
            
        Returns
        -------
        pd.DataFrame
            Spectrum DataFrame
        """
        # Compute periodogram
        freq, psd = scipy.signal.periodogram(signal, fs=fs, window=window)
        
        # Create DataFrame
        spectrum_df = pd.DataFrame({
            'frequency': freq,
            'power': psd,
            'magnitude': np.sqrt(psd),
            'phase': np.zeros_like(freq)  # Phase not available
        })
        
        logger.info(f"Computed periodogram with {len(spectrum_df)} frequency bins")
        
        return spectrum_df
    
    def window_averaged_fft(self, signal: Union[list, np.ndarray],
                           window_size: int,
                           overlap: float = 0.5,
                           sampling_rate: Optional[float] = None,
                           window_function: str = 'hann') -> pd.DataFrame:
        """
        Compute window-averaged FFT for long signals
        
        Parameters
        ----------
        signal : array-like
            Input signal
        window_size : int
            Size of each window
        overlap : float, default=0.5
            Overlap fraction (0 to 1)
        sampling_rate : float, optional
            Sampling rate
        window_function : str
            Window function name
            
        Returns
        -------
        pd.DataFrame
            Averaged spectrum DataFrame
        """
        # Get sampling rate
        fs = sampling_rate or self.sampling_rate
        if fs is None:
            raise ValueError("Sampling rate must be provided")
        
        # Convert to numpy array
        signal = np.asarray(signal)
        
        # Calculate step size
        step = int(window_size * (1 - overlap))
        
        # Get window function
        if window_function != 'boxcar':
            window = scipy.signal.get_window(window_function, window_size)
        else:
            window = np.ones(window_size)
        
        # Initialize accumulator
        accumulated_spectrum = None
        num_windows = 0
        
        # Process windows
        for start in range(0, len(signal) - window_size + 1, step):
            # Extract window
            windowed_signal = signal[start:start + window_size] * window
            
            # Compute FFT
            fft = scipy.fftpack.fft(windowed_signal)
            power = np.abs(fft) ** 2
            
            # Accumulate
            if accumulated_spectrum is None:
                accumulated_spectrum = power
            else:
                accumulated_spectrum += power
            
            num_windows += 1
        
        # Average
        if num_windows > 0:
            accumulated_spectrum /= num_windows
        else:
            raise ValueError("Signal too short for specified window size")
        
        # One-sided bins 0..window_size//2. fftfreq labels the even-window
        # Nyquist bin -fs/2, so take |freq| to keep it as +fs/2.
        n_bins = window_size // 2 + 1
        freq = np.abs(scipy.fftpack.fftfreq(window_size, d=1/fs)[:n_bins])

        spectrum_df = pd.DataFrame({
            'frequency': freq,
            'power': accumulated_spectrum[:n_bins],
            'magnitude': np.sqrt(accumulated_spectrum[:n_bins])
        })

        # Normalize (one-sided): DC is not doubled, as in _compute_fft, and
        # the even-window Nyquist bin has no negative twin either, so both
        # get 1/N instead of 2/N.
        # Divide by the window's coherent gain sum(w)/N so a tone's
        # amplitude does not depend on the window (Harris 1978, Table I:
        # Hann 0.50, rectangular 1.00).
        scale = np.full(n_bins, 2 / window_size)
        scale[0] = 1 / window_size
        if window_size % 2 == 0:
            scale[-1] = 1 / window_size
        coherent_gain = window.sum() / window_size
        spectrum_df['power'] *= scale / coherent_gain**2
        spectrum_df['magnitude'] *= scale / coherent_gain
        
        logger.info(f"Computed window-averaged FFT with {num_windows} windows")
        
        self.last_spectrum = spectrum_df
        return spectrum_df
    
    def find_peaks(self, spectrum: Optional[pd.DataFrame] = None,
                  threshold: Optional[float] = None,
                  n_peaks: Optional[int] = None,
                  min_distance: Optional[float] = None) -> pd.DataFrame:
        """
        Find peaks in frequency spectrum
        
        Parameters
        ----------
        spectrum : pd.DataFrame, optional
            Spectrum DataFrame (uses last_spectrum if not provided)
        threshold : float, optional
            Minimum peak height threshold
        n_peaks : int, optional
            Number of highest peaks to return
        min_distance : float, optional
            Minimum frequency distance between peaks, in Hz. Measured on
            the actual 'frequency' values, so it holds on uniform and
            nonuniform grids alike. A gap equal to min_distance is kept.
            Like scipy, the stronger peak wins and weaker peaks closer
            than min_distance to a kept peak are dropped.
            
        Returns
        -------
        pd.DataFrame
            DataFrame with peak information
        """
        if spectrum is None:
            spectrum = self.last_spectrum
            
        if spectrum is None:
            raise ValueError("No spectrum available")
        
        # Get power values
        power = spectrum['power'].values
        freq = spectrum['frequency'].values
        
        if min_distance is not None:
            given = min_distance
            min_distance = float(min_distance)
            if (isinstance(given, (int, np.integer))
                    and np.isfinite(min_distance)
                    and int(min_distance) != int(given)):
                raise ValueError(
                    f"min_distance {given} does not convert to a binary64 "
                    "float without rounding")
            if not np.isfinite(min_distance) or min_distance <= 0:
                raise ValueError(
                    f"min_distance must be a positive finite frequency "
                    f"in Hz, got {min_distance}")
            gap_freq = self._exact_gap_frequencies(freq)

        # Find peaks using scipy; spacing is enforced below in Hz, because
        # scipy counts `distance` in samples and a bin count is only exact
        # on a uniform grid (issues #6005, #6163 follow-up).
        peak_indices, peak_properties = scipy.signal.find_peaks(
            power,
            height=threshold,
        )
        if min_distance is not None and len(peak_indices) > 1:
            peak_indices = self._select_peaks_by_hz(
                peak_indices, gap_freq, power, min_distance)
        
        # Create peaks DataFrame
        peaks_df = pd.DataFrame({
            'frequency': freq[peak_indices],
            'power': power[peak_indices],
            'magnitude': np.sqrt(power[peak_indices])
        })
        
        # Sort by power
        peaks_df = peaks_df.sort_values('power', ascending=False)
        
        # Limit number of peaks
        if n_peaks is not None:
            peaks_df = peaks_df.head(n_peaks)
        
        logger.info(f"Found {len(peaks_df)} peaks in spectrum")

        return peaks_df

    @staticmethod
    def _exact_gap_frequencies(freq) -> list:
        """Frequencies as Python numbers whose differences are exact.

        Integer columns (any NumPy integer type) become Python ints, so
        gaps are exact integers and comparing them with the float cutoff
        is exact; casting to binary64 would round values above 2**53 and
        change the gaps. Other columns become binary64 floats; the cast
        must not change any value, so a lossy conversion raises
        ValueError, as do NaN or infinite values. The caller's output
        still uses the original column values.
        """
        dtype = getattr(freq, "dtype", None)
        if (isinstance(dtype, pd.api.extensions.ExtensionDtype)
                and pd.api.types.is_integer_dtype(dtype)):
            # Nullable Int: pandas < 2.2 converts it to object by default,
            # so ask for the NumPy integer type directly.
            if freq.isna().any():
                raise ValueError(
                    "min_distance needs finite values in the 'frequency' "
                    "column; found NaN or infinite values")
            freq = freq.to_numpy(dtype=dtype.numpy_dtype)
        raw = np.asarray(freq)
        if raw.dtype.kind in "iu":
            return raw.tolist()
        try:
            as_float = np.asarray(raw, dtype=float)
        except (TypeError, ValueError) as exc:
            raise ValueError(
                "min_distance needs numeric values in the 'frequency' "
                f"column; got dtype {raw.dtype}") from exc
        if not np.all(np.isfinite(as_float)):
            raise ValueError(
                "min_distance needs finite values in the 'frequency' "
                "column; found NaN or infinite values")
        # Compare each value as a Python number: NumPy rounds an integer
        # scalar to float64 before comparing, which hides the loss.
        if raw.dtype != as_float.dtype and not all(
                a == (int(x) if isinstance(x, np.integer) else x)
                for a, x in zip(as_float.tolist(), raw.tolist())):
            raise ValueError(
                "min_distance needs 'frequency' values that convert to "
                "binary64 floats without rounding; some values would "
                "change, so the gaps between them would too")
        return as_float.tolist()

    @staticmethod
    def _select_peaks_by_hz(peak_indices: np.ndarray, freq: list,
                            power: np.ndarray,
                            min_distance: float) -> np.ndarray:
        """Keep the strongest peaks at least ``min_distance`` Hz apart.

        Greedy, as scipy's sample-distance rule: visit peaks from the
        highest power down (ties: lower index first) and drop any peak
        closer than ``min_distance`` Hz to one already kept. A gap equal
        to ``min_distance`` is kept. A gap is dropped when it is below
        ``min_distance * (1 - 8 * eps)``, eps = 2**-52, rounded once to
        binary64: a relative allowance of 8 eps of ``min_distance``,
        which for normal values is 8 to 16 ULPs of ``min_distance``
        depending on where it sits in its power-of-two range (10 ULPs at
        5 Hz, 12 at 3 Hz); at subnormal values the allowance can round
        away, leaving the cutoff equal to ``min_distance``.
        The allowance does not grow with the absolute frequency, so
        translating a grid without changing its gaps does not change
        which peaks are kept. ``freq`` holds Python ints (exact integer
        gaps) or binary64 floats (the gap is the binary64 difference of
        the two values; their own round-off is not absorbed).
        """
        f = [freq[i] for i in peak_indices]
        order = np.argsort(-power[peak_indices], kind="stable")
        # Built-in float: NumPy would round an int gap to float64 before
        # comparing with a numpy.float64 cutoff.
        cutoff = float(min_distance * (1.0 - 8 * np.finfo(float).eps))

        # Python int - int is exact and int < float compares exactly.
        def too_close(a, b) -> bool:
            return abs(a - b) < cutoff

        # The nearest kept frequency on each side of a candidate is the
        # closest one on that side, so checking those two is enough.
        kept_freqs: list = []
        kept: list = []
        for i in order:
            pos = bisect.bisect_left(kept_freqs, f[i])
            if pos > 0 and too_close(f[i], kept_freqs[pos - 1]):
                continue
            if pos < len(kept_freqs) and too_close(f[i], kept_freqs[pos]):
                continue
            kept_freqs.insert(pos, f[i])
            kept.append(i)
        return np.sort(peak_indices[np.asarray(kept, dtype=int)])
    
    def filter_spectrum(self, spectrum: Optional[pd.DataFrame] = None,
                       filter_type: str = 'bandpass',
                       low_freq: Optional[float] = None,
                       high_freq: Optional[float] = None) -> pd.DataFrame:
        """
        Apply frequency domain filtering
        
        Parameters
        ----------
        spectrum : pd.DataFrame, optional
            Spectrum DataFrame
        filter_type : str
            Filter type: 'bandpass', 'bandstop', 'lowpass', 'highpass'
        low_freq : float, optional
            Low frequency cutoff
        high_freq : float, optional
            High frequency cutoff
            
        Returns
        -------
        pd.DataFrame
            Filtered spectrum
        """
        if spectrum is None:
            spectrum = self.last_spectrum
            
        if spectrum is None:
            raise ValueError("No spectrum available")
        
        # Copy spectrum
        filtered_spectrum = spectrum.copy()
        freq = filtered_spectrum['frequency'].values

        # Apply the same cutoff rules to the undisplayed Nyquist coefficient.
        has_nyquist = 'nyquist_coefficient' in filtered_spectrum.attrs
        if has_nyquist:
            freq = np.append(freq, filtered_spectrum.attrs['nyquist_frequency'])
        
        # Create filter mask
        if filter_type == 'bandpass':
            if low_freq is None or high_freq is None:
                raise ValueError("Both low_freq and high_freq required for bandpass")
            mask = (freq >= low_freq) & (freq <= high_freq)
            
        elif filter_type == 'bandstop':
            if low_freq is None or high_freq is None:
                raise ValueError("Both low_freq and high_freq required for bandstop")
            mask = (freq < low_freq) | (freq > high_freq)
            
        elif filter_type == 'lowpass':
            if high_freq is None:
                raise ValueError("high_freq required for lowpass")
            mask = freq <= high_freq
            
        elif filter_type == 'highpass':
            if low_freq is None:
                raise ValueError("low_freq required for highpass")
            mask = freq >= low_freq
            
        else:
            raise ValueError(f"Unknown filter type: {filter_type}")

        if has_nyquist:
            if not mask[-1]:
                filtered_spectrum.attrs['nyquist_coefficient'] = 0j
            mask = mask[:-1]
        
        # Apply filter
        filtered_spectrum.loc[~mask, ['power', 'magnitude']] = 0
        
        if 'fft_complex' in filtered_spectrum.columns:
            filtered_spectrum.loc[~mask, 'fft_complex'] = 0
        
        logger.info(f"Applied {filter_type} filter to spectrum")
        
        return filtered_spectrum
    
    def compute_psd(self, signal: Union[list, np.ndarray],
                   sampling_rate: Optional[float] = None,
                   method: str = 'welch',
                   **kwargs) -> pd.DataFrame:
        """
        Compute power spectral density
        
        Parameters
        ----------
        signal : array-like
            Input signal
        sampling_rate : float, optional
            Sampling rate
        method : str
            PSD method: 'welch', 'periodogram', 'fft'
        **kwargs
            Additional method parameters
            
        Returns
        -------
        pd.DataFrame
            PSD DataFrame
        """
        # Store original method
        original_method = self.method
        
        # Set method for PSD
        self.method = method
        
        # Compute spectrum
        psd = self.compute_spectrum(signal, sampling_rate, **kwargs)
        
        # Restore original method
        self.method = original_method
        
        # Ensure it's labeled as PSD
        if 'power' in psd.columns:
            psd['psd'] = psd['power']
        
        return psd
    
    def inverse_transform(self, spectrum: pd.DataFrame) -> np.ndarray:
        """
        Compute inverse FFT to reconstruct time domain signal
        
        Parameters
        ----------
        spectrum : pd.DataFrame
            Spectrum DataFrame with 'fft_complex' column. DataFrame attributes
            from compute_spectrum preserve the original transform length and
            omitted Nyquist coefficient. Without these attributes, the final
            supplied bin is assumed to be Nyquist, as in the legacy convention.
            
        Returns
        -------
        np.ndarray
            Reconstructed time domain signal
        """
        if 'fft_complex' not in spectrum.columns:
            raise ValueError("Spectrum must contain 'fft_complex' column for inverse transform")
        
        # Get complex FFT values
        fft_complex = spectrum['fft_complex'].values

        n = spectrum.attrs.get('fft_length')
        if n is not None:
            if n % 2 == 0:
                fft_complex = np.append(
                    fft_complex, spectrum.attrs['nyquist_coefficient']
                )
            # NumPy irfft requires explicit n to distinguish odd/even lengths:
            # https://numpy.org/doc/1.26/reference/generated/numpy.fft.irfft.html
            signal = np.fft.irfft(fft_complex, n=n)
            logger.info(f"Reconstructed signal with {len(signal)} samples")
            return signal
        
        # Reconstruct full spectrum (negative frequencies)
        # Assuming we have positive frequencies only
        if len(fft_complex) > 1:
            # Mirror for negative frequencies
            full_fft = np.concatenate([fft_complex, np.conj(fft_complex[-2:0:-1])])
        else:
            full_fft = fft_complex
        
        # Inverse FFT
        signal = np.real(scipy.fftpack.ifft(full_fft))
        
        logger.info(f"Reconstructed signal with {len(signal)} samples")
        
        return signal
