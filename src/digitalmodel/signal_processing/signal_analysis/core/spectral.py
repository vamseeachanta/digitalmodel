"""
Spectral analysis implementation

FFT and spectral analysis tools for signal processing.
"""

import numpy as np
import pandas as pd
import scipy.signal
import scipy.fft
import scipy.fftpack
from typing import Union, Tuple, Optional, Dict, Any
import logging
import warnings

from digitalmodel.common import validate as _validate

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
        
    def _resolve_rate(self, sampling_rate):
        """Rate for one call: the argument, else the constructor rate.

        Only a missing rate (None) falls back to the constructor rate. An
        explicit 0 used to be read as "not given" by ``sampling_rate or
        self.sampling_rate`` and silently replaced (#7847).
        """
        fs = self.sampling_rate if sampling_rate is None else sampling_rate
        if fs is None:
            raise ValueError("Sampling rate must be provided")
        # validate.positive refuses NaN, inf and <= 0 (ValueError) and any
        # non-real scalar (TypeError): bool, NumPy bool, masked, complex,
        # text, datetime and timedelta, np.timedelta64 included.
        return _validate.positive("sampling_rate", fs)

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
            Sampling rate in Hz; only None falls back to self.sampling_rate
            (an explicit 0 is refused, #7847). Every method (fft, welch,
            periodogram) accepts a finite positive real scalar: a Python or
            NumPy int or float, Fraction or Decimal. It raises ValueError
            for NaN, inf or <= 0, and TypeError for bool, NumPy bool,
            masked, complex, text, datetime and timedelta values
            (np.timedelta64 included), as digitalmodel.common.validate does.
        **kwargs
            Additional parameters for specific methods
            
        Returns
        -------
        pd.DataFrame
            DataFrame with columns: frequency, magnitude, power, phase
        """
        fs = self._resolve_rate(sampling_rate)
        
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

        Raises
        ------
        ValueError
            For a NaN, infinite, zero or negative ``fs``, or a ``detrend``
            other than 'none', 'mean' or 'linear'. A NaN or infinite sample
            is not checked here: with detrend 'none' or 'mean' it
            propagates to the spectrum, as main's tests for #5994 and
            #6000 require; with the default 'linear', scipy's detrend
            raises ValueError.
        TypeError
            For an ``fs`` that is not a real scalar (bool, NumPy bool,
            masked, complex, text, datetime, timedelta).
        """
        # A NaN, infinite, zero or negative rate has no meaningful frequency
        # axis; NaN would give NaN frequencies with finite magnitudes. A
        # bool or np.timedelta64 (a NumPy integer) is not a rate at all.
        fs = _validate.positive("sampling_rate", fs)

        # Detrend signal; any other string used to mean "none" silently.
        if detrend not in ('none', 'mean', 'linear'):
            raise ValueError(
                f"detrend must be 'none', 'mean' or 'linear', got {detrend!r}"
            )
        if detrend == 'mean':
            signal = signal - np.mean(signal)
        elif detrend == 'linear':
            signal = scipy.signal.detrend(signal)

        # Compute FFT
        n = len(signal)
        fft = scipy.fftpack.fft(signal)
        
        # Calculate magnitude and power
        magnitude = np.abs(fft)
        power = magnitude ** 2
        phase = np.angle(fft)
        
        # One-sided bins k = 0 .. N//2. fftfreq labels the even-length
        # Nyquist bin k = N/2 as -fs/2; it is kept once, relabelled +fs/2,
        # as scipy.signal.periodogram does (#6000).
        n_one_sided = n // 2 + 1
        frequency = np.fft.rfftfreq(n, d=1 / float(fs))
        if n % 2 == 0:
            # rfftfreq rounds k * (1 / (N d)); for N = 22 at 100 Hz it gives
            # 50.00000000000001, so inclusive cutoffs at fs/2 would miss the
            # row. The Nyquist frequency is fs/2 exactly.
            frequency[-1] = float(fs) / 2

        spectrum_df = pd.DataFrame({
            'frequency': frequency,
            'magnitude': magnitude[:n_one_sided],
            'power': power[:n_one_sided],
            'phase': phase[:n_one_sided],
            'fft_complex': fft[:n_one_sided]
        })

        # Transform length lets inverse_transform tell odd from even N.
        spectrum_df.attrs['fft_length'] = n

        # One-sided PSD (units^2/Hz), as scipy.signal.periodogram
        # scaling='density': 2|X_k|^2/(N fs), with the unpaired DC bin and
        # even-length Nyquist bin not doubled, so that sum(power) * fs/N
        # equals the mean square of the processed signal (Parseval, #6000).
        # float() keeps NumPy integer fs from overflowing N * fs.
        spectrum_df['power'] *= 2.0 / (n * float(fs))
        spectrum_df.loc[0, 'power'] /= 2
        if n % 2 == 0:
            spectrum_df.loc[n // 2, 'power'] /= 2
        # Amplitude: paired bins 2|X|/N; the unpaired DC bin and even-length
        # Nyquist bin |X|/N, so DC equals the record mean (#5994).
        scale = np.full(len(spectrum_df), 2 / n)
        scale[0] = 1 / n
        if n % 2 == 0:
            scale[n // 2] = 1 / n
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
                           window_function: Union[str, tuple] = 'hann') -> pd.DataFrame:
        """
        Compute window-averaged FFT for long signals
        
        Parameters
        ----------
        signal : array-like
            One-dimensional real samples. NaN samples propagate to the spectrum.
        window_size : int
            Positive number of samples per window, at most the record length
        overlap : float, default=0.5
            Fraction in [0, 1) leaving at least one sample per step.
            The step is rounded down to a whole number of samples.
        sampling_rate : float, optional
            Sampling rate in Hz, checked as in compute_spectrum (only None
            falls back; ValueError for NaN, inf or <= 0, TypeError for a
            non-real value)
        window_function : str or tuple
            SciPy window name or name with parameters, e.g. ('kaiser', 8.6).
            
        Returns
        -------
        pd.DataFrame
            Averaged spectrum DataFrame. ``power`` is the one-sided PSD
            (signal units squared per Hz), as ``scipy.signal.welch`` with
            ``scaling='density'`` and no detrend.
        """
        fs = self._resolve_rate(sampling_rate)
        # NumPy promotes booleans in a mixed list to numbers and drops masks.
        if np.ma.is_masked(signal):
            raise TypeError("signal must contain real, unmasked samples")
        dtype = object if isinstance(signal, (list, tuple)) else None
        signal = np.asarray(signal, dtype=dtype)
        if signal.ndim == 1 and signal.dtype.kind == "O":
            signal = np.fromiter(
                (_validate.real("signal", x) for x in signal), dtype=float, count=len(signal)
            )
        if signal.ndim != 1 or signal.dtype.kind not in "iuf":
            raise TypeError("signal must be a one-dimensional real array")
        if np.isinf(signal).any():
            raise ValueError("signal contains an infinite sample")

        if isinstance(window_size, (bool, np.timedelta64)) or not isinstance(
            window_size, (int, np.integer)
        ):
            raise TypeError("window_size must be an integer")
        window_size = int(window_size)
        if window_size < 1:
            raise ValueError("window_size must be positive")
        if window_size > len(signal):
            raise ValueError("Signal too short for specified window_size")
        overlap = _validate.in_range("overlap", overlap, 0, 1, high_inclusive=False)
        # Round shared samples up, comparing in fractions at exact boundaries
        # because 25 * 0.56 rounds just above 14 in binary floating point.
        shared = round(window_size * overlap)
        if overlap > shared / window_size:
            shared += 1
        step = window_size - shared
        if step < 1:
            raise ValueError("overlap must leave a step of at least one sample")
        # Use the tuple form so SciPy cannot read a numeric string as Kaiser beta.
        if isinstance(window_function, str):
            window_function = (window_function,)
        if (
            not isinstance(window_function, tuple)
            or not window_function
            or not isinstance(window_function[0], str)
        ):
            raise TypeError("window_function requires a window name")
        name, *params = window_function
        try:
            # SciPy's non-scalar options are cosine coefficients, an automatic
            # exponential centre and the Taylor normalization flag.
            if name in ("general_cosine", "general cosine") and len(params) == 1:
                params = params[0]
            elif name in ("exponential", "poisson") and params and params[0] is None:
                params = params[1:]
            elif name in ("taylor", "taylorwin") and len(params) == 3:
                if not isinstance(params.pop(), (bool, np.bool_)):
                    raise TypeError("Taylor normalization requires a boolean")
            for param in params:
                _validate.finite("window_function parameter", param)
            with np.errstate(invalid="raise", divide="raise", over="raise"):
                window = scipy.signal.get_window(window_function, window_size)
                # A common scale cancels in both outputs. Remove it before squaring.
                window = window / np.max(np.abs(window))
        except (TypeError, ValueError, ArithmeticError) as exc:
            raise ValueError("invalid window_function") from exc
        gain = abs(window.sum())
        if not np.isfinite(gain) or gain == 0:
            raise ValueError("window_function must have finite nonzero coherent gain")

        n_bins = window_size // 2 + 1
        df = fs / window_size
        if df == 0:
            raise ValueError("sampling_rate is too small for this window_size")
        freq = np.arange(n_bins) * df

        # Accumulate the root sum of squares without overflowing |X|**2.
        starts = range(0, len(signal) - window_size + 1, step)
        rms = np.zeros(n_bins)
        for start in starts:
            block = signal[start:start + window_size] * window
            np.hypot(rms, np.abs(scipy.fft.rfft(block)), out=rms)
        rms /= np.sqrt(len(starts))

        # Only interior bins have a negative-frequency partner.
        doubling = np.full(n_bins, 2.0)
        doubling[0] = 1.0
        if window_size % 2 == 0:
            doubling[-1] = 1.0
        # Coherent gain sum(w)/N (Harris 1978, Table I) applies to amplitude.
        magnitude = rms * (doubling / gain)
        # Welch density (#6160). Scale before squaring to avoid overflow
        # in either |X|**2 or fs * sum(w**2) for representable results.
        with np.errstate(over="ignore"):
            power = (rms / np.sqrt(fs) * np.sqrt(doubling / np.sum(window**2))) ** 2
        if np.isinf(power).any() or (np.isnan(power).any() and not np.isnan(signal).any()):
            raise ValueError("signal power is outside the representable range")

        spectrum_df = pd.DataFrame({
            'frequency': freq, 'power': power, 'magnitude': magnitude
        })
        logger.info(f"Computed window-averaged FFT with {len(starts)} windows")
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
            Minimum frequency distance between peaks, in Hz. Converted
            to a bin count as ceil(min_distance / df), at least 1 bin.
            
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
        
        # scipy counts `distance` in samples; convert Hz to bins
        distance_bins = None
        if min_distance is not None:
            min_distance = float(min_distance)
            if not np.isfinite(min_distance) or min_distance <= 0:
                raise ValueError(
                    f"min_distance must be a positive finite frequency "
                    f"in Hz, got {min_distance}")
            if len(freq) > 1:
                df = float(np.median(np.abs(np.diff(freq))))
                distance_bins = max(1, int(np.ceil(round(min_distance / df, 9))))

        # Find peaks using scipy
        peak_indices, peak_properties = scipy.signal.find_peaks(
            power,
            height=threshold,
            distance=distance_bins
        )
        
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

        # Spectra from older versions held the even-length Nyquist
        # coefficient in attrs instead of a row; filter it by the same rule.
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
        if 'psd' in filtered_spectrum.columns:
            # compute_psd copies power into psd; clear it under the same mask.
            filtered_spectrum.loc[~mask, 'psd'] = 0
        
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
        
        # Compute spectrum; restore the method even when the input is refused
        try:
            psd = self.compute_spectrum(signal, sampling_rate, **kwargs)
        finally:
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
            from compute_spectrum preserve the original transform length;
            the even-length Nyquist coefficient is the last row. Without
            these attributes, the final supplied bin is assumed to be
            Nyquist, as in the legacy convention. Rows are read in order
            as bins 0, 1, 2, ... from 0 Hz; with ``fft_length`` set,
            trailing rows may be removed (missing bins are zero-filled),
            but removing leading rows such as the DC row shifts the bins.
            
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
            if (
                n % 2 == 0
                and len(fft_complex) == n // 2
                and 'nyquist_coefficient' in spectrum.attrs
            ):
                # Older spectra held the Nyquist coefficient in attrs.
                # A newer frame with rows removed has no such attribute;
                # irfft(n=n) below zero-fills its missing bins.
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
