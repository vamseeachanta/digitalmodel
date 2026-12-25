"""
Spectral analysis implementation

FFT and spectral analysis tools for signal processing.
"""

import numpy as np
import pandas as pd
import scipy.signal
import scipy.fftpack
from typing import Union, Tuple, Optional, Dict, Any
import logging
import warnings

from digitalmodel.common import validate as _validate

logger = logging.getLogger(__name__)


def _restore_legacy_nyquist_row(spectrum: pd.DataFrame) -> pd.DataFrame:
    """Return a copy with an older spectrum's hidden Nyquist bin as a row.

    Earlier versions of compute_spectrum returned N/2 rows for an even N and
    kept the Nyquist coefficient in ``attrs['nyquist_coefficient']``. The
    current layout holds it as row N/2 at fs/2, scaled by 1/N (not doubled).
    An older FFT 'psd' column held power; it becomes power / fs, the density
    per Hz, with fs = 2 * nyquist_frequency. Older frames may have doubled
    DC (scaled it by 2/N), so when 'fft_complex' is present the DC magnitude
    and power of the row at frequency 0 are recomputed as |X[0]|/N and
    |X[0]|**2/N, which is right for either stored convention and for rows in
    any order. Any other frame is returned as an unchanged copy.
    """
    restored = spectrum.copy()
    attrs = spectrum.attrs
    n = attrs.get('fft_length')
    if (n is None or 'nyquist_coefficient' not in attrs
            or 'nyquist_frequency' not in attrs
            or int(n) % 2 != 0 or len(spectrum) != int(n) // 2):
        return restored
    n = int(n)
    coefficient = complex(attrs['nyquist_coefficient'])
    frequency = float(attrs['nyquist_frequency'])
    row = {}
    for column in spectrum.columns:
        if column == 'frequency':
            row[column] = frequency
        elif column == 'fft_complex':
            row[column] = coefficient
        elif column == 'magnitude':
            row[column] = abs(coefficient) / n
        elif column == 'power':
            row[column] = abs(coefficient) ** 2 / n
        elif column == 'phase':
            row[column] = np.angle(coefficient)
        else:
            row[column] = np.nan
    restored = pd.concat([restored, pd.DataFrame([row])], ignore_index=True)
    if 'fft_complex' in restored.columns and 'frequency' in restored.columns:
        # Pick the DC row by its frequency, not its position: a stored frame
        # may have been re-sorted, and row 0 is then an interior bin. A NaN
        # or missing label marks no row as DC, so stored values are kept.
        for label in restored.index[restored['frequency'] == 0]:
            dc = abs(complex(restored.at[label, 'fft_complex']))
            if 'magnitude' in restored.columns:
                restored.loc[label, 'magnitude'] = dc / n
            if 'power' in restored.columns:
                restored.loc[label, 'power'] = dc ** 2 / n
    if 'psd' in restored.columns and 'power' in restored.columns:
        # Older FFT PSD frames copied power into 'psd'. The density per Hz is
        # power / fs (see compute_psd), with fs = 2 * nyquist_frequency.
        restored['psd'] = restored['power'] / (2 * frequency)
    restored.attrs = {
        key: value for key, value in attrs.items()
        if key not in ('nyquist_coefficient', 'nyquist_frequency')
    }
    return restored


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
            Sampling rate in Hz (uses self.sampling_rate if not provided).
            The FFT method accepts a positive finite real scalar (Python or
            NumPy int or float, Fraction, Decimal); it raises ValueError for
            NaN, inf or <= 0 and TypeError for bool, complex, text, dates
            and timedeltas.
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
        
        # A NaN, infinite, zero or negative rate would label every bin NaN or
        # negative and give a NaN or negative density, so refuse it here.
        fs = _validate.positive("sampling_rate", fs)

        # Compute FFT
        n = len(signal)
        fft = scipy.fftpack.fft(signal)
        freq = scipy.fftpack.fftfreq(n, d=1/fs)
        
        # Calculate magnitude and power
        magnitude = np.abs(fft)
        power = magnitude ** 2
        phase = np.angle(fft)
        
        # One-sided spectrum: bins 0..n//2. fftfreq labels the even-length
        # Nyquist bin -fs/2, so select by index and relabel it +fs/2.
        # fftfreq computes k * (1 / (n * d)), which can round fs/2 upwards
        # (n=22, fs=100 gives 50.00000000000001), so set the endpoint exactly.
        one_sided = slice(0, n // 2 + 1)
        freq = np.abs(freq[one_sided])
        if n % 2 == 0:
            freq[-1] = fs / 2

        spectrum_df = pd.DataFrame({
            'frequency': freq,
            'magnitude': magnitude[one_sided],
            'power': power[one_sided],
            'phase': phase[one_sided],
            'fft_complex': fft[one_sided]
        })
        spectrum_df.attrs['fft_length'] = n

        # Normalize (one-sided): double every bin that has a negative twin.
        # DC and the even-length Nyquist bin have none and are not doubled.
        scale = np.full(len(spectrum_df), 2 / n)
        scale[0] = 1 / n
        if n % 2 == 0:
            scale[-1] = 1 / n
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
        
        # Copy spectrum; restore a legacy hidden Nyquist row so it is filtered
        filtered_spectrum = _restore_legacy_nyquist_row(spectrum)
        freq = filtered_spectrum['frequency'].values
        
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

        # Apply filter. Clear every amplitude column, including an FFT
        # density, so a rejected row reports |0|**2 / (N * fs) = 0.
        cleared = [column for column in ('power', 'magnitude', 'psd')
                   if column in filtered_spectrum.columns]
        filtered_spectrum.loc[~mask, cleared] = 0
        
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
        
        # Ensure it's labeled as PSD. Welch and periodogram already return a
        # density. FFT power is |X|^2 * w / N with sum(power) / N equal to the
        # mean square, so the density per Hz is power / fs:
        # sum(power / fs) * (fs / N) = sum(power) / N.
        if 'power' in psd.columns:
            if method == 'fft':
                fs = _validate.positive(
                    "sampling_rate", sampling_rate or self.sampling_rate)
                psd['psd'] = psd['power'] / fs
            else:
                psd['psd'] = psd['power']
        
        return psd
    
    def inverse_transform(self, spectrum: pd.DataFrame) -> np.ndarray:
        """
        Compute inverse FFT to reconstruct time domain signal
        
        Parameters
        ----------
        spectrum : pd.DataFrame
            Spectrum DataFrame with 'fft_complex' column. DataFrame attributes
            from compute_spectrum preserve the original transform length.
            An older even-length spectrum that holds N/2 rows and the
            Nyquist coefficient in attributes has that row restored first.
            Without these attributes, the final supplied bin is assumed to be
            Nyquist, as in the legacy convention.
            
        Returns
        -------
        np.ndarray
            Reconstructed time domain signal
        """
        if 'fft_complex' not in spectrum.columns:
            raise ValueError("Spectrum must contain 'fft_complex' column for inverse transform")

        spectrum = _restore_legacy_nyquist_row(spectrum)
        
        # Get complex FFT values
        fft_complex = spectrum['fft_complex'].values

        n = spectrum.attrs.get('fft_length')
        if n is not None:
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
