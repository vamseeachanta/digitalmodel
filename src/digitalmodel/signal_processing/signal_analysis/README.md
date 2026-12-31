# Signal Analysis Module

A comprehensive, unified signal analysis module for Digital Model that consolidates all rainflow counting, FFT/spectral analysis, and fatigue damage calculation capabilities into a single, well-organized package.

## Features

### Core Capabilities
- **Rainflow Counting**: ASTM E1049-85 compliant implementation without external dependencies
- **Spectral Analysis**: Multiple FFT methods including standard FFT, Welch's method, and window-averaged FFT
- **Fatigue Analysis**: Complete fatigue damage calculations with standard S-N curves (DNV, API, BS)
- **Signal Filtering**: Advanced frequency domain filtering (Butterworth, Chebyshev, Bessel, Elliptic)
- **Time Series Processing**: Detrending, smoothing, outlier removal, and resampling
- **Peak Detection**: Automatic identification of dominant frequencies in spectral data
- **Backward Compatibility**: Adapters for legacy TimeSeriesComponents code

### Key Advantages
- **No OrcaFlex Dependency in the core**: `core`, `fatigue` and `filters` are Python on NumPy, SciPy and pandas
- **Scope**: The rainflow tests check a worked ASTM E1049-85 case. Compliance of the full analysis with a design standard is not established.
- **Modular Design**: Clean separation of concerns with dedicated submodules
- **Full Test Coverage**: Comprehensive unit and integration tests
- **Legacy Support**: Seamless migration path from existing code

## Installation

The module is part of the Digital Model package and requires:
```python
numpy>=1.24.0,<2.0.0
scipy>=1.10.0,<2.0.0
pandas>=2.0.0,<3.0.0
```

## Module Structure

```
signal_analysis/
├── core/
│   ├── rainflow.py         # ASTM E1049-85 rainflow counting
│   ├── spectral.py         # FFT and spectral analysis
│   └── timeseries.py       # Time series preprocessing
├── fatigue/
│   ├── damage.py           # Miner's rule damage calculation
│   └── curves.py           # S-N curve implementations
├── filters/
│   └── frequency.py        # Frequency domain filtering
├── visualization/
│   └── filter_comparison.py # Original/filtered comparison plot
├── orcaflex/               # OrcaFlex time-series extraction and batch analysis
├── adapters.py             # Backward compatibility adapters
└── __init__.py            # Module exports
```

## Quick Start

### Basic Rainflow Counting
```python
from digitalmodel.signal_processing.signal_analysis import RainflowCounter

# Initialize counter
counter = RainflowCounter(method='astm')

# Count cycles from stress signal
cycles = counter.count_cycles(stress_signal, extract_info=True)

# Get statistics
stats = counter.get_statistics(cycles)
print(f"Total cycles: {stats['total_cycles']:.1f}")
print(f"Max range: {stats['max_range']:.1f} MPa")
```

### Spectral Analysis
```python
from digitalmodel.signal_processing.signal_analysis import SpectralAnalyzer

# Initialize analyzer
analyzer = SpectralAnalyzer(sampling_rate=1000, method='welch')

# Compute spectrum
spectrum = analyzer.compute_spectrum(signal)

# Find peaks
peaks = analyzer.find_peaks(spectrum, n_peaks=5)
```

### Fatigue Damage Calculation
```python
from digitalmodel.signal_processing.signal_analysis.fatigue import (
    FatigueDamageCalculator, SNCurve
)

# Select S-N curve (DNV F curve for welded joints)
sn_curve = SNCurve(curve_type='standard', standard='DNV', **{'class': 'F'})

# Calculate damage
damage_calc = FatigueDamageCalculator(method='miners')
damage = damage_calc.calculate_damage(
    cycles,
    sn_curve.get_curve_parameters(),
    mean_stress_correction='goodman'
)

print(f"Total damage: {damage['total_damage']:.2e}")
```

### Signal Filtering
```python
from digitalmodel.signal_processing.signal_analysis.filters import FrequencyFilter

# Initialize filter
freq_filter = FrequencyFilter(filter_type='butterworth', order=4)

# Apply filters
filtered_lp = freq_filter.lowpass_filter(signal, cutoff_freq=30, sampling_rate=1000)
filtered_bp = freq_filter.bandpass_filter(signal, 5, 15, sampling_rate=1000)
filtered_notch = freq_filter.bandstop_filter(signal, 48, 52, sampling_rate=1000)
```

### FFT Filter Comparison

`plot_filter_comparison` returns a Plotly figure with original and filtered
time traces and one-sided amplitude spectra. Plotly is a runtime dependency.
This synthetic example retains the 4 Hz component of amplitude 2 and removes
the 12 Hz component of amplitude 5:

```python
import numpy as np
from digitalmodel.signal_processing.signal_analysis.visualization import (
    plot_filter_comparison,
)

time = np.arange(64) / 64
signal = 2 * np.sin(2 * np.pi * 4 * time) + 5 * np.sin(2 * np.pi * 12 * time)
figure = plot_filter_comparison(signal, 64, high_cutoff=4, units="input units")
figure.write_html("filter_comparison.html", include_plotlyjs=True, auto_open=False)
```

An upper cutoff alone selects low pass, a lower cutoff alone selects high pass,
and both select band pass. Bounds include their boundary bins; omitting both
retains the signal up to floating-point roundoff. Uniform sampling is assumed;
time is shown in seconds and frequency in Hz. Amplitude is in the input units,
not power spectral density; DC and even-length Nyquist bins are not doubled.
The unit label performs no conversion. The helper neither opens a browser nor
writes files; the explicit export above embeds Plotly assets for offline viewing.

The existing FFT mask treats the record as periodic without padding, windowing
or detrending. Nonperiodic endpoints can cause leakage, and sharp masks can cause
ringing and circular edge effects. Nonfinite time or amplitude coordinates at
floating-point limits raise `ValueError` in this plotting helper.

## API Reference

### RainflowCounter
Main class for rainflow cycle counting.

**Methods:**
- `count_cycles(signal, extract_info=True)`: Extract cycles from time series
- `get_histogram(cycles_df, bins=None)`: Generate cycle histogram
- `get_statistics(cycles_df)`: Calculate cycle statistics

### SpectralAnalyzer
Comprehensive spectral analysis tools.

**Methods:**
- `compute_spectrum(signal, **kwargs)`: Compute frequency spectrum
- `window_averaged_fft(signal, window_size, overlap)`: Window-averaged FFT
- `find_peaks(spectrum, threshold=None, n_peaks=None)`: Detect spectral peaks
- `filter_spectrum(spectrum, filter_type, **kwargs)`: Apply frequency filtering

### TimeSeriesProcessor
Time series preprocessing utilities.

**Methods:**
- `detrend(signal, method='linear')`: Remove trends
- `smooth(signal, method='moving_average', window_size=5, **kwargs)`: Apply smoothing
- `remove_outliers(signal, method='zscore', threshold=3)`: Remove outliers
- `resample(signal, original_rate, target_rate, method='linear')`: Resample signal
- `calculate_statistics(signal)`: Compute signal statistics

### FatigueDamageCalculator
Fatigue damage assessment using Miner's rule.

**Methods:**
- `calculate_damage(cycles_df, sn_params, mean_stress_correction=None)`: Calculate cumulative damage
- `calculate_equivalent_stress(cycles_df, reference_cycles=2e6, m=3.0)`: Damage-equivalent stress range

### SNCurve
S-N curve implementations for fatigue analysis.

**Supported Standards:**
- DNV, in air (Classes B1, B2, C, C1, C2, D, E, F, F1, F3, G, W1, W2, W3)
- API RP 2A-WSD WJ (tubular joints) from `digitalmodel.fatigue.sn_library`; X and X' refuse to run as unconfirmed
- BS (Classes B, C, D, E, F, F2, G, W)

## Rerunning OrcaFlex batches

Keep the output directory outside the input search. With summaries enabled,
`TimeSeriesAnalyzer.process_pattern` and `BatchProcessor.process_files` refresh
`batch_summary.csv` on each run. A pattern summary includes the file's
`analysis_complete` status. An empty search writes only the header.
`BatchProcessor` lists completed files in the CSV, updates `batch_report.html`
when HTML is enabled, and clears a previous `batch_errors.txt` on success.
Each report is replaced atomically. A requested input always keeps its name,
even if missing. If that name is reserved, the report uses the first eligible
suffix such as `batch_summary_2.csv` and reuses it on reruns.

The default per-file layout refreshes that input's exports and retires obsolete
ones. With `output.organization.by_file` set to `false`, flat CSV and plot
exports **never replace previous files**. For example, `fft_Tension.csv` can
belong to an earlier run and `fft_Tension_2.csv` to the current run. Read the
current paths from `result["columns"][column]["exports"]` or give each flat
run a fresh directory. A failed transform has no current FFT export.

## Migration from Legacy Code

For existing code using TimeSeriesComponents:

```python
from digitalmodel.signal_processing.signal_analysis.adapters import TimeSeriesComponentsAdapter

# Use existing configuration
adapter = TimeSeriesComponentsAdapter(legacy_config)

# Legacy method names still work (the constructor issues a DeprecationWarning)
cycles_df, cycles_dict = adapter.get_rainflow_count_from_time_series(signal)
fft_result = adapter.window_average_fft(config, signal, time_step)
```

## Examples

The integration tests include a synthetic signal and a complete filtering
example in `TestSignalAnalysisIntegration.test_filtering_workflow`.

## Testing

Run tests with:
```bash
# Unit tests
python -m pytest tests/signal_processing/signal_analysis/

# Integration tests
python -m pytest tests/signal_processing/signal_analysis/test_signal_integration.py

# Filtering example
python -m pytest tests/signal_processing/signal_analysis/test_signal_integration.py -k test_filtering_workflow
```

## Contributing

When adding new features:
1. Follow the existing module structure
2. Add comprehensive docstrings
3. Include unit tests
4. Update integration tests
5. Document in this README

## License

Part of Digital Model - MIT License

## References

- ASTM E1049-85: Standard Practices for Cycle Counting in Fatigue Analysis
- DNV-RP-C203: Fatigue Design of Offshore Steel Structures
- API RP 2A-WSD: Planning, Designing, and Constructing Fixed Offshore Platforms
- BS 7910: Guide to Methods for Assessing the Acceptability of Flaws in Metallic Structures

## Continual improvement

Keep rerun tests for both layouts when adding batch output formats.
