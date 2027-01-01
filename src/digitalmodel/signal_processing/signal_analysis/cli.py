#!/usr/bin/env python3
"""
ABOUTME: Command-line interface for signal analysis providing rainflow counting,
FFT/spectral analysis, and signal processing utilities.
"""

import csv
import json
import sys
from pathlib import Path

import click
import numpy as np
import pandas as pd
import scipy.signal

from digitalmodel.common import validate
from digitalmodel.common.validate import finite_values, in_range

from . import __version__, RainflowCounter, SpectralAnalyzer


def _load_signal(input_file, column):
    """Read one column of a UTF-8 .csv or single-column UTF-8 .txt file.

    Accepted domain: a nonempty one-dimensional record of finite real
    numbers. NaN, infinity, an empty cell, text, booleans, time values and
    complex entries are refused through
    ``digitalmodel.common.validate.finite_values``. A .csv goes through
    ``_csv_signal``: its first line must be a header of nonblank,
    nonnumeric names (a headerless file is refused, so its first sample
    is never taken as a name), and every record, including a blank line,
    must have the header's width. A .txt file must hold exactly one value
    per line; a blank line or a row of several values is refused, and a
    single value is a one-sample record. Returns None for an unsupported
    file extension.
    """
    if input_file.endswith('.csv'):
        signal = _csv_signal(input_file, column)
    elif input_file.endswith('.txt'):
        with open(input_file, encoding="utf-8") as f:
            if any(not line.strip() for line in f.read().splitlines()):
                raise ValueError("signal has a blank line (missing sample)")
        # ndmin=2 keeps one row of several values as shape (1, n) instead
        # of squeezing it into an n-sample record.
        table = np.loadtxt(input_file, ndmin=2, encoding="utf-8")
        if table.shape[1] != 1:
            raise ValueError(
                f"signal .txt must hold one column; found {table.shape[1]}")
        signal = table[:, 0]
    else:
        return None
    signal = validate.finite_values("signal", signal)
    if signal.ndim != 1 or signal.size == 0:
        raise ValueError("signal must be a nonempty single-column record")
    return signal


def _csv_signal(input_file: str | Path, column: str) -> np.ndarray:
    """Read finite real samples from a UTF-8 CSV path with nonblank, nonnumeric labels.

    Select by exact name or zero-based decimal index supplied as text.
    Each record must match the header width and supply one selected sample.
    """
    if not isinstance(column, str) or not column.strip():
        raise ValueError("CSV column must be a name or index in text form")
    with Path(input_file).open(encoding="utf-8-sig", newline="") as stream:
        rows = csv.reader(stream, strict=True)
        header = next(rows, None)
        if not header or any(not name.strip() for name in header):
            raise ValueError("CSV requires a nonblank header for each column")
        for name in header:
            try:
                float(name)
            except ValueError:
                continue
            raise ValueError("CSV requires a nonnumeric header")
        if column.isdecimal():
            index = int(in_range("column", int(column), 0, len(header) - 1))
        elif column in header:
            index = header.index(column)
        else:
            raise ValueError(f"CSV column {column!r} not found")

        # Consume the validated records directly. A second parser can skip blank lines.
        samples = []
        for row in rows:
            if len(row) != len(header):
                raise ValueError(
                    f"CSV line {rows.line_num} has {len(row)} fields, expected {len(header)}"
                )
            try:
                samples.append(float(row[index]))
            except ValueError as exc:
                raise ValueError(f"CSV line {rows.line_num} requires a numeric signal") from exc
    return finite_values("signal", samples)


@click.group()
@click.version_option(version=__version__, prog_name="signal-analysis")
def cli():
    """Signal Analysis Tools - Rainflow, FFT, and signal processing"""
    pass


@cli.command('rainflow')
@click.argument('input_file', type=click.Path(exists=True))
@click.option('--column', '-c', type=str, default='0', help='Column name or index')
@click.option('--method', type=click.Choice(['astm', 'rainflow']), default='astm', help='Counting method')
@click.option('--output', '-o', type=click.Path(), help='Output JSON file')
@click.option('--bins', type=int, default=64, help='Number of bins for histogram')
def rainflow_cmd(input_file, column, method, output, bins):
    """Perform rainflow cycle counting on signal data.

    Input: a nonempty single column of finite real numbers. The JSON
    output lists every grouped cycle (range, mean, count).
    """

    try:
        signal = _load_signal(input_file, column)
        if signal is None:
            click.echo(f"Error: Unsupported file format. Use .csv or .txt", err=True)
            sys.exit(1)

        # Perform rainflow counting
        counter = RainflowCounter(method=method)
        cycles = counter.count_cycles(signal, extract_info=True)

        # Get statistics
        stats = counter.get_statistics(cycles)

        # Output results
        click.echo("\n=== Rainflow Cycle Counting Results ===\n")
        click.echo(f"Method:        {method.upper()}")
        click.echo(f"Total Cycles:  {stats['total_cycles']:.1f}")
        click.echo(f"Max Range:     {stats['max_range']:.2f}")
        click.echo(f"Mean Range:    {stats['weighted_mean_range']:.2f}")
        click.echo(f"Std Range:     {stats['weighted_std_range']:.2f}")

        if output:
            output_data = {
                'method': method,
                'statistics': {
                    'total_cycles': float(stats['total_cycles']),
                    'max_range': float(stats['max_range']),
                    'mean_range': float(stats['weighted_mean_range']),
                    'std_range': float(stats['weighted_std_range']),
                },
                'cycles': cycles[['range', 'mean', 'count']].to_dict('records')
            }
            if stats['total_cycles'] == 0:
                # JSON has no NaN literal for undefined cycle statistics.
                output_data['statistics'].update(max_range=None, mean_range=None, std_range=None)
            with open(output, 'w') as f:
                json.dump(output_data, f, indent=2)
            click.echo(f"\nResults saved to: {output}")

    except Exception as e:
        click.echo(f"Error: {e}", err=True)
        sys.exit(1)


@cli.command('fft')
@click.argument('input_file', type=click.Path(exists=True))
@click.option('--column', '-c', type=str, default='0', help='Column name or index')
@click.option('--sampling-rate', '-fs', type=float, required=True, help='Sampling rate (Hz)')
@click.option('--method', type=click.Choice(['fft', 'welch']), default='welch', help='Analysis method')
@click.option('--output', '-o', type=click.Path(), help='Output JSON file')
@click.option('--n-peaks', type=int, default=5, help='Number of peaks to identify')
def fft_cmd(input_file, column, sampling_rate, method, output, n_peaks):
    """Perform FFT/spectral analysis on signal data.

    Supply at least two samples in one column of finite real numbers, a
    finite positive sampling rate and a non-negative integer peak count.
    The JSON spectrum holds every one-sided bin
    from 0 Hz to the last bin (Nyquist for an even record).
    """

    try:
        signal = _load_signal(input_file, column)
        if signal is None:
            click.echo(f"Error: Unsupported file format. Use .csv or .txt", err=True)
            sys.exit(1)

        if signal.size < 2:
            raise ValueError("Spectral analysis requires at least two samples")
        sampling_rate = validate.positive("sampling_rate", sampling_rate)
        analyzer = SpectralAnalyzer(sampling_rate=sampling_rate, method=method)
        spectrum = analyzer.compute_spectrum(signal)

        # Find peaks
        peaks = analyzer.find_peaks(spectrum, n_peaks=n_peaks).to_dict('records')
        units = 'signal units' if method == 'fft' else 'signal units/sqrt(Hz)'

        # Output results
        click.echo("\n=== FFT/Spectral Analysis Results ===\n")
        click.echo(f"Method:         {method.upper()}")
        click.echo(f"Sampling Rate:  {sampling_rate} Hz")
        click.echo(f"Signal Length:  {len(signal)} samples")
        click.echo(f"\nDominant Frequencies:")
        for i, peak in enumerate(peaks[:n_peaks], 1):
            click.echo(f"  {i}. {peak['frequency']:.4f} Hz ({peak['magnitude']:.2e} {units})")

        if output:
            output_data = {
                'method': method,
                'sampling_rate': sampling_rate,
                'signal_length': len(signal),
                'magnitude_units': units,
                'peaks': [
                    {
                        'frequency': float(p['frequency']),
                        'amplitude': float(p['magnitude']),
                    }
                    for p in peaks
                ],
                'spectrum': {
                    'frequencies': spectrum['frequency'].tolist(),
                    'amplitudes': spectrum['magnitude'].tolist(),
                }
            }
            with open(output, 'w') as f:
                json.dump(output_data, f, indent=2)
            click.echo(f"\nResults saved to: {output}")

    except Exception as e:
        click.echo(f"Error: {e}", err=True)
        sys.exit(1)


@cli.command('psd')
@click.argument('input_file', type=click.Path(exists=True))
@click.option('--column', '-c', type=str, default='0', help='Column name or index')
@click.option('--sampling-rate', '-fs', type=float, required=True, help='Sampling rate (Hz)')
@click.option('--output', '-o', type=click.Path(), help='Output JSON file')
def psd_cmd(input_file, column, sampling_rate, output):
    """Compute Power Spectral Density of signal.

    Supply at least two samples in one column of finite real numbers and
    a finite positive sampling rate. Total power is the integrated Welch power:
    the sum of the one-sided density bins times their spacing. It is the
    Hann-weighted mean square averaged over the Welch segments, taken
    after subtracting each segment's own mean (SciPy's default constant
    detrend). A steady offset therefore adds no power: a constant 4 gives
    0, not 16. It can also differ from the record's plain mean square
    without an offset. The peak is the bin of highest density; when that
    density is shared by more than one bin (a flat or idle channel) no
    peak is defined and the JSON gives null. The JSON lists every bin.
    """

    try:
        signal = _load_signal(input_file, column)
        if signal is None:
            click.echo(f"Error: Unsupported file format", err=True)
            sys.exit(1)

        if signal.size < 2:
            raise ValueError("Spectral analysis requires at least two samples")
        sampling_rate = validate.positive("sampling_rate", sampling_rate)
        analyzer = SpectralAnalyzer(sampling_rate=sampling_rate, method='welch')
        psd = analyzer.compute_psd(signal)

        # Welch one-sided density bins already hold the DC and Nyquist bins
        # undoubled, so integrated power = sum(P_k) * df. Trapezoidal
        # integration would halve the two endpoint bins (SciPy 1.15.3
        # signal.welch). This is the window-weighted mean square after
        # each segment's mean is subtracted (welch's default
        # detrend='constant'), not always the record's plain mean square.
        freq = psd['frequency'].to_numpy()
        spacing = freq[1] - freq[0]
        total_power = float(np.sum(psd['psd'])) * spacing
        density = psd['psd'].to_numpy()
        peak_psd = float(np.max(density))
        # argmax would pick the first of several equal maxima arbitrarily.
        if np.count_nonzero(density == peak_psd) == 1:
            peak_freq = float(freq[np.argmax(density)])
        else:
            peak_freq = None

        # Output results
        click.echo("\n=== Power Spectral Density Results ===\n")
        click.echo(f"Sampling Rate:  {sampling_rate} Hz")
        click.echo(f"Total Power:    {total_power:.2e}")
        if peak_freq is None:
            click.echo("Peak Frequency: no peak found (highest density shared by several bins)")
        else:
            click.echo(f"Peak Frequency: {peak_freq:.4f} Hz")
        click.echo(f"Peak PSD:       {peak_psd:.2e}")

        if output:
            output_data = {
                'sampling_rate': sampling_rate,
                'total_power': float(total_power),
                'peak_frequency': peak_freq,
                'peak_psd': peak_psd,
                'psd': {
                    'frequencies': psd['frequency'].tolist(),
                    'psd': psd['psd'].tolist(),
                }
            }
            with open(output, 'w') as f:
                json.dump(output_data, f, indent=2)
            click.echo(f"\nResults saved to: {output}")

    except Exception as e:
        click.echo(f"Error: {e}", err=True)
        sys.exit(1)


@cli.command('filter')
@click.argument('input_file', type=click.Path(exists=True))
@click.argument('output_file', type=click.Path())
@click.option('--column', '-c', type=str, default='0', help='Column name or index')
@click.option('--sampling-rate', '-fs', type=float, required=True, help='Sampling rate (Hz)')
@click.option('--filter-type', type=click.Choice(['lowpass', 'highpass', 'bandpass']), default='lowpass')
@click.option('--cutoff', type=float, multiple=True, required=True,
              help='Cutoff in Hz. For bandpass, supply twice in ascending order.')
@click.option('--order', type=int, default=4, help='Filter order')
def filter_cmd(input_file, output_file, column, sampling_rate, filter_type, cutoff, order):
    """Apply a zero-phase Butterworth filter to the signal.

    Input: a single column of finite real numbers, longer than the
    filter's edge padding; a finite positive sampling rate; a positive
    integer order; cutoffs finite and strictly between 0 Hz and Nyquist,
    two ascending values for bandpass. The filter runs as second-order
    sections forward and backward; a non-finite result is refused and no
    file is written.
    """

    try:
        signal = _load_signal(input_file, column)
        if signal is None:
            click.echo(f"Error: Unsupported file format", err=True)
            sys.exit(1)

        # Apply filter
        sampling_rate = validate.positive("sampling_rate", sampling_rate)
        order = int(validate.positive("order", order))
        expected = 2 if filter_type == 'bandpass' else 1
        if len(cutoff) != expected:
            raise ValueError(f"{filter_type} requires {expected} cutoff value(s)")
        nyquist = sampling_rate / 2
        edges = [validate.in_range("cutoff", f, 0, nyquist,
                                   low_inclusive=False, high_inclusive=False)
                 for f in cutoff]
        if expected == 2 and not edges[0] < edges[1]:
            raise ValueError("bandpass cutoffs must be in ascending order")
        cutoff = tuple(edges) if expected == 2 else edges[0]
        # Second-order sections: the transfer-function (b, a) form loses
        # its poles to rounding for narrow bands at high sampling rates
        # (SciPy 1.15.3 signal.butter, numerical stability note).
        sos = scipy.signal.butter(order, cutoff, btype=filter_type,
                                  fs=sampling_rate, output='sos')
        filtered = scipy.signal.sosfiltfilt(sos, signal)
        if not np.all(np.isfinite(filtered)):
            raise ValueError("filter produced non-finite values; nothing written")

        # Save filtered signal
        if output_file.endswith('.csv'):
            pd.DataFrame({'filtered': filtered}).to_csv(output_file, index=False)
        else:
            np.savetxt(output_file, filtered)

        click.echo(f"\n=== Signal Filtering Complete ===\n")
        click.echo(f"Filter Type:    {filter_type}")
        click.echo(f"Cutoff Freq:    {cutoff} Hz")
        click.echo(f"Filter Order:   {order}")
        click.echo(f"Filtered signal saved to: {output_file}")

    except Exception as e:
        click.echo(f"Error: {e}", err=True)
        sys.exit(1)


def main():
    """Main entry point"""
    cli()


if __name__ == '__main__':
    main()
