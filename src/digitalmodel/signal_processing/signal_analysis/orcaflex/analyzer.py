"""
Time Series Analyzer for comprehensive signal analysis

Orchestrates rainflow counting and FFT analysis on time series data
with support for batch processing and flexible output generation.
"""

import hashlib
import json
from tempfile import TemporaryDirectory

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from pathlib import Path
from typing import AbstractSet, Dict, List, Optional, Union, Any
import logging
from datetime import datetime

from digitalmodel.common.validate import finite, finite_values, positive
from ..core.rainflow import RainflowCounter
from ..core.spectral import SpectralAnalyzer
from ..core.timeseries import TimeSeriesProcessor
from .reader import GenericTimeSeriesReader, column_name
from .error_handling import SafeAnalyzer, ErrorHandler, safe_analysis

logger = logging.getLogger(__name__)


def file_analysis_complete(results: Dict) -> bool:
    """Success rule for one analysed file, shared by every caller.

    The file's data must pass ``validate_data`` (time axis and measured
    columns), at least one column must have been analysed, and every
    analysed column must report ``analysis_complete``.
    """
    columns = results.get("columns") or {}
    return (
        bool(results.get("validation", {}).get("valid"))
        and bool(columns)
        and all(column.get("analysis_complete") for column in columns.values())
    )


def file_errors(results: Dict) -> List[str]:
    """Validation and column errors of one file, for failure messages."""
    errors = list(results.get("validation", {}).get("errors", []))
    for name, column in (results.get("columns") or {}).items():
        errors.extend(f"{name}: {error}" for error in column.get("errors", []))
    if not results.get("columns"):
        errors.append("No measured column was analysed")
    return errors


def _shown(value: Any, digits: int = 2) -> str:
    """A finite real number to ``digits`` places; anything else as unavailable.

    None, NaN, infinities, booleans, complex and time values, text and a
    missing entry are not results, so they never print as a number or zero.
    """
    try:
        number = finite("value", value)
    except (TypeError, ValueError):
        return "unavailable"
    return f"{number:.{digits}f}"


def summary_text(col_results: Dict) -> str:
    """Plot panel text; a value that was not computed shows as unavailable."""
    stats = col_results.get('statistics') or {}
    rainflow_stats = (col_results.get('rainflow') or {}).get('statistics') or {}
    cycles = rainflow_stats.get('total_cycles')
    return f"""Statistics:
Mean: {_shown(stats.get('mean'))}
Std: {_shown(stats.get('std'))}
Max: {_shown(stats.get('max'))}
Min: {_shown(stats.get('min'))}

Rainflow:
Cycles: {_shown(cycles, 1)}
Max Range: {_shown(rainflow_stats.get('max_range'))}
Mean Range: {_shown(rainflow_stats.get('mean_range'))}"""


def reserve_path(directory: Path, stem: str, suffix: str, inputs: AbstractSet[Path] = frozenset()) -> Path:
    """Create and return a new, empty file ``stem`` + ``suffix`` in ``directory``.

    Skip resolved input paths even if missing. The name takes ``_2``, ``_3`` ...
    until exclusive creation succeeds. Exclusive creation is atomic across
    threads and processes, so two results (two files in one flat output
    directory, or columns such as ``Tension A`` and ``Tension_A`` whose safe
    names agree) and the job's own input files always keep distinct paths.
    """
    number = 0
    while True:
        number += 1
        label = stem if number == 1 else f"{stem}_{number}"
        path = directory / f"{label}{suffix}"
        if inputs and path.resolve() in inputs:
            continue
        try:
            with open(path, "x", encoding="utf-8"):
                return path
        except FileExistsError:
            continue


def write_batch_report(destination: Path, inputs: AbstractSet[Path], text: str) -> None:
    """Publish UTF-8 report text in an existing directory, skipping resolved input paths.

    A batch has one current report of each kind. Reuse the first eligible
    name even on a rerun. Empty text clears a previous error log.
    """
    path = destination
    number = 1
    while path.is_symlink() or path.is_dir() or path.resolve() in inputs:
        number += 1
        path = destination.with_stem(f"{destination.stem}_{number}")
    if not text and not path.exists():
        return
    with TemporaryDirectory(dir=path.parent) as staging:
        staged = Path(staging) / path.name
        staged.write_text(text, encoding="utf-8", newline="")
        staged.replace(path)
    logger.info("Saved batch report: %s", path)


class TimeSeriesAnalyzer:
    """Main analyzer for time series data processing"""
    
    def __init__(self, 
                 config: Optional[Dict] = None,
                 auto_detect_columns: bool = False,
                 profile: Optional[str] = None):
        """
        Initialize analyzer
        
        Args:
            config: Configuration dictionary
            auto_detect_columns: Whether to auto-detect columns
            profile: Column mapping profile to use
        """
        self.config = config or {}
        self.auto_detect = auto_detect_columns
        self.profile = profile
        
        # Initialize components
        self.reader = GenericTimeSeriesReader(config)
        self.rainflow_counter = RainflowCounter(
            method=self.config.get('analysis', {}).get('rainflow', {}).get('method', 'astm')
        )
        self.processor = TimeSeriesProcessor()
        
        # Initialize error handling
        self.error_handler = ErrorHandler(
            continue_on_error=self.config.get('error_handling', {}).get('continue_on_error', True),
            detailed_logging=self.config.get('error_handling', {}).get('detailed_logging', False)
        )
        self.safe_analyzer = SafeAnalyzer(self.error_handler)
        
        # Results storage
        self.results = {}
        
    def process_file(self, 
                    filepath: Union[str, Path],
                    column_mapping: Optional[Dict] = None,
                    output_dir: Optional[Union[str, Path]] = None,
                    *, inputs: AbstractSet[Path] = frozenset()) -> Dict:
        """
        Process a single file
        
        Args:
            filepath: Path to file
            column_mapping: Optional column mapping override
            output_dir: Output directory for results
            inputs: Resolved paths requested by the batch, including missing files
            
        Returns:
            Dictionary of analysis results
        """
        filepath = Path(filepath)
        logger.info(f"Processing file: {filepath}")
        
        # Read file
        df, mapping = self.reader.read_file(
            filepath, 
            column_mapping=column_mapping,
            auto_detect=self.auto_detect
        )
        
        # Validate data
        validation = self.reader.validate_data(df, mapping)
        # A configured rate cannot repair a recorded clock. Without a
        # clock, the configured rate is the only sampling information.
        analysis_cfg = self.config.get("analysis", {})
        has_time = mapping.get("time") is not None
        stats = validation["statistics"]
        spectral_analyzer = None
        if analysis_cfg.get("fft", {}).get("enable", True):
            sampling = analysis_cfg.get("sampling", {})
            rate = stats.get("sampling_rate")
            if has_time and stats.get("uniform_sampling") is not True:
                validation["valid"] = False
                validation["errors"].append("The FFT requires uniformly spaced timestamps")
            else:
                if not has_time or not sampling.get("auto_detect", True):
                    rate = sampling.get("default_rate", 10.0)
                spectral_analyzer = SpectralAnalyzer(sampling_rate=positive("sampling rate", rate))
        for warning in validation["warnings"]:
            logger.warning(warning)

        # An increasing but irregular clock still supports interpolation.
        # Leave invalid clocks alone and report the validation failure.
        if (self.config.get('preprocessing', {}).get('enable', False)
                and (not has_time or "uniform_sampling" in stats)):
            df = self.reader.preprocess(
                df, mapping,
                fill_gaps=self.config['preprocessing'].get('fill_gaps', True),
                remove_outliers=self.config['preprocessing'].get('remove_outliers', False),
                detrend=self.config['preprocessing'].get('detrend', False)
            )
        
        # Analyze each data column
        results = {
            'file': str(filepath),
            'timestamp': datetime.now().isoformat(),
            'validation': validation,
            'columns': {}
        }
        
        for col_spec in mapping.get('data_columns', []):
            col_name = column_name(col_spec)
            col_info = col_spec if isinstance(col_spec, dict) else {'name': col_name}

            if col_name not in df.columns:
                continue
            
            # Analyze column
            col_results = self._analyze_column(
                df[col_name].values,
                col_info,
                spectral_analyzer
            )
            
            results['columns'][col_name] = col_results
        
        # Generate outputs if directory specified
        if output_dir:
            self._generate_outputs(results, output_dir, inputs or {filepath.resolve()})
        
        results['analysis_complete'] = file_analysis_complete(results)

        # Store results
        self.results[str(filepath)] = results
        
        return results
    
    def _analyze_column(self, 
                       signal: np.ndarray,
                       col_info: Dict,
                       spectral_analyzer: Optional[SpectralAnalyzer]) -> Dict:
        """
        Analyze a single data column with error handling
        
        Args:
            signal: Nonempty vector of finite real measurements after preprocessing
            col_info: Column information
            spectral_analyzer: FFT analyzer for a qualified clock, otherwise None
            
        Returns:
            Analysis results dictionary
        """
        results = {
            'info': col_info,
            'statistics': {},
            'rainflow': {},
            'spectral': {},
            'errors': [],
            'warnings': []
        }
        
        name = col_info.get("name", "Signal")
        try:
            signal = finite_values(name, signal)
        except ValueError as exc:
            results["errors"].append(str(exc))
            results["analysis_complete"] = False
            return results
        validation = self.safe_analyzer.validate_signal(signal, context=name)
        if validation['warnings']:
            results['warnings'].extend(validation['warnings'])
        
        if not validation["valid"]:
            results["errors"].extend(validation["errors"])
            results["analysis_complete"] = False
            return results

        # Calculate statistics with error handling
        try:
            stats = self.processor.calculate_statistics(signal)
            results['statistics'] = stats
        except Exception as e:
            self.error_handler.log_error("Statistics calculation", e)
            results['statistics'] = {
                'mean': np.mean(signal) if len(signal) > 0 else 0,
                'std': np.std(signal) if len(signal) > 0 else 0,
                'max': np.max(signal) if len(signal) > 0 else 0,
                'min': np.min(signal) if len(signal) > 0 else 0,
                'error': str(e)
            }
            results['errors'].append(f"Statistics: {e}")
        
        # Rainflow analysis with error handling
        if self.config.get('analysis', {}).get('rainflow', {}).get('enable', True):
            rainflow_results = self.safe_analyzer.safe_rainflow_analysis(
                signal, 
                self.rainflow_counter
            )
            results['rainflow'] = rainflow_results
            if rainflow_results.get('error'):
                results['errors'].append(f"Rainflow: {rainflow_results['error']['error_message']}")
        
        fft_config = self.config.get("analysis", {}).get("fft", {})
        if fft_config.get("enable", True):
            if spectral_analyzer is None:
                results["spectral"] = {"success": False}
                results["errors"].append("FFT skipped because the time axis is invalid")
            else:
                spectral = self.safe_analyzer.safe_spectral_analysis(signal, spectral_analyzer, fft_config)
                results["spectral"] = spectral
                if spectral.get("error"):
                    results["errors"].append(f"Spectral: {spectral['error']['error_message']}")

        # Add analysis success flag
        results["analysis_complete"] = not results["errors"] and all(
            results[key].get("success", False)
            for key, option in (("rainflow", "rainflow"), ("spectral", "fft"))
            if self.config.get("analysis", {}).get(option, {}).get("enable", True)
        )

        return results
    
    def process_pattern(self,
                       pattern: str,
                       directory: Union[str, Path],
                       output_dir: Optional[Union[str, Path]] = None,
                       parallel: bool = False,
                       recursive: bool = False) -> Dict:
        """
        Process files matching a pattern
        
        Args:
            pattern: File pattern (e.g., "*.csv")
            directory: Directory to search
            output_dir: Output directory
            parallel: Whether to process in parallel
            recursive: Whether to search subdirectories too
            
        Returns:
            Dictionary of results keyed by filename
        """
        # Discover files
        files = self.reader.discover_files(
            pattern=pattern, directory=directory, recursive=recursive
        )
        
        if not files:
            logger.warning(f"No files found matching pattern: {pattern}")
        results = self.batch_process(files, output_dir, parallel) if files else {}

        # Generate summary if configured
        if self.config.get('output', {}).get('summary', {}).get('create', True):
            self._generate_summary(results, output_dir, files)
        
        return results
    
    def _process_parallel(self, files: List[Path], output_dir: Optional[Path], inputs: AbstractSet[Path]) -> Dict:
        """Process paths in parallel with the same set of reserved input paths."""
        from concurrent.futures import ProcessPoolExecutor, as_completed
        
        max_workers = self.config.get('batch', {}).get('parallel', {}).get('max_workers', 4)
        results = {}
        
        with ProcessPoolExecutor(max_workers=max_workers) as executor:
            futures = {
                executor.submit(self.process_file, file, output_dir=output_dir, inputs=inputs): file
                for file in files
            }
            
            for future in as_completed(futures):
                file = futures[future]
                try:
                    file_results = future.result()
                    results[str(file)] = file_results
                except Exception as e:
                    logger.error(f"Failed to process {file}: {e}")
                    if not self.config.get('batch', {}).get('continue_on_error', True):
                        raise
        
        return results
    
    def batch_process(self,
                     files: List[Union[str, Path]],
                     output_dir: Optional[Union[str, Path]] = None,
                     parallel: bool = True) -> Dict:
        """
        Process a list of files
        
        Args:
            files: List of file paths
            output_dir: Output directory
            parallel: Whether to process in parallel
            
        Returns:
            Dictionary of results
        """
        files = [Path(f) for f in files]
        inputs = frozenset(f.resolve() for f in files)
        
        if parallel:
            results = self._process_parallel(files, output_dir, inputs)
        else:
            results = {}
            for file in files:
                try:
                    file_results = self.process_file(file, output_dir=output_dir, inputs=inputs)
                    results[str(file)] = file_results
                except Exception as e:
                    logger.error(f"Failed to process {file}: {e}")
                    if not self.config.get('batch', {}).get('continue_on_error', True):
                        raise
        
        return results
    
    def _generate_outputs(self, results: Dict, output_dir: Union[str, Path], inputs: AbstractSet[Path] = frozenset()):
        """Export a process_file result to a directory given as a string or Path.

        The result maps the input file and its columns, including failed
        columns. Requested input paths take precedence over any previous
        exports listed in the per-file manifest.
        """
        output_dir = Path(output_dir)
        
        if not self.config.get('output', {}).get('organization', {}).get('by_file', True):
            output_dir.mkdir(parents=True, exist_ok=True)
            self._export_columns(results, output_dir, inputs)
            return

        # Identify the input across runs without recording its path. Keep
        # exclusive directory creation for unrelated files with the same stem.
        source = Path(results['file'])
        owner = hashlib.sha256(bytes(source.resolve())).hexdigest()
        number = 1
        previous = set()
        while True:
            target = output_dir / (source.stem if number == 1 else f"{source.stem}_{number}")
            manifest = target / f".exports-{owner}.json"
            if target.resolve() in inputs or manifest.resolve() in inputs:
                number += 1
                continue
            try:
                target.mkdir(parents=True)
                break
            except FileExistsError:
                if not target.is_symlink() and manifest.is_file():
                    listed = set(json.loads(manifest.read_text(encoding="utf-8")))
                    previous = {
                        p.name for p in target.iterdir()
                        if p.name in listed and p.resolve() not in inputs
                    }
                    break
                number += 1

        # Stage a complete run before replacing any of its previous exports.
        with TemporaryDirectory(dir=target) as staging:
            self._export_columns(results, Path(staging))
            current = []
            for column in results['columns'].values():
                exports = column.get("exports", {})
                for kind, filename in exports.items():
                    staged = Path(filename)
                    path = target / staged.name
                    if staged.name not in previous:
                        path = reserve_path(target, staged.stem, staged.suffix, inputs)
                    staged.replace(path)
                    exports[kind] = str(path)
                    current.append(path.name)

            # Retire missing columns and disabled plots before giving up
            # ownership. Never follow a path supplied by the JSON file.
            stale = previous.difference(current)
            for path in target.iterdir():
                if path.name in stale and path.is_file():
                    path.unlink()
            record = Path(staging) / manifest.name
            record.write_text(json.dumps(current), encoding="utf-8")
            record.replace(manifest)

    def _export_columns(self, results: Dict, output_dir: Path, inputs: AbstractSet[Path] = frozenset()):
        """Export validated per-column tables to a staging or flat output directory."""
        for col_name, col_results in results['columns'].items():
            safe_name = str(col_name).replace(' ', '_').replace('(', '').replace(')', '')
            
            # Export rainflow cycles
            if 'cycles' in col_results.get('rainflow', {}):
                cycles = col_results['rainflow']['cycles']
                if isinstance(cycles, pd.DataFrame):
                    csv_path = reserve_path(output_dir, f"rainflow_{safe_name}", ".csv", inputs)
                    col_results.setdefault('exports', {})['rainflow'] = str(csv_path)
                    cycles.to_csv(csv_path, index=False)
                    logger.info(f"Exported rainflow cycles: {csv_path}")
            
            # Export FFT spectrum
            if 'window_fft' in col_results.get('spectral', {}):
                spectrum = col_results['spectral']['window_fft']
                if isinstance(spectrum, pd.DataFrame):
                    csv_path = reserve_path(output_dir, f"fft_{safe_name}", ".csv", inputs)
                    col_results.setdefault('exports', {})['fft'] = str(csv_path)
                    spectrum.to_csv(csv_path, index=False)
                    logger.info(f"Exported FFT spectrum: {csv_path}")
            
            # Generate plots if configured. An incomplete analysis has no
            # valid result to draw, so it gets no plot.
            if (self.config.get('output', {}).get('plots', {}).get('enable', True)
                    and col_results.get('analysis_complete')):
                self._generate_plots(col_name, col_results, output_dir, inputs)
    
    def _generate_plots(self, col_name: str, col_results: Dict, output_dir: Path, inputs: AbstractSet[Path]):
        """Generate visualization plots for a column"""
        safe_name = str(col_name).replace(' ', '_').replace('(', '').replace(')', '')
        
        # Create figure with subplots
        fig, axes = plt.subplots(2, 2, figsize=(12, 10))
        fig.suptitle(f"Analysis: {col_name}", fontsize=14)
        
        # Rainflow histogram
        if 'histogram' in col_results.get('rainflow', {}):
            ax = axes[0, 0]
            histogram = col_results['rainflow']['histogram']
            if isinstance(histogram, pd.DataFrame) and len(histogram) > 0:
                centers = (histogram['range_min'] + histogram['range_max']) / 2
                ax.bar(centers, histogram['count'],
                      width=(histogram['range_max'] - histogram['range_min']).mean())
            ax.set_xlabel('Range')
            ax.set_ylabel('Count')
            ax.set_title('Rainflow Histogram')
            ax.grid(True, alpha=0.3)
        
        # FFT spectrum
        if 'window_fft' in col_results.get('spectral', {}):
            ax = axes[0, 1]
            spectrum = col_results['spectral']['window_fft']
            if isinstance(spectrum, pd.DataFrame) and len(spectrum) > 0:
                freq_limit = self.config.get('analysis', {}).get('fft', {}).get('frequency_limit', 10)
                mask = spectrum['frequency'] <= freq_limit
                ax.semilogy(spectrum.loc[mask, 'frequency'],
                          spectrum.loc[mask, 'power'])
            ax.set_xlabel('Frequency (Hz)')
            ax.set_ylabel('Power')
            ax.set_title('FFT Spectrum')
            ax.grid(True, alpha=0.3)
        
        # Rainflow matrix
        if 'cycles' in col_results.get('rainflow', {}):
            ax = axes[1, 0]
            cycles = col_results['rainflow']['cycles']
            if isinstance(cycles, pd.DataFrame) and len(cycles) > 0:
                scatter = ax.scatter(cycles['mean'], cycles['range'],
                                   c=cycles['count'], s=10, alpha=0.6, cmap='viridis')
                plt.colorbar(scatter, ax=ax)
            ax.set_xlabel('Mean')
            ax.set_ylabel('Range')
            ax.set_title('Rainflow Matrix')
            ax.grid(True, alpha=0.3)
        
        # Statistics summary
        ax = axes[1, 1]
        ax.axis('off')
        ax.text(0.1, 0.9, summary_text(col_results), transform=ax.transAxes,
               fontsize=10, verticalalignment='top', fontfamily='monospace')
        
        plt.tight_layout()
        
        # Save figure
        plot_path = reserve_path(output_dir, f"analysis_{safe_name}", ".png", inputs)
        col_results.setdefault('exports', {})['plot'] = str(plot_path)
        plt.savefig(plot_path, dpi=150, bbox_inches='tight')
        plt.close(fig)
        logger.info(f"Saved plot: {plot_path}")
    
    def _generate_summary(self, results: Dict, output_dir: Optional[Path], files: List[Path]):
        """Summarize analyzer results for requested paths in an optional output directory."""
        if not output_dir:
            return
            
        output_dir = Path(output_dir)
        output_dir.mkdir(parents=True, exist_ok=True)
        
        # Create summary DataFrame
        summary_data = []
        
        for file_path, file_results in results.items():
            for col_name, col_results in file_results.get('columns', {}).items():
                row = {
                    'file': Path(file_path).name,
                    'column': col_name,
                    'analysis_complete': file_results['analysis_complete'],
                    'mean': col_results.get('statistics', {}).get('mean'),
                    'std': col_results.get('statistics', {}).get('std'),
                    'max': col_results.get('statistics', {}).get('max'),
                    'min': col_results.get('statistics', {}).get('min'),
                    'cycles': col_results.get('rainflow', {}).get('statistics', {}).get('total_cycles'),
                    'max_range': col_results.get('rainflow', {}).get('statistics', {}).get('max_range')
                }
                
                # Add dominant frequency
                peaks = col_results.get('spectral', {}).get('peaks')
                if isinstance(peaks, pd.DataFrame) and len(peaks) > 0:
                    row['dominant_freq'] = peaks.iloc[0]['frequency']
                
                summary_data.append(row)
        
        columns = None if summary_data else ["file", "column", "analysis_complete"]
        summary_df = pd.DataFrame(summary_data, columns=columns)
        write_batch_report(output_dir / "batch_summary.csv", {p.resolve() for p in files},
                           summary_df.to_csv(index=False))
