"""
OrcaFlex Time Trace Processor

Integrates OrcaFlex simulation outputs with signal analysis module
for automated fatigue and spectral analysis.
"""

from dataclasses import dataclass, field
from typing import Dict, List, Optional, Union, Any
from pathlib import Path
import pandas as pd
import numpy as np
import logging
from concurrent.futures import ProcessPoolExecutor
from functools import partial

from digitalmodel.fatigue import c203_sn_tables as c203
from digitalmodel.solvers.orcaflex.run_state import check_simulation

# Configure logging
logger = logging.getLogger(__name__)

HOURS_PER_YEAR = 365.25 * 24.0
# Factor from the stated unit of the trace to the MPa of the S-N curves.
STRESS_TO_MPA = {'MPa': 1.0, 'kPa': 1e-3, 'Pa': 1e-6}
# Strength in MPa that each mean stress correction divides by.
MEAN_STRESS_STRENGTH = {
    'goodman': 'ultimate_strength',
    'gerber': 'ultimate_strength',
    'soderberg': 'yield_strength',
}


def _sn_parameters(sn_class: str, environment: str) -> Dict:
    """DNV-RP-C203 (October 2011) two-slope curve, stress range in MPa.

    Table 2-1 in air, Table 2-2 in seawater with cathodic protection.
    """
    if sn_class not in c203.BILINEAR:
        raise ValueError(
            f"fatigue_analysis.sn_class {sn_class!r} is not in DNV-RP-C203 "
            f"Table 2-1; use one of {list(c203.CLASSES)}"
        )
    row = c203.BILINEAR[sn_class]
    if environment == 'air':
        log_a1, knee, table = row.log_a1_air, c203.N_KNEE_AIR, '2-1'
    elif environment == 'seawater_cp':
        log_a1, knee, table = row.log_a1_cp, c203.N_KNEE_SEAWATER_CP, '2-2'
    else:
        raise ValueError(
            f"fatigue_analysis.environment must be 'air' or 'seawater_cp', "
            f"got {environment!r}"
        )
    return {
        'type': 'bilinear',
        'A1': 10.0 ** log_a1, 'm1': row.m1,
        'A2': 10.0 ** row.log_a2, 'm2': row.m2,
        'N_transition': knee,
        'source': f'DNV-RP-C203 (October 2011) Table {table}, class {sn_class}',
    }


def _positive(name: str, value: Any) -> float:
    if (
        isinstance(value, bool)
        or not isinstance(value, (int, float))
        or not 0.0 < value < float('inf')
    ):
        raise ValueError(f"fatigue_analysis.{name} must be a positive number, got {value!r}")
    return float(value)


@dataclass
class TimeTraceConfig:
    """Configuration for time trace processing"""
    # Source configuration
    source_type: str = 'orcaflex'  # 'orcaflex', 'csv', 'hdf5'
    file_path: Optional[Path] = None
    model: Optional[Any] = None  # OrcaFlex model object
    
    # Time trace selection
    objects: List[str] = field(default_factory=list)
    variables: List[str] = field(default_factory=list)
    time_range: Optional[tuple] = None
    
    # Processing options
    preprocessing: Dict = field(default_factory=dict)
    fatigue_analysis: Dict = field(default_factory=dict)
    spectral_analysis: Dict = field(default_factory=dict)
    
    # Output configuration
    output_dir: Path = field(default=Path('./results'))
    save_intermediate: bool = False
    generate_report: bool = True
    
    # Performance options
    parallel_processing: bool = True
    n_workers: int = 4
    chunk_size: Optional[int] = None  # For memory-efficient processing


class OrcaFlexTimeTraceProcessor:
    """
    Main processor for OrcaFlex time trace analysis
    Bridges OrcaFlex outputs with signal analysis module
    """
    
    def __init__(self, config: TimeTraceConfig):
        self.config = config
        self.results = {}
        self._setup_output_directory()
        
    def _setup_output_directory(self):
        """Create output directory if it doesn't exist"""
        self.config.output_dir.mkdir(parents=True, exist_ok=True)
        
    def process(self) -> Dict:
        """
        Main processing pipeline
        
        Returns:
            Dictionary containing analysis results
        """
        logger.info(f"Starting time trace processing from {self.config.source_type}")
        
        try:
            # Step 1: Load time traces
            time_traces = self._load_time_traces()
            logger.info(f"Loaded {len(time_traces.columns)-1} time traces")
            
            # Step 2: Preprocess signals
            if self.config.preprocessing:
                time_traces = self._preprocess_signals(time_traces)
                logger.info("Preprocessing completed")
            
            # Step 3: Perform analyses
            results = {}
            
            if self.config.fatigue_analysis:
                logger.info("Performing fatigue analysis...")
                results['fatigue'] = self._perform_fatigue_analysis(time_traces)
                
            if self.config.spectral_analysis:
                logger.info("Performing spectral analysis...")
                results['spectral'] = self._perform_spectral_analysis(time_traces)
            
            # Step 4: Save results
            if self.config.save_intermediate:
                self._save_intermediate_results(results)
            
            # Step 5: Generate reports
            if self.config.generate_report:
                self._generate_reports(results)
                
            logger.info("Processing completed successfully")
            return results
            
        except Exception as e:
            logger.error(f"Processing failed: {str(e)}")
            raise
    
    def _load_time_traces(self) -> pd.DataFrame:
        """
        Load time traces from specified source
        
        Returns:
            DataFrame with time traces
        """
        if self.config.source_type == 'orcaflex':
            return self._load_from_orcaflex()
        elif self.config.source_type == 'csv':
            return self._load_from_csv()
        elif self.config.source_type == 'hdf5':
            return self._load_from_hdf5()
        else:
            raise ValueError(f"Unknown source type: {self.config.source_type}")
    
    def _load_from_orcaflex(self) -> pd.DataFrame:
        """Load time traces directly from OrcaFlex model"""
        try:
            import OrcFxAPI
        except ImportError:
            raise ImportError("OrcFxAPI not available. Please install OrcaFlex Python API")
        
        # Load model if file path provided
        if self.config.file_path:
            model = OrcFxAPI.Model(str(self.config.file_path))
        elif self.config.model:
            model = self.config.model
        else:
            raise ValueError("Either file_path or model must be provided")
        
        # Ensure model is simulated
        if model.state != OrcFxAPI.ModelState.InSimulation:
            logger.info("Running simulation...")
            model.RunSimulation()
            # #3838: RunSimulation returns success for a diverged run; traces
            # extracted from one are not a result.
            check_simulation(model, context=str(self.config.file_path))
        
        # Extract time traces
        time_traces = {'Time': model.GetTimeHistory('Time')}
        
        for obj_name in self.config.objects:
            try:
                obj = model[obj_name]
                for var_name in self.config.variables:
                    column_name = f"{obj_name}.{var_name}"
                    time_traces[column_name] = obj.TimeHistory(var_name)
                    logger.debug(f"Loaded {column_name}")
            except Exception as e:
                raise RuntimeError(
                    f"Could not load the requested trace {obj_name}.{var_name}"
                ) from e
        
        df = pd.DataFrame(time_traces)
        
        # Apply time range if specified
        if self.config.time_range:
            start, end = self.config.time_range
            df = df[(df['Time'] >= start) & (df['Time'] <= end)]
        
        return df
    
    def _load_from_csv(self) -> pd.DataFrame:
        """Load time traces from CSV file"""
        if not self.config.file_path:
            raise ValueError("file_path must be provided for CSV source")
        
        df = pd.read_csv(self.config.file_path)
        
        # Apply time range if specified
        if self.config.time_range and 'Time' in df.columns:
            start, end = self.config.time_range
            df = df[(df['Time'] >= start) & (df['Time'] <= end)]
        
        return df
    
    def _load_from_hdf5(self) -> pd.DataFrame:
        """Load time traces from HDF5 file"""
        if not self.config.file_path:
            raise ValueError("file_path must be provided for HDF5 source")
        
        with pd.HDFStore(self.config.file_path, 'r') as store:
            df = store['time_traces']
        
        # Apply time range if specified
        if self.config.time_range and 'Time' in df.columns:
            start, end = self.config.time_range
            df = df[(df['Time'] >= start) & (df['Time'] <= end)]
        
        return df
    
    def _preprocess_signals(self, traces: pd.DataFrame) -> pd.DataFrame:
        """
        Apply preprocessing to signals
        
        Args:
            traces: DataFrame with time traces
            
        Returns:
            Preprocessed DataFrame
        """
        from digitalmodel.signal_processing.signal_analysis import TimeSeriesProcessor
        
        processor = TimeSeriesProcessor()
        processed = traces.copy()
        
        for column in processed.columns:
            if column == 'Time':
                continue
            
            signal = processed[column].values
            
            # Apply preprocessing steps
            if self.config.preprocessing.get('remove_outliers'):
                signal = processor.remove_outliers(
                    signal, 
                    method=self.config.preprocessing.get('outlier_method', 'zscore'),
                    threshold=self.config.preprocessing.get('outlier_threshold', 3)
                )
            
            if self.config.preprocessing.get('detrend'):
                signal = processor.detrend(
                    signal,
                    method=self.config.preprocessing.get('detrend_method', 'linear')
                )
            
            if self.config.preprocessing.get('smooth'):
                signal = processor.smooth(
                    signal,
                    method=self.config.preprocessing.get('smooth_method', 'savgol'),
                    **self.config.preprocessing.get('smooth_params', {})
                )
            
            processed[column] = signal
        
        return processed
    
    def _perform_fatigue_analysis(self, traces: pd.DataFrame) -> Dict:
        """
        Perform fatigue analysis on stress time traces.

        The damage D of one history of duration T hours is scaled to time:

            damage_per_hour    = D / T
            damage_design_life = D / T * 8766 h/year * design life
            life_years         = 1 / (D / T * 8766)

        This assumes that the history repeats for the whole life. Weight the
        results by sea-state occurrence where it does not. No design fatigue
        factor or thickness correction is applied.

        Entries of ``config.fatigue_analysis``:

        - ``stress_unit`` (required): ``MPa``, ``kPa`` or ``Pa``. OrcaFlex gives
          kPa in the SI unit system. A tension trace cannot be used: the curves
          take a stress range in MPa.
        - ``environment`` (required): ``air`` or ``seawater_cp``.
        - ``sn_class``: DNV-RP-C203 (October 2011) class, default ``F``.
          ``sn_standard`` other than ``DNV`` is refused: the API and BS values
          in ``signal_analysis.fatigue.curves`` have no confirmed source.
        - ``scf``: default 1.0. ``design_life_years``: default 25.
        - ``mean_stress_correction``: ``goodman``, ``gerber`` or ``soderberg``,
          with ``ultimate_strength`` or ``yield_strength`` in MPa. Not allowed
          with detrended traces, which have lost their mean.

        Args:
            traces: DataFrame with a ``Time`` column in seconds and one column
                per trace

        Returns:
            Dictionary with one result per trace

        Raises:
            ValueError: an input is missing or cannot be used.
            RuntimeError: a trace failed; the message names every failed trace.
        """
        cfg = self.config.fatigue_analysis
        unit = cfg.get('stress_unit')
        if unit not in STRESS_TO_MPA:
            raise ValueError(
                f"fatigue_analysis.stress_unit must be one of {list(STRESS_TO_MPA)}, "
                f"got {unit!r}; the S-N curves take a stress range in MPa"
            )
        standard = cfg.get('sn_standard', 'DNV')
        if str(standard).upper() != 'DNV':
            raise ValueError(
                f"fatigue_analysis.sn_standard {standard!r} is refused: its curve "
                "constants have no confirmed source. Use DNV"
            )
        sn_params = _sn_parameters(cfg.get('sn_class', 'F'), cfg.get('environment'))
        scf = _positive('scf', cfg.get('scf', 1.0))
        design_life_years = _positive('design_life_years', cfg.get('design_life_years', 25))
        correction = cfg.get('mean_stress_correction')
        if correction is not None:
            if correction not in MEAN_STRESS_STRENGTH:
                raise ValueError(
                    f"fatigue_analysis.mean_stress_correction must be one of "
                    f"{list(MEAN_STRESS_STRENGTH)}, got {correction!r}"
                )
            if self.config.preprocessing.get('detrend'):
                raise ValueError(
                    "mean_stress_correction needs the mean stress, which "
                    "preprocessing.detrend removes"
                )
            strength = MEAN_STRESS_STRENGTH[correction]
            sn_params[strength] = _positive(strength, cfg.get(strength))

        hours = self._duration_hours(traces)
        columns = [c for c in traces.columns if c != 'Time']
        if not columns:
            raise ValueError("No stress trace to analyse")
        jobs = {
            column: (
                traces[column].to_numpy(dtype=float) * STRESS_TO_MPA[unit],
                column, scf, sn_params, correction, design_life_years, hours,
            )
            for column in columns
        }
        if self.config.parallel_processing and len(columns) > 1:
            return self._parallel_fatigue_analysis(jobs)
        return self._collect({c: partial(self._analyze_single_trace, *a) for c, a in jobs.items()})

    @staticmethod
    def _duration_hours(traces: pd.DataFrame) -> float:
        """Length of the history in hours, from its ``Time`` column in seconds."""
        if 'Time' not in traces.columns:
            raise ValueError(
                "Fatigue damage needs a 'Time' column in seconds: without the "
                "length of the history it cannot be scaled to the design life"
            )
        time = traces['Time'].to_numpy(dtype=float)
        if len(time) < 2 or not np.isfinite(time).all() or not (np.diff(time) > 0).all():
            raise ValueError("'Time' must hold at least two finite, increasing values")
        return float(time[-1] - time[0]) / 3600.0

    @staticmethod
    def _collect(calls: Dict) -> Dict:
        """Run every call; raise one error that names all failed traces."""
        results, failed = {}, {}
        for column, call in calls.items():
            try:
                results[column] = call()
            except Exception as e:
                failed[column] = e
        if failed:
            detail = '; '.join(f"{name}: {error}" for name, error in failed.items())
            raise RuntimeError(
                f"Fatigue analysis failed for {len(failed)} of {len(calls)} traces: {detail}"
            ) from next(iter(failed.values()))
        return results

    def _perform_spectral_analysis(self, traces: pd.DataFrame) -> Dict:
        """
        Perform spectral analysis on time traces
        
        Args:
            traces: DataFrame with time traces
            
        Returns:
            Dictionary with spectral analysis results
        """
        from digitalmodel.signal_processing.signal_analysis import SpectralAnalyzer
        
        results = {}
        
        # Get spectral parameters
        method = self.config.spectral_analysis.get('method', 'welch')
        window = self.config.spectral_analysis.get('window', 'hann')
        nperseg = self.config.spectral_analysis.get('nperseg', 256)
        n_peaks = self.config.spectral_analysis.get('n_peaks', 5)
        
        # Calculate sampling rate
        fs = self._get_sampling_rate(traces)
        
        # Initialize analyzer
        analyzer = SpectralAnalyzer(sampling_rate=fs, method=method)
        
        # Process each time trace
        for column in traces.columns:
            if column == 'Time':
                continue
            
            logger.debug(f"Spectral analysis of {column}")
            
            signal = traces[column].values
            
            # Compute spectrum
            if method == 'welch':
                spectrum = analyzer.compute_spectrum(
                    signal,
                    nperseg=nperseg,
                    window=window
                )
            elif method == 'window_averaged':
                spectrum = analyzer.window_averaged_fft(
                    signal,
                    window_size=nperseg,
                    window_function=window
                )
            else:
                spectrum = analyzer.compute_spectrum(signal)
            
            # Find peaks
            peaks = analyzer.find_peaks(spectrum, n_peaks=n_peaks)
            
            # Store results
            results[column] = {
                'spectrum': spectrum,
                'peaks': peaks,
                'dominant_frequency': peaks.iloc[0]['frequency'] if len(peaks) > 0 else None,
                'dominant_period': 1.0 / peaks.iloc[0]['frequency'] if len(peaks) > 0 and peaks.iloc[0]['frequency'] > 0 else None,
                'total_power': spectrum['power'].sum(),
                'parameters': {
                    'method': method,
                    'window': window,
                    'nperseg': nperseg,
                    'sampling_rate': fs
                }
            }
        
        return results
    
    def _get_sampling_rate(self, traces: pd.DataFrame) -> float:
        """Calculate sampling rate from time trace"""
        if 'Time' in traces.columns:
            dt = traces['Time'].iloc[1] - traces['Time'].iloc[0]
            return 1.0 / dt
        else:
            # Assume 1 Hz if no time column
            return 1.0
    
    def _parallel_fatigue_analysis(self, jobs: Dict) -> Dict:
        """Run `_analyze_single_trace` in worker processes, one per trace."""
        with ProcessPoolExecutor(max_workers=self.config.n_workers) as executor:
            futures = {
                column: executor.submit(self._analyze_single_trace, *args)
                for column, args in jobs.items()
            }
            return self._collect({c: future.result for c, future in futures.items()})

    @staticmethod
    def _analyze_single_trace(stress, name, scf, sn_params,
                             mean_stress_correction, design_life_years, hours):
        """Fatigue damage of one trace in MPa that lasts ``hours`` hours.

        See `_perform_fatigue_analysis` for the scaling.
        """
        from digitalmodel.signal_processing.signal_analysis import RainflowCounter
        from digitalmodel.signal_processing.signal_analysis.fatigue import FatigueDamageCalculator

        stress = np.asarray(stress, dtype=float)
        if not np.isfinite(stress).all():
            raise ValueError(f"trace {name} holds a missing or infinite value")

        counter = RainflowCounter(method='astm')
        if np.ptp(stress) == 0.0:
            # A constant stress has no cycle.
            cycles = pd.DataFrame(columns=['range', 'mean', 'count'], dtype=float)
            stats = {'total_cycles': 0.0, 'max_range': 0.0}
            damage = 0.0
        else:
            cycles = counter.count_cycles(stress * scf, extract_info=True)
            stats = counter.get_statistics(cycles)
            damage = FatigueDamageCalculator(method='miners').calculate_damage(
                cycles, sn_params, mean_stress_correction=mean_stress_correction
            )['total_damage']

        damage_per_hour = damage / hours
        damage_per_year = damage_per_hour * HOURS_PER_YEAR
        return {
            'cycles': cycles,
            'damage_history': damage,
            'duration_hours': hours,
            'damage_per_hour': damage_per_hour,
            'damage_per_year': damage_per_year,
            'damage_design_life': damage_per_year * design_life_years,
            'life_years': 1.0 / damage_per_year if damage > 0 else float('inf'),
            'statistics': stats,
            'parameters': {
                'sn_curve': sn_params['source'],
                'stress_range_unit': 'MPa',
                'scf': scf,
                'mean_stress_correction': mean_stress_correction,
                'design_life_years': design_life_years,
                'basis': 'history repeated for the whole life; no design fatigue factor',
            },
        }

    def _save_intermediate_results(self, results: Dict):
        """Save intermediate results to files"""
        import json
        
        # Save summary to JSON
        summary_path = self.config.output_dir / 'analysis_summary.json'
        
        # Convert non-serializable objects
        summary = {}
        for analysis_type, analysis_results in results.items():
            summary[analysis_type] = {}
            for trace_name, trace_results in analysis_results.items():
                summary[analysis_type][trace_name] = {
                    k: v for k, v in trace_results.items()
                    if not isinstance(v, (pd.DataFrame, np.ndarray))
                }
        
        with open(summary_path, 'w') as f:
            json.dump(summary, f, indent=2, default=str)
        
        # Save detailed results to HDF5
        if any('cycles' in r for r in results.get('fatigue', {}).values()):
            hdf_path = self.config.output_dir / 'detailed_results.h5'
            with pd.HDFStore(hdf_path, 'w') as store:
                for trace_name, trace_results in results.get('fatigue', {}).items():
                    if 'cycles' in trace_results:
                        store[f'cycles/{trace_name}'] = trace_results['cycles']
        
        logger.info(f"Intermediate results saved to {self.config.output_dir}")
    
    def _generate_reports(self, results: Dict):
        """Generate analysis reports"""
        # Create summary DataFrame
        summary_data = []
        
        for trace_name in results.get('fatigue', {}).keys():
            row = {'trace': trace_name}
            
            # Add fatigue results
            if 'fatigue' in results and trace_name in results['fatigue']:
                fatigue = results['fatigue'][trace_name]
                row['damage_per_year'] = fatigue['damage_per_year']
                row['damage_design_life'] = fatigue['damage_design_life']
                row['life_years'] = fatigue['life_years']
                row['max_range'] = fatigue['statistics']['max_range']
                row['total_cycles'] = fatigue['statistics']['total_cycles']
            
            # Add spectral results
            if 'spectral' in results and trace_name in results['spectral']:
                spectral = results['spectral'][trace_name]
                row['dominant_frequency'] = spectral['dominant_frequency']
                row['dominant_period'] = spectral['dominant_period']
                row['total_power'] = spectral['total_power']
            
            summary_data.append(row)
        
        summary_df = pd.DataFrame(summary_data)
        
        # Save to Excel
        excel_path = self.config.output_dir / 'analysis_report.xlsx'
        with pd.ExcelWriter(excel_path, engine='openpyxl') as writer:
            summary_df.to_excel(writer, sheet_name='Summary', index=False)
            
            # Add detailed sheets if needed
            if 'fatigue' in results:
                fatigue_df = pd.DataFrame([
                    {
                        'trace': k,
                        **v['statistics'],
                        'damage_per_hour': v['damage_per_hour'],
                        'life_years': v['life_years']
                    }
                    for k, v in results['fatigue'].items()
                ])
                fatigue_df.to_excel(writer, sheet_name='Fatigue Details', index=False)
        
        logger.info(f"Report generated: {excel_path}")
        
        return summary_df


def create_default_config(
    file_path: Path,
    objects: List[str],
    variables: List[str],
    output_dir: Path = Path('./results')
) -> TimeTraceConfig:
    """
    Create default configuration for common analysis

    ``fatigue_analysis`` still needs ``stress_unit`` and ``environment`` from
    the caller. Outliers are kept, because removing a peak lowers the damage.
    
    Args:
        file_path: Path to OrcaFlex file
        objects: List of object names
        variables: List of variable names
        output_dir: Output directory
        
    Returns:
        TimeTraceConfig with sensible defaults
    """
    return TimeTraceConfig(
        source_type='orcaflex',
        file_path=file_path,
        objects=objects,
        variables=variables,
        preprocessing={
            'detrend': True,
            'detrend_method': 'linear'
        },
        fatigue_analysis={
            'sn_standard': 'DNV',
            'sn_class': 'F',
            'scf': 1.0,
            'design_life_years': 25
        },
        spectral_analysis={
            'method': 'welch',
            'window': 'hann',
            'nperseg': 512,
            'n_peaks': 5
        },
        output_dir=output_dir,
        save_intermediate=True,
        generate_report=True,
        parallel_processing=True,
        n_workers=4
    )
