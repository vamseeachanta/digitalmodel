# Fatigue Analysis Module

## Overview

The Fatigue Analysis Module provides comprehensive fatigue assessment capabilities for offshore structures, with a focus on strut foundations using reference seastate scaling methodology. It implements industry-standard algorithms including ASTM E1049 rainflow counting and S-N curve-based damage calculations using Miner's rule.

The module report [`docs/reports/modules/fatigue_apps/index.html`](../../../../docs/reports/modules/fatigue_apps/index.html) inventories the public load-scaling, conversion, rainflow and damage API, works one synthetic chain from reference tensions to Miner damage against hand calculations, and records the corrections to F2 (#6749) and F3 (#6750, corrected by #6854). Physical validation is `NOT_EVALUATED` there.

## Key Features

- **Reference Seastate Scaling**: Scale reference wind (10 m/s) and wave (Hs=0.5m) conditions to actual environmental conditions
- **Rainflow Counting**: ASTM E1049-compliant cycle counting algorithm
- **S-N Curve Analysis**: Multiple curve options (ABS, DNV) with bi-linear support
- **Configuration Weighting**: Support for multiple vessel configurations with operational time distribution
- **Tension-to-Stress Conversion**: Linear interpolation within a supplied lookup table (kN to MPa). The batch converters require an explicit table and refuse ranges outside it (#6749).
- **Comprehensive Visualization**: Automated dashboard generation with damage histograms, S-N curves, and configuration comparisons
- **CLI Interface**: Full-featured command-line interface for batch processing

## Installation

The module is part of the digitalmodel package. Ensure you have the required dependencies:

```bash
uv add numpy pandas matplotlib seaborn
```

## Quick Start

### Command Line Interface

```bash
# Run with sample data
python -m digitalmodel.structural.fatigue_apps --sample --stress-table table.csv

# Run with production data
python -m digitalmodel.structural.fatigue_apps --input-directory /path/to/data --stress-table table.csv

# Process specific configurations
python -m digitalmodel.structural.fatigue_apps --configs fsts_l015,fsts_l095 --stress-table table.csv

# Use different S-N curve
python -m digitalmodel.structural.fatigue_apps --sn-curve DNV_D_AIR --scf 1.2 --stress-table table.csv

# Preview without processing
python -m digitalmodel.structural.fatigue_apps --dry-run
```

### Python API

```python
from digitalmodel.structural.fatigue_apps import ReferenceSeaStateProcessor

# Initialize processor
processor = ReferenceSeaStateProcessor(
    data_path="/path/to/data",
    output_path="output",
    scf=1.0,
    design_life_years=20.0,
    stress_table_path="tension_stress.csv",  # required: no built-in table
)

# Load fatigue conditions
conditions = processor.load_fatigue_conditions("conditions.csv")

# Run analysis
processor.run_analysis(
    conditions=conditions,
    strut_nums=[1, 2, 3, 4, 5, 6, 7, 8],
    config_names=['fsts_l015', 'fsts_l095']
)
```

### Visualization

```python
from digitalmodel.structural.fatigue_apps import FatigueVisualizer

# Create visualizer
visualizer = FatigueVisualizer("output/visualizations")

# Generate S-N curve plot
sn_params = {
    'name': 'ABS E in Air',
    'log_a1': 12.017,
    'm1': 3.0,
    'log_a2': 15.362,
    'm2': 5.0,
    'threshold': 1e7
}
visualizer.plot_sn_curve(sn_params)

# Generate all standard visualizations
from digitalmodel.structural.fatigue_apps import generate_all_visualizations
generate_all_visualizations("output", "output/visualizations")
```

## Module Components

### 1. Rainflow Counter (`rainflow_counter.py`)

Implements ASTM E1049 rainflow counting algorithm for identifying stress/load cycles.

```python
from digitalmodel.structural.fatigue_apps import RainflowCounter

counter = RainflowCounter(gate_value=5.0)  # Filter small cycles
ranges, counts = counter.count_cycles(time_series_data)
```

### 2. Fatigue Damage Calculator (`fatigue_damage_calculator.py`)

Calculates fatigue damage using S-N curves and Miner's linear damage accumulation rule.

```python
import numpy as np
from digitalmodel.structural.fatigue_apps import FatigueDamageCalculator, SNCurveParameters

# Define S-N curve
sn_curve = SNCurveParameters(
    name="ABS E in Air",
    log_a1=12.017,
    m1=3.0,
    log_a2=15.362,
    m2=5.0,
    threshold=1e7
)

# Calculate damage
calculator = FatigueDamageCalculator(sn_curve=sn_curve, scf=1.0)
stress_ranges = np.array([100.0])  # MPa
cycle_counts = np.array([1.0])
damage = calculator.calculate_damage(stress_ranges, cycle_counts)  # about 9.62e-7
```

### 3. Reference Seastate Processor (`reference_seastate_processor.py`)

Main processing pipeline that orchestrates the complete fatigue analysis.

Key capabilities:
- Automatic data path detection (production vs sample)
- Configuration management with operational weights
- Reference seastate selection based on wind/wave parameters
- Batch processing for multiple struts and conditions
- Results aggregation and reporting

### 4. Visualizer (`visualizer.py`)

Comprehensive visualization suite for analysis results.

Generated plots include:
- S-N curves with data points overlay
- Damage distribution histograms
- Configuration comparison charts
- Fatigue life heatmaps
- Integrated analysis dashboard

## Data Structure

### Input Data Organization

```
data_path/
├── fsts_l015/                      # Configuration 1
│   ├── wind_000deg/                # Wind reference (10 m/s)
│   │   └── Strut[1-8].csv         # Strut tension data
│   └── wave_000deg_Hs050cm_Tp270cs/  # Wave reference (Hs=0.5m)
│       └── Strut[1-8].csv
├── fsts_l095/                      # Configuration 2
├── fsts_l015_125km3_l100_pb/      # Configuration 3 (Port Berthing)
└── fsts_l095_125km3_l000_pb/      # Configuration 4 (Port Berthing)
```

### Required CSV Formats

For reference conditions, named sea states and wind and wave histories, give
every record the same number of fields as the header. A trailing comma adds
a field. Quote text containing commas. Blank lines are ignored, and named
headers must be unique after trimming whitespace.

#### Wind and wave histories

Supply finite vessel-end effective tensions in kN and one seconds column named
`time`, `Time (s)`, `time [s]`, `Time s` or `time_s`. A leading row index is ignored
only when it has its own header cell, which may be blank.
The selected wind and wave samples must share at least two finite, strictly
increasing timestamps. Spacing may vary. A combined CSV keeps the original
timestamps, including a nonzero start. Annual damage uses the elapsed time
from the first selected sample to the last. If rainflow finds no ranges, the
condition is incomplete and cannot establish fatigue life.

For flat files such as `{config}_mwl_REF_WIND01_Strut2.csv` and
`{config}_mwl_REF_WAVE01_Strut2.csv`, supply one vessel-end tension column.
Use `Effective Vessel End (kN)`. The exact legacy names `Effective Vessel End`
and `Effective Tension at Vessel End` assume kN. The loader rejects competing
columns, unsupported labels and other units, regardless of column order.

#### Named sea states (`input/sea_states.csv`)

Each row needs all six physical columns shown below for fatigue conditions,
from `Wind Speed (m/s)` through `Occurrence (%)`. Supply finite numbers,
nonnegative wind speed and wave height, a positive period for nonzero waves
(otherwise nonnegative), and occurrence between 0 and 100 percent inclusive.
Named headers must be unique. `Sea_State_ID` and `Description` are optional.
An absent file selects demonstration states. The default sea-state batch
includes all rows. Explicit selections can cover part of a year.

If any selected case is missing or has no ranges, the named processor leaves
annual damage and life blank for that strut in the summary CSV and records the
count in `missing_contributions`. It withholds the configuration minimum and
critical strut. Complete struts and individual case results remain available.
A wholly incomplete batch produces no new strut summary and clears life
values in an existing one.

#### Fatigue Conditions (`fatigue_conditions.csv`)

The reference and strut readers also accept the header
`condition_id,wind_speed,wind_direction,hs,tp,wave_direction,occurrence_pct`.
Both formats require an integer identifier and finite numeric fields.
The readers trim surrounding whitespace before matching headings. Supply
each field once. For example, `occurrence_pct` and `Occurrence (%)` name the
same field. The reference processor checks CSV rows and directly supplied
conditions before scaling. Wind speed and wave height must be nonnegative.
Period must be positive for nonzero waves and otherwise nonnegative.
Directions must be finite and occurrence must be in [0, 100] percent.

```csv
Row,Wind Speed (m/s),Wind Dir (°),Hs (m),Tp (s),Wave Dir (°),Occurrence (%)
1,5.0,0,0.15,1.93,0,7.76
2,10.0,45,0.25,2.70,45,5.50
```

#### Configuration Weights (`configuration_weights.csv`)
```csv
Configuration,Weight (%)
fsts_l015,46.25
fsts_l095,46.25
fsts_l015_125km3_l100_pb,3.75
fsts_l095_125km3_l000_pb,3.75
```

#### Tension-to-Stress Conversion (`table.csv`)

Supply a project table with at least two finite, non-negative rows and strictly increasing tension.
The batch converters reject ranges outside the table. The following values are synthetic.

```csv
Tension Range (kN),Stress Range (Mpa)
0,0
500,125
1000,250
2000,500
```

## Vessel Configurations

The module supports 4 default vessel configurations:

1. **fsts_l015**: FSTs Light (15% loaded) - 46.25% operational time
2. **fsts_l095**: FSTs Full (95% loaded) - 46.25% operational time
3. **fsts_l015_125km3_l100_pb**: FSTs Light + LNGC Full (Port Berthing) - 3.75%
4. **fsts_l095_125km3_l000_pb**: FSTs Full + LNGC Light (Port Berthing) - 3.75%

## S-N Curves Available

- **ABS_E_AIR**: ABS E curve in air, ABS Guide for Fatigue Assessment of Offshore Structures (June 2020) Table 1 (A = 1.04e12, C = 2.30e15, knee at 10^7 cycles)
- **ABS_F_AIR**: ABS F curve in air, same table (A = 6.30e11, C = 9.97e14, knee at 10^7 cycles)
- **ABS_E_CP** and **ABS_F_CP**: ABS E and F curves in seawater with cathodic protection, same guide, Table 2 (knee at 1.01e6 cycles)
- **DNV_D_AIR**: DNV D curve in air, DNV-RP-C203 (October 2011) Table 2-1
- **DNV_C_SEAWATER**: DNV C curve in seawater with cathodic protection, DNV-RP-C203 (October 2011) Table 2-2 (knee at 10^6 cycles, m2 = 5 below it)

## Scaling Methodology

### Wind Scaling
```
Scaled_Wind_Tension = Reference_Wind_Tension × (V/10)²
```
Where V is the actual wind speed in m/s.

### Wave Scaling
```
Scaled_Wave_Tension = Reference_Wave_Tension × (Hs/0.5)
```
Where Hs is the actual significant wave height in meters.

### Combined Loading
```
Effective_Tension = Scaled_Wind_Tension + Scaled_Wave_Tension
```

## Output Files

### Analysis Results

- `fatigue_analysis_results.csv`: Detailed results for each strut/condition/configuration (command line and Python API)
- `analysis_summary.json`: Configuration summaries and overall fatigue life (Python API `ReferenceSeaStateProcessor.save_results` only)
- `fatigue_analysis_report.md`: Markdown-formatted report (Python API only)
- `configuration_summary.json`: Configuration summary from the command line or `integrated_processor.main`

### Visualizations

- `sn_curve.png`: S-N curve with analysis points
- `config_comparison.png`: Multi-panel configuration comparison
- `damage_histogram_*.png`: Damage distribution for each configuration
- `fatigue_dashboard.png`: Comprehensive analysis dashboard

## Performance Considerations

- **Sample Mode**: Use `--sample --timesteps 1000` for quick testing
- **Parallel Processing**: Use `--parallel N` to process multiple struts concurrently
- **Memory Usage**: Large datasets may require chunked processing
- **Typical Runtime**: 
  - Sample data (1000 timesteps): < 1 second per configuration
  - Full production (200,000 timesteps): ~1 minute per configuration

## Testing

Run the test suite:

```bash
# Run all fatigue analysis tests
pytest tests/structural/fatigue_apps/ tests/structural/fatigue_analysis/ -v

# Run specific test file
pytest tests/structural/fatigue_analysis/test_rainflow_counter.py -v

# With coverage
pytest tests/structural/fatigue_apps/ --cov=digitalmodel.structural.fatigue_apps
```

## Known Issues

- Fatigue life calculations may show very low values with uncalibrated data
- Annual damage scaling requires verification with production data
- Some test expectations need adjustment for actual algorithm behavior

## References

- ASTM E1049-85: Standard Practices for Cycle Counting in Fatigue Analysis
- DNV-RP-C203: Fatigue Design of Offshore Steel Structures
- ABS Guide for Fatigue Assessment of Offshore Structures

## Contributing

When contributing to this module:

1. Follow the existing code style and patterns
2. Add unit tests for new functionality
3. Update documentation for API changes
4. Run the test suite before submitting changes
5. Generate sample visualizations to verify output

## License

See the main repository LICENSE file for details.

## Support

For issues or questions:
- Create an issue in the repository
- Refer to the specification documents in `specs/modules/fatigue-analysis/`
- Check the task summary for current development status

## Continual improvement

Keep the reference and integrated readers under the same regression tests
as new history export formats are added.
