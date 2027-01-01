# Load Scaling Module - Complete Documentation

## Overview

The processor combines aligned wind and wave tension histories in kN for each
fatigue case. The formulas below assume quadratic wind scaling, linear wave
scaling and superposition. The reference values of 10 m/s and 0.5 m are
synthetic examples. The processor reads the actual values from the metadata.

## Mathematical Foundation

### Scaling Formulas

#### Wind Load Scaling
The wind load scaling follows a quadratic relationship with wind speed:

```
F_wind_scaled = F_wind_ref × (V_target / V_ref)²

Where:
- F_wind_scaled = Scaled wind load
- F_wind_ref = Reference wind load at 10 m/s
- V_target = Target wind speed (m/s)
- V_ref = Reference wind speed (10 m/s)
```

**Physical Basis**: Wind force is proportional to dynamic pressure, which varies with velocity squared (F ∝ ½ρV²)

#### Wave Load Scaling
The wave load scaling follows a linear relationship with significant wave height:

```
F_wave_scaled = F_wave_ref × (Hs_target / Hs_ref)

Where:
- F_wave_scaled = Scaled wave load
- F_wave_ref = Reference wave load at Hs = 0.5 m
- Hs_target = Target significant wave height (m)
- Hs_ref = Reference wave height (0.5 m)
```

**Physical Basis**: Wave forces are approximately proportional to wave height for small amplitude waves

#### Combined Loading
The total effective tension is obtained by superposition:

```
F_total = F_wind_scaled + F_wave_scaled
```

## Input File Specifications

### 1. Reference Seastates Definition (`reference_seastates.csv`)

Each `env reference` identifies one history per configuration and strut.
Use an ID containing `wind` or `wave`. Wind rows supply `Vw [m/s]` and
`Wind Dir [deg]`. Wave rows supply `Hs [m]`, `Tp [s]` and `Wave Dir [deg]`.
Use positive reference speeds, heights and periods. The selected row
supplies the divisor for its scaling factor.

### 2. Fatigue Conditions (`fatigue_conditions.csv`)

Each row defines a case in file order. Use `Wind Speed (m/s)`, `Wind Dir (deg)`,
`Hs (m)`, `Tp (s)`, `Wave Dir (deg)` and `Occurrence (%)`. Target speed and
height may be zero. Peak period must be positive. Directions may be signed.

### 3. Time Series Data

Use one CSV named `{config}_mwl_{env_ref}_Strut{strut}.csv` for each reference
history. The configuration and reference IDs are nonblank filename components.
The strut number is a positive integer.

- **Tension** comes from the configured `tension_column` or a recognized fallback
  such as `Effective Tension (kN)`. Use finite signed samples. Mark N, kN or MN
  as a separate token, including inside parentheses, brackets or a name such
  as `Tension_MN_at_Vessel_End`. The reader converts to kN before scaling.
  Only `Tension`, `Effective Tension`, `EffectiveTension`, `Tension at Vessel End`
  and `Effective Tension at Vessel End` may omit the kN label. This unit check
  ignores case and treats underscores as spaces in those names. Other channels
  need an explicit unit. Conflicting markings, compound units such as N/m and
  labels such as `tension_t`, `max_tension_te`, `Tension_Te`, `Tension_lbf` and
  `Tension_klbf` cause an error. The tension header must appear once; a
  repeated header causes an error instead of selecting the first channel.
- **Time** is optional. Use a single column named `Time`, `Time (s)`, `Time [s]`,
  `time_s`, `t_s` or `Seconds`, ignoring case. Samples must be finite, strictly increasing
  seconds. Multiple time columns, missing samples and any other header that
  names time or seconds, such as `t_ms`, `SimulationTime`, `DateTime` or
  `Elapsed sec`, cause an error. Only a history without a time column uses
  the grid starting at zero with the configured step.

## Output Files

The bundled writer saves each case under `output.base_folder` in
`tension_data/{config}_FC{nnn}_Strut{strut}_tension.csv`. Each row pairs
`Time (s)` with `Scaled Tension (kN)` by position. The writer checks the
filename without regard to case before adding metadata or writing the CSV.
Within a run, a second configuration differing only in capitalization cannot
replace an existing history for the same fatigue case and strut.

The reader expects exactly these two columns in this order. It rejects an
inferred index, extra fields, blank rows and missing values. The number of
finite pairs must match the mapping and the times must increase strictly.

`metadata/file_metadata_mapping.csv` links each filename and sample count to
a row in `metadata/metadata_lookup.csv`. The reader rejects repeated case keys
and filenames that match after case folding, even on a case-sensitive filesystem.
Each lookup row has exactly the fields `metadata_id`, `wind_factor`,
`wave_factor`, `wind_reference` and `wave_reference`; an extra or missing
field causes an error instead of shifting the factors. The references are
nonblank and the factors finite and nonnegative. When summaries are enabled,
`scaling_factors_applied.csv` also lists the reference matches for each case.

## Usage Examples

### 1. Basic Usage

```python
from digitalmodel.structural.fatigue_apps.load_scaling import LoadScalingProcessor

# The YAML configuration names the reference seastates, fatigue conditions
# and output directory
processor = LoadScalingProcessor("config.yml")

# Load inputs, scale every case and save the outputs
processor.run()
```

### 2. Command Line Interface

`cli_load_scaling.py` is not wired to a load scaling processor (#6509). Only
`--dry-run` works; every other run exits with code 2. Run the module with a
YAML configuration instead:

```bash
python -m digitalmodel.structural.fatigue_apps.load_scaling config.yml
```

### 3. Running the Example

```bash
# Run the complete example with sample data
python examples/load_scaling_runner.py

# Run validation tests
python test_load_scaling.py
```

## Validation and Quality Checks

### 1. Scaling Factor Validation

Each selected reference ID must identify one metadata row. The processor
clips the wind and wave factors to the configured nonnegative limits.

### 2. Time Series Validation

Both histories must be nonempty and have the same sample count. Corresponding
times must agree within 1 ns, including when only one history supplies times
and the other uses the grid. The processor keeps the wind times when available,
then the wave times, then the grid. It does not interpolate or fill missing rows.

### 3. Test Suite

Run the comprehensive test suite to validate calculations:

```bash
python test_load_scaling.py
```

Tests include:
- Wind scaling formula (quadratic)
- Wave scaling formula (linear)
- Load combination (superposition)
- Edge cases (zero values, extreme values)
- File generation and format

## Configuration Options

### Processing Parameters

| Parameter | Default | Description |
|-----------|---------|-------------|
| base_wind_speed | 10.0 m/s | Reference wind speed |
| base_hs | 0.5 m | Reference wave height |
| `processing.time_series.time_step_seconds` | 0.1 s | Finite positive step for histories without timestamps |
| duration | 200 s | Time series duration |

### CLI Options

| Option | Description |
|--------|-------------|
| `--validate` | Validate inputs before processing |
| `--verbose` | Enable detailed logging |
| `--dry-run` | Show what would be done without executing |
| `--no-save` | Process without saving individual files |
| `--parallel N` | Use N workers for parallel processing |

## Performance Considerations

### Memory Usage

- Each time series: ~16 KB (2000 points × 8 bytes)
- Per condition-strut: ~100 KB including intermediate data
- Total for 81 conditions × 8 struts: ~65 MB

### Processing Time

- Single condition-strut: ~0.1 seconds
- Full configuration (81 × 8): ~1 minute (sequential)
- With parallel processing (4 workers): ~15 seconds

### Optimization Tips

1. **Use parallel processing** for multiple configurations
2. **Pre-calculate scaling factors** (done automatically)
3. **Batch process** similar conditions together
4. **Use binary format** (NPZ) for large datasets

## Troubleshooting

### Common Issues

1. **Missing Reference Data**
   - Error: "Reference file not found"
   - Solution: Ensure all reference seastates have corresponding time series files

2. **Occurrence Sum ≠ 100%**
   - Warning: "Occurrence sum: 95.5% (should be 100%)"
   - Solution: Adjust occurrence percentages to sum to 100%

3. **Memory Issues with Large Datasets**
   - Error: "MemoryError"
   - Solution: Process in batches or reduce time series length

### Debug Mode

Enable verbose logging for detailed troubleshooting:

```bash
python -m digitalmodel.structural.fatigue_apps.load_scaling config.yml --verbose
```

This will show:
- Detailed processing steps
- Intermediate calculations
- File I/O operations
- Timing information

## Integration with Pipeline

The load scaling module outputs are designed to feed directly into the next stage (Rainflow Counting):

```python
# Output from Load Scaling, with output.base_folder = "output/scaled_loads":
# the bundled writer puts one CSV per case in tension_data/,
# named {config}_FC{nnn}_Strut{n}_tension.csv

# Input to Rainflow Counting
from digitalmodel.structural.fatigue_apps.rainflow_counting import RainflowCounter

counter = RainflowCounter()
counter.process_batch("output/scaled_loads/tension_data", pattern="*_tension.csv")
```

The default pattern `*.npz` finds none of these files. With no file matched,
the summary step raises `KeyError: 'total_cycles'`.

## References

1. **Wind Load Scaling**: Based on dynamic pressure relationship (Bernoulli's equation)
2. **Wave Load Scaling**: Linear wave theory for small amplitude waves
3. **Superposition Principle**: Linear elastic response assumption
4. **ASTM Standards**: Reference for fatigue analysis procedures

## Version History

- v1.0.0: Initial implementation with basic scaling
- v1.1.0: Added parallel processing support
- v1.2.0: Enhanced validation and error handling
- v1.3.0: Added CLI interface and batch processing

---

*Last Updated: 2024*
*Module Version: 1.3.0*
