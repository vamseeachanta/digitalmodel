# Marine Analysis Module

**Version:** 2.1.0
**Status:** Production Ready
**Last Updated:** October 3, 2025

## Overview

The Marine Analysis module provides comprehensive tools for marine engineering analysis including hydrodynamic response analysis, performance profiling, data extraction, validation, and visualization.

## Features

- **RAO Processing**: Unified reading and processing of Response Amplitude Operators from AQWA and OrcaFlex
- **Performance Profiling**: Comprehensive profiling and optimization analysis tools
- **Data Extraction**: Extract data from OCIMF databases, hydrodynamic models, and mooring components
- **Validation**: Extensive validation tools for marine engineering computations
- **Visualization**: Specialized visualization tools for marine engineering data
- **Analysis**: General analysis utilities for marine engineering datasets

## Displacement RAO inputs

The quality check sorts each heading separately. It rejects repeated headings
and repeated periods or frequencies within a heading, even for identical rows.
Different headings can share a period. A duplicate within one heading makes
`report.validation.is_valid` false and `report.overall_status` `UNKNOWN`.
The report lists the input error and skips all phase and peak checks.
An omitted heading defaults to zero degrees. Use positive periods in seconds
or nonnegative frequencies in Hz or rad/s. Zero frequency denotes the
long-wave limit. Supply a finite heading in degrees, a finite nonnegative
amplitude and a finite phase in degrees or radians for every observation.
For rotations the quality check assumes maximum wave slope when the wave
unit is omitted. It rejects any other declared normalization before comparison.
[Aqwa listings](https://ansyshelp.ansys.com/public/Views/Secured/corp/v242/en/aqwa_thy/aqwathy_dirandangle_conv.html)
use positive phase lag. An explicit phase convention takes precedence.
For oblique yaw the check assumes slender ship and FPSO hulls.
At 45° the reference amplitude
is 0.5 with 180° lag. Other hull classes omit the oblique yaw comparison.
See [Orcina’s long-wave limits](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Vesseltheory,RAOqualitychecks.htm).

The unified YAML reader returns rotations in degrees per metre. It accepts
wave-amplitude normalization (the default) and rejects steepness and slope
ratios, which require wavelength information for conversion.
See [Orcina’s unit conventions](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Vesseltypes%2CConventions.htm).

## Module Structure

```
marine_analysis/
├── profiling/          # Performance profiling and optimization
├── extraction/         # Data extraction from various sources
├── validation/         # Validation and verification tools
├── visualization/      # Visualization and charting tools
├── analysis/          # General analysis utilities
├── models/            # Data models
└── parsers/           # File format parsers
```

## Installation

This module is part of the digitalmodel package. Ensure you have the required dependencies:

```bash
# Core dependencies
pip install numpy pandas matplotlib seaborn

# Optional dependencies for full functionality
pip install memory_profiler psutil openpyxl xlrd
```

## Quick Start

### Using the CLI

```bash
# Profile performance
python -m digitalmodel.marine_ops.marine_analysis profile --module wave_spectra

# Extract OCIMF data
python -m digitalmodel.marine_ops.marine_analysis extract --type ocimf --input database.xlsx

# Run Phase 2 validation
python -m digitalmodel.marine_ops.marine_analysis validate --phase 2

# Generate integration charts
python -m digitalmodel.marine_ops.marine_analysis visualize --type integration

# Analyze Excel data
python -m digitalmodel.marine_ops.marine_analysis analyze --input vessel_data.xlsx
```

### Using as a Python Module

```python
from digitalmodel.marine_ops.marine_analysis import profiling, extraction, validation

# Profile a module
from digitalmodel.marine_ops.marine_analysis.profiling import profile_modules
profiler = profile_modules.ProfilerTool()
results = profiler.profile('wave_spectra')
print(results.summary())

# Extract OCIMF data
from digitalmodel.marine_ops.marine_analysis.extraction import extract_ocimf
data = extract_ocimf.extract_ocimf_database("database.xlsx", "ocimf_database.csv")

# Run validation
from digitalmodel.marine_ops.marine_analysis.validation import validate_phase2
validator = validate_phase2.Phase2Validator()
report = validator.validate_all()
print(report.generate_report())
```

## Submodules

### Profiling

Performance profiling and optimization analysis for marine engineering computations.

**Modules:**
- `profile_modules`: Core profiling functionality
- `performance_charts`: Visualization of performance metrics
- `optimization_report`: Detailed optimization recommendations
- `run_analysis`: Convenience wrapper for running analysis

**Example:**
```python
from digitalmodel.marine_ops.marine_analysis.profiling import profile_modules

profiler = profile_modules.ProfilerTool()
results = profiler.profile('wave_spectra')
results.save_report('tests/outputs/profiling/')
```

### Extraction

Data extraction from various marine engineering sources.

**Modules:**
- `extract_ocimf`: OCIMF database extraction
- `extract_hydro`: Hydrodynamic coefficient extraction
- `extract_mooring`: Mooring component extraction
- `run_extraction`: Batch extraction utilities

**Example:**
```python
from digitalmodel.marine_ops.marine_analysis.extraction import extract_hydro

extractor = extract_hydro.HydroExtractor()
coefficients = extractor.extract_from_aqwa('output.lis')
coefficients.save('tests/outputs/extraction/hydro_coeffs.csv')
```

### Validation

Validation and verification tools for marine engineering computations.

**Modules:**
- `validate_phase2`: Complete Phase 2 validation suite
- `validate_catenary`: Catenary mooring solver validation

**Example:**
```python
from digitalmodel.marine_ops.marine_analysis.validation import validate_phase2

validator = validate_phase2.Phase2Validator()
results = validator.validate_all()
results.generate_html_report('tests/outputs/validation/')
```

### Visualization

Specialized visualization tools for marine engineering data.

**Modules:**
- `integration_charts`: System integration visualizations
- `ocimf_charts`: OCIMF coefficient visualizations
- `RAOPlotter`: RAO plotting utilities

**Example:**
```python
from digitalmodel.marine_ops.marine_analysis.visualization import ocimf_charts

plotter = ocimf_charts.OCIMFPlotter(vessel_data)
plotter.plot_wind_coefficients()
plotter.plot_polar_diagrams()
plotter.save_all('tests/outputs/visualization/')
```

### Analysis

General analysis utilities for marine engineering datasets.

**Modules:**
- `excel_analyzer`: Excel-based data analysis
- `hydro_usage_example`: Example usage patterns

**Example:**
```python
from digitalmodel.marine_ops.marine_analysis.analysis import excel_analyzer

analyzer = excel_analyzer.MarineExcelAnalyzer('vessel_data.xlsx')
summary = analyzer.analyze_stability()
summary.save('tests/outputs/analysis/')
```

## CLI Commands

Commands return 0 on success, 1 on failure and 2 for a usage error.
An unknown option or a missing file supplied to `--input` gives 2, including
an empty path or a directory. Integration charts ignore `--input`.
A missing default input, such as the repository OCIMF CSV that
`visualize --type ocimf` reads when `--input` is omitted, gives 1.

### Profile Command

Run performance profiling on marine engineering modules.

```bash
python -m digitalmodel.marine_ops.marine_analysis profile [OPTIONS]

Options:
  --module TEXT   Module to profile [all|wave_spectra|ocimf|catenary|hydro] (default: all)
  --output PATH   Output directory (default: tests/outputs/profiling)

Examples:
  python -m digitalmodel.marine_ops.marine_analysis profile --module wave_spectra
  python -m digitalmodel.marine_ops.marine_analysis profile --module all --output results/
```

### Extract Command

Extract data from various marine engineering sources.

```bash
python -m digitalmodel.marine_ops.marine_analysis extract [OPTIONS]

Options:
  --type TEXT     Type of extraction [ocimf|hydro|mooring] (required)
  --input PATH    Input Excel workbook; must exist (required)
  --output PATH   Output directory (default: tests/outputs/extraction)

```

OCIMF trims vessel names and matches wind and current by vessel and heading.
The CSV includes only rows with a positive displacement and all six finite
coefficients. Displacement assumes 300,000 tonnes at a ratio of one.
The extractor leaves `<output>/ocimf_database.csv` intact if no complete
row exists or the database reader rejects the table. The returned DataFrame
also includes unmatched observations for inspection. A wind row without
current readings stays out of the CSV even when it has a displacement.
A current row without a matching wind row has no displacement.

Hydro requires positive frequencies and complete finite coefficient pairs.
Measured CSVs go to `<output>`, charts to `docs/charts/phase2/` and the HTML
report to `docs/`. An unreadable workbook fails without sample substitution.
The standalone hydro CLI (`--demo`) and Python sample generation put synthetic
CSVs in `<output>/demo/` and both report and charts under `docs/demo/`.

Mooring exits 1 if a sheet cannot be read or yields no components.
Wire and line exports keep rows with a finite number or numeric text in
any column. A unit-bearing label such as "76 mm" can accompany a numeric
mass or load. A numeric footnote can also count. Dates, flags, blanks and
nonfinite values do not count. Empty wire or line results leave existing exports intact.

```bash
  python -m digitalmodel.marine_ops.marine_analysis extract --type ocimf --input database.xlsx
  python -m digitalmodel.marine_ops.marine_analysis extract --type hydro --input coefficients.xlsx
```

### Validate Command

Run validation tests on marine engineering computations.

```bash
python -m digitalmodel.marine_ops.marine_analysis validate [OPTIONS]

Options:
  --phase INT     Phase to validate; only phase 2 has a suite [2] (default: 2)
  --output PATH   Output directory (default: tests/outputs/validation)

Exits 1 unless both the OCIMF and hydro checks pass and each maximum
error is finite, nonnegative and within its module's tolerance.

Examples:
  python -m digitalmodel.marine_ops.marine_analysis validate --phase 2
  python -m digitalmodel.marine_ops.marine_analysis validate --phase 2 --output results/
```

### Visualize Command

Generate visualizations for marine engineering data.

```bash
python -m digitalmodel.marine_ops.marine_analysis visualize [OPTIONS]

Options:
  --type TEXT     Type of visualization [integration|ocimf|performance] (required)
  --input PATH    ocimf: database CSV (optional); performance: metrics JSON
                  (required); integration: not used
  --output PATH   Output directory (default: tests/outputs/visualization)

Examples:
  python -m digitalmodel.marine_ops.marine_analysis visualize --type integration
  python -m digitalmodel.marine_ops.marine_analysis visualize --type ocimf --input ocimf_data.csv
```

### Analyze Command

Analyze the structure of an Excel workbook.

```bash
python -m digitalmodel.marine_ops.marine_analysis analyze [OPTIONS]

Options:
  --input PATH    Excel workbook to analyze (required); the JSON report is
                  written beside it as <filename>_analysis.json

Examples:
  python -m digitalmodel.marine_ops.marine_analysis analyze --input vessel_data.xlsx
```

## Configuration

The module uses sensible defaults but can be configured through:

1. **Environment variables** (for paths and common settings)
2. **Configuration files** (for detailed module configuration)
3. **Command-line arguments** (for CLI usage)
4. **Python API** (for programmatic usage)

## Output Directories

All outputs are organized in the `tests/outputs/` directory:

```
tests/outputs/
├── phase2/
│   ├── ocimf/          # OCIMF coefficient outputs
│   ├── hydro/          # Hydrodynamic analysis outputs
│   └── validation/     # Validation test outputs
└── phase3/
    ├── integration/    # System integration outputs
    └── performance/    # Performance analysis outputs
```

## Testing

Run the comprehensive test suite:

```bash
# Run all reorganization tests
pytest tests/test_module_reorganization.py -v

# Run specific test class
pytest tests/test_module_reorganization.py::TestModuleStructure -v

# Run with coverage
pytest tests/test_module_reorganization.py --cov=digitalmodel.marine_ops.marine_analysis
```

## Migration from Old Structure

If you're migrating from the old `scripts/` based structure, see the [Migration Guide](../../../../docs/domains/project-docs/MIGRATION_GUIDE.md) for detailed instructions.

### Quick Migration Reference

**Old (Deprecated):**
```python
# Old script execution
python scripts/python/digitalmodel/legacy/profile_marine_modules.py --module wave_spectra

# Old imports
import sys
sys.path.append('scripts')
from profile_marine_modules import ProfilerTool
```

**New (Current):**
```python
# New CLI
python -m digitalmodel.marine_ops.marine_analysis profile --module wave_spectra

# New imports
from digitalmodel.marine_ops.marine_analysis.profiling import profile_modules
profiler = profile_modules.ProfilerTool()
```

## Documentation

- **Migration Guide**: [docs/domains/project-docs/MIGRATION_GUIDE.md](../../../../docs/domains/project-docs/MIGRATION_GUIDE.md)
- **Reorganization Summary**: [docs/domains/project-docs/REORGANIZATION_SUMMARY.md](../../../../docs/domains/project-docs/REORGANIZATION_SUMMARY.md)
- **Directory Structure**: [docs/domains/project-docs/DIRECTORY_STRUCTURE.txt](../../../../docs/domains/project-docs/DIRECTORY_STRUCTURE.txt)
- **API Documentation**: See module docstrings
- **Examples**: See `analysis/hydro_usage_example.py`

## Version History

### v2.1.0 (October 2025)
- Module reorganization with proper package structure
- Added submodules: profiling, extraction, validation, visualization, analysis
- Created unified CLI interface
- Comprehensive documentation and migration guide
- Test suite for verification

### v2.0.0 (August 2025)
- Unified RAO reader implementation
- Support for AQWA and OrcaFlex formats
- Data models and parsers
- RAO plotting utilities

## Support

For issues, questions, or contributions:

1. Check the [Migration Guide](../../../../docs/domains/project-docs/MIGRATION_GUIDE.md)
2. Review the [Reorganization Summary](../../../../docs/domains/project-docs/REORGANIZATION_SUMMARY.md)
3. Run the test suite: `pytest tests/test_module_reorganization.py`
4. Contact the development team

## License

Part of the digitalmodel package. See main repository for license information.

## Contributing

Contributions are welcome! Please:

1. Follow the established package structure
2. Add tests for new functionality
3. Update documentation
4. Follow PEP 8 style guidelines
5. Add examples for new features

## Related Modules

- `digitalmodel.structural.fatigue`: Fatigue analysis tools
- `digitalmodel.subsea.catenary`: Catenary mooring analysis
- `digitalmodel.hydrodynamics.aqwa`: AQWA interface utilities
- `digitalmodel.solvers.orcaflex`: OrcaFlex interface utilities

---

**Maintained by:** Digital Model Development Team
**Last Updated:** October 3, 2025
**Version:** 2.1.0
