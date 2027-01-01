# Marine Analysis Module

**Version:** 2.3.0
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

## Module Structure

```
marine_analysis/
├── analysis/                  # General analysis utilities
├── catenary/                  # Catenary, simplified and lazy-wave solvers
├── environmental_loading/     # OCIMF wind and current loads
├── extraction/                # Data extraction from various sources
├── hydrodynamic_coefficients/ # Added-mass and damping coefficient database
├── models/                    # Data models
├── parsers/                   # File format parsers
├── profiling/                 # Performance profiling and optimization
├── reporting/                 # OCIMF interactive report
├── validation/                # Validation and verification tools
└── visualization/             # Visualization and charting tools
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

# Profile the marine modules
from digitalmodel.marine_ops.marine_analysis.profiling import profile_modules
profiler = profile_modules.PerformanceProfiler(output_dir='outputs/profiling')
profiler.run_all()
profiler.print_summary()

# Extract OCIMF coefficients from a workbook to CSV
from digitalmodel.marine_ops.marine_analysis.extraction import extract_ocimf
df = extract_ocimf.extract_ocimf_database('ocimf.xlsx', 'ocimf.csv')

# Run validation
from digitalmodel.marine_ops.marine_analysis.validation import validate_phase2
validator = validate_phase2.Phase2Validator()
validator.run_complete_validation()
```

### Catenary and chain inputs

`CatenarySolver.solve` takes a `CatenaryInput`. Length, horizontal span and
submerged weight per unit length must be positive. The solver accepts **zero
seabed friction only**, even with no bed. All line values must be finite real
scalars except for these two cases.

- Positive axial stiffness (EA) may be infinite. An inextensible line must
  be longer than the straight distance between its endpoints. A line with
  finite EA can stretch.
- `water_depth=None` selects free hanging and allows a signed vertical span,
  including zero. With a bed, depth and rise must be positive. Rise may
  exceed depth only within the relative tolerance of `1e-12`.

For chain selection, load a populated component library. The public seed
has no chain rows. The second argument of `find_chain_by_mbl` is the grade.
Pass the safety factor by name. It must be finite and at least one.

```python
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import ComponentDatabase

db = ComponentDatabase(data_dir=chain_dir)
available = db.list_available_chains(grade="R4", link_type="Stud Link")
chain = db.find_chain_by_mbl(100, safety_factor=1.5)
```

The last call uses the same grade and link type by default. It selects the
smallest diameter with a minimum breaking load of at least 100 × 1.5 = 150 kN.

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

profiler = profile_modules.PerformanceProfiler(output_dir='tests/outputs/profiling')
profiler.profile_wave_spectrum()
profiler.save_metrics()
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

extractor = extract_hydro.HydrodynamicCoefficientExtractor(
    'hydro_coefficients.xlsx', output_dir='tests/outputs/extraction')
extractor.run_complete_extraction()
```

### Validation

Validation and verification tools for marine engineering computations.

**Modules:**
- `validate_phase2`: Complete Phase 2 validation suite
- `validate_catenary`: Catenary mooring solver validation

**Example:**
```python
from digitalmodel.marine_ops.marine_analysis.validation import validate_phase2

validator = validate_phase2.Phase2Validator(output_dir='tests/outputs/validation')
validator.run_complete_validation()
```

### Visualization

Specialized visualization tools for marine engineering data.

**Modules:**
- `integration_charts`: System integration visualizations
- `ocimf_charts`: OCIMF coefficient visualizations
- `rao_plotter`: RAO plotting utilities (`RAOPlotter` class in `visualization/rao_plotter.py`)

**Example:**
```python
from digitalmodel.marine_ops.marine_analysis.visualization import ocimf_charts

# df: OCIMF coefficient table (pandas DataFrame)
ocimf_charts.plot_polar_diagrams(df, output_dir='tests/outputs/visualization/')
ocimf_charts.plot_heatmaps(df, output_dir='tests/outputs/visualization/')
```

### Analysis

General analysis utilities for marine engineering datasets.

**Modules:**
- `excel_analyzer`: Excel-based data analysis
- `hydro_usage_example`: Example usage patterns

**Example:**
```python
from digitalmodel.marine_ops.marine_analysis.analysis import excel_analyzer

excel_analyzer.analyze_excel_file('vessel_data.xlsx')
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

ocimf writes <output>/ocimf_database.csv; mooring writes chain, wire and line
property CSVs into <output>. hydro writes frequency and coefficient CSVs into
<output>; its charts and HTML report go to docs/charts/phase2/ and docs/ under
the current folder.

Hydro exits 1 without substituting sample data if the workbook is unreadable
or the damping sheet has no finite numeric frequencies. Flags are skipped.
Mooring exits 1 when any of the three sheets cannot be read or gives no
components. A wire or line row counts
as a component only when one of its first three cells is a number (a numeric
cell or numeric text such as " 76 " or "1e3"). A date, a time, a TRUE/FALSE
flag and NaN do not count. This skips text-only units, notes, date stamps,
flags, blank rows and values with embedded units ("160 mm"). A note led by an
integer ([1, "From catalogue"]) and text "inf" do count.

Examples:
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
                  written beside it as <stem>_analysis.json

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
profiler = profile_modules.PerformanceProfiler()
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
- `digitalmodel.subsea.catenary_riser`: Catenary riser analysis
- `digitalmodel.hydrodynamics.aqwa`: AQWA interface utilities
- `digitalmodel.solvers.orcaflex`: OrcaFlex interface utilities

---

**Maintained by:** Digital Model Development Team
**Last Updated:** October 3, 2025
**Version:** 2.3.0
