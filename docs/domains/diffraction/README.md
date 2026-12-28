# Unified Diffraction Output Module

**ABOUTME**: Complete diffraction analysis toolkit with AQWA/OrcaWave converters, validation, comparison, batch processing, and CLI tools.

**Version**: 3.0.0
**Status**: Production Ready - All Phases Complete ✅

---

## Overview

This module provides a complete production-ready toolkit for handling diffraction analysis outputs from both AQWA and OrcaWave, enabling:

- **AQWA .LIS Parser**: Real extraction from ANSYS AQWA output files
- **OrcaWave Converter**: Data extraction from OrcaFlex models via OrcFxAPI
- **Standardized Schemas**: Unified data structures for RAOs, added mass, damping
- **CLI Tools**: 4 commands (convert-aqwa, convert-orcawave, compare, batch)
- **Validation Framework**: 20+ comprehensive checks
- **Multi-format Export**: YAML, CSV, Excel, JSON (5 formats)
- **Batch Processing**: Parallel multi-vessel processing
- **Comparison**: AQWA vs OrcaWave statistical analysis

---

## Module Structure

```
src/digitalmodel/hydrodynamics/diffraction/
├── __init__.py                    # Module exports
├── output_schemas.py              # Unified data schemas (Phase 1)
├── aqwa_converter.py              # AQWA converter (Phase 2/4)
├── aqwa_lis_parser.py             # AQWA .LIS parser (Phase 4) ✨
├── orcawave_converter.py          # OrcaWave converter (Phase 3.2)
├── orcawave_data_extraction.py    # OrcaWave extractor (Phase 3.2)
├── orcawave_test_utilities.py     # Mock data generation (Phase 3.2)
├── orcaflex_exporter.py           # OrcaFlex export (Phase 2)
├── output_validator.py            # Validation framework (Phase 2)
├── comparison_framework.py        # AQWA vs OrcaWave (Phase 3.1)
├── batch_processor.py             # Batch processing (Phase 3.3)
├── geometry_quality.py            # Geometry validation (Phase 3)
└── cli.py                         # CLI tools (Phase 3.4) ✨

docs/domains/diffraction/
├── README.md                      # This file
├── CLI_GUIDE.md                   # CLI documentation ✨
├── AQWA_PARSER.md                 # AQWA parser guide ✨
├── ORCAWAVE_CONVERTER_GUIDE.md    # OrcaWave guide
├── PHASE_2_COMPLETION.md          # Phase 2 report
└── examples/
    ├── README.md                  # Examples documentation
    ├── batch_config_example.json  # Batch config template ✨
    └── complete_conversion_example.py
```

### Licensed interface boundary

Importing `digitalmodel.hydrodynamics.diffraction`, its `solver` subpackage or
any offline numerical, parsing or mesh module attempts no `import OrcFxAPI`
(issue #2526). The OrcFxAPI-dependent names (`OrcaWaveConverter`,
`convert_orcawave_results`, `OrcaWaveDataExtractor`, `extract_all_*`,
`solver.OrcFxAPI`) and the `ORCAWAVE_AVAILABLE` flag resolve on first
attribute access. On a host without the interface the names resolve to `None`
and `ORCAWAVE_AVAILABLE` to `False`. The regression is
`tests/hydrodynamics/diffraction/test_licensed_import_boundary.py`: it
records import attempts in a fresh interpreter, without stubbing the
interface.

---

## Quick Start

### Paired benchmark inputs

Run `python -m digitalmodel.hydrodynamics.diffraction.paired_inputs row.yml out`
with `PYTHONPATH=src`. Save this example as `row.yml` at the repository root.
It uses the unit box fixture to demonstrate file conversion.

```yaml
name: box
mesh_file: tests/hydrodynamics/bemrosetta/fixtures/sample_box.gdf
mass_kg: 1025
centre_of_gravity_m: [0.5, 0.5, -0.5]
radii_of_gyration_m: [0.408248, 0.408248, 0.408248]
headings_deg: [0, 45, 90, 180]
periods_s: [5, 8, 12]
water_depth_m: 50
water_density_kg_m3: 1025
# Optional for a hull with a moonpool or an external gap
# damping_lid: {mesh_file: lid.gdf, damping_factor: 0.02, aqwa_gap_m: 10}
```

Use one full wetted WAMIT GDF in metres, with the free surface at z=0 and
principal radii about the centre of gravity. Paths resolve beside the YAML.
The writers use the same expanded propagation directions from +x, including
reflected positive headings, 0 and 180 degrees. AQWA also requires -180.
OrcaWave receives this expanded set too: requested headings
`[0, 45, 90, 180, 270]` also produce 315 degrees. The report retains the
original list in `requested_headings_deg`.

The paired writer preserves explicit period precision in OrcaWave so that
nearby requested periods remain distinct. Ordinary OrcaWave specifications
retain the default rounding to four decimal places.

`write_pair` writes `aqwa/box.dat`, `orcawave/box.yml`, the referenced meshes
and `consistency.json`. The report compares the written properties in SI and
ordered panel corners at AQWA coordinate precision. To check later edits,
call `input_consistency.compare_models(dat_path, yml_path)` from the diffraction
package. The CLI exits with status 1 on a mismatch. The AQWA reader accepts
either case and ignores lines whose first nonblank character is `*`, `!`
or `/`. For a single structure, `FIXD` in JOB columns 17–20 or Deck 2
columns 7–10 fixes all six freedoms (Aqwa Reference Manual 2025 R1,
§§3.1.4, 4.1 and 6.8). The report lists OrcaWave gravity of 9.80665 m/s²
under `assumed`. OrcaWave Help, Data, Model says SI fixes gravity without
giving a numerical value.

The report's `buoyancy` block compares `mass_kg` with the displaced water mass
rho*V of the wetted mesh, where V = integral(z n_z dA) over the full body
(declared GDF symmetry sectors are expanded first). The criterion is
`equilibrium_checks.check_mass_displacement`: abs(m - rho*V) <= tolerance *
rho*V. `buoyancy_relative_tolerance` defaults to 0.01, a stated screening value
and not a class-rule criterion; set it from the mass budget and mesh
resolution. Status `WARN` (outside the tolerance) or `NOT_EVALUATED` (the mesh
is not a closed, outward wetted surface) raises `BuoyancyMismatchWarning`. Both
models are still written, because a moored or deliberately trimmed benchmark
need not float freely at its mesh draft. For the example above, V = 1 m3 and
rho*V = 1025 kg, so the status is `PASS`.

Lid panels must face upwards on the exterior free surface. The shared numeric
factor sets AQWA DAMP and OrcaWave epsilon. AQWA alone uses the gap length,
so matching inputs do not establish equal physical damping. See the
[Aqwa Reference Manual, sections 6.9 and 10.3-10.4](https://ansyshelp.ansys.com/public/Views/Secured/corp/v251/en/pdf/Aqwa_Reference_Manual.pdf#page=78),
[OrcaWave inertia](https://www.orcina.com/webhelp/OrcaWave/Content/html/Data,Inertia.htm)
and [damping lid](https://www.orcina.com/webhelp/OrcaWave/Content/html/Data,Dampinglid.htm).
The tests use the [Ansys moonpool barge principal dimensions](https://ansyshelp.ansys.com/public/Views/Secured/corp/v242/en/wb_vm/vm-aqwa-mech-004.html).

### Mesh and response checks

`diffraction resolve` protects the template and every body, damping lid,
control surface and free surface zone mesh from output aliases. For this
check it looks for relative paths in the working directory and beside both
the template and the output, including symlink targets. Packaging still
resolves relative paths beside the output specification.

For general GDF specifications, `length_units` applies to mesh coordinates.
The resolver and AQWA writer convert these to metres. The waterline,
depth and centre of gravity are already in metres. In finite water,
`validate-spec` requires positive clearance for both solver placements.
It checks signed volume separately on each closed component, including
components closed entirely by symmetry planes. For the orientation check
alone, a horizontal opening can be capped at its own height, including at
the bottom. If open edges branch at multiple vertices, as at a moonpool
seam with mismatched panels, an independent cap is ambiguous and orientation
remains unestablished. The quality report treats a fourth index of `-1`
from a triangle reader as a repeated third vertex.

AQWA readback treats a blank or zero second structure on an `SSTF` card
as the current structure. It reads the row separately and sums repeated
entries. With the `NASF` option, the paired comparison uses zero external
stiffness. Unreadable stiffness and coupling to another structure stop the
comparison. See [AQWA §11.7.1](https://ansyshelp.ansys.com/public/Views/Secured/corp/v251/en/aqwa_ref/aqwaref_deck7_sstf.html).

For damping, the paired reader accepts only `FIDP`. Each active row needs an
integer from 1 to 6 in columns 16–20 and six explicit finite coefficients in
columns 21–80. Write zeros in unused fields. A blank or unreadable field
stops the comparison, as do active `FIDD`, `AIDD` and `AIDP` records. The
standalone AQWA reader keeps readable rows and records a warning and
`fidp_error` for an unreadable row. See [AQWA §11.6.1](https://ansyshelp.ansys.com/public/Views/Secured/corp/v251/en/aqwa_ref/aqwaref_deck7_fiam_fidp.html)
and [§3.3.3 on omitted fields](https://ansyshelp.ansys.com/public/Views/Secured/corp/v261/en/aqwa_ref/aqwaref_data_prep_field_omiss.html).

OrcaWave external stiffness and damping must each be a finite 6 × 6 matrix.
For each nonzero matrix, the paired reader requires an explicit
`Centre of mass` origin. Any other or missing origin raises `ValueError`.
The three finite mass-centre coordinates refer to the mesh. Even at
`[0, 0, 0]` they cannot establish where the body or user origin lies.
The reader does not shift matrices between origins. A zero matrix adds no
load at any origin. See [OrcaWave inertia](https://www.orcina.com/webhelp/OrcaWave/Content/html/Data,Inertia.htm)
and [constraints](https://www.orcina.com/webhelp/OrcaWave/Content/html/Data,Constraints.htm).

The response comparison matches columns by unique heading in degrees.
It requires positive increasing frequencies in rad/s, finite nonnegative
magnitudes and finite phases in degrees. Both solvers must use m/m for
translation and the same rotational unit (deg/m or rad/m). Complex relative
RMS uses the aligned phase difference even below the response resolution.
The existing null-response decision uses absolute magnitude error. A missing
sample or incompatible grid or unit makes the complex error unavailable
and prevents full consensus.

In hydrodynamic YAML, use the response component's `grid` when present,
then the solver's `grid`, then the shared `grid`. Each grid labels the
original magnitude and phase columns in their recorded order.
The export records separate added-mass and damping axes when they
differ from the response grid. Each matrix axis must be in rad/s, positive,
increasing and contain the sampled frequencies in order. For incomplete
sets, the comparison stays refused and the export labels only the samples
present. Convert Hz to rad/s before comparison. A non-rad/s matrix axis,
a missing grid entry or an absent phase array returns an unsuccessful run
with the refusal in memory, before writing any report files.
Invalid response cells, matrix
sample frequencies and matrices keep their positions as `null` in YAML.
Each solver's `raw_data_refusals` lists zero-based row and column indices
for responses and sample indices for matrix data. JSON and HTML retain
the refusal. The runner omits plots and raw HTML tables when the input
arrays fail validation.

### CLI Tools (Recommended)

```bash
# Convert AQWA results
diffraction convert-aqwa ./aqwa_analysis FPSO_A -d 1200 -o ./output

# Convert OrcaWave results
diffraction convert-orcawave model.sim -d 1200 -o ./output

# Compare AQWA vs OrcaWave
diffraction compare ./aqwa_analysis model.sim FPSO_A -d 1200

# Batch process multiple vessels
diffraction batch fleet_config.json
```

**See**: [CLI Guide](CLI_GUIDE.md) for complete documentation

### Programmatic API - Convert AQWA Results

```python
from digitalmodel.diffraction import convert_aqwa_results

# Convert and export in one step
output_dir = convert_aqwa_results(
    analysis_folder="C:/AQWA/Projects/MyVessel",
    vessel_name="FPSO_A",
    water_depth=1200.0,
    output_folder="C:/OrcaFlex/Vessels/FPSO_A"
)

# Generated files:
# - FPSO_A_vessel_type.yml        (OrcaFlex vessel type)
# - FPSO_A_raos.csv               (RAO data)
# - FPSO_A_added_mass.csv         (Added mass matrices)
# - FPSO_A_damping.csv            (Damping matrices)
# - FPSO_A_hydrodynamics.xlsx     (Complete workbook)
# - FPSO_A_summary.txt            (Summary report)
```

### Manual Workflow with Validation

```python
from digitalmodel.diffraction import (
    AQWAConverter,
    OrcaFlexExporter,
    validate_results
)
from pathlib import Path

# Step 1: Convert AQWA results to unified schema
converter = AQWAConverter(
    analysis_folder=Path("C:/AQWA/Projects/MyVessel"),
    vessel_name="FPSO_A"
)

results = converter.convert_to_unified_schema(water_depth=1200.0)

# Step 2: Validate results
validation_report = validate_results(
    results,
    output_file=Path("validation_report.json")
)

print(f"Validation status: {validation_report['overall_status']}")

# Step 3: Export to OrcaFlex format
exporter = OrcaFlexExporter(
    results,
    output_dir=Path("C:/OrcaFlex/Vessels/FPSO_A")
)

output_files = exporter.export_all()

for output_type, file_path in output_files.items():
    print(f"{output_type}: {file_path}")
```

### Convert OrcaWave Results to OrcaFlex Format (Phase 3)

**NEW in Version 3.0.0** - OrcaWave converter for extracting diffraction data from OrcaFlex models:

```python
from digitalmodel.diffraction import (
    ORCAWAVE_AVAILABLE,
    convert_orcawave_results
)

# Check if OrcFxAPI is available
if not ORCAWAVE_AVAILABLE:
    print("OrcFxAPI required - install OrcaFlex with Python API")
else:
    # Convert and export in one step
    output_dir = convert_orcawave_results(
        model_file="path/to/model.sim",
        water_depth=1200.0,
        output_folder="output/",
        vessel_name="MyVessel"  # Optional - auto-detects if None
    )

    # Same output files as AQWA converter:
    # - vessel_type.yml, raos.csv, added_mass.csv, damping.csv, etc.
```

**Manual OrcaWave Workflow**:

```python
from digitalmodel.diffraction import (
    OrcaWaveConverter,
    OrcaFlexExporter,
    validate_results
)

# Step 1: Convert OrcaWave results
converter = OrcaWaveConverter(
    model_file="analysis/fpso.sim",
    vessel_name="FPSO_A"  # Optional
)

results = converter.convert_to_unified_schema(water_depth=1200.0)

# Step 2: Validate (same as AQWA)
validation_report = validate_results(results)

# Step 3: Export (same as AQWA)
exporter = OrcaFlexExporter(results, output_dir="output/")
output_files = exporter.export_all()
```

**See**: `docs/domains/diffraction/ORCAWAVE_CONVERTER_GUIDE.md` for complete documentation

---

## Examples

### Complete Conversion Example

A comprehensive end-to-end example demonstrating the Phase 2 workflow is available:

**Location**: `docs/domains/diffraction/examples/complete_conversion_example.py`

**What it demonstrates**:
1. Creating realistic mock AQWA diffraction data for an FPSO
2. Converting to unified `DiffractionResults` schema
3. Running comprehensive validation (6 categories)
4. Exporting to all 6 OrcaFlex formats

**How to run**:
```bash
cd D:/workspace-hub/digitalmodel
uv run python docs/domains/diffraction/examples/complete_conversion_example.py
```

**Generates 7 output files**:
- Vessel type YAML
- RAO CSV (wide format)
- Added mass CSV (long format)
- Damping CSV (long format)
- Excel workbook (5 sheets)
- Summary text report
- Validation report JSON

**Mock Data**: 17 frequencies, 12 headings, 6 DOFs for a generic FPSO at 1200m water depth

See `docs/domains/diffraction/examples/README.md` for complete documentation.

---

## Data Schemas

### DiffractionResults

Top-level container for complete diffraction analysis:

```python
@dataclass
class DiffractionResults:
    vessel_name: str
    analysis_tool: str              # "AQWA" or "OrcaWave"
    water_depth: float              # meters

    # Main coefficient sets
    raos: RAOSet
    added_mass: AddedMassSet
    damping: DampingSet

    # Metadata
    created_date: str
    analysis_date: Optional[str]
    source_files: Optional[List[str]]
    notes: Optional[str]
```

### RAOSet

Response Amplitude Operators for all 6 DOFs:

```python
@dataclass
class RAOSet:
    vessel_name: str
    analysis_tool: str
    water_depth: float

    # RAO components (magnitude + phase)
    surge: RAOComponent
    sway: RAOComponent
    heave: RAOComponent
    roll: RAOComponent
    pitch: RAOComponent
    yaw: RAOComponent

    # Metadata
    created_date: str
    source_file: Optional[str]
```

### AddedMassSet / DampingSet

Frequency-dependent 6×6 hydrodynamic matrices:

```python
@dataclass
class AddedMassSet:
    vessel_name: str
    analysis_tool: str
    water_depth: float

    matrices: List[HydrodynamicMatrix]  # One per frequency
    frequencies: FrequencyData

    created_date: str
    source_file: Optional[str]
```

---

## Validation

### Automatic Validation

```python
from digitalmodel.diffraction import validate_results

# Run complete validation suite
report = validate_results(results)

# Check overall status
if report['overall_status'] == 'PASS':
    print("✓ All validations passed")
elif report['overall_status'] == 'WARNING':
    print("⚠ Validation completed with warnings")
else:
    print("✗ Validation failed - check report")

# Export detailed report
with open('validation_report.json', 'w') as f:
    json.dump(report, f, indent=2)
```

### Validation Checks

The validator performs:

1. **Schema Validation**
   - All DOFs present with correct dimensions
   - No NaN or Inf values
   - Frequency and heading consistency

2. **Physical Validity**
   - RAO magnitudes within reasonable ranges
   - Added mass diagonal terms positive
   - Damping diagonal terms non-negative

3. **Range Checks**
   - Phase angles within bounds (-180 to 360 deg)
   - Coefficient magnitudes reasonable
   - No extreme values

4. **Frequency Coverage**
   - Adequate low-frequency coverage (< 0.1 rad/s)
   - Sufficient high-frequency range (> 1.5 rad/s)
   - Uniform discretization
   - Minimum 20 frequencies recommended

5. **Heading Coverage**
   - Full 360-degree coverage recommended
   - Maximum gap < 45 degrees
   - Minimum 8 headings recommended

6. **Symmetry Checks**
   - Added mass matrices symmetric
   - Damping matrices symmetric
   - Symmetry error < 1% of maximum value

---

## Export Formats

### OrcaFlex Vessel Type (YAML)

```yaml
VesselType:
  Name: FPSO_A
  WaterDepth: 1200.0
  DiffractionSource: AQWA
  CreatedDate: '2026-01-03 14:30:00'
  RAODataFile: FPSO_A_raos.csv
  AddedMassDataFile: FPSO_A_added_mass.csv
  DampingDataFile: FPSO_A_damping.csv
  Notes: Generated from AQWA analysis results
```

### RAO CSV Format

Columns: `Frequency, Period, Surge_Mag_H0, Surge_Phase_H0, ..., Yaw_Phase_H360`

One row per frequency, magnitude and phase for each DOF at each heading.

### Added Mass / Damping CSV Format

Long-form with columns: `Frequency, Period, DOF_i, DOF_j, Value, Unit`

One row per matrix element at each frequency.

### Excel Workbook

Multi-sheet workbook:
- **Summary**: Metadata and analysis overview
- **RAOs**: All RAO data in tabular format
- **AddedMass**: Added mass matrices
- **Damping**: Damping matrices
- **Discretization**: Frequency and heading information

---

## Units

### Standard Units (SI)

| Quantity | Unit | Symbol |
|----------|------|--------|
| Translation RAO | m/m | meters per meter wave amplitude |
| Rotation RAO | deg/m | degrees per meter wave amplitude |
| Added Mass (linear) | kg | kilograms |
| Added Mass (angular) | kg·m or kg·m² | coupling dependent |
| Damping (linear) | N·s/m | Newton-seconds per meter |
| Damping (angular) | N·m·s/rad | Newton-meter-seconds per radian |
| Frequency | rad/s | radians per second |
| Period | s | seconds |
| Heading | deg | degrees |

---

## Integration with OrcaFlex

### Loading Vessel Type in OrcaFlex

```python
import OrcFxAPI

# Create OrcaFlex model
model = OrcFxAPI.Model()

# Create vessel
vessel = model.CreateObject(OrcFxAPI.otVessel, 'FPSO_A')

# Load vessel type from generated file
vessel.VesselType = 'C:/OrcaFlex/Vessels/FPSO_A/FPSO_A_vessel_type.yml'

# The RAO, added mass, and damping data are automatically loaded
# from referenced CSV files

# Run analysis
model.RunSimulation()
```

---

## Advanced Usage

### Custom RAO Processing

```python
from digitalmodel.diffraction import DiffractionResults, RAOSet

# Access specific RAO data
raos = results.raos

# Get surge RAO at specific frequency and heading
freq_idx = 10  # 10th frequency
heading_idx = 0  # First heading (e.g., 0 deg)

surge_mag = raos.surge.magnitude[freq_idx, heading_idx]
surge_phase = raos.surge.phase[freq_idx, heading_idx]

print(f"Surge RAO: {surge_mag:.3f} m/m at {surge_phase:.1f} deg")

# Get frequency value
freq = raos.surge.frequencies.values[freq_idx]
period = raos.surge.frequencies.periods[freq_idx]

print(f"Frequency: {freq:.4f} rad/s (Period: {period:.2f} s)")
```

### Extracting Specific Matrix

```python
# Get added mass matrix at specific frequency
target_freq = 0.5  # rad/s

matrix = results.added_mass.get_matrix_at_frequency(target_freq)

if matrix:
    # Access specific coupling (e.g., surge-surge)
    surge_surge = matrix.get_coupling(DOF.SURGE, DOF.SURGE)
    print(f"Surge-surge added mass: {surge_surge:.2f} kg")

    # Get full 6x6 matrix
    full_matrix = matrix.matrix
    print(full_matrix)
```

### Converting to Dictionary for JSON Export

```python
# Convert to dictionary
results_dict = results.to_dict()

# Export to JSON
import json
with open('results.json', 'w') as f:
    json.dump(results_dict, f, indent=2)
```

---

## Troubleshooting

### Missing Data

If conversion fails with missing data:
1. Check AQWA .LIS file exists and is readable
2. Verify analysis completed successfully
3. Check for corrupt output files
4. Review AQWA log files for errors

### Validation Warnings

Common warnings and resolutions:

**"RAO magnitude exceeds typical range"**
- May indicate numerical issues in analysis
- Review geometry and mesh quality
- Check for extremely light/heavy structures

**"Negative diagonal added mass"**
- Indicates physical invalidity
- Rerun analysis with different settings
- Check geometry and mass properties

**"Insufficient frequency coverage"**
- Extend frequency range in analysis
- Add more frequency points
- Focus on wave energy spectrum range

### Export Errors

**"File permission denied"**
- Close Excel if workbook is open
- Check write permissions on output directory

**"Invalid path"**
- Use absolute paths
- Ensure output directory exists

---

## API Reference

### AQWAConverter

```python
converter = AQWAConverter(analysis_folder, vessel_name)
results = converter.convert_to_unified_schema(water_depth)
```

### OrcaFlexExporter

```python
exporter = OrcaFlexExporter(results, output_dir)
output_files = exporter.export_all()

# Or export individually
vessel_type = exporter.export_vessel_type()
rao_csv = exporter.export_raos_csv()
excel = exporter.export_excel_workbook()
```

### OutputValidator

```python
validator = OutputValidator(results)
report = validator.run_all_validations()
validator.export_report(output_file)
```

---

## Performance

- **Conversion**: < 1 second for typical analysis
- **Validation**: < 2 seconds for complete suite
- **Export**: < 5 seconds for all formats including Excel

---

## Development Phases

### Phase 1: Foundation ✅ (Complete)
- Unified output schemas (Pydantic models)
- DOF enumerations and unit definitions
- Base validation framework

### Phase 2: Core Conversion ✅ (Complete)
- AQWA converter (initial with placeholders)
- OrcaWave converter (OrcFxAPI integration)
- OrcaFlex exporter (5 formats: YAML, CSV, Excel, JSON)
- Output validator (20+ checks)

### Phase 3: Automation + QA ✅ (Complete)
- **3.1**: AQWA vs OrcaWave comparison framework
- **3.2**: OrcaWave data extraction (RAOs, matrices)
- **3.3**: Batch processing with parallel execution
- **3.4**: CLI tools (4 commands with full documentation)
- Geometry quality validation
- Test utilities and mock data generation

### Phase 4: AQWA Parser ✅ (Complete - Jan 2026)
- **Real .LIS file parsing** (replaces placeholders)
- RAO extraction for all 6 DOFs
- Added mass/damping matrix extraction
- Frequency and heading data parsing
- Robust regex patterns with scientific notation
- Complete integration with AQWAConverter
- Tested with real 3.3 MB .LIS file

---

## Module Statistics

| Metric | Value |
|--------|-------|
| **Total Lines of Code** | ~6,300 |
| **Number of Modules** | 12 |
| **CLI Commands** | 4 |
| **Export Formats** | 5 |
| **Validation Checks** | 20+ |
| **Documentation Files** | 4 guides |
| **Development Time** | 4 phases |
| **Status** | Production Ready ✅ |

---

## Future Enhancements (Optional)

- [ ] Multi-structure support (multiple vessels in one analysis)
- [ ] QTF (Quadratic Transfer Function) extraction
- [ ] Mean drift forces
- [ ] Sum/difference frequency effects
- [ ] Direct .HYD file support (alternative to .LIS)
- [ ] WAMIT converter
- [ ] SESAM HydroD converter
- [ ] Interactive HTML reports

---

**Last Updated**: 2026-01-04
**Version**: 3.0.0 - All Phases Complete
**Status**: Production Ready - Tested with Real Data ✅

## Continual improvement

Keep deck readback tests alongside placement and response calculations
when solver formats change.
