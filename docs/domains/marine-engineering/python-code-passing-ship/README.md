# Passing Ship Forces

Surge force, sway force and yaw moment on a moored vessel caused by a passing
vessel, using Wang's slender-body formulation with a finite-depth correction.

Package: `digitalmodel.hydrodynamics.passing_ship`
(source: `src/digitalmodel/hydrodynamics/passing_ship/`). The old path
`digitalmodel.marine_ops.marine_analysis.python_code_passing_ship` no longer exists.

## Pages

| Page | Content |
|------|---------|
| [api_reference.md](api_reference.md) | Classes and functions |
| [configuration_guide.md](configuration_guide.md) | YAML schema, templates, validation |
| [integration_guide.md](integration_guide.md) | Workflow router, time histories, exports, response analysis |
| [methodology.md](methodology.md) | Formulation as implemented |
| [CONVENTIONS.md](../../../../src/digitalmodel/hydrodynamics/passing_ship/CONVENTIONS.md) | Axes, signs, units |

## Quick start

### Python

```python
from digitalmodel.hydrodynamics.passing_ship import (
    PassingShipCalculator, VesselConfig, EnvironmentalConfig,
)

moored = VesselConfig(length=180.0, beam=32.0, draft=12.0, block_coefficient=0.85)
passing = VesselConfig(length=200.0, beam=35.0, draft=14.0, block_coefficient=0.80)
env = EnvironmentalConfig(water_depth=50.0, water_density=1025.0)

calc = PassingShipCalculator(moored_vessel=moored, passing_vessel=passing, environment=env)
r = calc.calculate_forces(separation=50.0, stagger=0.0, velocity=5.0)
print(f"Surge: {r['surge']:.1f} N")   # N
print(f"Sway:  {r['sway']:.1f} N")    # N
print(f"Yaw:   {r['yaw']:.1f} N.m")   # N.m
```

Inputs are SI: metres, m/s, kg/m³. Results are N and N·m.

### Command line

```bash
python -m digitalmodel.hydrodynamics.passing_ship --help

# One calculation from a YAML file (see configuration_guide.md)
python -m digitalmodel.hydrodynamics.passing_ship \
    --config config.yml --output-directory results --export-json results/forces.json

# Several stagger values; a leading minus needs the "=" form
python -m digitalmodel.hydrodynamics.passing_ship \
    --config config.yml --stagger-range=-100,100,50 --export-csv results/forces.csv

# Every matching file in a folder (the default pattern is *.yaml)
python -m digitalmodel.hydrodynamics.passing_ship \
    --batch --input-directory configs --pattern "*.yml" --parallel 4
```

All options are listed in [api_reference.md](api_reference.md#command-line).

## Module layout

```
src/digitalmodel/hydrodynamics/passing_ship/
├── __init__.py            # public exports
├── __main__.py            # python -m entry point
├── cli.py                 # command line
├── calculator.py          # PassingShipCalculator, ForceResults, ResultCache
├── configuration.py       # Pydantic configs, YAML parser, UnitConverter, merger
├── formulations.py        # S, kernel and force functions, depth correction
├── force_time_history.py  # ForceTimeHistory, generate_time_history
├── visualization.py       # plotting
├── exporters.py           # ResultExporter, export_batch_results
├── workflow.py            # router for the `passing_ship` basename
├── input_schemas.py, analysis.py, mooring_response.py   # spec-based response analysis
├── preparation.py, preparation_report.py, response_report.py, benchmark_report.py
├── CONVENTIONS.md
└── templates/             # basic.yml, tanker.yml, offshore.yml
```

## Validation evidence

- [`tests/hydrodynamics/passing_ship/test_mathcad_validation.py`](../../../../tests/hydrodynamics/passing_ship/test_mathcad_validation.py):
  one legacy MathCAD case; sway force within 1 % of the reference, surge and yaw near zero at stagger 0.
- [`tests/hydrodynamics/passing_ship/test_wang_cross_check.py`](../../../../tests/hydrodynamics/passing_ship/test_wang_cross_check.py)
  and its [report](../../passing_ship/wang_benchmark/REPORT.md): an independent
  evaluation of Wang's equations. `PassingShipCalculator` fails all six
  comparisons (peaks differ by 15 % to 319 %). Treat its results as screening values.
- [`tests/hydrodynamics/passing_ship/test_documentation_examples.py`](../../../../tests/hydrodynamics/passing_ship/test_documentation_examples.py):
  basic usage, configuration, formulation, export and plot examples.

The legacy-validated port is `digitalmodel.hydrodynamics.wang_passing_ship`, described in
[wang-passing-ship-forces.md](../../hydrodynamics/wang-passing-ship-forces.md).

## Related modules

| Module | Page |
|--------|------|
| `digitalmodel.hydrodynamics.wang_passing_ship`, basename `passing_ship_forces` | [wang-passing-ship-forces.md](../../hydrodynamics/wang-passing-ship-forces.md) |
| Quasi-static mooring response (`solve_response`, `run_analysis_cases`) | [passing-ship-response.md](../../hydrodynamics/passing-ship-response.md) |

## Known limitations

- `--plot` in the CLI raises an error (the CLI passes arguments `plot_forces` does not accept). Use the Python plotting API.
- `CalculationConfig.num_points`, `integration_tolerance`, `max_iterations` and `depth_modes` are validated but do not change the integration; it uses fixed tolerances and 10 harmonic terms.
- `to_aqwa_format`, `to_orcaflex_format` and `to_summary_report` read the keys `surge_force`, `sway_force`, `yaw_moment`; see [integration_guide.md](integration_guide.md#exporters).
- Finite-depth correction is a simplified harmonic series, not Wang's image-method sum (see [methodology.md](methodology.md#finite-depth-correction)).

## Troubleshooting

- `ValidationError` on a vessel: `block_coefficient` is required, in (0, 1].
- `ValidationError` on `lateral_separation`: it must be at least 10 m.
- Water depth below the moored draft is rejected when a YAML file is parsed.
- `from_imperial` needs `assetutilities.units`; install the repository's locked dependencies.
