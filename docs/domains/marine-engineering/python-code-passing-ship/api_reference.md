# API Reference

Package `digitalmodel.hydrodynamics.passing_ship`. Everything below is imported
from the package unless a submodule is named. Units are SI; see
[CONVENTIONS.md](../../../../src/digitalmodel/hydrodynamics/passing_ship/CONVENTIONS.md)
for axes and signs. Overview and quick start: [README.md](README.md).

## PassingShipCalculator

```python
PassingShipCalculator(
    moored_vessel: VesselConfig,
    passing_vessel: VesselConfig,
    environment: EnvironmentalConfig | None = None,        # default: infinite depth, 1025 kg/m³
    calculation_config: CalculationConfig | None = None,   # default: CalculationConfig()
)
```

| Method | Description |
|--------|-------------|
| `from_config_file(config_path)` | Classmethod. Parse a YAML file ([configuration_guide.md](configuration_guide.md)). |
| `from_imperial(moored_length_ft, moored_beam_ft, moored_draft_ft, moored_cb, passing_length_ft, passing_beam_ft, passing_draft_ft, passing_cb, water_depth_ft=None, water_density_slug_ft3=1.9905, **kwargs)` | Classmethod. Converts to SI with `assetutilities.units.TrackedQuantity`; `**kwargs` go to `CalculationConfig`. |
| `calculate_forces(separation, stagger, velocity=None, use_cache=True)` | Returns `{'surge': N, 'sway': N, 'yaw': N·m}`. |
| `calculate_batch(scenarios, parallel=True, n_workers=None, progress_callback=None)` | `scenarios` is a list of dicts with `separation`, `stagger`, optional `velocity`. Returns a list of result dicts. |
| `parametric_study(parameter, values, base_scenario)` | Varies `'separation'`, `'stagger'` or `'velocity'`. Returns `(values, {'surge': array, 'sway': array, 'yaw': array})`. |
| `clear_cache()`, `get_cache_stats()` | Cache control; stats keys `size`, `hits`, `misses`, `hit_rate`, `max_size`. |

Behaviour:

- `separation` is the centreline-to-centreline distance (m); `stagger` is positive when the passing ship's midship is ahead of the moored ship's midship (m).
- If `velocity` is `None` the configured `CalculationConfig.passing_velocity` is used; if that is missing too, a `ValueError` is raised.
- A non-zero `environment.current_velocity` is subtracted from `velocity`. It has no direction, so a current at or above `velocity` raises `ValueError`.
- `environment.water_depth=None` uses the infinite-depth formulas; a finite depth raises `NotImplementedError` unless `CalculationConfig.accept_placeholder_depth_factor` is true, because the depth factor is an uncited placeholder ([methodology.md](methodology.md#finite-depth-correction)).
- Results are cached by every model input and the accuracy settings. The cache holds `calculation_config.cache_size` entries (default 1000).

```python
import numpy as np
from digitalmodel.hydrodynamics.passing_ship import (
    PassingShipCalculator, VesselConfig, EnvironmentalConfig,
)

moored = VesselConfig(length=180.0, beam=32.0, draft=12.0, block_coefficient=0.85)
passing = VesselConfig(length=200.0, beam=35.0, draft=14.0, block_coefficient=0.80)
calc = PassingShipCalculator(moored, passing, EnvironmentalConfig())

scenarios = [{"separation": 50.0, "stagger": s, "velocity": 5.0} for s in (-200.0, 0.0, 200.0)]
results = calc.calculate_batch(scenarios, parallel=False)

values, forces = calc.parametric_study(
    "separation", np.array([40.0, 60.0, 80.0]),
    {"separation": 50.0, "stagger": 0.0, "velocity": 5.0},
)
print(forces["sway"])
```

## ForceResults and ResultCache

`ForceResults(surge, sway, yaw, calculation_time=None, convergence_achieved=None, integration_error=None)`
is a dataclass; `to_dict()` returns the three forces. The plotting classes take lists of it.
`ResultCache(max_size=1000)` has `get`, `set`, `clear`, `stats`; the calculator owns one as `.cache`.

## Configuration classes

Fields, limits and defaults are in [configuration_guide.md](configuration_guide.md).

| Class | Purpose |
|-------|---------|
| `VesselConfig` | `length`, `beam`, `draft`, `block_coefficient`, `name`; properties `midship_area` (beam × draft × Cb, m²) and `displacement` |
| `EnvironmentalConfig` | `water_depth`, `water_density`, `current_velocity`; property `is_infinite_depth`; method `is_shallow_for(draft)` (h/T ≤ 1.5) |
| `CalculationConfig` | scenario values and numerical settings |
| `PassingShipConfig` | `moored_vessel`, `passing_vessel`, `environment`, `calculation`, `output_units`, `description` |
| `YAMLConfigParser` | `parse_file(path)`, `parse_string(text)`; supports `!var` and `!eval` |
| `UnitConverter` | `convert(value, from_unit, to_unit)`, `detect_units`, `convert_config` |
| `ConfigurationMerger` | `merge`, `merge_multiple`, `apply_overrides` |

## Formulation functions

Module `digitalmodel.hydrodynamics.passing_ship.formulations`, also exported from the package.
Lengths in m, `rho` in kg/m³, `U` in m/s.

| Function | Signature | Returns |
|----------|-----------|---------|
| `s1_function` | `(x, L)` | 1 − (2x/L)² inside the hull, 0 outside |
| `s2_function` | `(x, L)` | `s1_function(x, L) · 2x/L` |
| `ds1_dx`, `ds2_dx` | `(x, L)` | derivatives of the above |
| `f_kernel` | `(xi, eta, x, y, L1, L2=None)` | `dS1(xi)·dS1(eta)·y / r³` (sway, yaw) |
| `g_kernel` | `(xi, eta, x, y, L1, L2=None)` | `dS1(xi)·dS1(eta)·dx / r³` (surge) |
| `calculate_surge_force_infinite`, `calculate_sway_force_infinite`, `calculate_yaw_moment_infinite` | `(L1=, A1=, L2=, A2=, U=, y=, x=, rho=1025.0)`, or legacy `(L, B, T, Cb, U, y, x, rho)` | N, N, N·m |
| `finite_depth_correction` | `(h, T, L, y, mode='surge', *, accept_placeholder=False)`, mode `'surge'`, `'sway'` or `'yaw'` | factor |
| `calculate_forces_with_depth` | `(vessel_params, passing_params, water_depth=None, rho=1025.0, *, accept_placeholder=False)` | `(surge, sway, yaw)` |

`calculate_forces_with_depth` takes dicts: `vessel_params` with `L`, `B`, `T`, `Cb`;
`passing_params` with `U`, `y`, `x`. The calculator itself calls the `L1/A1/L2/A2` form so that the two vessels differ.

```python
from digitalmodel.hydrodynamics.passing_ship import (
    calculate_sway_force_infinite, calculate_forces_with_depth, finite_depth_correction,
)

sway = calculate_sway_force_infinite(L1=180.0, A1=326.4, L2=200.0, A2=392.0,
                                     U=5.0, y=50.0, x=0.0, rho=1025.0)
surge, sway, yaw = calculate_forces_with_depth(
    {"L": 180.0, "B": 32.0, "T": 12.0, "Cb": 0.85},
    {"U": 5.0, "y": 50.0, "x": 0.0},
    water_depth=50.0, accept_placeholder=True,   # uncited placeholder factor
)
```

## Time history

`generate_time_history(calculator, speed_ms, separation_m, dt=1.0, x_start_factor=-2.0, x_end_factor=2.0)`
moves the passing ship from `x_start_factor × L_moored` to `x_end_factor × L_moored` at `speed_ms`
and returns a `ForceTimeHistory` with arrays `time`, `surge`, `sway`, `yaw`, `stagger` and scalars
`separation`, `speed`. Properties `peak_surge`, `peak_sway`, `peak_yaw` (absolute maxima);
methods `to_dataframe()` and `to_csv(path)`. `ValueError` if speed, separation or `dt` is not finite and positive, if the
window does not run forward, or if fewer than two samples span it.

## Visualization

Module `digitalmodel.hydrodynamics.passing_ship.visualization` (matplotlib).

| Item | Signature |
|------|-----------|
| `ForceDistributionPlotter` | `plot_force_distribution(staggers, forces, title=..., label=None, fig=None)`; `plot_multiple_distributions(staggers, datasets=[(forces, label), ...], title=...)` |
| `ParametricStudyVisualizer` | `plot_2d_parametric`, `plot_3d_surface`, `plot_sensitivity_analysis` |
| `InteractivePlotManager` | `enable_interactivity`, `add_data_cursor`, `add_parameter_sliders` |
| `ComparisonLayoutManager` | `create_grid_layout`, `create_comparison_matrix`, `create_side_by_side` |
| `PlotExporter` | `export(fig, filepath, format='png', dpi=150)`, `export_batch(fig, base_path, formats=[...])` |
| `plot_forces` | `(staggers, forces: list[ForceResults], title=..., export_path=None, interactive=False)` |
| `create_parametric_study` | `(param1, param2, results, param1_name, param2_name, result_name, plot_3d=False)` |
| `create_comparison_plots` | `(datasets, layout='grid', **kwargs)`; each dataset has `staggers` and `forces` |

```python
import numpy as np
from digitalmodel.hydrodynamics.passing_ship import ForceResults, plot_forces

staggers = np.linspace(-300.0, 300.0, 13)
forces = [ForceResults(**calc.calculate_forces(50.0, float(s), 5.0)) for s in staggers]
fig = plot_forces(staggers, forces, export_path="forces.png")
```

(`calc` as in the example above.)

## Exporters

`ResultExporter` and `export_batch_results` are in `digitalmodel.hydrodynamics.passing_ship.exporters`.
They are not exported from the package root. See [integration_guide.md](integration_guide.md#exporters).

## Command line

`python -m digitalmodel.hydrodynamics.passing_ship [options]`. One of `--config` or `--batch` is required;
`--batch` also requires `--input-directory`. The exit code is 1 when a file gives no result or a batch matches no file; the files without a result are named on stderr.

| Option | Default | Meaning |
|--------|---------|---------|
| `--config`, `-c` | | YAML file for one calculation |
| `--batch`, `-b` | off | Process every matching file in `--input-directory` |
| `--input-directory`, `--directory`, `-d` | | Folder with YAML files |
| `--pattern` | `*.yaml` | File pattern (the bundled templates use `.yml`) |
| `--recursive`, `-r` | off | Search sub-folders |
| `--parallel`, `-p N` | 1 | Worker threads, 1 to 100 |
| `--output-directory`, `--output`, `-o` | `results` | Folder, created if missing |
| `--export-json FILE`, `--export-csv FILE` | | Write results |
| `--stagger-range min,max,step` | | Single-configuration sweep allowing fractional positions and steps, e.g. `--stagger-range=-100,100,50` |
| `--dry-run` | off | List what would run |
| `--cache` / `--no-cache` | cache on | Accepted; the single-file and batch paths do not pass it to the calculator |
| `--verbose`, `-v` / `--quiet`, `-q` | | Output level |
| `--plot`, `--plot-format {png,pdf,svg}`, `--interactive` | | Write a plot to the output folder: force curves in `forces.<format>` for a stagger sweep, otherwise one bar per configuration in `comparison.<format>`. `--interactive` also opens the window |

Each file supplies `calculation.lateral_separation` (default 50 m if missing), `stagger_distance` (default 0)
and `passing_velocity`. A single run writes `{"surge", "sway", "yaw"}`; a stagger sweep adds
`stagger_distance` per row; a batch maps each file path to its result.

## Errors

Invalid configuration raises `pydantic.ValidationError` (a `ValueError`). Invalid YAML expressions or
undefined variables raise `ValueError`. There are no module-specific exception classes.
