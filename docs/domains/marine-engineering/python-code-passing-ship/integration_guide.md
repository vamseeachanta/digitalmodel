# Integration Guide

How to get passing-ship results out of the package: the workflow router, force time histories,
file exports and the mooring-response hand-off. The package does not call OrcaFlex, AQWA or ANSYS;
it writes files and arrays you load there. Class details: [api_reference.md](api_reference.md).

## Workflow router (basename `passing_ship`)

`digitalmodel.engine` routes the basename `passing_ship` to
`digitalmodel.hydrodynamics.passing_ship.workflow.router`. The block takes the same fields as the
YAML schema ([configuration_guide.md](configuration_guide.md)) and one extra key, `output_dir`
(default `results`, relative to the input file's folder):

```yaml
basename: passing_ship
passing_ship:
  moored_vessel: {length: 180.0, beam: 32.0, draft: 12.0, block_coefficient: 0.85}
  passing_vessel: {length: 200.0, beam: 35.0, draft: 14.0, block_coefficient: 0.80}
  environment: {water_density: 1025.0}   # infinite depth
  calculation: {stagger_distance: 0.0, lateral_separation: 50.0, passing_velocity: 5.0}
  output_dir: results
```

`lateral_separation` and `passing_velocity` must be positive and `stagger_distance` given; otherwise the
router raises `ValueError`. It writes `<input stem>_passing_ship.csv` (columns `separation_m`,
`stagger_m`, `velocity_m_s`, `surge_N`, `sway_N`, `yaw_Nm`) and replaces `cfg["passing_ship"]` with
`formulation`, `separation_m`, `stagger_m`, `velocity_m_s`, `forces` (`surge_N`, `sway_N`, `yaw_Nm`)
and `results_csv`. The separate `passing_ship_forces` basename is described in
[wang-passing-ship-forces.md](../../hydrodynamics/wang-passing-ship-forces.md).

## Force time history

```python
from digitalmodel.hydrodynamics.passing_ship import (
    PassingShipCalculator, VesselConfig, EnvironmentalConfig, generate_time_history,
)

moored = VesselConfig(length=180.0, beam=32.0, draft=12.0, block_coefficient=0.85)
passing = VesselConfig(length=200.0, beam=35.0, draft=14.0, block_coefficient=0.80)
calc = PassingShipCalculator(moored, passing, EnvironmentalConfig())

fth = generate_time_history(calc, speed_ms=5.0, separation_m=50.0, dt=10.0)
print(fth.peak_sway)                 # N
fth.to_csv("passing_forces.csv")     # columns: time, surge, sway, yaw, stagger
```

The stagger runs from −2 to +2 moored lengths by default; `time` starts at 0 s. This `ForceTimeHistory`
is the input to the mooring-response solver.

## Exporters

`ResultExporter(results)` takes a dict or a list of dicts.

| Method | Output |
|--------|--------|
| `to_json(path)` | `{"metadata": {...}, "results": ...}` |
| `to_csv(path)`, `to_dataframe()`, `to_excel(path)` | one row per dict; nested dicts are flattened with `_`; Excel adds a `Metadata` sheet |
| `to_orcaflex_format(path)` | JSON with `ForceType`, `TimeHistories` (`Time`, `SurgeForce`, `SwayForce`, `YawMoment`), `Units`; uses strictly increasing time values in seconds when supplied, otherwise row indices |
| `to_aqwa_format(path)` | text, one `FORC` and one `MOMT` line per case |
| `to_summary_report(path)` | markdown with statistics |

`export_batch_results(results, output_dir, formats=['json', 'csv', 'summary'])` writes time-stamped files
for a `{config_file: result}` dict; formats are `json`, `csv`, `excel`, `summary`, `orcaflex`, `aqwa`.

`to_orcaflex_format`, `to_aqwa_format` and `to_summary_report` accept the calculator's keys (`surge`,
`sway`, `yaw`) or the long names (`surge_force`, `sway_force`, `yaw_moment`). A missing or non-finite
component raises an error and no file is written. The AQWA writer also reads `heave_force`, `roll_moment`
and `pitch_moment`; the calculator does not compute these, so they are 0 when absent.

```python
rows = [
    {"time": float(t), "surge": float(a), "sway": float(b), "yaw": float(c)}
    for t, a, b, c in zip(fth.time, fth.surge, fth.sway, fth.yaw)
]
from digitalmodel.hydrodynamics.passing_ship.exporters import ResultExporter
exporter = ResultExporter(rows)
exporter.to_csv("forces.csv")
exporter.to_orcaflex_format("orcaflex.json")
exporter.to_aqwa_format("aqwa.dat")
```

The OrcaFlex file is plain JSON, not a native OrcaFlex data file; convert it with your own script.
Both writers change axes. AQWA and OrcaFlex vessel axes are right-handed with +z up, so +y is port and yaw is
positive bow-to-port: the files carry the calculator's sway and yaw negated and its surge unchanged. See the mapping
table in [CONVENTIONS.md](../../../../src/digitalmodel/hydrodynamics/passing_ship/CONVENTIONS.md).

## Mooring response

`ForceTimeHistory` feeds `solve_response(vessel, forces, settings)` and `run_analysis_cases(spec, time_s=..., start_stagger_m=...)`,
a quasi-static line-tension, motion and fender screening. Inputs (`MooredVesselSpec`, `MooringLineSpec`,
`ResponseSettings`, `PassingShipSpec`), stiffness requirements, equations and limits are in
[passing-ship-response.md](../../hydrodynamics/passing-ship-response.md).

## Units

The calculator works in SI. Convert external data before calling it (`PassingShipCalculator.from_imperial`
for vessel data, `UnitConverter` for single values). Exported files are in N, N·m, m and s.
