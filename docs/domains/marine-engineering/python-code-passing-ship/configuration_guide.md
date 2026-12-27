# Configuration Guide

A calculation is described by `PassingShipConfig` (YAML file or Python objects).
All values are SI unless stated. Class and method signatures: [api_reference.md](api_reference.md).

## File structure

```yaml
variables:               # optional; removed before validation
  hull_length: 150.0

moored_vessel:           # required
  length: 150.0          # m, > 0
  beam: 25.0             # m, > 0
  draft: 9.0             # m, > 0
  block_coefficient: 0.75   # (0, 1]
  name: "Generic Cargo Vessel"   # optional

passing_vessel:          # required, same fields
  length: 120.0
  beam: 20.0
  draft: 7.0
  block_coefficient: 0.72

environment:             # required (may be empty: {})
  water_depth: null      # null or omitted = infinite depth; a depth in m is refused by default
  water_density: 1025.0  # kg/m³, 958.65 to 1214 (default 1025)
  current_velocity: 0.0  # m/s, >= 0 (default 0)

calculation:             # required (may be empty: {})
  stagger_distance: 75.0     # m
  lateral_separation: 40.0   # m, >= 10
  passing_velocity: 5.0      # m/s

output_units: "SI"       # only SI output is supported
description: "free text"
```

Keys not in the schema (for example `operational_limits` in `offshore.yml`) are ignored.
`environment` and `calculation` must be present as keys; `moored_vessel` and
`passing_vessel` need all four dimension fields.

## Field limits

| Field | Limit | Default |
|-------|-------|---------|
| `VesselConfig.length`, `beam`, `draft` | > 0 | required |
| `VesselConfig.block_coefficient` | 0 < Cb ≤ 1 | required |
| `EnvironmentalConfig.water_depth` | > 0 or `None` | `None` |
| `EnvironmentalConfig.water_density` | 958.65 to 1214 kg/m³ | 1025.0 |
| `EnvironmentalConfig.current_velocity` | ≥ 0 | 0.0 |
| `CalculationConfig.lateral_separation` | ≥ 10 (or `None`) | `None` |
| `CalculationConfig.num_points` | 10 < n ≤ 500 | 50 |
| `CalculationConfig.integration_tolerance` | 0 < tol ≤ 1e-2 | 1e-6 |
| `CalculationConfig.max_iterations` | 100 < n ≤ 10000 | 1000 |
| `CalculationConfig.cache_size` | 100 < n ≤ 10000 | 1000 |
| `CalculationConfig.depth_modes` | 1 < n ≤ 50 | 10 |
| `CalculationConfig.accept_placeholder_depth_factor` | `true` or `false` | `false` |

Cross-check: the file is rejected if `water_depth` is smaller than the moored vessel draft.
A finite `water_depth` is refused at calculation unless `accept_placeholder_depth_factor` is `true`.
`integration_tolerance` is the absolute and relative tolerance of the force integrals (1/m², yaw 1/m). `depth_modes` is the
number of harmonic terms in the placeholder depth factor. `num_points` and `max_iterations` have no effect, and
setting one gives a warning ([README.md](README.md#known-limitations)).
`stagger_distance`, `lateral_separation` and `passing_velocity` are read by the CLI and the workflow
router; `calculate_forces` takes them as arguments.

## Templates

`src/digitalmodel/hydrodynamics/passing_ship/templates/`:

| File | Scenario | Depth | Separation |
|------|----------|-------|-----------|
| `basic.yml` | 150 m cargo vessel passed by a 120 m supply vessel | 40 m | 40 m |
| `tanker.yml` | 330 m tanker passed by a 250 m tanker, uses `variables`, `!var`, `!eval` | 33 m | 72 m |
| `offshore.yml` | 285 m moored vessel, offshore case | 1500 m | 100 m |

Copy a template and edit it. Load one from the installed package:

```python
from pathlib import Path
import digitalmodel.hydrodynamics.passing_ship as ps
from digitalmodel.hydrodynamics.passing_ship import PassingShipCalculator

tpl = Path(ps.__file__).parent / "templates" / "basic.yml"
calc = PassingShipCalculator.from_config_file(tpl)
cc = calc.calculation_config
print(calc.calculate_forces(cc.lateral_separation, cc.stagger_distance, cc.passing_velocity))
```

## Variables and expressions

`variables:` defines named numbers. `!var name` inserts one; `!eval "expression"` evaluates arithmetic
(`+ - * / **`, unary minus, numbers) in which `var:name` inserts a variable. Function calls, attributes and
subscripts are rejected.

```python
from digitalmodel.hydrodynamics.passing_ship import YAMLConfigParser

cfg = YAMLConfigParser().parse_string("""
variables:
  L: 150.0
moored_vessel: {length: !var L, beam: !eval "var:L / 6", draft: 9.0, block_coefficient: 0.75}
passing_vessel: {length: 120.0, beam: 20.0, draft: 7.0, block_coefficient: 0.72}
environment: {water_depth: null}
calculation: {stagger_distance: 0.0, lateral_separation: 40.0, passing_velocity: 5.0}
""")
print(cfg.moored_vessel.beam, cfg.environment.is_infinite_depth)   # 25.0 True
```

## Merging and overrides

```python
from digitalmodel.hydrodynamics.passing_ship import ConfigurationMerger

merger = ConfigurationMerger()
merged = merger.merge({"environment": {"water_depth": 40.0}}, {"environment": {"water_depth": 25.0}})
```

`merge_multiple(list_of_dicts)` merges in order; `apply_overrides(config, overrides)` returns a new
`PassingShipConfig`. There is no `extends:`/inheritance key in YAML.

## Units

`UnitConverter().convert(value, from_unit, to_unit)` handles length (`m`, `ft`), force (`N`, `kN`, `MN`, `lbf`, `kip`),
moment (`N.m`, `kN.m`, `MN.m`), velocity (`m/s`, `knots`, `kt`, `ft/s`) and density (`kg/m3`, `sg`).
An unknown unit, or two units of different kinds, raises `ValueError`. For Imperial vessel data use
`PassingShipCalculator.from_imperial`. Unit table for the module: [CONVENTIONS.md](../../../../src/digitalmodel/hydrodynamics/passing_ship/CONVENTIONS.md).

## Python configuration

```python
from digitalmodel.hydrodynamics.passing_ship import (
    PassingShipConfig, VesselConfig, EnvironmentalConfig, CalculationConfig,
)

config = PassingShipConfig(
    moored_vessel=VesselConfig(length=180.0, beam=32.0, draft=12.0, block_coefficient=0.85),
    passing_vessel=VesselConfig(length=200.0, beam=35.0, draft=14.0, block_coefficient=0.80),
    environment=EnvironmentalConfig(water_depth=50.0),
    calculation=CalculationConfig(stagger_distance=0.0, lateral_separation=50.0, passing_velocity=5.0),
)
```
