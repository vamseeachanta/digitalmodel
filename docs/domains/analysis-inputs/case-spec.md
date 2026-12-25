# Solver-neutral case spec

`digitalmodel.analysis_inputs.case_spec` defines one case spec for every solver and expands a base spec into a parametric matrix (#7287).

## Sections

| Key | Type | Content |
| --- | --- | --- |
| `case_id` | string | Letters, digits, `.`, `_`, `-`; expanded cases append a 10-character hash of their parameters |
| `basis` | object | `status` (`cited`, `synthetic` or `project`) and `statement` of where the values come from |
| `structure` | object | Structure type and its geometry |
| `line_types` | list of objects | Pipe, chain, wire or cable properties |
| `environment` | object | Water depth, waves, current and wind |
| `soil` | object | Soil type and strength profile |
| `load_case` | object | Name and type of the load case |
| `analysis` | object | Solver and analysis settings |
| `parameters` | object | Set by the expanders: the values varied in this case |

Table 1. Case spec sections; the schema is `CASE_SPEC_SCHEMA`. It fixes the sections, not their contents.

## Expanders

- `full_factorial(base, axes)` gives every combination of the values at dotted paths, for example `environment.wave.hs_m` or `line_types.0.outer_diameter_m`. The last axis varies fastest. A path must already exist in the base spec. `case_id`, `basis` and `parameters` cannot be varied.
- `latin_hypercube(base, ranges, n_samples=..., seed=...)` puts one sample in each of `n_samples` equal strata of every uniform range (McKay, Beckman and Conover (1979), Technometrics 21(2), 239-245). The same seed gives the same cases.
- `dump_yaml(cases, path)` writes the cases as one YAML list.

The expanders supply no engineering values. Every number comes from the base spec and the ranges.
The pile axial generator (`geotechnical.pile_axial_cases`, #7316) and the mudmat generator (`geotechnical.mudmat_vhm`, #7319) use the same section names.

## Not yet covered

The bridge from a case spec to a `solvers/orcaflex/modular_generator` spec is not built yet. Writers for other solvers come later, and the curated example dataset is also not yet in place (#7287).
