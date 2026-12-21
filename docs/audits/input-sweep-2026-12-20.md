# Input sweep · 20 December 2026

**920 of 1,553 public functions returned a finite number or a pass after a substitution.**
268 did so for NaN and 907 for a negative value. The sets overlap.
The [CSV](input-sweep-2026-12-20.csv) has 4,319 open findings from 14,476 substitutions.
100 substitutions reversed a verdict in 41 functions.

The 19 December sweep in [#5364](https://github.com/vamseeachanta/digitalmodel/issues/5364) reported 687 of 1,547 functions (258 NaN, 654 negative).
Of the 920 flagged functions, 730 had findings on direct arguments and 190 only on
nested fields or sequence elements. This sweep also kept signed inputs that the first
sweep filtered by name. The lost list prevents a function-by-function comparison.
All 15 functions named in #5364 appear in the CSV. Signed quantities and Boolean
predicates need review. Mark a case harmless only with a reason.

**Status on 20 December 2026.** The sweep ran before the first fixes (#5369). The list now marks 2,258 findings as fixed and 2,134 as harmless; 0 are open. 16 of the marked rows come from the list in #5369, because this sweep did not report them; their valid result is blank. All 100 verdict reversals have a status (PRO-58): 26 are refused by PRO-58, 53 were already refused on main and 21 are harmless, each with its reason. A rerun on the PRO-58 branch found 3 more reversals in `is_self_righting`; they are added to the list as fixed. All 516 `naval_architecture` rows are fixed or harmless, each with its reason (PRO-57); 3 rows for `topside_gz`, which postdates the sweep, come from the `naval_architecture` rerun of 20 December. Every structural and fatigue row has a status (PRO-60): 270 are refused by PRO-60, 40 were already refused on main and 130 are harmless, each with its reason. PRO-87 checked the review notes on the sweep pull requests: a negative `can_layout` interface is a signed elevation and is now harmless; the other corrections let valid zero, `None`, masked or single-pass inputs through and change no row. The counts below are from the sweep and do not change with the status.

## Functions with findings / functions called

Each pair counts distinct functions in a module group. Groups with no successful baseline are omitted.

| Group | Count | Group | Count | Group | Count |
|---|---:|---|---:|---|---:|
| `naval_architecture` | 135/219 | `hydrostatics` | 6/6 | `marine_operations` | 2/4 |
| `structural` | 89/122 | `production_engineering` | 6/7 | `materials` | 2/5 |
| `hydrodynamics` | 83/163 | `wind` | 6/8 | `process_piping` | 2/4 |
| `solvers` | 79/113 | `wind_propulsion` | 6/6 | `riser_fatigue` | 2/2 |
| `subsea` | 78/150 | `alt_fuel_ship_sizing` | 4/9 | `specialized` | 2/7 |
| `drilling_riser` | 66/87 | `orcawave` | 4/12 | `thermal` | 2/9 |
| `marine_ops` | 63/82 | `power` | 4/8 | `workflows` | 2/7 |
| `asset_integrity` | 38/77 | `weather_window` | 4/4 | `ansys` | 1/5 |
| `well` | 30/49 | `corrosion_allowance` | 3/9 | `benchmarks` | 1/1 |
| `cathodic_protection` | 22/80 | `current_loads` | 3/8 | `corrosion` | 1/1 |
| `installation` | 20/26 | `data_systems` | 3/3 | `lifting_lug` | 1/6 |
| `wind_energy` | 19/21 | `economics` | 3/3 | `mooring_analysis_workflow` | 1/2 |
| `fatigue` | 16/22 | `foam_system` | 3/4 | `nde` | 1/1 |
| `field_development` | 13/19 | `reservoir` | 3/4 | `production_chemistry` | 1/2 |
| `geotechnical` | 13/58 | `residual` | 3/3 | `reporting` | 1/1 |
| `tug` | 11/13 | `verification_uncertainty` | 3/4 | `riser_results` | 1/1 |
| `cad` | 10/11 | `viv_screening` | 3/3 | `seismic` | 1/2 |
| `motion_forecast` | 10/10 | `wave_loads` | 3/5 | `verification` | 1/2 |
| `code_checks` | 9/20 | `common` | 2/4 | `bha_database` | 0/1 |
| `orcaflex` | 8/13 | `floating_wind` | 2/3 | `mooring_fatigue` | 0/1 |
| `infrastructure` | 7/18 | `hull_wastage_screen` | 2/2 | `mooring_resilience` | 0/1 |

## 30 functions with the largest effect

A reversal ranks first, followed by a nonzero result becoming zero, another numeric
change and an unchanged answer. All 30 below had reversals, ordered by reversal count,
then NaN reversals, then qualified name. One example per function is shown.
A reversal can affect a single check inside a larger result. A bare Boolean uses `True` as pass.

| Group | Function | Reversals | Example input | Valid → substituted |
|---|---|---:|---|---|
| `structural` | `assess_plate_uniform_loss` | 13 | NaN `geometry.width` | `passes=False` → `passes=True` |
| `installation` | `concrete_crushing_check` | 7 | NaN `bend_radius` | `passes=False` → `passes=True` |
| `structural` | `axial_compression_uc` | 5 | NaN `section.outer_diameter` | `passes=False` → `passes=True` |
| `structural` | `mooring_chain` | 5 | NaN `design_life_years` | `passes=False` → `passes=True` |
| `structural` | `pipeline_girth_weld` | 5 | NaN `design_life_years` | `passes=False` → `passes=True` |
| `structural` | `scr_touchdown` | 5 | NaN `design_life_years` | `passes=False` → `passes=True` |
| `subsea` | `api_combined_loading_external_check` | 4 | NaN `D` | `pass=False` → `pass=True` |
| `naval_architecture` | `is_directionally_stable` | 4 | negative `Nr_prime` | `False` → `True` |
| `subsea` | `manifold_balance` | 3 | NaN `p_header` | `wells[1].feasible=False` → `wells[1].feasible=True` |
| `subsea` | `well_balance` | 3 | NaN `dp_jumper` | `feasible=False` → `feasible=True` |
| `solvers` | `is_within_range` | 3 | NaN `min_value` | `False` → `True` |
| `structural` | `combined_loading_internal_overpressure` | 3 | negative `gamma_m` | `passes=False` → `passes=True` |
| `tug` | `berthing_energy` | 3 | negative `eccentricity_coefficient` | `adequate=False` → `adequate=True` |
| `asset_integrity` | `evaluate_plate_metal_loss` | 2 | negative `gamma_m` | `acceptable=False` → `acceptable=True` |
| `hydrodynamics` | `assess_quad_mesh` | 2 | negative `nodes[1][0]` | `panels[0].checks.convexity.status=fail` → `panels[0].checks.convexity.status=pass` |
| `installation` | `smys_stress_check` | 2 | negative `outer_diameter` | `passes=False` → `passes=True` |
| `production_engineering` | `size_esp` | 2 | negative `dynamic_fluid_level_m` | `checks[0].passes=False` → `checks[0].passes=True` |
| `structural` | `tube_end` | 2 | negative `actions[0]` | `asme_intensity.passes=False` → `asme_intensity.passes=True` |
| `subsea` | `feasibility` | 2 | negative `stack.mass_air` | `feasible=False` → `feasible=True` |
| `subsea` | `bending_from_radius` | 2 | negative `youngs_modulus` | `passed=False` → `passed=True` |
| `subsea` | `api_propagating_buckle_check` | 2 | negative `depth` | `pass=False` → `pass=True` |
| `weather_window` | `assess_weather_window` | 2 | negative `hs_timeseries[2]` | `screening_status=fail` → `screening_status=pass` |
| `asset_integrity` | `check_upper_limit` | 1 | negative `value` | `ok=False` → `ok=True` |
| `cathodic_protection` | `api_rp_1632.check_protection_potential` | 1 | negative `measured_potential_V_CSE` | `pass=False` → `pass=True` |
| `cathodic_protection` | `iso_15589_2.check_protection_potential` | 1 | negative `measured_V_AgAgCl` | `pass=False` → `pass=True` |
| `common` | `within_limit` | 1 | negative `value` | `False` → `True` |
| `common` | `within_limit_each` | 1 | negative `values` | `False` → `True` |
| `infrastructure` | `evaluate_g42` | 1 | negative `reference_temperature_c` | `passes=False` → `passes=True` |
| `marine_ops` | `rods_parted` | 1 | negative `static_peak_load_lbs` | `False` → `True` |
| `residual` | `is_significant` | 1 | negative `rmse_after` | `False` → `True` |

## Rerun

From the repository root on Linux with Python 3.12 and the project dependencies available, run

```sh
PYTHONHASHSEED=0 python3.12 scripts/audits/input_sweep.py --workers 8 --timeout 3
```

The command replaces the CSV and prints group counts. Use `--output` to keep reviewed statuses.
For one package add `--module digitalmodel.weather_window --output findings.csv`.
The sweep runs outside the PR gate.

The sweep used 1,124 test-based baselines and 429 from signatures and defaults.
It tries up to six literal examples per function, selected fixtures and small synthetic inputs.
A baseline needs 1–40 numeric inputs and a finite numeric result or verdict, excluding
`details`. Domain validity of synthetic inputs remains unverified.
Each call runs in a separate process for up to three seconds. Positive values change sign.
Zero and existing negatives become −1, or −2 for −1. Booleans stay fixed.
The CSV records the highest-ranked comparable field per substitution. Exceptions,
timeouts and results without a comparable number or pass are omitted.
The sweep skips file writers, network calls and solver launches. This run used
NumPy 1.26.4, SciPy 1.17.1 and pandas 2.3.3. Of 1,572 candidate modules, 106 failed
to load, including 93 with missing imports. Two baseline attempts and seven
substitutions timed out. Sequence outputs compare by position. In repeat runs with
NaN in `generate_sweep`, the first changed case varied with the order of the results.

A cold `digitalmodel.sections` import took 79 seconds, including 63 seconds in
Matplotlib's font manager. Loading the analysis dependencies on first use reduced
the import to under a second.
