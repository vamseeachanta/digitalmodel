# Rigid-jumper installation knowledge pack

| Header | Value |
| --- | --- |
| Module | installation/jumper_installation |
| Repository | digitalmodel |
| Package | src/digitalmodel/installation/jumper_installation |
| Pack revision | 1 |
| Code revision | 29a87f1aba14aa22067794846aa5c2ec8bf407c1 |
| Analysis family | OrcaFlex installation; analytical screening |
| QA family | IN |
| Quality manager role | OrcaFlex installation quality manager |
| Status | DRAFT |

Citations refer to the code revision above, except all implementation-map YAML citations use the map file revision in section 9; checks below are proposed acceptance criteria, not solver clearance.

Accuracy update, 2026-12-18: statements marked `main 205ab782a` were checked against that revision; all other citations keep the code pin above.

**2026-12-26 update to the pinned review below**

The sweep now uses unrounded phase ratios (F4). Static lowering includes
submerged rigging assuming solid steel at 7850 kg/m³ (F6). The self-weight
flag requires a boolean (F2), and an ERROR row stops export with its cause
(F3). See `tests/installation/test_review_findings_8000.py`.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 0 | 2026-10-18 | Initial implementation inventory and regression evidence; physical validation remains open |
| 1 | 2026-10-25 | Replace the untraceable QA reference with an explicit local proposal basis and record the missing engineering derivation before gate clearance |

### Lift dynamic factor, 2026-12-19 (#5200)

Rows below that describe `DAF_LIFT`, or a lift factor of 1.10 without a config, describe the code pin. The current code differs:

- The lift factor has no default. The config carries `daf_liftoff` (a project value) or `lift_location` (`onshore`, `inshore` or `offshore`), and the calculation refuses neither or both.
- With `lift_location` the factor is DNVGL-ST-N001 (2016) Table 16-1 at the static hook load, jumper plus rigging. It is 1.35 at 50 t offshore.
- Each result names the basis of its factor in `daf_basis` and `lift_daf_basis`.
- The splash zone factor `DAF_SPLASH` is unchanged. It is a project value with no clause.

## 1. Purpose and scope

The main path loads two JSON catalogs, sweeps selected combinations, evaluates five installation phases, and writes case CSV and summary JSON through `router`. [src/digitalmodel/installation/jumper_installation/workflow.py:L24-L49] On main, when the settings carry a `metrology` block, `router` also adds `summary["metrology"]` from `check_metrology` (fixed A/B end poses against survey means and seeded Gaussian draws, validated by pydantic models that forbid extra keys, NaN/inf and booleans); this pack's sections do not otherwise cover it. [src/digitalmodel/installation/jumper_installation/workflow.py:L33-L36] (main 205ab782a) [src/digitalmodel/installation/jumper_installation/metrology.py:L194-L240] (main 205ab782a)

`run_single_case` combines lift-off, in-air bending, splash-zone loading, lowering and tie-in deflection; its verdict uses the maximum of the rounded phase utilisations. [src/digitalmodel/installation/jumper_installation/calculations.py:L294-L335]

The engine dispatches `basename: jumper_installation` to this package, separately from the `installation` branch; the routing registry calls the enclosing installation domain beta. [src/digitalmodel/engine.py:L289-L298] [docs/registry/module-routing.yaml:L557-L562]

The lowering model uses a scalar peak heave amplitude and one derived wave period; it does not resolve a time history, sling geometry or a directional wave phase in that calculation. [src/digitalmodel/installation/jumper_installation/calculations.py:L223-L245]

UNVERIFIED: physical applicability outside a checked design basis, independent benchmark accuracy, and engineering suitability of the supplied screening factors remain unestablished; see item O1 in section 10.

## 2. Inputs and outputs

### Input contract

Ranges below distinguish implemented acceptance from the stricter proposed G0 checks; `_float` enforces finiteness but not positivity; on main it also rejects booleans before conversion [src/digitalmodel/installation/jumper_installation/workflow.py:L221-L229] (main 205ab782a). [src/digitalmodel/installation/jumper_installation/workflow.py:L221-L238]

| Input | Unit | Implemented range / default | Source |
| --- | --- | --- | --- |
| `vessels.catalog`, `jumpers.catalog` | path | Required by `router`; UTF-8 JSON keys `vessels`, `common_properties`, `jumpers`; relative paths use config directory | [src/digitalmodel/installation/jumper_installation/calculations.py:L51-L69] [src/digitalmodel/installation/jumper_installation/workflow.py:L24-L28] [src/digitalmodel/installation/jumper_installation/workflow.py:L200-L212] |
| `vessels.selected`, `jumpers.lengths_m` | name, m | Empty lists if absent; exact catalog lookup; lengths converted with `float` | [src/digitalmodel/installation/jumper_installation/workflow.py:L61-L65] [src/digitalmodel/installation/jumper_installation/calculations.py:L344-L348] |
| `sweep.depths_m`, `sweep.hs_m` | m | Empty lists if absent; depth converted with `int`, wave height with `float`; no range check here | [src/digitalmodel/installation/jumper_installation/workflow.py:L61-L65] |
| `constants.daf_liftoff`, `daf_splash`, `cs_slamming`, `cd_cylinder`, `ca_cylinder`, `wire_allowable_factor`, `bending_allowable` | dimensionless | Required finite scalars; coefficient provenance is O1, not a licensed-standard attestation | [src/digitalmodel/installation/jumper_installation/workflow.py:L66-L84] [src/digitalmodel/installation/jumper_installation/workflow.py:L221-L228] |
| `rigging_mass_kg`, `v_lowering`, `v_current`, `splash_submerged_length_m`, `cable_unit_weight_sub_n_per_m`, `tie_in_tolerance_mm` | kg; m/s; m/s; m; N/m; mm | Required finite scalars; no sign check | [src/digitalmodel/installation/jumper_installation/workflow.py:L68-L80] [src/digitalmodel/installation/jumper_installation/workflow.py:L221-L228] |
| `reference_hs`, `tp_coefficient`, `go_marginal_threshold`, `nogo_utilisation` | m; s/√m; dimensionless; dimensionless | Required finite scalars; `reference_hs` is stored in config but not used by the five calculations | [src/digitalmodel/installation/jumper_installation/workflow.py:L81-L84] [src/digitalmodel/installation/jumper_installation/calculations.py:L72-L85] [src/digitalmodel/installation/jumper_installation/calculations.py:L94-L291] |
| `physical_constants.seawater_density_kg_m3`, `gravity_m_s2` | kg/m³; m/s² | Required finite scalars | [src/digitalmodel/installation/jumper_installation/workflow.py:L85-L86] [src/digitalmodel/installation/jumper_installation/workflow.py:L221-L228] |
| `lift_span_model.lift_span_fraction`, `moment_coeff`; `tiein_span_model.tiein_unsupported_span_fraction`, `deflection_coeff` | dimensionless | Required finite scalars; no positivity check | [src/digitalmodel/installation/jumper_installation/workflow.py:L87-L95] [src/digitalmodel/installation/jumper_installation/workflow.py:L221-L228] |
| `lift_span_m`, `tiein_unsupported_span_m` | m | Missing or null → `None`; supplied override must be finite and > 0 m; otherwise the calculation uses fraction × horizontal span | [src/digitalmodel/installation/jumper_installation/workflow.py:L231-L238] [src/digitalmodel/installation/jumper_installation/calculations.py:L137-L142] [src/digitalmodel/installation/jumper_installation/calculations.py:L267-L272] |
| `tiein_span_model.include_self_weight` | Boolean | Default false; converted using Python `bool` rather than a typed Boolean parser | [src/digitalmodel/installation/jumper_installation/workflow.py:L90-L95] |
| Jumper/common catalog fields | m, kg/m, N/m, m⁴, Pa | `length_m`, `horizontal_span_m`, `od_m`, `mass_per_meter.total_air_kg_per_m`, air/submerged weights, `i_steel_m4`, `smys_pa`, `youngs_modulus_pa`; direct dictionary access | [src/digitalmodel/installation/jumper_installation/calculations.py:L104-L108] [src/digitalmodel/installation/jumper_installation/calculations.py:L126-L147] [src/digitalmodel/installation/jumper_installation/calculations.py:L265-L279] |
| Capacity/motion catalog fields | te; te; m/m | `crane_main.swl_max_te`, `main_wire_mbl_te`, `motion_characteristics.heave_rao.peak_amplitude_m_per_m`; direct dictionary access | [src/digitalmodel/installation/jumper_installation/calculations.py:L190-L192] [src/digitalmodel/installation/jumper_installation/calculations.py:L230-L235] |
| `output_dir`; config location metadata | path | Output directory defaults to `results`; config directory, config-file parent, then current directory determine relative paths | [src/digitalmodel/installation/jumper_installation/workflow.py:L193-L218] |
| Direct calculation calls without config | mixed SI | Fallbacks when config is `None`: lift/splash DAF 1.10/1.30; bending/wire allowable fractions 0.6/0.85; density 1025.0 kg/m³; gravity 9.80665 m/s²; period coefficient 4.0 s/√m; marginal/no-go thresholds 0.85/1.0. A supplied config missing an attribute raises through `getattr` | [src/digitalmodel/installation/jumper_installation/calculations.py:L18-L42] [src/digitalmodel/installation/jumper_installation/calculations.py:L45-L48] [src/digitalmodel/installation/jumper_installation/calculations.py:L72-L85] |

Lift-off is mass-based: `hook_load_te = mass_total * daf_lift / 1000.0`, independent of `gravity_m_s2` despite reading it; splash and lowering convert force in N to `te` by dividing by gravity and 1000. The implementation reports stresses in MPa, moments in kN·m and deflection in mm. [src/digitalmodel/installation/jumper_installation/calculations.py:L100-L106] [src/digitalmodel/installation/jumper_installation/calculations.py:L193-L204] [src/digitalmodel/installation/jumper_installation/calculations.py:L155-L158] [src/digitalmodel/installation/jumper_installation/calculations.py:L232-L244] [src/digitalmodel/installation/jumper_installation/calculations.py:L276-L290]

UNVERIFIED: a global coordinate origin, positive-depth convention and RAO phase convention are not specified by this scalar interface; see O2 in section 10.

### Output contract

| Output | Unit / format | Contents and default behaviour | Source |
| --- | --- | --- | --- |
| `run_single_case` dictionary | mixed SI and te | Five phase dictionaries, phase utilisations, overall status and governing phase; load/capacity ratio determines each phase status | [src/digitalmodel/installation/jumper_installation/calculations.py:L110-L118] [src/digitalmodel/installation/jumper_installation/calculations.py:L315-L335] |
| Sweep results / DataFrame | list / pandas table | Cartesian nesting: selected vessel, jumper, depth, Hs; failed cases become `ERROR` rows | [src/digitalmodel/installation/jumper_installation/calculations.py:L344-L399] |
| `<input stem>_jumper_installation_cases.csv` | UTF-8 CSV | One row per case, coordinates of sweep, period in s, statuses and dimensionless phase utilisations | [src/digitalmodel/installation/jumper_installation/workflow.py:L31-L37] [src/digitalmodel/installation/jumper_installation/workflow.py:L128-L155] |
| `<input stem>_jumper_installation_summary.json` | UTF-8 JSON | Summary plus complete case dictionaries; `screening_status` maps `NO_GO` to fail and other normal statuses to pass | [src/digitalmodel/installation/jumper_installation/workflow.py:L99-L125] [src/digitalmodel/installation/jumper_installation/workflow.py:L158-L171] |
| Returned config / console | dictionary / text | Replaces `jumper_installation` settings with results; adds output paths; prints a self-check | [src/digitalmodel/installation/jumper_installation/workflow.py:L39-L49] [src/digitalmodel/installation/jumper_installation/workflow.py:L174-L190] |

## 3. Method and governing standards

These equations describe the implementation, not independently validated design criteria. [src/digitalmodel/installation/jumper_installation/calculations.py:L94-L291]

| Method | Implementation and reference boundary | Source |
| --- | --- | --- |
| Period | `hs_to_tp`: coefficient × √Hs; the demo explicitly calls this a screening simplification | [src/digitalmodel/installation/jumper_installation/calculations.py:L72-L74] [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L208-L215] |
| Lift-off | `calc_phase_1_liftoff`: (air mass per length × length + rigging mass) × lift factor / 1000, divided by maximum crane SWL; radius-dependent crane curves are not read in this function | [src/digitalmodel/installation/jumper_installation/calculations.py:L100-L118] |
| Bending | `calc_phase_2_inair_bending`: effective distributed air load × span² / moment coefficient; stress = moment × OD / (2I); utilisation = stress / (allowable fraction × SMYS) | [src/digitalmodel/installation/jumper_installation/calculations.py:L126-L159] |
| Splash | `calc_phase_3_splash`: projected area = OD × capped submerged length; wave speed = πHs/Tp; relative speed adds lowering speed; quadratic slam and drag add to air weight before amplification | [src/digitalmodel/installation/jumper_installation/calculations.py:L170-L204] |
| Lowering | `calc_phase_4_lowering`: submerged jumper weight + cable weight × depth; added mass from cylindrical displacement; inertial load from scalar heave amplitude × angular frequency²; total divided by wire factor × MBL | [src/digitalmodel/installation/jumper_installation/calculations.py:L216-L245] |
| Tie-in / additional current-force implementation | `calc_phase_5_tiein`: distributed current load proportional to density × drag coefficient × OD × current speed²; optional vertical weight enters `hypot`; deflection proportional to resultant load × span⁴ / (deflection coefficient × EI) | [src/digitalmodel/installation/jumper_installation/calculations.py:L254-L290] |
| Aggregation | `status_from_utils`: `NO_GO` above configured upper threshold, `MARGINAL` at or above lower threshold, otherwise `GO`; empty mapping behaves as zero utilisation; `governing_phase` returns `N/A` for empty mapping | [src/digitalmodel/installation/jumper_installation/calculations.py:L77-L91] |

The demo's report reference list names DNV-RP-H103, *Modelling and Analysis of Marine Operations*, 2011; DNV-ST-N001, *Marine Operations and Marine Warranty*, 2021; DNV-OS-F101, *Submarine Pipeline Systems*, 2021 (pipe stress limits); API 17R, *Subsea Production System Connectors*, 2015 (tie-in tolerance basis); and API 5L, *Line Pipe*, 2018 (X65 material properties), without clause titles in that list; clause text not checked against the licensed copy. [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L1270-L1276]

UNVERIFIED: the governing editions, clause titles, coefficient provenance and applicability of all five references to each screening equation, including the API 17R tie-in tolerance and API 5L SMYS bases, have not been established; no standard's tabulated value is reproduced here; see O1 in section 10.

The workflow JSON writer emits `summary` and `cases` with no `Citation` sidecar in its payload construction; provenance work is O1 rather than an assertion that a standards check passed. [src/digitalmodel/installation/jumper_installation/workflow.py:L158-L171]

## 4. Validated worked examples

Validated examples: 0; the located durable workflow asserts consistency with its own outputs, and the demo golden test compares serialized module results with a frozen output list. [tests/workflows/test_durable_workflows.py:L113-L136] [examples/demos/gtm/tests/test_demo_05_baseline_golden.py:L68-L107]

| Regression case | Input / expected result / tolerance basis | Existing test node ID | Last offline result |
| --- | --- | --- | --- |
| R1 durable small sweep | `examples/workflows/jumper-installation/input.yml`; exactly 3 rows, Hs ordered as in fixture, monotonic maximum utilisation, splash-zone governing, pass status; maximum compared using pytest's default `approx` | `tests/workflows/test_durable_workflows.py::test_workflow_registry[jumper-installation]` | PASS at the code pin; assertions [tests/workflows/test_durable_workflows.py:L113-L136] |
| R2 demo golden sweep | `examples/demos/gtm/inputs/demo_05_jumper.yml`; exact ordered equality to `examples/demos/gtm/tests/fixtures/golden/demo_05_baseline_results.json`, with no numeric tolerance | `examples/demos/gtm/tests/test_demo_05_baseline_golden.py::test_produced_results_equal_golden_in_order_field_by_field` | PASS at the code pin; assertion [examples/demos/gtm/tests/test_demo_05_baseline_golden.py:L96-L107] |
| R3 lift-span regression | Same demo input; expected span 37.5 m, effective load 997.14 N/m, moment 175.28 kN·m and stress 327.84 MPa; moment and stress absolute error < 0.1 in kN·m and MPa respectively; tolerance is a regression assertion, not an independent validation basis | `examples/demos/gtm/tests/test_demo_05_baseline_golden.py::test_phase2_inair_bending_scales_and_is_bounded` | PASS at the code pin; assertions [examples/demos/gtm/tests/test_demo_05_baseline_golden.py:L166-L189] |
| R4 current-only tie-in regression | Same demo input; zero vertical self-weight contribution, resultant/current difference < 0.01 N/m, expected anchor deflection 7.036 mm with absolute difference (mm) < 0.01; tolerance is a regression assertion | `examples/demos/gtm/tests/test_demo_05_baseline_golden.py::test_phase5_tiein_current_only_lateral_never_governs` | PASS at the code pin; assertions [examples/demos/gtm/tests/test_demo_05_baseline_golden.py:L192-L223] |

The demo rebinds its calculation functions to this package before chart generation; these tests therefore exercise the shared calculations rather than only the earlier copied function bodies. [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L751-L764]

Execution protocol: use the pinned tree in a temporary copy for tests writing alongside input files; `PYTHONPATH=src uv run --no-sources python -m pytest <node-or-paths> -q -rA -p no:cacheprovider --basetemp=<scratch>`; run R1 separately from the demo suites because combining them fails collection through a `tests` package clash. R2–R4 demo suites rewrite the tracked `examples/demos/gtm/output/demo_05_jumper_installation_report.html`, so run them in the temporary copy as well; do not invoke the demo's solver-adjacent paths as an engineering reference. [tests/workflows/test_durable_workflows.py:L61-L92] [src/digitalmodel/installation/jumper_installation/workflow.py:L31-L37]

## 5. QA gates

G0–G5 are local groupings for input review, model loading, statics, startup dynamics, diffraction and evidence compilation. The earlier reference, “AQG r0”, has no retrievable title, revision record or supporting sections in the inspected repository; it is not used as acceptance authority. The table defines proposed checks to reproduce; an offline screening regression does not clear a solver gate.

The repository reference for the retained numerical proposals is *Rigid-jumper installation knowledge pack*, pack revision 1, section 5.1, “Local acceptance basis, revision 0”, in `src/digitalmodel/installation/jumper_installation/docs/agent-pack.md`. Sections 5.1.1–5.1.3 give the selection basis, calculation and qualification gap for each limit. These locally proposed limits are assumed, based on previous experience; they are not established engineering acceptance limits. C07/C08 balance acceptance and C09 duration/tension acceptance remain NOT_RUN pending the independent basis and approval recorded in O6. Code citations below establish the implemented quantities only.

| Gate / check | Applicability and module-specific executable procedure | Numeric pass criterion and unit | Evidence / present limit |
| --- | --- | --- | --- |
| G0 / C01 typed input | Applicable. Parse input and both catalogs; before `_workflow_config`, compare external scalar types, axis lengths and every numeric design-basis field; reject Boolean/nonnumeric depth, fractional depth and string Boolean | 0 type violations, 0 nonfinite scalars, 0 missing fields; count | Input audit; current coercion sites require explicit review [src/digitalmodel/installation/jumper_installation/workflow.py:L52-L96] |
| G0 / C02 physical domain | Applicable. Check positive length, OD, I, E, SMYS, SWL, MBL, density, gravity, period coefficient, tolerance and denominator coefficients; check nonnegative depths, masses, weights, speeds and Hs, with Hs strictly positive for the period division; require upper status threshold ≥ lower threshold | 0 violated inequalities; count; quantities in m, m⁴, Pa, te, kg, N/m, m/s, kg/m³, m/s², s/√m, mm and dimensionless | Design-basis audit; `_float` alone checks only finiteness [src/digitalmodel/installation/jumper_installation/workflow.py:L221-L238] [src/digitalmodel/installation/jumper_installation/calculations.py:L179-L192] |
| G0 / C03 complete sweep | Applicable. Compare the Cartesian-product count to `run_parametric_sweep` results; require every row's five phase results and finite utilisations before `_case_row` | Absolute count difference = 0 cases; ERROR rows = 0 cases; missing phases = 0 phases | Sweep manifest and error ledger [src/digitalmodel/installation/jumper_installation/calculations.py:L357-L399] [src/digitalmodel/installation/jumper_installation/workflow.py:L128-L146] |
| G0 / C04 output integrity | Applicable. Re-read CSV/JSON written by `router`; match each phase status to its unrounded ratio and compare the summary maximum to persisted case maximum; check `status_from_utils({})` and a nonfinite utilisation cannot count as an evaluated case | 0 contradictory statuses; maximum absolute difference ≤ 0.0001 dimensionless; empty/nonfinite cases accepted = 0 cases | R1 covers normal readback; malformed-case checks expose O3 [tests/workflows/test_durable_workflows.py:L122-L136] [src/digitalmodel/installation/jumper_installation/calculations.py:L77-L91] |
| G0 / C05 paths and provenance | Applicable. Resolve default catalog files and configured output location; require output inside approved artifact root; fingerprint input/catalog files and compare emitted fingerprint with recomputation | Missing paths = 0 files; escaping paths = 0 paths; fingerprint mismatches = 0 files | Manual path/manifest audit; fingerprint emission is absent from the current writer, O5 [src/digitalmodel/installation/jumper_installation/calculations.py:L15-L16] [src/digitalmodel/installation/jumper_installation/workflow.py:L158-L171] [src/digitalmodel/installation/jumper_installation/workflow.py:L193-L218] |
| G1 / C06 load | Applicable at an OrcaFlex handoff. `router` writes CSV/JSON, so first require a separately generated model, explicit target version and manifest tied to its screening case; load in matching-version demo where supported, otherwise load through the licensed program interface in an authorised environment | 0 load errors; 0 warnings; absolute object-count difference = 0 objects | NOT_RUN: this package emits no model or target-version record; never load CSV as an OrcaFlex deck [src/digitalmodel/installation/jumper_installation/workflow.py:L24-L49] |
| G2 / C07 hand arithmetic | Applicable per lowering stage. Independently sum payload/rigging mass for lift-off: compare `hook_load_te` with mass × lift factor / 1000, independent of `gravity_m_s2`; for splash and lowering, sum air force, slam/drag and cable/submerged loads and compare `hook_load_splash_te` and `max_tension_te` after force conversion with declared gravity; check span-based moment, stress and deflection separately | Proposed hook/load relative difference ≤ 2.0 %; basis: section 5.1.1. Stress/deflection absolute difference bounded by declared rounding of 0.01 MPa and deflection error (mm) ≤ 0.0001 | NOT_RUN for qualified balance acceptance, O6; hand arithmetic does not independently establish the chosen physical model [src/digitalmodel/installation/jumper_installation/calculations.py:L104-L117] [src/digitalmodel/installation/jumper_installation/calculations.py:L183-L204] [src/digitalmodel/installation/jumper_installation/calculations.py:L223-L245] [src/digitalmodel/installation/jumper_installation/calculations.py:L273-L290] |
| G2 / C08 component balance | Applicable to a solver model at every stage. Compare hook total with all sling vertical components; check every line/constraint and persist plan/elevation views; no substitute sling solution is inferred from the scalar maximum SWL | Proposed hook balance error ≤ 2.0 %; basis: section 5.1.1; unchecked objects = 0 objects; unconverged stages = 0 stages | NOT_RUN: sling geometry, stage statics and component tables are not produced by this path, O6 [src/digitalmodel/installation/jumper_installation/calculations.py:L104-L118] [src/digitalmodel/installation/jumper_installation/calculations.py:L324-L334] |
| G3 / C09 short dynamics | Applicable at splash-zone and deepest-stage solver handoff. From converged stage statics run the target program for a proposed 1 s startup probe; compare hook/line tension time histories to C07/C08 static loads; save end image | Proposed reached time ≥ 1 s and tension deviation ≤ 25.0 %; bases: sections 5.1.2–5.1.3; errors/warnings/nonfinite values = 0 counts; new compression/slack = 0 components | NOT_RUN: no solver model, stage time history or licensed run; scalar `dynamic_load_kn` is not a G3 record [src/digitalmodel/installation/jumper_installation/calculations.py:L225-L245] |
| G4 / C10 diffraction | NOT_APPLICABLE to this scalar catalog route: no mesh, displaced-volume integration or imported diffraction record enters `router`; if new diffraction-derived motion data are substituted, require the associated G4 record before reuse | For that future handoff, missing associated records = 0 records | Applicability recheck against the motion input; no G4 clearance claimed [src/digitalmodel/installation/jumper_installation/workflow.py:L24-L29] [src/digitalmodel/installation/jumper_installation/calculations.py:L230-L231] |
| G5 / C11 appendix | Applicable. Build an evidence appendix from the same `router` case rows, not retyped values; include gate statuses, program version, fingerprints, C07/C08 comparisons, stage images, deviations and independent signature | Missing required records = 0 records; fingerprint mismatches = 0 files; unsigned applicable gates = 0 gates | NOT_RUN: current CSV/JSON/self-check output is not this appendix, O6 [src/digitalmodel/installation/jumper_installation/workflow.py:L31-L48] [src/digitalmodel/installation/jumper_installation/workflow.py:L158-L190] |

C01–C05 also define manual detection procedures for the section-6 sites; where a shipped automated regression is absent, that absence is stated rather than attributing fault coverage to R1. [tests/workflows/test_durable_workflows.py:L113-L136]

### 5.1. Local acceptance basis, revision 0

This section records the local proposals and their derivation status, not a recovered AQG document or an engineering standard. No engineering derivation, uncertainty budget, independent benchmark or approved duration study supporting the three numerical choices is available in the inspected evidence. The calculations below make each proposal reproducible; they do not establish its physical suitability. A result inside a proposed band cannot clear G2/G3. O6 requires a reviewed, case-specific basis before acceptance, including any replacement limits and their source title, revision and exact supporting sections.

#### 5.1.1. Balance tolerance

Selection basis: 2.0 % is a local discrepancy trigger, assumed, based on previous experience; it was not derived from output rounding, an error budget or a cited standard. For C07 let `F_ref` be the independent stage load and `F_calc` the calculated load in the same force unit; for C08 let `F_ref` be the hook load and `F_calc` the sum of the sling vertical components. For finite, positive `F_ref`, calculate `e_balance = 100 * abs(F_calc - F_ref) / F_ref`. The proposed `e_balance ≤ 2.0 %` gives the band `0.98 * F_ref ≤ F_calc ≤ 1.02 * F_ref`. A zero reference requires an independently declared absolute tolerance in force units; a negative or nonfinite reference cannot qualify under this recipe. Equal-and-opposite component errors can cancel in the sum, so every component still requires an independent check. The percentage does not validate the load model or justify the separate rounding checks in C07.

#### 5.1.2. Startup duration

Selection basis: 1 s is a local startup diagnostic interval, assumed, based on previous experience; it was not derived from a natural period, wave period, integration step or decay/convergence study. Calculate elapsed simulated time as `t_end - t_start`, excluding the preceding statics solution; the proposed probe requires at least 1 s. It need not contain a full wave cycle and supplies no duration for design dynamics or extreme-response assessment. O6 requires the actual stage periods, startup settings, time-step and duration sensitivity, and a justified observation interval before G3 acceptance; completing the probe alone supplies no clearance.

#### 5.1.3. Tension deviation

Selection basis: 25.0 % is a local startup discrepancy trigger, assumed, based on previous experience; it was not derived from a dynamic amplification factor, capacity margin or validated transient response. For each component with finite, positive static tension `T_static`, calculate `e_tension = 100 * max(abs(T(t) - T_static)) / T_static` over every saved sample of the probe. The proposed `e_tension ≤ 25.0 %` gives the band `0.75 * T_static ≤ T(t) ≤ 1.25 * T_static`; it neither authorises a capacity exceedance nor permits new slack/compression. Zero static tension requires a separately justified absolute criterion; negative/nonfinite references or missing/nonfinite samples cannot qualify. Sampling and probe duration can omit peaks, so O6 requires independent transient evidence and a justified bound before acceptance.

## 6. Known failure modes and pitfalls

The sweep includes intentional defaults as audit sites; an entry is not automatically a confirmed defect. The confirmed counterexamples are F1–F6 below, and all other sites require the indicated manual design-basis checks. [src/digitalmodel/installation/jumper_installation/calculations.py:L18-L48] [src/digitalmodel/installation/jumper_installation/workflow.py:L52-L96]

| Finding | Symptom / cause / detection | Tracking |
| --- | --- | --- |
| F1 false pass | `status_from_utils({})` returns GO and NaN can bypass both comparisons; C04 requires zero empty/nonfinite cases accepted; no shipped malformed-case regression exists | issue pending (3) [src/digitalmodel/installation/jumper_installation/calculations.py:L77-L91] |
| F2 coercion | Depth conversion truncates fractional values; `bool` treats a nonempty false-like string as true; list values bypass `_float` finiteness checks; C01/C02 detect type/sign/domain violations | issue pending (3) [src/digitalmodel/installation/jumper_installation/workflow.py:L61-L65] [src/digitalmodel/installation/jumper_installation/workflow.py:L90-L95] [src/digitalmodel/installation/jumper_installation/workflow.py:L221-L238] |
| F3 case-error incompatibility | Sweep catches an exception and emits ERROR without phase keys; `_case_row` immediately indexes phase utilisations; C03 detects incomplete results before export | issue pending (4) [src/digitalmodel/installation/jumper_installation/calculations.py:L366-L384] [src/digitalmodel/installation/jumper_installation/workflow.py:L128-L146] |
| F4 rounding boundary | Per-phase PASS/FAIL uses unrounded demand/capacity; the overall status consumes rounded ratios, allowing a failed phase to appear MARGINAL and screen pass near the upper boundary; C04 compares both verdicts | issue pending (3) [src/digitalmodel/installation/jumper_installation/calculations.py:L110-L118] [src/digitalmodel/installation/jumper_installation/calculations.py:L307-L334] [src/digitalmodel/installation/jumper_installation/workflow.py:L113-L117] |
| F5 output location / provenance | Configured paths can escape the artifact root and `_display_path` returns absolute paths; no fingerprint is added by the payload writer; C05 checks resolution, containment and provenance | issue pending (5) [src/digitalmodel/installation/jumper_installation/calculations.py:L15-L16] [src/digitalmodel/installation/jumper_installation/calculations.py:L51-L69] [src/digitalmodel/installation/jumper_installation/workflow.py:L21-L21] [src/digitalmodel/installation/jumper_installation/workflow.py:L193-L212] [src/digitalmodel/installation/jumper_installation/workflow.py:L251-L256] |
| F6 static load completeness | Lowering's static sum adds submerged jumper and wire weights but does not include rigging weight although rigging enters inertial mass; C07 reconciles each contribution against the intended stage basis; physical disposition remains open | #636; issue pending (1) [src/digitalmodel/installation/jumper_installation/calculations.py:L223-L235] |
| F7 registry routing | The template registry declares `solver: orcaflex`, `basename: orcaflex`, `analysis: [static, dynamic]` and `readiness: ready`, although this template declares `basename: jumper_installation` and its router produces CSV/JSON without running a solver; C06/G1 remains NOT_RUN and no detection check exists for registry consistency | issue pending (10) [src/digitalmodel/usecase_registry/registry.yaml:L182-L190] [examples/workflows/jumper-installation/input.yml:L1-L2] [src/digitalmodel/installation/jumper_installation/workflow.py:L24-L49] |
| Screening limitations | Maximum SWL replaces a radius-dependent capacity curve, and lowering uses one peak heave amplitude; C02/C07 require a design basis before interpreting GO; sling loads, dynamics and the evidence appendix still need C06/C08/C09/C11 | #636; issue pending (6) [src/digitalmodel/installation/jumper_installation/calculations.py:L104-L108] [src/digitalmodel/installation/jumper_installation/calculations.py:L230-L245] |

The read-only issue search found #1112 (an adjacent splash-envelope feature) and #941 (a use-case catalog request), rather than three confirmed incidents in this package; the package's sweep/export and scalar-method boundaries remain the primary evidence for the findings above. [src/digitalmodel/installation/jumper_installation/calculations.py:L163-L245] [src/digitalmodel/usecase_registry/registry.yaml:L182-L190]

Exact sweep commands (run from the repository root):

```sh
rg -n 'except|continue|return None|return \[\]|return \{\}|\b(?:1970)\b|\b0\.05\b|= 0(\.0)?\b' src/digitalmodel/installation/jumper_installation --glob '*.py'
rg -n '\b(int|float|bool)\(|\.get\(|_cfg\(|_json_safe|write_text|json.dump|round\(' src/digitalmodel/installation/jumper_installation --glob '*.py'
```

sweep: 123 found

This is a curated inventory of 123 inspected sites, not the match count of the two commands above: those commands match 121 lines, and the inventory additionally covers the density and gravity assignments at S001/S002 through whole-file inspection. Each row records an inspected site, its potential symptom or deliberate fallback, and a section-5 detection recipe; O references resolve to section 10. No `continue`, error-path empty-list/dict return, 1970 fallback or empty-result cache write was found by these searches and whole-file inspection. [src/digitalmodel/installation/jumper_installation/calculations.py:L338-L399] [src/digitalmodel/installation/jumper_installation/workflow.py:L99-L125] [src/digitalmodel/installation/jumper_installation/workflow.py:L149-L171]

| Site | Kind / symptom | Detection | Tracking |
| --- | --- | --- | --- |
| S001 | Assumption: `SEAWATER_DENSITY` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L18-L18] |
| S002 | Assumption: `GRAVITY` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L19-L19] |
| S003 | Assumption: `WATER_DEPTHS` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L20-L20] |
| S004 | Assumption: `HS_VALUES` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L21-L21] |
| S005 | Assumption: `REFERENCE_HS` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L22-L22] |
| S006 | Assumption: `DAF_LIFT` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L23-L23] |
| S007 | Assumption: `DAF_SPLASH` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L24-L24] |
| S008 | Assumption: `RIGGING_MASS_KG` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L25-L25] |
| S009 | Assumption: `CS_PIPE` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L26-L26] |
| S010 | Assumption: `CD_CYLINDER` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L27-L27] |
| S011 | Assumption: `CA_CYLINDER` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L28-L28] |
| S012 | Assumption: `V_LOWERING` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L29-L29] |
| S013 | Assumption: `V_CURRENT` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L30-L30] |
| S014 | Assumption: `SPLASH_SUBMERGED_LENGTH` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L31-L31] |
| S015 | Assumption: `WIRE_ALLOWABLE_FACTOR` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L32-L32] |
| S016 | Assumption: `BENDING_ALLOWABLE` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L33-L33] |
| S017 | Assumption: `TIE_IN_TOLERANCE_MM` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L34-L34] |
| S018 | Assumption: `CABLE_UNIT_WEIGHT_SUB` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L35-L35] |
| S019 | Assumption: `LIFT_SPAN_FRACTION` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L36-L36] |
| S020 | Assumption: `LIFT_SPAN_M` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L37-L37] |
| S021 | Assumption: `LIFT_MOMENT_COEFF` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L38-L38] |
| S022 | Assumption: `TIEIN_UNSUPPORTED_SPAN_FRACTION` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L39-L39] |
| S023 | Assumption: `TIEIN_UNSUPPORTED_SPAN_M` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L40-L40] |
| S024 | Assumption: `TIEIN_INCLUDE_SELF_WEIGHT` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L41-L41] |
| S025 | Assumption: `TIEIN_DEFLECTION_COEFF` supplies an unchecked direct-call baseline; retained as a design-basis assumption, not an independently established value | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L42-L42] |
| S026 | Fallback: `tp_coefficient` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L73-L73] |
| S027 | Fallback: `nogo_utilisation` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L78-L78] |
| S028 | Fallback: `go_marginal_threshold` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L79-L79] |
| S029 | Zero fallback: An empty utilisation map sets maximum utilisation to zero and can yield GO without an evaluated phase; C04 checks for empty maps | C04/C07 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L80-L80] |
| S030 | Empty phase label: An empty phase map returns N/A instead of an evaluated governing phase | C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L90-L90] |
| S031 | Fallback: `gravity_m_s2` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L100-L100] |
| S032 | Fallback: `daf_liftoff` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L101-L101] |
| S033 | Fallback: `rigging_mass_kg` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L102-L102] |
| S034 | Units / criterion: Air kg/m × m plus rigging kg becomes te; maximum crane SWL ignores radius in this function | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L104-L117] |
| S035 | Fallback: `daf_liftoff` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L131-L131] |
| S036 | Fallback: `bending_allowable` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L132-L132] |
| S037 | Fallback: `lift_span_fraction` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L133-L133] |
| S038 | Fallback: `lift_span_m` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L134-L134] |
| S039 | Fallback: `lift_moment_coeff` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L135-L135] |
| S040 | Units / criterion: Fallback span and moment coefficient impose a beam model; outputs round stress/moment and utilisation before case aggregation | C04/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L137-L159] |
| S041 | Conversion: `float(span_override)` converts the positive lift span override; localized decimal/thousands separators are not normalized and this direct-call path has no finiteness guard | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L139-L139] |
| S042 | Fallback: `gravity_m_s2` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L170-L170] |
| S043 | Fallback: `seawater_density_kg_m3` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L171-L171] |
| S044 | Fallback: `cs_slamming` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L172-L172] |
| S045 | Fallback: `cd_cylinder` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L173-L173] |
| S046 | Fallback: `v_lowering` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L174-L174] |
| S047 | Fallback: `daf_splash` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L175-L175] |
| S048 | Fallback: `rigging_mass_kg` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L176-L176] |
| S049 | Fallback: `splash_submerged_length_m` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L177-L177] |
| S050 | Units / criterion: OD/length in m and density in kg/m³; partial submergence is capped; wave velocity and DAF are scalar assumptions; Hs=0 causes division by zero | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L179-L204] |
| S051 | Fallback: `gravity_m_s2` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L216-L216] |
| S052 | Fallback: `seawater_density_kg_m3` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L217-L217] |
| S053 | Fallback: `ca_cylinder` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L218-L218] |
| S054 | Fallback: `cable_unit_weight_sub_n_per_m` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L219-L219] |
| S055 | Fallback: `wire_allowable_factor` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L220-L220] |
| S056 | Fallback: `rigging_mass_kg` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L221-L221] |
| S057 | Units / criterion: Submerged force/cable weight use N and N/m; mass uses kg; scalar peak heave RAO has no phase; rigging enters inertial mass but not the explicit static-tension sum | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O1 [src/digitalmodel/installation/jumper_installation/calculations.py:L223-L245] |
| S058 | Fallback: `seawater_density_kg_m3` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L254-L254] |
| S059 | Fallback: `cd_cylinder` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L255-L255] |
| S060 | Fallback: `v_current` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L256-L256] |
| S061 | Fallback: `tie_in_tolerance_mm` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L257-L257] |
| S062 | Fallback: `tiein_unsupported_span_fraction` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L258-L260] |
| S063 | Fallback: `tiein_unsupported_span_m` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L261-L261] |
| S064 | Fallback: `tiein_include_self_weight` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L262-L262] |
| S065 | Fallback: `tiein_deflection_coeff` uses a module baseline when config is absent; supplied config has no schema at this call | C01/C02 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L263-L263] |
| S066 | Units / criterion: Current-only lateral deflection becomes a vector magnitude if self-weight is enabled; m-to-mm and force/moment conventions require a stated basis | C02/C07 (manual recipe; not a claim of shipped negative-case coverage) | O2 [src/digitalmodel/installation/jumper_installation/calculations.py:L267-L290] |
| S067 | Conversion: `float(span_override)` converts the positive tie-in span override; localized decimal/thousands separators are not normalized and this direct-call path has no finiteness guard | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L269-L269] |
| S068 | Zero fallback: Vertical submerged self-weight is set to zero when `include_sw` is false; C07 checks that the deliberate current-only model matches the intended load basis | C04/C07 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L274-L274] |
| S069 | Units / criterion: Rounded phase ratios feed status; a phase can fail while its rounded ratio reaches a nonfailing overall threshold | C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L307-L334] |
| S070 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L348-L348] |
| S071 | Empty accumulator: Result accumulator starts empty; empty axes leave no cases, and workflow summary rejects the empty result | C03 (manual recipe; not a claim of shipped negative-case coverage) | O4 [src/digitalmodel/installation/jumper_installation/calculations.py:L359-L359] |
| S072 | Caught case error: Broad exception logs a warning and appends ERROR without complete phase keys; normal workflow export subsequently indexes those keys | C03 (manual recipe; not a claim of shipped negative-case coverage) | O4 [src/digitalmodel/installation/jumper_installation/calculations.py:L371-L384] |
| S073 | Default: Lookup `'vessel'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L388-L388] |
| S074 | Default: Lookup `'jumper_name'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L389-L389] |
| S075 | Default: Lookup `'length_m'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L390-L390] |
| S076 | Default: Lookup `'water_depth_m'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L391-L391] |
| S077 | Default: Lookup `'hs_m'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L392-L392] |
| S078 | Default: Lookup `'overall_status'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L393-L393] |
| S079 | Default: Lookup `'max_utilisation'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L394-L394] |
| S080 | Default: Lookup `'governing_phase'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/calculations.py:L395-L395] |
| S081 | Default: Lookup `'jumper_installation'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L25-L25] |
| S082 | Empty settings: Absent or false-like settings become an empty mapping before later field conversion or direct indexing | C01 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L25-L25] |
| S083 | Default: Lookup `'outputs'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L46-L46] |
| S084 | Default: Lookup `'constants'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L53-L53] |
| S085 | Empty settings: Absent or false-like settings become an empty mapping before later field conversion or direct indexing | C01 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L53-L53] |
| S086 | Default: Lookup `'physical_constants'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L54-L54] |
| S087 | Empty settings: Absent or false-like settings become an empty mapping before later field conversion or direct indexing | C01 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L54-L54] |
| S088 | Default: Lookup `'lift_span_model'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L55-L55] |
| S089 | Empty settings: Absent or false-like settings become an empty mapping before later field conversion or direct indexing | C01 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L55-L55] |
| S090 | Default: Lookup `'tiein_span_model'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L56-L56] |
| S091 | Empty settings: Absent or false-like settings become an empty mapping before later field conversion or direct indexing | C01 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L56-L56] |
| S092 | Default: Lookup `'jumpers'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L57-L57] |
| S093 | Empty settings: Absent or false-like settings become an empty mapping before later field conversion or direct indexing | C01 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L57-L57] |
| S094 | Default: Lookup `'sweep'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L58-L58] |
| S095 | Empty settings: Absent or false-like settings become an empty mapping before later field conversion or direct indexing | C01 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L58-L58] |
| S096 | Default: Lookup `'vessels'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L59-L59] |
| S097 | Empty settings: Absent or false-like settings become an empty mapping before later field conversion or direct indexing | C01 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L59-L59] |
| S098 | Default: Lookup `'selected'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L62-L62] |
| S099 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L63-L63] |
| S100 | Default: Lookup `'lengths_m'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L63-L63] |
| S101 | Conversion: `int` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L64-L64] |
| S102 | Default: Lookup `'depths_m'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L64-L64] |
| S103 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L65-L65] |
| S104 | Default: Lookup `'hs_m'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L65-L65] |
| S105 | Conversion: `bool` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L94-L94] |
| S106 | Default: Lookup `'include_self_weight'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L94-L94] |
| S107 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L108-L108] |
| S108 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L110-L110] |
| S109 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L117-L117] |
| S110 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L120-L120] |
| S111 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L121-L121] |
| S112 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L122-L122] |
| S113 | Default: Lookup `'output_dir'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L194-L194] |
| S114 | Default: Lookup `'_config_dir_path'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L208-L208] |
| S115 | Default: Lookup `'_config_file_path'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L210-L210] |
| S116 | Default: Lookup `'_config_file_path'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L216-L216] |
| S117 | Default: Lookup `'basename'` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L218-L218] |
| S118 | Default: Lookup `name` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L222-L222] |
| S119 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` (on main `_float` also rejects booleans; the `metrology` block is validated separately by pydantic with `allow_inf_nan=False` [src/digitalmodel/installation/jumper_installation/metrology.py:L32-L33] (main 205ab782a)) | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L225-L225] |
| S120 | Default: Lookup `name` supplies a default or implicit None; check missing values separately from a real zero/empty result | C01/C03/C05 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L232-L232] |
| S121 | Optional None: Missing override returns None deliberately; it switches calculation to the fractional-span path rather than indicating a calculation error | C01/C07 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L234-L234] |
| S122 | Conversion: `float` coerces external/config or persisted values; int can truncate, bool accepts nonempty strings, float does not normalize localized separators; finite checks cover only `_float` and `_optional_float` | C01/C04 (manual recipe; not a claim of shipped negative-case coverage) | O3 [src/digitalmodel/installation/jumper_installation/workflow.py:L235-L235] |
| S123 | Path fallback: Failed relative-path conversion returns an absolute path, exposing runtime location to output consumers | C05 (manual recipe; not a claim of shipped negative-case coverage) | O5 [src/digitalmodel/installation/jumper_installation/workflow.py:L255-L256] |

## 7. Lessons log

| Date | Entry ID | Lesson / pack change | Evidence | Shared-log entry |
| --- | --- | --- | --- | --- |
| 2026-10-18 | L1 | Initial pack separates numerical regression from physical validation and records the demo's shared-function rebinding | [examples/demos/gtm/tests/test_demo_05_baseline_golden.py:L96-L107] [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L751-L764] | Pending maintainer integration; O9 |
| 2026-10-18 | L2 | Empty/nonfinite verdicts, coercion and ERROR export require explicit guards before screening results are reused | [src/digitalmodel/installation/jumper_installation/calculations.py:L77-L91] [src/digitalmodel/installation/jumper_installation/calculations.py:L366-L384] [src/digitalmodel/installation/jumper_installation/workflow.py:L128-L146] | Pending maintainer integration; O9 |
| 2026-10-25 | L3 | Every proposed acceptance limit needs a retrievable basis with its selection and derivation status; arithmetic bands alone supply no engineering qualification | Local acceptance basis, revision 0, sections 5.1.1–5.1.3 | Pending maintainer integration; O6/O9 |

## 8. Ownership

Proposed review assignment: OrcaFlex installation quality manager; deputy: riser/mooring quality manager; producing discipline: installation calculations. The maintainer assigns the deputy and routes unresolved engineering classifications to the family quality manager. These are local assignments for this DRAFT, not completed approvals.

## 9. Dependencies and implementation inventory

| Dependency / consumer | Interface and inventory boundary |
| --- | --- |
| Python standard library, pandas | JSON/path/math support and DataFrame export; no solver import appears in these module imports [src/digitalmodel/installation/jumper_installation/calculations.py:L3-L11] [src/digitalmodel/installation/jumper_installation/workflow.py:L3-L18]; on main the workflow also imports `metrology`, which uses numpy and pydantic [src/digitalmodel/installation/jumper_installation/workflow.py:L18] (main 205ab782a) [src/digitalmodel/installation/jumper_installation/metrology.py:L1-L10] (main 205ab782a) |
| Engine | `basename: jumper_installation` dispatches to `router` [src/digitalmodel/engine.py:L293-L298] |
| Catalogs | Explicit UTF-8 JSON loaders; defaults resolve from the package repository root; the durable input supplies explicit catalog paths [src/digitalmodel/installation/jumper_installation/calculations.py:L51-L69] [examples/workflows/jumper-installation/input.yml:L3-L12] |
| Durable workflow | `jumper-installation` names input, outputs and R1; no inventory row ID for upstream dependencies is declared there [docs/registry/workflows.yaml:L48-L56] |
| Demo | Shared calculations replace its earlier copied definitions [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L751-L764] |
| Reporting consumers | CSV and complete case JSON are returned by `router`; a solver version, independent hand-check sheet and gate appendix are not fields in this construction [src/digitalmodel/installation/jumper_installation/workflow.py:L31-L48] [src/digitalmodel/installation/jumper_installation/workflow.py:L158-L171] |

### Map pin and counted family

Implementation-map file revision: `3256bab95f84da3d9fadce8d5dcf8458d66d1eb4` on `codex/implmap-work`; map data revision: `270c8759c374b67a7f032953e7fcdb14e0224461`. Citations to `docs/registry/implementation-map.yaml` refer to that file revision, not the pack's code revision. [docs/registry/implementation-map.yaml:L1-L4]

The sole family with an in-package implementation row is `wind-and-current-force-routes`: 1 in-package row, 135 total rows. Therefore it is the sole counted family; no ranking tie or package-signal exclusion applies. The complete map inventory below includes helpers, tests and scripts with the map's recorded symbols; it does not independently certify their physical correctness. [docs/registry/implementation-map.yaml:L15897-L15907]

Exact case-sensitive Python `re` signals used, one pattern per map search category:

```text
algorithm: (?:0\.5|1\s*/\s*2).*(?:rho|density).*(?:cd|drag|area)|(?:wind|current|drag|lift)_forces?|calculate_(?:wind|current)|OCIMF|current_profile|wind_height_coefficient
vocabulary: OCIMF|wind.load|current.load|wind.force|current.force|drag.coefficient|current.profile
constants_or_keys: Cxw|Cyw|CXw|CYw|CXc|CYc|drag_coefficient|lift_coefficient|wind_speed|current_velocity
```

The package-path comparison for exclusions is case-insensitive; each retained signal was searched line by line in every pinned package `.py` file, with hits assigned to its innermost enclosing function/class and module statements grouped. Both matched definitions are already in section 3: `calc_phase_3_splash` and `calc_phase_5_tiein`; the second computes current drag itself and is an additional map candidate, not a wrapper. Further unlisted in-package implementations: 0. A8 self-check: PASS, subject to independent review. [src/digitalmodel/installation/jumper_installation/calculations.py:L163-L205] [src/digitalmodel/installation/jumper_installation/calculations.py:L249-L291]

Whole-repository searches included `scripts/` and the demo; the demo contains earlier calculation bodies but rebinds their public names to this package. The map inventory retains both as recorded entries. [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L256-L290] [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L751-L764]

```sh
rg -n '^def (hs_to_tp|calc_phase_[1-5]_|run_single_case|run_parametric_sweep)' --glob '*.py'
rg -n 'tiein_deflection_coeff|TIEIN_DEFLECTION_COEFF|lift_moment_coeff|LIFT_MOMENT_COEFF' --glob '*.py'
```

### Complete mapped inventory

| Map row | Path | Recorded symbol / coordinate | Evidence at map pin |
| --- | --- | --- | --- |
| 1 | `examples/demos/gtm/demo_03_deepwater_mudmat_installation.py` | `calc_splash_zone`, line 312 | [docs/registry/implementation-map.yaml:L15400-L15409] |
| 2 | `examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py` | `calc_phase_3_splash`, line 375 | [docs/registry/implementation-map.yaml:L15410-L15419] |
| 3 | `examples/demos/gtm/results_store_demo05.py` | `<module>`, line 51 | [docs/registry/implementation-map.yaml:L15420-L15428] |
| 4 | `examples/demos/gtm/tests/test_demo_05_results_store.py` | `_good_case`, line 80 | [docs/registry/implementation-map.yaml:L15429-L15438] |
| 5 | `examples/domains/fpso/fpso_mooring_analysis.py` | `calculate_environmental_forces`, line 194 | [docs/registry/implementation-map.yaml:L15439-L15448] |
| 6 | `examples/domains/fpso/fpso_mooring_analysis.py` | `main`, line 497 | [docs/registry/implementation-map.yaml:L15449-L15460] |
| 7 | `examples/domains/ocimf/ocimf_demo.py` | `main`, line 24 | [docs/registry/implementation-map.yaml:L15461-L15470] |
| 8 | `examples/domains/workflows/01_spread_mooring_8point.py` | `calculate_environmental_forces`, line 123 | [docs/registry/implementation-map.yaml:L15471-L15480] |
| 9 | `examples/domains/workflows/03_calm_buoy.py` | `analyze_calm_buoy`, line 53 | [docs/registry/implementation-map.yaml:L15481-L15490] |
| 10 | `examples/domains/workflows/05_jackup_installation.py` | `analyze_jackup_mooring`, line 37 | [docs/registry/implementation-map.yaml:L15491-L15500] |
| 11 | `examples/domains/workflows/06_floating_wind_turbine.py` | `analyze_floating_wind_mooring`, line 37 | [docs/registry/implementation-map.yaml:L15501-L15510] |
| 12 | `examples/domains/workflows/07_wave_energy_converter.py` | `analyze_wec_mooring`, line 36 | [docs/registry/implementation-map.yaml:L15511-L15520] |
| 13 | `examples/domains/workflows/08_aquaculture_mooring.py` | `analyze_aquaculture_mooring`, line 35 | [docs/registry/implementation-map.yaml:L15521-L15530] |
| 14 | `examples/domains/workflows/09_spm_terminal.py` | `analyze_spm_terminal`, line 34 | [docs/registry/implementation-map.yaml:L15531-L15540] |
| 15 | `examples/domains/workflows/10_dp_backup_mooring.py` | `analyze_dp_backup_mooring`, line 36 | [docs/registry/implementation-map.yaml:L15541-L15550] |
| 16 | `scripts/capabilities/build_onepagers.py` | `<module>`, line 36 | [docs/registry/implementation-map.yaml:L15551-L15559] |
| 17 | `scripts/python/digitalmodel/legacy/extract_ocimf_database.py` | `<module>`, line 25 | [docs/registry/implementation-map.yaml:L15560-L15568] |
| 18 | `scripts/python/digitalmodel/legacy/extract_ocimf_database.py` | `extract_ocimf_database`, line 220 | [docs/registry/implementation-map.yaml:L15569-L15578] |
| 19 | `scripts/python/digitalmodel/legacy/generate_integration_charts.py` | `<module>`, line 40 | [docs/registry/implementation-map.yaml:L15579-L15587] |
| 20 | `scripts/python/digitalmodel/legacy/generate_ocimf_report.py` | `main`, line 16 | [docs/registry/implementation-map.yaml:L15588-L15597] |
| 21 | `scripts/python/digitalmodel/legacy/profile_marine_modules.py` | `PerformanceProfiler._setup_test_data`, line 112 | [docs/registry/implementation-map.yaml:L15598-L15607] |
| 22 | `scripts/python/digitalmodel/legacy/profile_marine_modules.py` | `PerformanceProfiler.profile_ocimf_lookup`, line 196 | [docs/registry/implementation-map.yaml:L15608-L15617] |
| 23 | `scripts/python/digitalmodel/legacy/profile_marine_modules.py` | `PerformanceProfiler.run_all`, line 499 | [docs/registry/implementation-map.yaml:L15618-L15629] |
| 24 | `scripts/python/digitalmodel/legacy/profile_marine_modules.py` | `main`, line 518 | [docs/registry/implementation-map.yaml:L15630-L15639] |
| 25 | `scripts/python/digitalmodel/legacy/validate_phase2.py` | `Phase2Validator.generate_excel_reference_data`, line 104 | [docs/registry/implementation-map.yaml:L15640-L15649] |
| 26 | `scripts/python/digitalmodel/legacy/validate_phase2.py` | `Phase2Validator.export_statistics_to_csv`, line 853 | [docs/registry/implementation-map.yaml:L15650-L15659] |
| 27 | `scripts/python/digitalmodel/legacy/validate_phase2.py` | `Phase2Validator.export_json_summary`, line 1191 | [docs/registry/implementation-map.yaml:L15660-L15669] |
| 28 | `scripts/python/digitalmodel/legacy/validate_phase2.py` | `Phase2Validator.run_complete_validation`, line 1216 | [docs/registry/implementation-map.yaml:L15670-L15684] |
| 29 | `scripts/python/digitalmodel/legacy/visualize_ocimf_data.py` | `<module>`, line 22 | [docs/registry/implementation-map.yaml:L15685-L15693] |
| 30 | `scripts/python/digitalmodel/legacy/visualize_ocimf_data.py` | `main`, line 371 | [docs/registry/implementation-map.yaml:L15694-L15703] |
| 31 | `scripts/python/digitalmodel/ocimf/build_coefficient_explorer.py` | `make_polar_overlay`, line 406 | [docs/registry/implementation-map.yaml:L15704-L15713] |
| 32 | `scripts/python/digitalmodel/ocimf/build_coefficient_explorer.py` | `parse_args`, line 802 | [docs/registry/implementation-map.yaml:L15714-L15723] |
| 33 | `src/digitalmodel/ansys/pressure_vessel.py` | `PressureVesselGenerator.generate_wind_load`, line 704 | [docs/registry/implementation-map.yaml:L15724-L15733] |
| 34 | `src/digitalmodel/data_systems/data_procurement/mooring/database_clients/synthetic_rope_db_client.py` | `SyntheticRopeDatabaseClient._generate_rope_spec`, line 171 | [docs/registry/implementation-map.yaml:L15734-L15743] |
| 35 | `src/digitalmodel/data_systems/data_scraping/validators/validate_ocimf_data.py` | `main`, line 367 | [docs/registry/implementation-map.yaml:L15744-L15753] |
| 36 | `src/digitalmodel/drilling_riser/drift_off.py` | `environmental_force_n`, line 97 | [docs/registry/implementation-map.yaml:L15754-L15763] |
| 37 | `src/digitalmodel/drilling_riser/envelope.py` | `CurrentProfile.drag_load_n_per_m`, line 108 | [docs/registry/implementation-map.yaml:L15764-L15773] |
| 38 | `src/digitalmodel/drilling_riser/global_model/orcaflex_run.py` | `as_analysed_sections`, line 248 | [docs/registry/implementation-map.yaml:L15774-L15783] |
| 39 | `src/digitalmodel/dynmoor_mooring/workflow.py` | `router`, line 101 | [docs/registry/implementation-map.yaml:L15784-L15793] |
| 40 | `src/digitalmodel/engine.py` | `engine`, line 90 | [docs/registry/implementation-map.yaml:L15794-L15806] |
| 41 | `src/digitalmodel/hydrodynamics/cli.py` | `ocimf_wind_cmd`, line 105 | [docs/registry/implementation-map.yaml:L15807-L15816] |
| 42 | `src/digitalmodel/hydrodynamics/cli.py` | `ocimf_current_cmd`, line 163 | [docs/registry/implementation-map.yaml:L15817-L15826] |
| 43 | `src/digitalmodel/hydrodynamics/cli.py` | `combined_env_cmd`, line 221 | [docs/registry/implementation-map.yaml:L15827-L15836] |
| 44 | `src/digitalmodel/infrastructure/base_solvers/fatigue/fatigue_analysis_components.py` | `FatigueAnalysisComponents.get_total_viv_fatigue`, line 99 | [docs/registry/implementation-map.yaml:L15837-L15846] |
| 45 | `src/digitalmodel/infrastructure/base_solvers/fatigue/fatigue_analysis_components.py` | `FatigueAnalysisComponents.tabulate_viv_results`, line 114 | [docs/registry/implementation-map.yaml:L15847-L15856] |
| 46 | `src/digitalmodel/infrastructure/base_solvers/viv/viv_fatigue_analysis_components.py` | `VIVFatigueAnalysisComponents.get_total_viv_fatigue`, line 176 | [docs/registry/implementation-map.yaml:L15857-L15866] |
| 47 | `src/digitalmodel/infrastructure/base_solvers/viv/viv_fatigue_analysis_components.py` | `VIVFatigueAnalysisComponents.tabulate_viv_results`, line 200 | [docs/registry/implementation-map.yaml:L15867-L15876] |
| 48 | `src/digitalmodel/infrastructure/utils/ETL_components.py` | `ETL_components.transform_viv_current_reformat_1`, line 746 | [docs/registry/implementation-map.yaml:L15877-L15886] |
| 49 | `src/digitalmodel/installation/installation_pamphlet/calculations.py` | `compute_splashzone_envelope`, line 456 | [docs/registry/implementation-map.yaml:L15887-L15896] |
| 50 | `src/digitalmodel/installation/jumper_installation/calculations.py` | `calc_phase_3_splash`, line 163 | [docs/registry/implementation-map.yaml:L15897-L15906] |
| 51 | `src/digitalmodel/marine_ops/marine_analysis/__main__.py` | `main`, line 27 | [docs/registry/implementation-map.yaml:L15907-L15916] |
| 52 | `src/digitalmodel/marine_ops/marine_analysis/environmental_loading/ocimf.py` | `OCIMFDatabase.get_coefficients`, line 306 | [docs/registry/implementation-map.yaml:L15917-L15926] |
| 53 | `src/digitalmodel/marine_ops/marine_analysis/environmental_loading/ocimf.py` | `EnvironmentalForces.calculate_total_forces`, line 628 | [docs/registry/implementation-map.yaml:L15927-L15936] |
| 54 | `src/digitalmodel/marine_ops/marine_analysis/environmental_loading/ocimf.py` | `create_sample_database`, line 861 | [docs/registry/implementation-map.yaml:L15937-L15946] |
| 55 | `src/digitalmodel/marine_ops/marine_analysis/environmental_loading/workflow.py` | `OCIMFWorkflow.router`, line 48 | [docs/registry/implementation-map.yaml:L15947-L15956] |
| 56 | `src/digitalmodel/marine_ops/marine_analysis/extraction/extract_ocimf.py` | `<module>`, line 25 | [docs/registry/implementation-map.yaml:L15957-L15965] |
| 57 | `src/digitalmodel/marine_ops/marine_analysis/extraction/extract_ocimf.py` | `extract_ocimf_database`, line 220 | [docs/registry/implementation-map.yaml:L15966-L15975] |
| 58 | `src/digitalmodel/marine_ops/marine_analysis/profiling/profile_modules.py` | `PerformanceProfiler._setup_test_data`, line 110 | [docs/registry/implementation-map.yaml:L15976-L15987] |
| 59 | `src/digitalmodel/marine_ops/marine_analysis/profiling/profile_modules.py` | `PerformanceProfiler.profile_ocimf_lookup`, line 188 | [docs/registry/implementation-map.yaml:L15988-L15997] |
| 60 | `src/digitalmodel/marine_ops/marine_analysis/profiling/profile_modules.py` | `PerformanceProfiler.run_all`, line 494 | [docs/registry/implementation-map.yaml:L15998-L16009] |
| 61 | `src/digitalmodel/marine_ops/marine_analysis/profiling/profile_modules.py` | `main`, line 513 | [docs/registry/implementation-map.yaml:L16010-L16019] |
| 62 | `src/digitalmodel/marine_ops/marine_analysis/reporting/ocimf_interactive_report.py` | `main`, line 644 | [docs/registry/implementation-map.yaml:L16020-L16029] |
| 63 | `src/digitalmodel/marine_ops/marine_analysis/validation/validate_phase2.py` | `Phase2Validator.generate_excel_reference_data`, line 104 | [docs/registry/implementation-map.yaml:L16030-L16039] |
| 64 | `src/digitalmodel/marine_ops/marine_analysis/validation/validate_phase2.py` | `Phase2Validator.export_statistics_to_csv`, line 853 | [docs/registry/implementation-map.yaml:L16040-L16049] |
| 65 | `src/digitalmodel/marine_ops/marine_analysis/validation/validate_phase2.py` | `Phase2Validator.export_json_summary`, line 1191 | [docs/registry/implementation-map.yaml:L16050-L16059] |
| 66 | `src/digitalmodel/marine_ops/marine_analysis/validation/validate_phase2.py` | `Phase2Validator.run_complete_validation`, line 1216 | [docs/registry/implementation-map.yaml:L16060-L16074] |
| 67 | `src/digitalmodel/marine_ops/marine_analysis/visualization/integration_charts.py` | `<module>`, line 40 | [docs/registry/implementation-map.yaml:L16075-L16083] |
| 68 | `src/digitalmodel/marine_ops/marine_analysis/visualization/ocimf_charts.py` | `_output_dir`, line 25 | [docs/registry/implementation-map.yaml:L16084-L16093] |
| 69 | `src/digitalmodel/marine_ops/marine_analysis/visualization/ocimf_charts.py` | `_cli_output_dir`, line 34 | [docs/registry/implementation-map.yaml:L16094-L16103] |
| 70 | `src/digitalmodel/marine_ops/marine_analysis/visualization/ocimf_charts.py` | `load_data`, line 55 | [docs/registry/implementation-map.yaml:L16104-L16113] |
| 71 | `src/digitalmodel/marine_ops/marine_analysis/visualization/ocimf_charts.py` | `main`, line 448 | [docs/registry/implementation-map.yaml:L16114-L16126] |
| 72 | `src/digitalmodel/marine_ops/marine_engineering/environmental_loading/ocimf.py` | `OCIMFDatabase.get_coefficients`, line 320 | [docs/registry/implementation-map.yaml:L16127-L16136] |
| 73 | `src/digitalmodel/marine_ops/marine_engineering/environmental_loading/ocimf.py` | `EnvironmentalForces.calculate_total_forces`, line 642 | [docs/registry/implementation-map.yaml:L16137-L16146] |
| 74 | `src/digitalmodel/marine_ops/marine_engineering/environmental_loading/ocimf.py` | `create_sample_database`, line 875 | [docs/registry/implementation-map.yaml:L16147-L16156] |
| 75 | `src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_workflow.py` | `FPSOMooringFullWorkflow._environmental_forces`, line 77 | [docs/registry/implementation-map.yaml:L16157-L16168] |
| 76 | `src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_workflow.py` | `FPSOMooringFullWorkflow._ocimf_database_path`, line 103 (the method is `_ocimf_database` on main [src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_workflow.py:L110] (main 205ab782a)) | [docs/registry/implementation-map.yaml:L16169-L16178] |
| 77 | `src/digitalmodel/marine_ops/marine_engineering/visualization/polar_force_overlay.py` | `_resolve_arrow_direction_in_body_frame`, line 39 | [docs/registry/implementation-map.yaml:L16179-L16188] |
| 78 | `src/digitalmodel/marine_ops/marine_engineering/visualization/polar_force_overlay.py` | `polar_force_overlay`, line 273 | [docs/registry/implementation-map.yaml:L16189-L16198] |
| 79 | `src/digitalmodel/naval_architecture/maneuvering_envelope.py` | `threshold_speed_for_steerage`, line 211 | [docs/registry/implementation-map.yaml:L16199-L16208] |
| 80 | `src/digitalmodel/naval_architecture/maneuvering_envelope_workflow.py` | `run_maneuvering_envelope_sweep`, line 233 | [docs/registry/implementation-map.yaml:L16209-L16218] |
| 81 | `src/digitalmodel/orcaflex/installation_analysis.py` | `SplashZoneInput.calculate_splash_zone_loads`, line 245 | [docs/registry/implementation-map.yaml:L16219-L16228] |
| 82 | `src/digitalmodel/orcawave/drift_forces.py` | `compute_wind_current_drift`, line 224 | [docs/registry/implementation-map.yaml:L16229-L16238] |
| 83 | `src/digitalmodel/solvers/orcaflex/examples_integration/integrator.py` | `KnowledgeIntegrator._extract_configurations`, line 104 | [docs/registry/implementation-map.yaml:L16239-L16248] |
| 84 | `src/digitalmodel/solvers/orcaflex/modular_generator/builders/environment_builder.py` | `EnvironmentBuilder.build`, line 171 | [docs/registry/implementation-map.yaml:L16249-L16258] |
| 85 | `src/digitalmodel/solvers/orcaflex/reporting/extractors/loads_extractor.py` | `extract_loads`, line 12 | [docs/registry/implementation-map.yaml:L16259-L16268] |
| 86 | `src/digitalmodel/structural/parachute/chute_assessment.py` | `calculate_dual_chute_drag`, line 81 | [docs/registry/implementation-map.yaml:L16269-L16280] |
| 87 | `src/digitalmodel/structural/parachute/chute_assessment.py` | `assess_all_load_cases`, line 131 | [docs/registry/implementation-map.yaml:L16281-L16293] |
| 88 | `src/digitalmodel/structural/parachute/chute_assessment.py` | `simulate_deployment_transient`, line 189 | [docs/registry/implementation-map.yaml:L16294-L16304] |
| 89 | `src/digitalmodel/structural/parachute/chute_assessment.py` | `export_results_yaml`, line 296 | [docs/registry/implementation-map.yaml:L16305-L16314] |
| 90 | `src/digitalmodel/structural/parachute/parachute_drag.py` | `calculate_drag_force`, line 37 | [docs/registry/implementation-map.yaml:L16315-L16324] |
| 91 | `src/digitalmodel/subsea/mooring_analysis/cli.py` | `design_verification`, line 145 | [docs/registry/implementation-map.yaml:L16325-L16334] |
| 92 | `src/digitalmodel/subsea/mooring_analysis/designer.py` | `MooringDesigner.calculate_environmental_loads`, line 60 | [docs/registry/implementation-map.yaml:L16335-L16344] |
| 93 | `src/digitalmodel/subsea/mooring_analysis/dynmoor.py` | `build_wind_model.force`, line 1094 | [docs/registry/implementation-map.yaml:L16345-L16354] |
| 94 | `src/digitalmodel/subsea/on_bottom_stability/e305_simplified.py` | `_phase_demand`, line 194 | [docs/registry/implementation-map.yaml:L16355-L16364] |
| 95 | `src/digitalmodel/subsea/on_bottom_stability/simplified.py` | `hydrodynamic_loads`, line 171 | [docs/registry/implementation-map.yaml:L16365-L16374] |
| 96 | `src/digitalmodel/subsea/on_bottom_stability/simplified.py` | `drag_force_per_meter`, line 214 | [docs/registry/implementation-map.yaml:L16375-L16384] |
| 97 | `src/digitalmodel/subsea/on_bottom_stability/simplified.py` | `lateral_stability_check`, line 291 | [docs/registry/implementation-map.yaml:L16385-L16396] |
| 98 | `src/digitalmodel/subsea/on_bottom_stability/simplified.py` | `check_lateral_stability`, line 363 | [docs/registry/implementation-map.yaml:L16397-L16408] |
| 99 | `src/digitalmodel/subsea/pipeline/integrity_workflows.py` | `run_on_bottom_stability`, line 7 | [docs/registry/implementation-map.yaml:L16409-L16418] |
| 100 | `src/digitalmodel/subsea/viv_analysis/screening.py` | `VIVScreening.screen_with_current_profile`, line 278 | [docs/registry/implementation-map.yaml:L16419-L16428] |
| 101 | `src/digitalmodel/subsea/viv_analysis/viv_analysis_legacy.py` | `viv_analysis`, line 52 | [docs/registry/implementation-map.yaml:L16429-L16438] |
| 102 | `src/digitalmodel/subsea/viv_analysis/vortex_shedding.py` | `VortexSheddingAnalyzer.analyze_with_profile`, line 160 | [docs/registry/implementation-map.yaml:L16439-L16448] |
| 103 | `src/digitalmodel/workflows/workflow_automation/templates.py` | `create_mooring_design_template`, line 306 | [docs/registry/implementation-map.yaml:L16449-L16458] |
| 104 | `src/digitalmodel/workflows/workflow_automation/workflows.py` | `MooringSystemDesignWorkflow.create`, line 168 | [docs/registry/implementation-map.yaml:L16459-L16468] |
| 105 | `tests/contracts/test_force_units_boundary_contract.py` | `<module>`, line 52 | [docs/registry/implementation-map.yaml:L16469-L16477] |
| 106 | `tests/legal/test_published_pages_have_no_internal_paths.py` | `_load_producer`, line 147 | [docs/registry/implementation-map.yaml:L16478-L16487] |
| 107 | `tests/marine_ops/marine_engineering/environmental_loading/test_ocimf.py` | `sample_database_path`, line 30 | [docs/registry/implementation-map.yaml:L16488-L16497] |
| 108 | `tests/marine_ops/marine_engineering/environmental_loading/test_ocimf.py` | `ocimf_db`, line 50 | [docs/registry/implementation-map.yaml:L16498-L16507] |
| 109 | `tests/marine_ops/marine_engineering/environmental_loading/test_ocimf.py` | `env_forces`, line 56 | [docs/registry/implementation-map.yaml:L16508-L16517] |
| 110 | `tests/marine_ops/marine_engineering/integration/integration_example.py` | `main`, line 32 | [docs/registry/implementation-map.yaml:L16518-L16528] |
| 111 | `tests/marine_ops/marine_engineering/integration/test_ocimf_mooring_integration.py` | `TestOCIMFMooringIntegration.test_combined_environmental_forces`, line 105 | [docs/registry/implementation-map.yaml:L16529-L16538] |
| 112 | `tests/marine_ops/marine_engineering/test_marine_eng_perf.py` | `ocimf_database`, line 32 | [docs/registry/implementation-map.yaml:L16539-L16549] |
| 113 | `tests/marine_ops/marine_engineering/test_marine_eng_perf.py` | `pytest_benchmark_update_json`, line 364 | [docs/registry/implementation-map.yaml:L16550-L16559] |
| 114 | `tests/marine_ops/marine_engineering/visualization/test_no_regression_traces.py` | `test_refactored_polar_signatures_match_fixture`, line 72 | [docs/registry/implementation-map.yaml:L16560-L16569] |
| 115 | `tests/solvers/orcaflex/reporting/fixture_helpers.py` | `_build_loads`, line 161 | [docs/registry/implementation-map.yaml:L16570-L16579] |
| 116 | `tests/structural/parachute/test_chute_assessment.py` | `TestAssessAllLoadCases.test_governing_force_within_1_percent_of_hand_calc`, line 136 | [docs/registry/implementation-map.yaml:L16580-L16589] |
| 117 | `tests/structural/parachute/test_parachute_drag.py` | `TestDragForce.test_drag_200_mph`, line 70 | [docs/registry/implementation-map.yaml:L16590-L16600] |
| 118 | `tests/structural/parachute/test_parachute_drag.py` | `TestDragForce.test_drag_250_mph`, line 82 | [docs/registry/implementation-map.yaml:L16601-L16611] |
| 119 | `tests/structural/parachute/test_parachute_drag.py` | `TestDragForce.test_force_scales_with_v_squared`, line 98 | [docs/registry/implementation-map.yaml:L16612-L16622] |
| 120 | `tests/structural/parachute/test_parachute_drag.py` | `TestDragForce.test_result_has_newtons`, line 105 | [docs/registry/implementation-map.yaml:L16623-L16633] |
| 121 | `tests/structural/parachute/test_parachute_drag.py` | `TestChatGPTCrossValidation.test_steady_state_250mph_matches_chatgpt_newtons`, line 173 | [docs/registry/implementation-map.yaml:L16634-L16644] |
| 122 | `tests/structural/parachute/test_parachute_drag.py` | `TestChatGPTCrossValidation.test_steady_state_250mph_matches_chatgpt_lbs`, line 188 | [docs/registry/implementation-map.yaml:L16645-L16655] |
| 123 | `tests/subsea/catenary_riser/conftest.py` | `catenary_environment`, line 18 | [docs/registry/implementation-map.yaml:L16656-L16665] |
| 124 | `tests/subsea/on_bottom_stability/test_dnv_rp_f109.py` | `TestLiftForce.test_known_lift_force`, line 103 | [docs/registry/implementation-map.yaml:L16666-L16675] |
| 125 | `tests/subsea/pipeline/test_on_bottom_stability.py` | `TestDragForce.test_scenario_1`, line 72 | [docs/registry/implementation-map.yaml:L16676-L16685] |
| 126 | `tests/subsea/pipeline/test_on_bottom_stability.py` | `TestLiftForce.test_scenario_1`, line 82 | [docs/registry/implementation-map.yaml:L16686-L16695] |
| 127 | `tests/test_automation/fixtures/engineering_fixtures.py` | `get_dnv_circular_mock`, line 145 | [docs/registry/implementation-map.yaml:L16696-L16705] |
| 128 | `tests/test_automation/fixtures/engineering_fixtures.py` | `get_dnv_rectangular_mock`, line 170 | [docs/registry/implementation-map.yaml:L16706-L16715] |
| 129 | `tests/test_on_bottom_stability.py` | `TestHydrodynamicLoads.test_drag_force_per_meter`, line 54 | [docs/registry/implementation-map.yaml:L16716-L16725] |
| 130 | `tests/test_on_bottom_stability.py` | `TestHydrodynamicLoads.test_lift_force_per_meter`, line 68 | [docs/registry/implementation-map.yaml:L16726-L16735] |
| 131 | `tests/workflows/test_durable_workflows.py` | `test_workflow_registry`, line 56 | [docs/registry/implementation-map.yaml:L16736-L16747] |
| 132 | `src/digitalmodel/subsea/on_bottom_stability/dnv_rp_f109.py` | `hydrodynamic_force_per_meter`, line 53 | [docs/registry/implementation-map.yaml:L16748-L16758] |
| 133 | `src/digitalmodel/subsea/on_bottom_stability/dnv_rp_f109.py` | `lift_force_per_meter`, line 90 | [docs/registry/implementation-map.yaml:L16759-L16769] |
| 134 | `src/digitalmodel/subsea/on_bottom_stability/simplified.py` | `lift_force_per_meter`, line 237 | [docs/registry/implementation-map.yaml:L16770-L16781] |
| 135 | `src/digitalmodel/subsea/on_bottom_stability/simplified.py` | `inertia_force_per_meter`, line 268 | [docs/registry/implementation-map.yaml:L16782-L16791] |

### Map follow-up

Add `calc_phase_5_tiein` to the current-force inventory and reconcile the demo's rebinding relationship. Families used in section 3 but without in-package map rows are lift-off hook-load screening, unsupported-span beam bending, wave-height-to-period screening, scalar-heave lowering tension, beam tie-in deflection and utilisation verdict aggregation; map them before counting them in a later acceptance audit. O8 tracks these gaps; they do not enlarge the current counted-family set. [src/digitalmodel/installation/jumper_installation/calculations.py:L72-L91] [src/digitalmodel/installation/jumper_installation/calculations.py:L94-L291] [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L751-L764]

## 10. Coverage and open items

### Read inventory

The package read consists of all three Python files and no pre-existing package README, docs or tests: the exported entry points, calculations and workflow are the complete source surface at the pin. [src/digitalmodel/installation/jumper_installation/__init__.py:L1-L29] [src/digitalmodel/installation/jumper_installation/calculations.py:L1-L399] [src/digitalmodel/installation/jumper_installation/workflow.py:L1-L256]

Discovery commands:

```sh
rg --files src/digitalmodel/installation/jumper_installation
rg -l -i 'jumper.installation|jumper-installation|deepwater.rigid.jumper' docs --glob '*.md' --glob '*.yaml'
rg -n 'installation.jumper_installation|jumper-installation|rigid_jumper_analysis' tests examples --glob '*.py'
```

- `docs/domains/SPEC_AUDIT_REPORT.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/domains/SPEC_AUDIT_REPORT.md:L1-L185]
- `docs/domains/installation/jumpers.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/domains/installation/jumpers.md:L1-L34]
- `docs/domains/orcaflex/subsea/jumper/installation/README.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/domains/orcaflex/subsea/jumper/installation/README.md:L1-L81]
- `docs/plans/2026-05-05-issue-281-extract-s7-orcaflex-models.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-281-extract-s7-orcaflex-models.md:L1-L48]
- `docs/plans/2026-05-05-issue-471-jumper-installation-pipeline-story.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-471-jumper-installation-pipeline-story.md:L1-L60]
- `docs/plans/2026-05-05-issue-472-go-no-go-decision-logic.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-472-go-no-go-decision-logic.md:L1-L58]
- `docs/plans/2026-05-05-issue-475-jumper-lift-pytest-suite.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-475-jumper-lift-pytest-suite.md:L1-L54]
- `docs/plans/2026-05-05-issue-478-orcaflex-modular-generator-integration.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-478-orcaflex-modular-generator-integration.md:L1-L61]
- `docs/plans/2026-05-05-issue-479-jumper-html-pdf-report-renderer.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-479-jumper-html-pdf-report-renderer.md:L1-L53]
- `docs/plans/2026-05-05-issue-480-plet-plem-jumper-segments.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-480-plet-plem-jumper-segments.md:L1-L46]
- `docs/plans/2026-05-05-issue-481-plet-plem-workbook-conversion.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-481-plet-plem-workbook-conversion.md:L1-L39]
- `docs/plans/2026-05-05-issue-506-passing-ship-jumper-installation-schemas.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-05-issue-506-passing-ship-jumper-installation-schemas.md:L1-L38]
- `docs/plans/2026-05-15-issue-601-jumper-line-section-yaml-output.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/2026-05-15-issue-601-jumper-line-section-yaml-output.md:L1-L214]
- `docs/plans/parametrics-preparedness.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/plans/parametrics-preparedness.md:L1-L89]
- `docs/registry/implementation-map.md`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/registry/implementation-map.md:L1-L59]
- `docs/registry/implementation-map.yaml`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/registry/implementation-map.yaml:L15897-L15907]
- `docs/registry/workflows.yaml`: module discovery/context inspected; mentions may concern the separate marine-operations pipeline. [docs/registry/workflows.yaml:L1-L1351]

3 discovery files with identifying names are omitted from this list; codenaming is O7.

The separate marine-operations installation tests import that package's pipeline/schema rather than this package and are not counted as direct package coverage. The durable workflow supplies one indirect case, and the demo suites exercise shared functions through rebinding. [tests/marine_ops/installation/test_jumper_config_propagation.py:L32-L41] [tests/marine_ops/installation/test_jumper_installation_schema.py:L15-L20] [tests/workflows/test_durable_workflows.py:L113-L136] [examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py:L751-L764]

| Item | Open work / responsible role | Tracking |
| --- | --- | --- |
| O1 | Installation calculations maintainer: establish independent physical validation, resolve the rigging/static-load basis, applicable editions/clauses for all five section-3 references, API 17R tie-in tolerance and API 5L SMYS bases, and Citation sidecars; covers both UNVERIFIED applicability/provenance statements in sections 1 and 3 | #636; issue pending (1) |
| O2 | Installation calculations maintainer: resolve the UNVERIFIED coordinate origin, depth sign and RAO phase/amplitude convention in section 2 | issue pending (2) |
| O3 | Installation calculations maintainer: reject incomplete/nonfinite states, enforce typed/ranged inputs and align unrounded phase/case verdicts; sites C01/C02/C04 | issue pending (3) |
| O4 | Workflow maintainer: make ERROR cases serializable and failure explicit without dropping case diagnostics; C03 | issue pending (4) |
| O5 | Workflow maintainer: validate catalog resolution, constrain published paths, and record input provenance/fingerprints; C05 | issue pending (5) |
| O6 | Installation quality manager: qualify or replace the local C07/C08 balance and C09 duration/tension proposals in section 5.1 with an independent engineering derivation, source title/revision/sections and approval; perform model-specific C06/C08/C09/C11 handoff checks and independent stage/sling validation; no solver clearance is supplied by this pack | #636; issue pending (6) |
| O7 | Documentation maintainer: codename identifying discovery filenames; no client-derived quantities or private dataset values are reproduced in this pack | issue pending (7) |
| O8 | Method-inventory maintainer: reconcile tie-in current force, demo aliases and the uncounted section-3 families in the implementation map | issue pending (8) |
| O9 | Documentation maintainer: replace pending draft references with issue numbers and register the initial lessons and review assignments before clearance | issue pending (9) |
| O10 | Registry maintainer: correct the analytical template routing and readiness in the use-case registry; retain C06/G1 NOT_RUN until model and target-version evidence exists | issue pending (10) |

The calculation-output citation contract was readable; the workflow payload still lacks the numeric provenance sidecar described in O1. [src/digitalmodel/installation/jumper_installation/workflow.py:L158-L171]
