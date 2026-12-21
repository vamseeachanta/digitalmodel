# Atlas source declarations, 2026-12-20 (PRO-126, #5452)

`src/digitalmodel/parametric/refresh.py` hashes the files in `SOURCE_FILES[basename]` into each
atlas fingerprint. A module that a response function runs but the list omits can change atlas
values while `refresh` still reports the atlas as current. This audit records, for every atlas
with a response function in `parametric/generate.py`, the repository modules that function runs,
and compares them with the declared list.

## Method

1. **Function trace.** Each response function was run at up to 40 grid points (first, middle,
   last and a seeded random sample) under `sys.setprofile`. Every call into a file under
   `src/digitalmodel/` was recorded. One untraced warm-up call per atlas runs the lazy imports
   first, so import-time execution is not counted.
2. **Data-dependency pass.** For each traced module, the non-callable names it imports from other
   repository modules (tables, coefficients) were listed with an AST pass and checked by reading
   the code path. A first pass that included `parametric/generate.py` flagged
   `hydrodynamics/wave_spectra.py` and `mooring_fatigue/curves.py` for nearly every atlas; both
   came from `generate.py`'s own imports, not from the engines, and disappear once `generate.py`
   is left out.

`tests/parametric/test_atlas_source_trace.py` repeats step 1 at three grid points per atlas and
fails on a module that is neither declared nor excused. Step 2 is not automated; module-level
constants read without a function call are outside that test.

## Findings

| Atlas | Modules run and not declared (main) | Decision |
|---|---|---|
| `riser_fatigue` | `common/limits.py` | added |
| `code_check` | `common/limits.py` | added |
| `free_span` | `common/limits.py`, `subsea/pipeline/free_span/_bilinear_sn.py` | added, with `fatigue/c203_sn_tables.py` (the curve parameters `_bilinear_sn` reads) |
| `fowt_mooring` | `common/limits.py`; `citations/resolver.py`, `citations/schema.py` | limits added; citations excused |
| `mudmat_bearing_capacity` | `common/limits.py` | added |
| `esp_pump_hydraulics` | `common/limits.py` | added |
| `lifting_lug` | `common/limits.py` | added |
| `weather_window` | `common/limits.py` | added |
| `viv_analysis` | `infrastructure/base_solvers/marine/pipe_properties.py`; `common/validate.py` | pipe properties added; validate excused |
| `fpso_mooring_full` | `data_procurement/mooring/database_clients/chain_db_client.py`, `hydrodynamics/wave_spectra.py`, `environmental_loading/ocimf.py`; `mooring_analysis/fpso_full_output.py` | first three added; output module excused |

Table 1. Modules the response functions run that main's `SOURCE_FILES` omits. The other ten
atlases run only declared modules.

Reasons for each addition:

- `common/limits.py`: `within_limit` decides the pass/fail comparisons inside the engines; a
  change to its tolerance can change a governing branch and so a value.
- `_bilinear_sn.py` and `c203_sn_tables.py`: the free-span fatigue damage uses this S-N curve and
  its DNV-RP-C203 parameters.
- `pipe_properties.py`: computes the pipe section properties that `viv_analysis.py` adds to the configuration before the VIV checks run.
- `chain_db_client.py`: chain MBL and EA coefficients (component_database reads them; #5446
  changed EA).
- `wave_spectra.py`: the FPSO wave forcing takes its JONSWAP spectrum and spectral moments from this module.
- `ocimf.py`: the OCIMF wind and current coefficients come from its sample database generator.

Excused modules (`refresh.EXCUSED_SOURCE_FILES`, each with its reason in the code):

- `parametric/generate.py`: holds the response functions; excluded from the fingerprint by
  design.
- `common/validate.py`: input guards that return the given number as float or raise.
- `citations/resolver.py`, `citations/schema.py`: citation records; no numeric output.
- `fpso_full_output.py`: the response calls only `json_safe`, which converts numpy types to
  Python types with the values unchanged.

Data-dependency candidates checked and not added:

- `rao_tabulation`: `_jonswap.py` is imported inside `WaveParameters.zero_crossing_period` in `hydrodynamics/models.py`,
  which the RAO response does not call.
- `lifting_lug`: `lifting_lug/code_checks.py` constants and `orcaflex/installation_analysis.py`
  skew-load factors are imported by `lifting_lug/workflow.py`, but `design_load_kn` and
  `lug_checks`, the two functions the response calls, use neither.

Declared but not run in the trace: `fatigue/c203_sn_tables.py` and `fatigue/sn_curves.py`
(mooring fatigue), `synthetic_rope_mooring_fatigue/workflow.py` (the response replicates its
formula; tracked on purpose), `free_span/models.py` and `span_rectification.py`. These stay
declared: they hold data or formulas the responses read or replicate.

## Rebuild

`python -m digitalmodel.parametric.refresh --apply` rebuilt the 10 atlases whose fingerprint
changed. Grids were compared cell by cell with the previous default.

| Atlas | Previous | Rebuilt | Cells | Cells changed | Largest change |
|---|---|---|---|---|---|
| `riser_fatigue` | `f26049f4ead5` | `049d42aa9366` | 25 x 3 | 0 | none |
| `viv_analysis` | `d349955c0af6` | `3e1c703c6ed4` | 25 x 3 | 0 | none |
| `code_check` | `8c9ebd4c9b54` | `fcdb1b39c8a1` | 2700 x 6 | 0 | none |
| `free_span` | `a0215d4d2b0d` | `d9f7c0c5e435` | 700 x 5 | 0 | none |
| `fowt_mooring` | `78d2c397036f` | `b9436320c482` | 18 x 3 | 0 | none |
| `fpso_mooring_full` | `c8dca5bc406c` | `b6b35dd6b652` | 36 x 4 | 36 (tension only) | 4.59e-6 N, relative 8.9e-13; 12 higher, 24 lower |
| `mudmat_bearing_capacity` | `e0db8c5cf9e9` | `ff6b32f9e434` | 25 x 3 | 0 | none |
| `esp_pump_hydraulics` | `0ce44290852c` | `e221514b94df` | 25 x 3 | 0 | none |
| `lifting_lug` | `836a51e5b09f` | `a9d7a284a5c8` | 25 x 3 | 0 | none |
| `weather_window` | `78342b946d86` | `325d195a4dbf` | 25 x 3 | 0 | none |

Table 2. Rebuilt atlases and the change in their grid values.

The FPSO tension change is at floating-point round-off, with no side preferred. Since the previous
FPSO build (#5450), the three newly declared FPSO modules changed only in a docstring
(`wave_spectra.py`, #5456). The response is repeatable in this environment: four grid points
re-evaluated give the rebuilt values exactly. The cause of the 1e-13 difference is not
established; the previous build environment's numpy and scipy versions are not recorded in the
manifest.

The new grid files are added to `.legal-uninspectable-baseline.txt` after their content was read:
every column is a float axis or response value.
