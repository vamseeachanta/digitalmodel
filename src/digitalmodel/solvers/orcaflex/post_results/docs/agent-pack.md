# OrcaFlex post-results knowledge pack

| Header | Value |
| --- | --- |
| Module | solvers/orcaflex/post_results |
| Repository | digitalmodel |
| Package | `src/digitalmodel/solvers/orcaflex/post_results` |
| Pack revision | 0, 2026-11-08 |
| Code revision | `b47e42fbe7208c69b28dd436aa91fb129bc385f7` |
| Analysis family | OrcaFlex riser and mooring |
| Quality manager role | Riser and mooring quality manager |
| Status | DRAFT; independent review outstanding |

Accuracy update, 2026-12-18: statements marked `main 205ab782a` were checked against that revision; all other citations keep the code pin above.

## 1. Purpose and scope

The package labels itself legacy OrcaFlex post-results processing. [src/digitalmodel/solvers/orcaflex/post_results/__init__.py:L1-L1]
`postProcess` loads each configured file, collects range frames and appends summary rows; it returns two lists rather than a model or an analysis verdict. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L14-L51]
`postProcessRange` obtains solver range arrays, while `postProcessSummary` reduces selected arrays to extrema. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L54-L123] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L126-L237]
The fatigue script reads spreadsheets, divides life by a configured factor, plots results and saves a summary. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L44-L116]
The image renderer executes a sample conversion at module scope, so importing it runs that conversion; it cannot serve as an import-only entry point. [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L50-L79]
The containing `solvers` domain is beta; the registry does not independently grade this subpackage. [docs/registry/module-routing.yaml:L477-L483]

UNVERIFIED: U1 — geometry, depth, load and target-version applicability have not been qualified; the environment specification constrains Python but does not pin the solver version; issue pending (6). [src/digitalmodel/solvers/orcaflex/post_results/environment.yml:L1-L13]

Scope boundary: this pack covers every Python file in this package, not sibling `post_process/`, `results_analysis/` or the parent solver workflow. [src/digitalmodel/solvers/orcaflex/post_results/__init__.py:L1-L1]

## 2. Inputs and outputs

Inputs are direct dictionary lookups or spreadsheet cells; the listed constraints describe code paths, not a validated schema. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L20-L29] [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L9-L35]

| Input | Unit | Range/default in code | Source and evidence |
| --- | --- | --- | --- |
| `Files[].Name`, `Label`, `ObjectName` | Path/text | Required keys; an empty list does no work | `postProcess` → `loadSimulation`; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L14-L51] |
| `RangeGraph[].ObjectName` | Object name | Any selection exception falls back to the file object | `postProcessRange`; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L58-L65] |
| `SimulationPeriod`, `Variable`, `ArcLength` | Period selector; channel-dependent result and model length | `exec` constructs the period; one or two arc positions are used; exceptions retry with `None` | Range request; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L67-L99] |
| `RangeGraph[].AdditionalData` | Statistic name | Recognises `Max`, `Min`, `Mean`; all write the same result column | Range frame; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L103-L121] |
| `Summary[].Columns[]` | Labels and channel-dependent quantities | Object, period, variable, arc positions, label and statistics; only `Max`/`Min` append values | Summary request; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L129-L235] |
| Workbook `FileName`, `SheetName`, `KeyWords` | Path; text; exact cell values | Opens with `xlrd`; first row containing any supplied keyword | Both readers; [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L9-L16] [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L43-L48] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L9-L23] |
| `RowsToSkip`, `RowsToRead`, `Columns` | Row count; column labels | No function defaults; end row clamped; column labels padded or shortened | Both readers; [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L18-L35] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L18-L35] |
| `FactorOfSafety`, `Life (years)`, `S-N Curve` | Dimensionless factor; years by column label; category | No positivity or unit conversion check before division and grouping | Fatigue script; [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L47-L58] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L83-L93] |
| Plot titles, labels, limits, filenames and style arrays | Display text; inherited axes | Supplied by configuration; no unit conversion | Range plot and fatigue plot; [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L16-L59] [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L1-L41] |
| `PYTHONPATH` | Path-list text | Empty-string fallback, then separator split | Utility; [src/digitalmodel/solvers/orcaflex/post_results/temp.py:L1-L5] |

| Output | Unit | Shape/default | Consumer and evidence |
| --- | --- | --- | --- |
| `RangeAllFiles[file][graph]` | `X` in solver model length; response units inherited | DataFrame containing `X` and the variable column when recognised | Plotting reads those two columns; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L103-L123] [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L28-L34] |
| `SummaryDFAllFiles[summary]` | Channel units, except the labelled square-root transform | `Description` plus configured labels, one appended row per file | Returned list; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L29-L45] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L129-L139] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L222-L237] |
| Range plot files | Pixels; axes as configured | One `savefig` per range definition | Filename concatenated from analysis and range settings; [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L36-L60] |
| Fatigue PNGs and summary | Pixels; life labelled years | Images per limit range. `SN1`, `SN2` and `SN3` hold minimum life for the first, second and third distinct `S-N Curve` labels encountered in each workbook. Verify that the curve labels match before comparing columns across workbooks. | Fatigue plotting and saving; [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L36-L41] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L44-L45] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L83-L116] |
| Renderer image and temporary HTML | Pixels; HTML text | Image format defaults to PNG; temporary HTML in current directory | `imgkit.from_file`; [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L14-L47] |

UNVERIFIED: U2 — absolute units, coordinate frame, origin, sign and phase conventions of imported result files are not declared or checked by these copy/plot paths; obtain them from the model and upstream evidence before use; #2519. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L69-L120] [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L28-L46]

## 3. Method and governing standards

| Method | Implementation and reference | Limitation |
| --- | --- | --- |
| Load completed model/results | `loadSimulation` calls `OrcFxAPI.Model(FileName)` | No version selection or fingerprint is recorded here; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L48-L51] |
| Range extraction | `postProcessRange` copies `X` and requested statistic arrays | Later statistics overwrite the same variable column; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L103-L123] |
| Spatial extrema | `postProcessSummary` appends `max(Max)` or `min(Min)` after optional transformation | `Mean` has no append branch; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L211-L237] |
| Standards-labelled transform | Exact channel label `API STD 2RD Method 1` selects `sqrt(x)` | Range and summary both implement the transform; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L118-L120] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L222-L233] |
| Spreadsheet search | First row with any keyword exactly equal to a cell, followed by a configured slice | The second reader omits the explicit missing-keyword exception of the first; [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L12-L23] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L15-L23] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L43-L48] |
| Fatigue life presentation | `reported life = workbook life / FactorOfSafety`; minimum grouped by S-N label | This is reduction of supplied life, not an S-N damage calculation; [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L47-L58] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L83-L93] |
| Figure production | Range plot uses configured axes; fatigue plots use logarithmic life axes | Rendering is not an engineering acceptance criterion; [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L28-L60] [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L9-L20] [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L52-L71] |

UNVERIFIED: U3 — the API STD 2RD edition, title, clause title, the physical interpretation of the square-root transform and its Citation sidecar are not established by these branches; clause text not checked against the licensed copy; #2519. No edition conflict can be resolved from an edition-free label. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L118-L120] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L222-L233]

Do not use the transform as an independent hand-check reference until its source and units are established; #2519. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L118-L120]

## 4. Validated worked examples

Validated numerical examples: **0**; regression examples: **1**, an import-inventory regression, not an engineering result. The existing test scans syntax for module-scope imports and permits the known legacy importer. [tests/solvers/orcaflex/test_solver_version_record.py:L260-L334]

| Case | Kind/source | Input | Expected value and tolerance | Test node ID | Last offline result at code revision |
| --- | --- | --- | --- | --- | --- |
| Import-inventory ratchet | Regression; source allow-list | Python files below the parent solver package | 0 new module-scope vendor importers; exact set difference, unit: importer | `tests/solvers/orcaflex/test_solver_version_record.py::test_module_scope_orcfxapi_imports_do_not_grow` | PASS at BASE and AFTER; [tests/solvers/orcaflex/test_solver_version_record.py:L277-L334] |

UNVERIFIED: U4 — the engineering accuracy of the range transform, spreadsheet boundaries and life reduction has no independently sourced expected-result case in the discovered tests; issue pending (6). The regression above only inspects source. [tests/solvers/orcaflex/test_solver_version_record.py:L310-L334]

Offline audit selection: `tests/solvers/orcaflex/test_solver_version_record.py`, `tests/data/test_slwr_store_references.py`, `tests/docs/test_digitalmodel_routing_contract.py`, and the complete `tests/contracts/` domain. The first file includes a source ratchet for this package; the second tests result-reference resolution rather than numerical extraction. [tests/solvers/orcaflex/test_solver_version_record.py:L277-L334] [tests/data/test_slwr_store_references.py:L17-L44]

Reproduction command (generic paths):

```bash
PYTHONPATH=src uv run --no-sources python -m pytest   tests/solvers/orcaflex/test_solver_version_record.py   tests/data/test_slwr_store_references.py   tests/docs/test_digitalmodel_routing_contract.py tests/contracts   -q -rA -p no:cacheprovider --basetemp=<scratch>/bt-<run>
```

Audit results at `b47e42fbe7208c69b28dd436aa91fb129bc385f7`: BASE and AFTER each collected 605 tests, with 602 passed, 0 failed and 3 skipped; the skipped cases are NOT_RUN for licensed-interface evidence, not passes. The three existing guards require the vendor interface. [tests/solvers/orcaflex/test_solver_version_record.py:L33-L35] [tests/solvers/orcaflex/test_solver_version_record.py:L61-L65] [tests/solvers/orcaflex/test_solver_version_record.py:L98-L102] [tests/solvers/orcaflex/test_solver_version_record.py:L180-L184]

| Licensed-interface test node ID | Offline result and reason |
| --- | --- |
| `tests/solvers/orcaflex/test_solver_version_record.py::test_requested_version_is_selected_and_recorded` | NOT_RUN; pytest SKIP: `OrcFxAPI is not installed on this host`; [tests/solvers/orcaflex/test_solver_version_record.py:L61-L80] |
| `tests/solvers/orcaflex/test_solver_version_record.py::test_record_is_complete_when_no_version_is_requested` | NOT_RUN; same guard/reason; [tests/solvers/orcaflex/test_solver_version_record.py:L98-L110] |
| `tests/solvers/orcaflex/test_solver_version_record.py::test_selected_lib_path_is_in_force_for_a_later_module_scope_importer` | NOT_RUN; same guard/reason; [tests/solvers/orcaflex/test_solver_version_record.py:L180-L196] |

## 5. QA gates

Gate applicability follows AQG r0, sections 3–10, row “OrcaFlex riser and mooring”; G5 applies to every report. These are use-time acceptance checks, not claims that solver gates passed in this audit. (AQG r0, sections 3–10.)

| Gate | Applicability and module-specific check | Numeric pass criterion and unit | Procedure/evidence | Audit status |
| --- | --- | --- | --- | --- |
| G0 | Applicable, C0-I: import ratchet | 0 new module-scope importers (importer count) | Run the section-4 test; known legacy import remains permitted; [tests/solvers/orcaflex/test_solver_version_record.py:L277-L334] | PASS |
| G0 | Applicable, C0-S: silent-path inventory | 0 unreviewed fallback behaviors, 0 `continue`, 0 explicit `return None`, 0 `int`/`float` text conversions (syntax-node count) | The historical audit counted 9 handlers. Parse all package Python files without import. Check each fallback's trigger and outcome against section 6, including new, broadened or removed fallbacks. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L3-L6] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L29-L33] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L61-L99] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L147-L204] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L22-L39] [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L30-L33] | PASS, static audit |
| G0 | Applicable, C0-U: file/channel contract | 0 missing file digests, 0 missing unit/frame declarations, 0 unrecognised requested statistics (item count); exactly 1 range statistic and 1 summary extremum per labelled column (statistic count) | Hand-check configuration against `Files`, range requests and summary labels; record model units and selectors; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L20-L29] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L103-L120] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L129-L139] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L211-L235] | NOT_RUN; no public model/configuration qualification case; issue pending (6) |
| G1 | Applicable, C1-L: target-program result loading | 0 load errors, 0 warnings, 0 missing configured objects, 0 target-version mismatches (count) | Licensed route only: `loadSimulation` → `OrcFxAPI.Model(FileName)` for every result; record target/actual version and object count; no model writer exists in this path; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L20-L24] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L48-L51] | NOT_RUN; licensed interface prohibited in this audit |
| G2 | Applicable, C2-S: static-result trace | 0 unmatched summary rows and 0 mismatched extrema (row/value count), after applying the same documented units and transform | Compare `postProcessSummary` with the source range arrays for static cases; attach independent hand calculation and component coverage required by AQG r0 section 6; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L222-L237] | NOT_RUN; licensed result data and independent reference absent; issue pending (6) |
| G3 | Applicable, C3-D: dynamic-period coverage | 0 missing recorded start/stop times and 0 requested/actual period mismatches (record count); short-run duration at least 1 s | Record actual period passed by `postProcessRange` and `postProcessSummary`, reconcile with upstream short-run evidence; period-selection defect is section 6 S24/S25; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L69-L73] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L157-L163] | NOT_RUN; licensed dynamics evidence absent; #82 and issue pending (1) |
| G4 | Conditional, C4-R: new-diffraction dependency | 0 missing G4 records for new diffraction-derived input data (record count) | Trace loaded model's upstream diffraction record; compare input fingerprint and target version with that record before consuming range results; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L20-L24] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L48-L51] | NOT_RUN; no model provenance supplied; use NOT_APPLICABLE only with a recorded absence of new diffraction data (AQG r0 section 8) |
| G5 | Applicable, C5-A: output/evidence reconciliation | 0 missing range figures, 0 missing per-file summary rows, 0 untraced report quantities (artifact/row/quantity count) | Compare figure count with `len(RangeGraph)`, summary rows with `len(Files)`, and every report quantity with a signed gate record; [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L16-L62] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L20-L45] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L235-L237] | NOT_RUN; no qualified public result/report case; issue pending (6) |

Checks defined: G0 **3**, G1 **1**, G2 **1**, G3 **1**, G4 **1 conditional**, G5 **1**; total **8**. Engineering evidence remains open even when the source ratchet and syntax inventory pass. (AQG r0, sections 3, 9 and 10.)

## 6. Known failure modes and pitfalls

sweep: 37 found

The count includes the 9 exception handlers and additional implicit-None, empty-output, boundary, default and unit-assumption paths below; it is a risk inventory, not 37 reproduced runtime failures. Source is read as text; no licensed interface is imported. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L3-L6] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L14-L45] [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L9-L48] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L9-L48]

Exact lexical commands used, followed by AST classification of enclosing definitions and inspection of unit-sensitive assignments:

```bash
rg -n 'except|continue|return None|return \[\]|return \{\}|= 0(\.0)?\b|1970' src/digitalmodel/solvers/orcaflex/post_results --glob '*.py'
rg -n 'int\(|float\(|[Uu]nit|[Cc]ache|[Ff]actor|[Ll]ife|ArcLength|yscale|RowsToRead|Columns|exec\(' src/digitalmodel/solvers/orcaflex/post_results --glob '*.py'
```

| ID | Symptom/cause at code revision | Detection and follow-up |
| --- | --- | --- |
| S01 | Import failure is reduced to a print; later calls can reach an unbound vendor name. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L3-L6] | no detection check exists; #1631 documented the broader class and is now closed, but its plan left this module as follow-on work and the print-and-continue import is still present [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L3-L6] (main 205ab782a); issue pending (1) |
| S02 | Any summary-list lookup exception creates an empty frame, not just an out-of-range lookup. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L29-L33] | no detection check exists; issue pending (1) |
| S03 | Range object-selection exceptions silently choose the file object. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L61-L65] | no detection check exists; issue pending (1) |
| S04 | Any range request exception retries with an unspecified arc range, possibly changing the selected region. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L76-L99] | no detection check exists; issue pending (1) |
| S05 | Summary object-selection exceptions silently choose the file object. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L147-L153] | no detection check exists; issue pending (1) |
| S06 | Summary arc/request exceptions retry without the configured arc region. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L168-L204] | no detection check exists; issue pending (1) |
| S07 | Argument access exceptions select default configuration. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L22-L32] | no detection check exists; issue pending (3) |
| S08 | Filename derivation exceptions fall back to the default basename. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L35-L39] | no detection check exists; issue pending (3) |
| S09 | Any temporary-file deletion error is ignored, then HTML is opened in append mode. [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L28-L39] | no detection check exists; issue pending (4) |
| S10 | Keyword search falls through with implicit None; caller raises an explicit generic exception. [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L43-L48] | no detection check exists; issue pending (2) |
| S11 | Keyword search also falls through with implicit None; caller instead adds a row offset to None. [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L15-L23] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L43-L48] | no detection check exists; issue pending (2) |
| S12 | Rows requested beyond the worksheet are silently shortened. [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L18-L23] | no detection check exists; issue pending (2) |
| S13 | Duplicate reader silently shortens an overlong row request. [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L18-L23] | no detection check exists; issue pending (2) |
| S14 | Column-label mismatch is padded with integer labels or shortened. [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L27-L33] | no detection check exists; issue pending (2) |
| S15 | Duplicate reader silently pads/shortens column labels. [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L27-L33] | no detection check exists; issue pending (2) |
| S16 | An empty row slice becomes an empty returned DataFrame without a validity flag. [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L18-L35] | no detection check exists; issue pending (2) |
| S17 | Duplicate reader also returns an empty DataFrame for an empty slice. [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L18-L35] | no detection check exists; issue pending (2) |
| S18 | Empty Files returns two empty lists; empty Summary returns an empty summary list. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L14-L45] | no detection check exists; issue pending (1) |
| S19 | Empty RangeGraph leaves RangeFile empty and is returned without a validity flag. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L54-L58] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L121-L123] | no detection check exists; issue pending (1) |
| S20 | Empty AdditionalData yields only X, with no response column for plotting. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L103-L121] | no detection check exists; issue pending (1) |
| S21 | Unknown statistic has no explicit rejection; a response can be absent or a prior value reused. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L109-L120] | no detection check exists; issue pending (1) |
| S22 | Several requested statistics overwrite one response column; repeated unknown selectors can reapply the transform. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L112-L120] | no detection check exists; issue pending (1) |
| S23 | Summary Mean/unknown/empty statistic selections append no value; multiple extrema can outnumber column labels. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L211-L235] | no detection check exists; issue pending (1) |
| S24 | Assignment from exec supplies None rather than the referenced period object. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L69-L73] | no detection check exists; issue pending (1) |
| S25 | Summary period assignment also receives exec return None. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L157-L163] | no detection check exists; issue pending (1) |
| S26 | LinkedStatistics repeats the period pattern and references undefined configuration/object names. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L240-L249] | no detection check exists; issue pending (1) |
| S27 | Range values and arc positions carry no enforced units/frame or transform-source metadata. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L103-L120] | no detection check exists; #2519 |
| S28 | Summary extrema carry no enforced units or standards-citation sidecar. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L222-L237] | no detection check exists; #2519 |
| S29 | Life is assumed to be years and divided by an unchecked factor, including zero or negative factors. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L47-L58] | no detection check exists; issue pending (3) |
| S30 | Single-case logarithmic life plotting has no explicit positive/finite-data check. [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L9-L20] | no detection check exists; issue pending (3) |
| S31 | Comparison logarithmic life plotting has the same positive/finite-data assumption. [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L52-L71] | no detection check exists; issue pending (3) |
| S32 | Configured axis labels are applied directly without reconciling response units. [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L28-L46] | no detection check exists; #2519 |
| S33 | Missing path-list variable becomes a single empty element after split; intentional default, not a numeric result. [src/digitalmodel/solvers/orcaflex/post_results/temp.py:L3-L5] | no detection check exists; #1900 for import-path context |
| S34 | Summary schema fixes three S-N groups while row construction iterates every discovered group. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L44-L45] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L83-L93] | no detection check exists; issue pending (3) |
| S35 | Single-case life annotation uses fixed plot coordinates, independent of data units or bounds. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L67-L78] | no detection check exists; issue pending (3) |
| S36 | Comparison annotation repeats fixed plot coordinates. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L103-L112] | no detection check exists; issue pending (3) |
| S37 | Empty reading sets reach comparison plotting and empty-summary saving without a coverage verdict. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L44-L46] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L114-L116] | no detection check exists; issue pending (3) |

No `continue`, explicit `return None`, external-text `int()`/`float()` conversion, empty-dict return or cache writer was found by the lexical/AST audit; the keyword searches have implicit None exits, listed above. Zero-valued rounding settings in the formatting demonstration are presentation settings, not engineering defaults. [src/digitalmodel/solvers/orcaflex/post_results/DF_Format_check.py:L3-L13] [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L43-L48] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L43-L48]

Other operational pitfalls: the fatigue script uses unresolved bare sibling imports (#1900), while the renderer calls `imgkit` and removes its temporary file after conversion; renderer import therefore has side effects, issue pending (4). [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L12-L17] [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L42-L47] [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L79-L79]

Issue #82 calls for period-coverage warnings; C3-D specifies a manual evidence check but no automated detection check exists for this package's period fallbacks, issue pending (1). The period expressions are assigned from `exec` in both extraction functions. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L69-L73] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L157-L163]

## 7. Lessons log

Append-only initial entry; subsequent changes should retain earlier rows.

| Date | Evidence entry | Lesson | Evidence | Pack change | Shared-log entry |
| --- | --- | --- | --- | --- | --- |
| 2026-11-08 | Initial code audit | A source-import ratchet does not validate result selection or physical accuracy | [tests/solvers/orcaflex/test_solver_version_record.py:L310-L334] | Separate regression evidence from engineering gate evidence | Not assigned; issue pending (6) |

## 8. Ownership

Required review roles: riser and mooring quality manager, with a deputy in the same analysis family; diffraction quality manager for conditional G4 evidence. The reviewer must use a different provider from the producer. (AQG r0, sections 10–11.)

Deputy assignment and the shared-log entry remain open, issue pending (6). Refer engineering ambiguity, standards editions and tolerance changes to the family quality manager; refer cross-family scope to the maintainers. (AQG r0, section 11.)

## 9. Dependencies and implementation inventory

### Solver references, read as text only

The table includes comments and configuration strings, in addition to executable calls; none establishes that a solver ran. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L3-L6] [src/digitalmodel/solvers/orcaflex/post_results/environment.yml:L1-L13]

| Source occurrence(s) | Dependency role and evidence |
| --- | --- |
| Package description | Names legacy OrcaFlex processing; [src/digitalmodel/solvers/orcaflex/post_results/__init__.py:L1-L1] |
| Environment name | Names OrcaFlex; [src/digitalmodel/solvers/orcaflex/post_results/environment.yml:L1-L1] |
| Environment dependency | Lists unversioned OrcFxAPI; [src/digitalmodel/solvers/orcaflex/post_results/environment.yml:L13-L13] |
| Fatigue default configuration | Filename contains the solver name; this is a configuration dependency, not a vendor call; [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L20-L20] |
| Guarded module-scope import | Imports OrcFxAPI; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L3-L4] |
| Import-exception diagnostic | Names OrcaFlex; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L5-L6] |
| `loadSimulation` | Calls vendor model constructor; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L49-L51] |
| Range period expression | Formats vendor namespace into exec; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L69-L73] |
| Range arc selection, interval | Calls vendor arc selector; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L80-L85] |
| Range arc selection, point | Calls vendor arc selector; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L88-L93] |
| Range commented examples | Vendor calls in two inactive comments; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L94-L94] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L101-L101] |
| Summary period expression | Formats vendor namespace into exec; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L157-L163] |
| Summary arc selection, interval | Calls vendor arc selector; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L183-L188] |
| Summary arc selection, point | Calls vendor arc selector; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L191-L198] |
| Summary commented examples | Vendor calls in two inactive comments; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L199-L199] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L206-L206] |
| Linked-statistics comment | Explicitly labels the code not working; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L240-L241] |
| Linked-statistics arc selection | Calls vendor arc selector; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L243-L243] |
| Linked-statistics period | Formats vendor namespace into exec; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L244-L248] |

### Other upstream and downstream dependencies

| Dependency | Direction and interface | Evidence |
| --- | --- | --- |
| pandas, math | DataFrames and square-root transform | [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L1-L7] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L118-L120] |
| xlrd, pandas | Workbook ingestion | [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L6-L13] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L1-L15] |
| matplotlib | Range and life rendering | [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L1-L4] [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L1-L12] |
| imgkit and renderer executable | HTML-to-image path; executable prerequisite noted by its docstring, not exercised | [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L4-L26] [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L42-L47] |
| Legacy `results`, `common`, workbook-reader imports | Fatigue configuration, logging, plotting and summary persistence; import debt #1900 | [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L12-L17] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L114-L116] |
| Range plotting | Consumes returned frames and configuration labels | [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L28-L43] |
| Parent legacy script | References `custom.post_results` and calls extraction/plotting; this is an import expectation, not proof that the packaged route resolves | [src/digitalmodel/solvers/orcaflex/OrcaFlexAnalysis.py:L16-L20] [src/digitalmodel/solvers/orcaflex/OrcaFlexAnalysis.py:L71-L74] |
| Example workbook location | CLI example resolves an external private-data path when no argument is supplied; no dataset revision is given | [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L51-L66] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L51-L66] |

### Implementation-map audit

| Map pin | Value |
| --- | --- |
| Ref | `origin/codex/implmap-work` |
| Ref commit read | `3256bab95f84da3d9fadce8d5dcf8458d66d1eb4` |
| Named data revision | `270c8759c374b67a7f032953e7fcdb14e0224461` |
| Data source | `docs/registry/implementation-map.yaml` at the ref commit above |
| Package filter | Exact path prefix `src/digitalmodel/solvers/orcaflex/post_results/` |
| Result | 13 map families examined; 0 with in-package implementation rows |
| Counted families | 0 |
| Further-second-implementation grep | NOT_APPLICABLE: no map family has a row inside this package |
| Inventory | Empty; no implementations to enumerate under the module-family rule |

The map names its data revision and stores per-family search signals and implementation rows; this audit uses that ref's data, not later pack-index changes. [docs/registry/implementation-map.yaml@3256bab95f84da3d9fadce8d5dcf8458d66d1eb4:L1-L4] [docs/registry/implementation-map.yaml@3256bab95f84da3d9fadce8d5dcf8458d66d1eb4:L345-L355]

Map follow-up, issue pending (5): add or classify this package's range/summary extraction and API-labelled transform, keyword workbook extraction, supplied-life scaling/grouping, and figure/report rendering before treating them as counted module families. The existing `sn-curves-and-miner-damage` family has no implementation row in this package; the life script reduces supplied life, rather than computing Miner damage. [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L47-L58] [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L83-L93]

Repository-wide discovery, including `scripts/`, used:

```bash
rg -n 'def (postProcessRange|postProcessSummary|xlsx_To_DataFrame|WorkSheetRowNumberWithText)|API STD 2RD Method 1' . --glob '*.py'
```

| Further implementation/location | Classification and map follow-up |
| --- | --- |
| `xlsx_To_DataFrame` in both package readers | Two independent keyword/slice implementations; already listed in section 3, issue pending (5); [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L1-L48] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L9-L48] |
| `OrcaFlexAnalysis.postProcessRange` and `.postProcessSummary` | Outside-package extraction and transform implementations; map follow-up, not counted misses, issue pending (5); [src/digitalmodel/solvers/orcaflex/orcaflex_analysis_components.py:L401-L456] [src/digitalmodel/solvers/orcaflex/orcaflex_analysis_components.py:L526-L593] |
| `OPPRangeGraph.postProcessRange` | Outside-package extraction and transform implementation, issue pending (5); [src/digitalmodel/solvers/orcaflex/opp_range_graph.py:L34-L102] |
| `OPPSummary.get_additional_data` | Outside-package extremum/transform implementation, issue pending (5); [src/digitalmodel/solvers/orcaflex/opp_summary.py:L232-L255] |
| Two `orcaflex_post_process.py` files | Commented legacy implementations, not executable second implementations; [src/digitalmodel/solvers/orcaflex/orcaflex_post_process.py:L41-L92] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L41-L92] |

## 10. Coverage and open items

All ten Python files and both non-Python package files were read; `Output.txt` is empty and supplies no engineering evidence. The source description identifies a legacy package. [src/digitalmodel/solvers/orcaflex/post_results/__init__.py:L1-L1]

| Read inventory | Evidence or disposition |
| --- | --- |
| `postProcess.py` | All lines, extraction, extrema and unsupported linked statistics; [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L1-L255] |
| `OrcaFlexAnalysis_Fatigue.py` | All lines, configuration, division, grouping and export; [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L1-L116] |
| `xlsx_To_DataFrame.py`, `ASCII_To_DataFrame.py` | Both complete workbook readers; [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L1-L68] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L1-L68] |
| `plotCustomFatigue.py`, `postProcessPlotting.py` | Both complete plotting paths; [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L1-L92] [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L1-L62] |
| `DataFrame_to_image2_NotWorking.py`, `DF_Format_check.py` | Renderer and rounding demonstration; [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L1-L79] [src/digitalmodel/solvers/orcaflex/post_results/DF_Format_check.py:L1-L13] |
| `temp.py`, `__init__.py`, `environment.yml` | Utility, module description and environment; [src/digitalmodel/solvers/orcaflex/post_results/temp.py:L1-L5] [src/digitalmodel/solvers/orcaflex/post_results/__init__.py:L1-L1] [src/digitalmodel/solvers/orcaflex/post_results/environment.yml:L1-L13] |
| Parent pack | Defines the separate package boundary; [src/digitalmodel/solvers/orcaflex/docs/agent-pack.md:L782-L782] |
| `docs/plans/2026-08-05-issue-1631-licensed-lane-fail-closed.md` | Explicitly leaves this legacy print-and-continue module as follow-on work; [docs/plans/2026-08-05-issue-1631-licensed-lane-fail-closed.md:L513-L513] |
| Registry and discovery inventories | Existing solver-domain entry and two generated symbol inventories; [docs/registry/module-routing.yaml:L477-L483] [docs/registry/agent-pack-audit/production-nde-functions-2.json:L7760-L7773] [docs/registry/agent-pack-audit/production-nde-functions-3.json:L1711-L1724] |
| Test discovery | No direct numerical package tests found; parent source-import regression and result-reference contract tests read in full; [tests/solvers/orcaflex/test_solver_version_record.py:L1-L334] [tests/data/test_slwr_store_references.py:L1-L110] |

Documentation discovery used `rg -l 'post_results|OrcaFlex_Post|postProcessPlotting|DF_Format_check|ASCII_To_DataFrame|xlsx_To_DataFrame|plotCustomFatigue' docs src/digitalmodel/solvers/orcaflex tests`; generated inventories are discovery aids, not engineering validation. [docs/registry/agent-pack-audit/production-nde-functions-2.json:L7760-L7773] [docs/registry/agent-pack-audit/production-nde-functions-3.json:L1711-L1724]

| Open item | Responsible role | Issue reference | Evidence |
| --- | --- | --- | --- |
| U1: unqualified geometry/load/version applicability | Riser and mooring quality manager | issue pending (6) | [src/digitalmodel/solvers/orcaflex/post_results/environment.yml:L1-L13] |
| U2: units, coordinate frame, origin, sign and phase metadata | Riser and mooring quality manager | #2519 | [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L69-L120] |
| U3: API STD 2RD source edition, clause title, transform interpretation and Citation sidecar | Riser and mooring quality manager | #2519 | [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L118-L120] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L222-L233] |
| U4: independent numerical worked examples and direct extraction/reader regression tests | Riser and mooring quality manager | issue pending (6) | [tests/solvers/orcaflex/test_solver_version_record.py:L310-L334] |
| Selection exceptions, empty results, statistic loss and period handling, S01–S06/S18–S28 | Solver maintainer | issue pending (1); #82 for period warnings; #1631 for fail-closed context | [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L54-L120] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L147-L237] |
| Keyword/row/label/empty-slice contracts, S10–S17 | Calculation maintainer | issue pending (2) | [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L9-L48] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L9-L48] |
| Fatigue defaults, factor and group/plot coverage, S07/S08/S29–S31/S34–S37 | Calculation maintainer | issue pending (3) | [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L22-L116] [src/digitalmodel/solvers/orcaflex/post_results/plotCustomFatigue.py:L52-L71] |
| Renderer import side effect and temporary-file exception, S09 | Reporting maintainer | issue pending (4) | [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L28-L47] [src/digitalmodel/solvers/orcaflex/post_results/DataFrame_to_image2_NotWorking.py:L79-L79] |
| Legacy import resolution and path-default context, S33 | Solver maintainer | #1900 | [src/digitalmodel/solvers/orcaflex/post_results/OrcaFlexAnalysis_Fatigue.py:L12-L17] [src/digitalmodel/solvers/orcaflex/post_results/temp.py:L3-L5] |
| Map-family registration and outside-package implementations | Registry maintainer | issue pending (5) | [src/digitalmodel/solvers/orcaflex/post_results/xlsx_To_DataFrame.py:L1-L48] [src/digitalmodel/solvers/orcaflex/post_results/ASCII_To_DataFrame.py:L9-L48] |
| Full G0–G5 execution evidence, three licensed-interface cases, deputy assignment and shared-log entry | Riser and mooring quality manager | issue pending (6) | [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L48-L51] [tests/solvers/orcaflex/test_solver_version_record.py:L61-L80] |

Four distinct UNVERIFIED claims (U1–U4) remain open; the table repeats their identifiers rather than creating additional claims. Gate definitions are acceptance requirements and the logged offline results are regression evidence. (AQG r0, sections 3, 9 and 11.)
