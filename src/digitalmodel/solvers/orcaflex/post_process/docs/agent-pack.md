# OrcaFlex post-process knowledge pack

| Header | Value |
|---|---|
| Module | solvers/orcaflex/post_process |
| Repository | digitalmodel |
| Package | `src/digitalmodel/solvers/orcaflex/post_process` |
| Pack revision | 0 |
| Code revision | `b47e42fbe7208c69b28dd436aa91fb129bc385f7` |
| Analysis family | OrcaFlex riser and mooring |
| Quality review role | OrcaFlex riser/mooring quality manager |
| Status | DRAFT |

## 1. Purpose and scope

The executable path is `postProcessPlotting` delegating to `rangePlot`, which plots supplied arrays and saves one figure per configured range graph. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L11-L60]

The package initializer contains only a descriptive docstring; the extraction, summary and linked-statistics sketch is entirely commented, including the solver import. [src/digitalmodel/solvers/orcaflex/post_process/__init__.py:L1-L1] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L168]

Scope includes all three package Python files; the adjacent extraction pipeline and `post_results` package are dependencies or comparison candidates, rather than implementations supplied by this package. [src/digitalmodel/solvers/orcaflex/post_process/__init__.py:L1-L1] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L168] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L1-L62] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L14-L51]

The routing registry assigns beta maturity to the containing `solvers` domain; it supplies no separate maturity field for this package. [docs/registry/module-routing.yaml:L477-L525]

UNVERIFIED: U1 — supported solver versions, geometry, water depth and load applicability are unspecified; no engineering qualification is established by the plotting helper. Follow-up: issue pending (3).

## 2. Inputs and outputs

### Inputs

| Input | Unit, range and default | Source and behavior |
|---|---|---|
| `RangeAllFiles[fileIndex][RangeGraphIndex]` | Mapping or table holding `X` and the configured variable; no conversion or default | Indexed directly and passed to Matplotlib. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L28-L34] |
| `cfg["RangeGraph"]` | List of graphs; no minimum length enforced | Drives the outer loop. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L23] |
| Each graph's `Variable`, `Title`, `Subtitle`, `xlabel`, `ylabel`, `FileName`, `axhline` | Strings except optional numeric `axhline`; units supplied by caller; `None` suppresses the line | Direct key reads; no default substitution. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L19-L55] |
| `cfg["Files"]`, per-file `Label` | List and display strings; no count or uniqueness validation | Drives series selection and legend labels. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L28-L34] |
| `cfg["PlotSettings"]["SupTitle"]` | Display string; no default | Figure title. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L18-L20] |
| `cfg["Analysis"]["result_folder"]`, `file_name` | Caller-supplied strings; directory separator and extension must be supplied deliberately | Concatenated with `_` and each graph's `FileName`. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L38-L43] |

### Outputs and public symbols

| Public symbol | Inputs | Output | Evidence |
|---|---|---|---|
| `postProcessPlotting` | `RangeAllFiles`, `cfg` | Delegates; no explicit return | [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L11-L13] |
| `rangePlot` | `RangeAllFiles`, `cfg` | Figure files; configured titles, axes, legend, grid and optional horizontal line; closes each figure and prints configured graph count | [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L62] |

The image save call specifies 800 dpi; the output format is not specified in the call. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L59-L60]

UNVERIFIED: U2 — coordinate frame, origin, sign, phase, physical axis units and the unit of the optional horizontal criterion are not established; axis labels are copied without numerical conversion. Follow-up: issue pending (3). [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L29-L55]

## 3. Method and governing standards

`rangePlot` iterates configured graphs and files, plots `X` against the configured variable, adds labels and an optional horizontal line, then saves and closes the figure; it supplies no engineering acceptance calculation. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L62]

The commented range sketch selects Max, Min or Mean and square-roots the selected column for the literal variable `API STD 2RD Method 1`; the commented summary sketch square-roots Max or Min before reducing it. These are dormant transformations, not validated design checks. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L77-L87] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L139-L152]

UNVERIFIED: U3 — the edition, full title, clause, table, provenance and justification of that standard-specific transformation are absent from the sketch; clause text not checked against the licensed copy. No standard's tabulated value is reproduced here. Follow-up: issue pending (3). [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L85-L87] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L143-L150]

The commented extraction proposes `.sim` loading, object selection, range graphs, extrema and linked statistics, while explicitly describing linked statistics as not working. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L15-L39] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L41-L90] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L92-L168]

No `Citation` sidecar is emitted by the plotting path or the dormant transformation; standards-derived behavior needs provenance before activation. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L11-L62] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L77-L90]

## 4. Validated worked examples

Validated examples: 0; regression examples: 0; module test nodes: 0 (discovery audit at the code revision, not a solver qualification).

No case is promoted from the commented calculations or the placeholder usage example; neither supplies an independent expected value or an executable test node. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L168] [docs/domains/solvers/orcaflex_post_process/README.md:L5-L17]

| Case | Independent source | Input | Expected value and tolerance | Test node ID | Offline result |
|---|---|---|---|---|---|
| No qualifying case | Missing | Missing | Not established | None; no case claimed | NOT_RUN — no existing module test case; issue pending (4) |

The routing checks are documentation checks, not regression examples for this package. [tests/docs/test_digitalmodel_routing_contract.py:L67-L140]

Audit record: baseline contract and routing command collected 590 tests and passed 590, failed 0, skipped 0, NOT_RUN 0; code revision as in the header. Command form: `PYTHONPATH=src uv run --no-sources python -m pytest tests/contracts/ tests/docs/test_digitalmodel_routing_contract.py -q -rA -p no:cacheprovider --basetemp=<scratch>/bt-base`; no addopts override and no additional test workers.

## 5. QA gates

Gate applicability follows AQG r0, sections 3–10: G0, G1, G2, G3 and G5 apply to engineering use of riser/mooring results; G4 requires a cited record when new diffraction data supply the upstream model (AQG r0, section 10, “OrcaFlex riser and mooring”; section 9, “QA appendix”).

The following are **check definitions**, not claims that an engineering model passed; use caller-supplied reference data, units and evidence before relying on figures. The helper only consumes arrays and display labels. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L59]

| Gate / check | Module-specific executable procedure | Numeric pass criterion and unit | Evidence / current execution status |
|---|---|---|---|
| G0 / C0a | Before `rangePlot`, evaluate `len(cfg["RangeGraph"])`, `len(cfg["Files"])`; for every indexed table verify `X` and `Variable` exist, lengths agree and all values are finite | Graphs ≥ 1 graph; files ≥ 1 file; each series ≥ 1 point; length difference = 0 points; non-finite values = 0 values | Input audit table; NOT_RUN, no example arrays supplied. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L34] |
| G0 / C0b | Compare each `xlabel`, `ylabel` and non-null `axhline` with the upstream results' declared units, frame, sign and criterion provenance; require explicit conversion upstream when units differ | Missing or inconsistent declarations = 0 declarations; undocumented conversions = 0 conversions | Unit/provenance comparison; NOT_RUN, missing design basis. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L29-L55] |
| G1 / C1 | For any future activation of `loadSimulation`, load the exact `.sim` using `OrcFxAPI.Model(FileName)` in the target OrcaFlex version on the licensed route; compare graph object and variable to that model's exported record | Load errors = 0 errors; load warnings = 0 warnings; version mismatches = 0 versions; unresolved requested objects/variables = 0 references | Load record with version, messages and input digest; NOT_RUN, licensed solver/interface prohibited and loader is commented. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L15-L39] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L48-L63] |
| G2 / C2 | Before accepting a static-response plot, compare every `RangeAllFiles` static series with its signed upstream statics record, using the same variable, object, period and arc-length selection | Missing convergence records = 0 records; unchecked objects = 0 objects; sample-count difference = 0 points; data-copy difference = 0 in the declared response unit | Statics and array comparison; NOT_RUN, no licensed statics/reference result. This checks transfer, not independent statics accuracy (AQG r0, section 6). [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L28-L34] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L48-L70] |
| G3 / C3 | For a short-dynamics plot, join each supplied series to the upstream short-run record by input digest; compare requested period and copied samples with the export | Missing run records = 0 records; non-finite samples = 0 samples; transfer error = 0 in the declared response unit; run reaches its declared stop time ≥ 1 s | Dynamics record and data comparison; NOT_RUN, no licensed short run (AQG r0, section 7). [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L54-L70] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L28-L34] |
| G4 / C4 | Conditional check: if the source model uses new diffraction data, join its signed diffraction record and input digest to the response series before plotting | Missing or mismatched required records = 0 records | NOT_APPLICABLE to this documentation-only audit: no new diffraction run or model supplied; upstream use still requires the record (AQG r0, sections 8 and 10). [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L11-L34] |
| G5 / C5 | Enumerate the concatenated graph filenames, compare with produced files and a manifest of graph variable, input digest, physical units and gate statuses; attach rather than retype those records in the QA appendix | Missing figures = 0 files; empty figures = 0 files; untraceable series = 0 series; digest mismatches = 0 digests | Figure manifest and generated QA appendix; NOT_RUN, no engineering report or input records (AQG r0, section 9). [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L38-L62] |

These seven checks do not replace independent G2 hand calculations, configuration sampling, component coverage or G4 hydrostatic and mesh checks; retain their upstream records (AQG r0, sections 6–10).

## 6. Known failure modes and pitfalls

sweep: 19 found

Audit classification: five active plotting conditions and fourteen hazards in commented extraction; dormant text is not an executable exception handler. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L62] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L168]

Exact search commands (followed by reading every package line):

```sh
rg -n 'except|continue|return None|return \[\]|return \{\}|= 0(\.0)?\b|1970|0\.05|5\s*%|int\(|float\(|unit|cache' src/digitalmodel/solvers/orcaflex/post_process --glob '*.py'
rg -n 'exec\(|range\(0|None|AdditionalData|ArcLength|xlabel|ylabel|axhline|savefig|print' src/digitalmodel/solvers/orcaflex/post_process --glob '*.py'
```

The zero arguments to `range` are iteration starts; `None` in the active helper disables the horizontal line, rather than swallowing an error. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L17-L17] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L28-L28] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L50-L55]

| ID / status | Symptom and cause | Detection / tracking |
|---|---|---|
| S1 active | Empty graph list skips every output and prints the configured zero count. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L17] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L62-L62] | C0a; issue pending (2) |
| S2 active | Empty file list skips all response series while saving a configured figure. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L28-L34] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L57-L62] | C0a and C5; issue pending (2) |
| S3 active | Raw `X`, response and `axhline` values are plotted together without unit, frame, sign or criterion checks. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L29-L55] | C0b; issue pending (3) |
| S4 dormant | Bare exception creates a new summary table for any indexing failure. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L25-L31] | no detection check exists; issue pending (1) |
| S5 dormant | Bare exception silently changes range-graph object to the file object. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L48-L52] | no detection check exists; issue pending (1) |
| S6 dormant | Bare exception replaces requested range-graph arc lengths with the unrestricted `None` range. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L59-L70] | no detection check exists; issue pending (1) |
| S7 dormant | Bare exception silently changes summary object to the file object. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L110-L114] | no detection check exists; issue pending (1) |
| S8 dormant | Bare exception replaces requested summary arc lengths with the unrestricted `None` range. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L121-L132] | no detection check exists; issue pending (1) |
| S9 dormant | Range period is assigned from `exec` rather than an evaluated period value; the sketch does not validate the resulting period. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L54-L56] | no detection check exists; issue pending (1) |
| S10 dormant | Summary period repeats the unvalidated `exec` assignment. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L116-L118] | no detection check exists; issue pending (1) |
| S11 dormant | Linked-statistics period repeats the unvalidated `exec` assignment. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L161-L164] | no detection check exists; issue pending (1) |
| S12 dormant | Linked-statistics arc location is a fixed numeric literal without a declared length unit or configuration lookup. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L162-L162] | no detection check exists; issue pending (3) |
| S13 dormant example | Commented range alternative hardcodes arc limits without a declared length unit. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L67-L67] | no detection check exists; issue pending (3) |
| S14 dormant example | A second commented range alternative repeats hardcoded arc limits without a declared length unit. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L72-L72] | no detection check exists; issue pending (3) |
| S15 dormant example | Commented summary alternative hardcodes arc limits without a declared length unit. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L129-L129] | no detection check exists; issue pending (3) |
| S16 dormant example | A second commented summary alternative repeats hardcoded arc limits without a declared length unit. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L134-L134] | no detection check exists; issue pending (3) |
| S17 dormant | An unrecognized additional-data selector has no handling branch; the range sketch can append a table without the requested response column. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L77-L90] | no detection check exists; issue pending (1) |
| S18 active | Series values are forwarded without a non-empty sample check. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L28-L34] | C0a and C5; issue pending (2) |
| S19 active | Series values are forwarded without a finite-number check. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L28-L34] | C0a; issue pending (2) |

Additional pitfalls: the standard-specific square root sits inside the additional-data loop, which overwrites the same result column; the linked-statistics sketch explicitly says it is not working. No detection check exists for either dormant path; issue pending (1). [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L77-L87] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L159-L168]

The active function has no external-text `int`/`float` conversion, error-path empty-result return or cache write; its `range(0, ...)` loops and optional line control are the relevant zero/None constructs. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L1-L62]

Issue discovery found no confirmed package incident to attach to these rows; #531 and #885 concern the neighboring pipeline, which routes through `opp`, rather than this plotting helper. [src/digitalmodel/solvers/orcaflex/orcaflex.py:L5-L15] [src/digitalmodel/solvers/orcaflex/orcaflex.py:L23-L36]

## 7. Lessons log

| Date | Change reference | Lesson / evidence | Pack change | Shared-log entry |
|---|---|---|---|---|
| 2026-11-08 | Initial pack revision 0 | A commented extraction sketch does not provide callable post-processing; the live public functions are plotting only. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L168] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L11-L62] | Separate dormant hazards from executable behavior | Not assigned; issue pending (4) |

## 8. Ownership

Review assignment: OrcaFlex riser/mooring quality manager; proposed deputy: installation quality manager; producing function: documentation and code-evidence review. Escalation: unresolved method, tolerance or edition questions go to the family quality manager; cross-family or authorization questions go to the maintainers.

UNVERIFIED: U4 — deputy acceptance and an ongoing pack maintainer are not recorded in repository evidence; the review assignments above are proposed responsibilities, not completed approvals. Follow-up: issue pending (4).

## 9. Dependencies

### Runtime and data boundary

| Dependency / consumer | Role and version evidence |
|---|---|
| Matplotlib `pyplot`, `rc` | Only active external imports; sets the global mathtext default and saves plots; no version selected here. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L1-L4] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L34-L60] |
| Caller-supplied result tables and configuration | Required upstream inputs; no reader or unit normalizer is called by the helper. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L43] |
| Figure consumers | Output filenames and axes come from configuration; the helper closes the figure after saving. [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L36-L62] |
| Neighboring `opp` pipeline | The main router calls this sibling pipeline, rather than either plotting function documented here. [src/digitalmodel/solvers/orcaflex/orcaflex.py:L5-L15] [src/digitalmodel/solvers/orcaflex/orcaflex.py:L23-L36] |

### Complete solver-name inventory (read as text only)

Audit count: 23 source lines name OrcaFlex or its interface, including commented alternatives; none is an executed solver import in this package. [src/digitalmodel/solvers/orcaflex/post_process/__init__.py:L1-L1] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L168]

| Source location | Dependency meaning |
|---|---|
| `__init__.py` line 1 | OrcaFlex module description. [src/digitalmodel/solvers/orcaflex/post_process/__init__.py:L1-L1] |
| `orcaflex_post_process.py` line 1 | Commented `OrcFxAPI` import. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L1] |
| Line 38 | Commented `OrcFxAPI.Model` loader. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L37-L39] |
| Lines 50, 52 | Commented object selection and fallback. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L48-L52] |
| Line 56 | Commented range-graph period lookup. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L54-L56] |
| Lines 63, 66, 67, 70, 72 | Commented range-graph requests, specified arc lengths, fallback and example alternatives. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L59-L72] |
| Lines 112, 114 | Commented summary object selection and fallback. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L110-L114] |
| Line 118 | Commented summary period lookup. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L116-L118] |
| Lines 125, 128, 129, 132, 134 | Commented summary range requests, fallback and example alternatives. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L121-L134] |
| Lines 160, 162, 163, 164 | Commented OrcaFlex linked-statistics status, arc location, period and request. [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L159-L164] |

UNVERIFIED: U5 — supported solver/interface versions, upstream dataset inventory identifiers and a measured-results sidecar entry are unavailable; sidecar entry: to be created if private result evidence is later supplied. No private result or identifying discovery filename is included. Follow-up: issue pending (4).

### Implementation-map inventory and counted-family audit

Map pin: `3256bab95f84da3d9fadce8d5dcf8458d66d1eb4`; named data revision: `270c8759c374b67a7f032953e7fcdb14e0224461`. Implementation-map citations throughout this pack use the map pin rather than the code pin. [docs/registry/implementation-map.yaml:L1-L3]

Audit result: all 13 map families inspected; zero implementation rows have a path inside the header package. Inventory: empty; counted families: 0; counted-family grep: NOT_APPLICABLE because no map family has an in-package row. There is no further second implementation in a counted family to score. [docs/registry/implementation-map.yaml:L1-L53690]

Map follow-up: add the section-3 method families (range-series plotting/export, simulation range/statistic extraction and the dormant standard-specific square-root transformation) before they enter a future counted-family audit; issue pending (4). [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L62] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L41-L90] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L92-L168]

Repository-wide search, including `scripts/`, used `rg -n 'postProcessPlotting|def rangePlot|def postProcessRange|def postProcessSummary' . --glob '*.py' --glob '!*.egg-info/**'`; candidates below are map follow-up findings, not counted-family misses.

| Candidate | Classification and evidence |
|---|---|
| `post_results/postProcessPlotting.py` | Byte-identical plot implementation and wrapper, confirmed by direct file comparison; candidate duplicate outside package. [src/digitalmodel/solvers/orcaflex/post_results/postProcessPlotting.py:L1-L62] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L1-L62] |
| Sibling `orcaflex_post_process.py` | Byte-identical commented sketch; no executable duplicate. [src/digitalmodel/solvers/orcaflex/orcaflex_post_process.py:L1-L168] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L168] |
| `post_results/postProcess.py` | Executable extraction/summary candidate outside scope; not an independent hand-check reference. [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L54-L123] [src/digitalmodel/solvers/orcaflex/post_results/postProcess.py:L126-L165] |
| `opp_range_graph.py`, `orcaflex_analysis_components.py`, `opp_summary_superseded.py` | Other extraction/reduction candidates outside scope; requires family classification, issue pending (4). [src/digitalmodel/solvers/orcaflex/opp_range_graph.py:L34-L80] [src/digitalmodel/solvers/orcaflex/orcaflex_analysis_components.py:L401-L455] [src/digitalmodel/solvers/orcaflex/orcaflex_analysis_components.py:L526-L570] [src/digitalmodel/solvers/orcaflex/opp_summary_superseded.py:L88-L135] |

## 10. Coverage and open items

Read inventory: all package Python files (231 lines in total), no package subfolders at the code pin; the package docstring, dormant sketch and plotting implementation are covered above. [src/digitalmodel/solvers/orcaflex/post_process/__init__.py:L1-L1] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L1-L168] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L1-L62]

The exact-package documentation search found the moved README with placeholder overview/API and illustrative import, rather than a worked example; documentation completion is issue pending (4). [docs/domains/solvers/orcaflex_post_process/README.md:L1-L17]

Name-based discovery also found contextual workflow documentation, rather than a direct package guide; no performance or qualification claim from these pages is adopted. Their further audit is issue pending (4).

| Context document read | Relevant locator |
|---|---|
| `docs/domains/orcaflex/ORCAFLEX_AUTO_OPTIMIZATION_GUIDE.md` | Workflow router example. [docs/domains/orcaflex/ORCAFLEX_AUTO_OPTIMIZATION_GUIDE.md:L38-L57] |
| `docs/domains/orcaflex/CALM_BUOY_LEARNINGS_AND_PATTERNS.md` | Workflow configuration example. [docs/domains/orcaflex/CALM_BUOY_LEARNINGS_AND_PATTERNS.md:L168-L182] |
| `docs/plans/2026-08-05-issue-1631-licensed-lane-fail-closed.md` | Contextual pipeline routing discussion; no identifying content or result is reproduced. [docs/plans/2026-08-05-issue-1631-licensed-lane-fail-closed.md:L36-L36] |

Test discovery audit: package-local tests absent; repository searches for the dotted package, slash package, `postProcessPlotting` and `rangePlot` found no direct test reference. Similarly named workflow tests do not qualify as this package's worked examples; coverage follow-up is issue pending (4).

| Item | Maintainer action / tracking |
|---|---|
| Dormant exception, period, transformation and linked-statistics hazards | Decide whether to retire or implement the commented path with explicit errors and tests; issue pending (1). [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L25-L168] |
| Active empty-input and non-finite behavior S1–S2, S18–S19 | Add non-empty input checks and offline plot tests; issue pending (2). [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L16-L62] |
| U1 supported-use envelope; U2 units/frame/sign/phase; U3 standard edition, clause and sidecar | Establish design-basis and licensed-source provenance before engineering use; issue pending (3). [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L29-L55] [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L85-L87] |
| U4 deputy and ongoing maintenance; U5 versions, dataset identifiers and sidecar | Assign responsibility and record provenance without private values; issue pending (4). [src/digitalmodel/solvers/orcaflex/post_process/__init__.py:L1-L1] |
| No independent worked example or module regression test | Supply a public synthetic dataset and independent expected values, then bind cases to actual test nodes; issue pending (4). [docs/domains/solvers/orcaflex_post_process/README.md:L5-L17] |
| Map inventory empty; external duplicate candidates | Classify the section-3 families and section-9 candidates in the implementation map; issue pending (4). [docs/registry/implementation-map.yaml:L1-L53690] |
| G1–G3 and conditional G4 engineering evidence; G5 appendix | Obtain upstream evidence before using plots in an engineering report; no solver or licensed interface was run for this pack; issue pending (4). [src/digitalmodel/solvers/orcaflex/post_process/orcaflex_post_process.py:L15-L39] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L38-L62] |
| Documentation found and reference availability | Complete the placeholder module README; the calculation-citation contract was readable, and the active plotting helper emits no standards-derived calculation; issue pending (4). [docs/domains/solvers/orcaflex_post_process/README.md:L5-L17] [src/digitalmodel/solvers/orcaflex/post_process/postProcessPlotting.py:L11-L62] |

All open items are assigned to the maintainers for issue creation and family review; draft references are temporary and require issue numbers before clearance.
