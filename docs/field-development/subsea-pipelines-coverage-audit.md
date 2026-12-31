# Subsea pipelines coverage audit (R5)

**PARTIAL overall.** Two of twelve measured modules meet the STRONG rubric for
their stated task. Ten are PARTIAL. Two requested capabilities are GAPs: the
dynamic lateral stability method of DNV-RP-F109 and a dynamic pipelay analysis
checked against DNV-ST-F101. Free-span fatigue, lateral buckling and upheaval
buckling, marked "likely GAP" in the issue, all have implementations.

[Issue #1817](https://github.com/vamseeachanta/digitalmodel/issues/1817) ·
2026-12-27 · source `3b72af00617`. The direct suites named below ran 529 tests,
all passing, plus one expected failure, under Python 3.12.

## Rubric

- **STRONG**: a direct suite reaches at least 90% of statements and 80% of
  branches, the docstrings name the method source, and no quarantine gate or
  known open defect limits the stated task.
- **PARTIAL**: working code exists, but a criterion above is unmet or the code
  covers only part of the capability named in the issue.
- **GAP**: no implementation found under `src/digitalmodel/`. A dash means not
  applicable.

Ratings cover the named operation only and confer no standards approval.
**Standards refs** are the documents the module cites, counted by text search;
they are not verified against the standard text.

## Coverage table

Module paths start at `src/digitalmodel/`. **Direct** lists the primary test
files under `tests/`. **Defs** counts `test_*` definitions in those files before
parametrization. Statements and branches are covered / available, measured with
`pytest --cov-branch` over the direct suites only. Other suites that reach a
module are not counted, so these are lower bounds. Coverage does not prove
engineering correctness.

| Component | Module Path | Standards Refs | Direct | Defs | Statements | Branches | Status |
|---|---|---|---|---|---|---|---|
| Wall thickness sizing | `structural/analysis/wall_thickness_codes/dnv_st_f101.py` | DNV-ST-F101, DNV-OS-F101 | `structural/analysis/wall_thickness_codes/test_dnv_st_f101.py` | 20 | 156/163 (95.7%) | 24/32 (75.0%) | PARTIAL |
| Cross-section geometry and weight | `structural/pipe_cross_section/calculator.py` | DNV-ST-F101, ISO 21809 (named only) | `structural/pipe_cross_section/test_pipe_calculator.py` | 32 | 122/159 (76.7%) | 67/76 (88.2%) | PARTIAL |
| OBS absolute static method | `subsea/on_bottom_stability/dnv_rp_f109.py` | DNV-RP-F109 §3.4, §3.6 | `subsea/on_bottom_stability/test_dnv_rp_f109.py` | 28 | 105/144 (72.9%) | 15/28 (53.6%) | PARTIAL |
| OBS dynamic lateral stability | — | DNV-RP-F109 | — | — | — | — | GAP |
| Free-span fatigue damage | `subsea/pipeline/free_span/span_fatigue_damage.py` | DNV-RP-F105, DNV-RP-C203 | `subsea/pipeline/test_free_span_f105.py`, `subsea/pipeline/test_free_span_c203_hand_calc_4612.py` | 58 | 47/54 (87.0%) | 17/20 (85.0%) | PARTIAL |
| Lateral buckling | `subsea/pipeline/lateral_buckling.py` | None in module | `subsea/pipeline/test_friction_load_basis_5467.py`, `subsea/pipeline/test_buckling_units_5181.py` | 9 | 184/268 (68.7%) | 13/20 (65.0%) | PARTIAL |
| Upheaval buckling | `subsea/pipeline/upheaval_buckling.py` | DNV-RP-F110 (2007) | `subsea/pipeline/test_upheaval_effective_force_5172.py`, `subsea/pipeline/test_buckling_units_5181.py` | 12 | 164/228 (71.9%) | 12/14 (85.7%) | PARTIAL |
| Pipelay geometry and operability | `orcaflex/pipelay_analysis.py` | DNV-OS-F101; Bai and Bai (2014) | `orcaflex/test_pipelay_analysis.py` | 22 | 166/174 (95.4%) | 48/56 (85.7%) | PARTIAL |
| Dynamic pipelay checked to F101 | — | DNV-ST-F101 | — | — | — | — | GAP |
| Riser and mooring code checks | `orcaflex/code_check_engine.py` | DNV-OS-F201, API RP 2RD, API STD 2RD, API RP 2SK | `orcaflex/test_code_check_engine.py` | 29 | 165/168 (98.2%) | 59/60 (98.3%) | STRONG |
| Sacrificial anode sizing | `cathodic_protection/anode_sizing.py` | DNV-RP-B401, DNV-RP-F103 | `cathodic_protection/test_anode_sizing.py` | 19 | 200/231 (86.6%) | 44/62 (71.0%) | PARTIAL |
| ICCP design | `cathodic_protection/iccp_design.py` | ISO 15589-1, NACE SP0572, NACE SP0169 | `cathodic_protection/test_iccp_design.py` | 50 | 217/227 (95.6%) | 66/76 (86.8%) | PARTIAL |
| ISO 15589-2 pipeline CP | `cathodic_protection/iso_15589_2.py` | ISO 15589-2, DNV-RP-B401 | `cathodic_protection/test_iso_15589_2.py` | 26 | 50/54 (92.6%) | 10/14 (71.4%) | PARTIAL |
| Pipeline scour depth | `geotechnical/pipeline_scour.py` | Larsen, Fuhrman and Sumer (2016) | `geotechnical/test_pipeline_scour.py` | 9 | 51/51 (100.0%) | 20/20 (100.0%) | STRONG |

`subsea/pipeline/test_buckling_units_5181.py` serves both buckling rows and is
counted in each.

## Per-module review

- **Wall thickness** (`src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f101.py`):
  `DnvStF101Strategy` wraps `src/digitalmodel/code_checks/dnv_os_f101.py` and
  emits an edition-label warning. Sibling strategies cover API RP 1111, ASME
  B31.4 and B31.8, ISO 13623 and the riser codes. The branch shortfall sits in
  edition and load-case selection.
- **Cross-section** (`src/digitalmodel/structural/pipe_cross_section/calculator.py`):
  `PipeCrossSection` gives layer geometry, weight, buoyancy and steel section
  properties. It sizes no wall. The issue's row pointing wall thickness here is
  stale.
- **On-bottom stability** (`src/digitalmodel/subsea/on_bottom_stability/dnv_rp_f109.py`):
  `absolute_stability_check` and `absolute_stability_margin` apply the static
  check on caller-supplied peak loads; `generalized_stability_check` is a
  deprecated alias that warns that clause 3.5 remains open. The duplicate
  `geotechnical/on_bottom_stability.py` named in the issue was removed in
  `56e775d04eb`. No displacement-based (dynamic) method exists.
- **Free span** (`src/digitalmodel/subsea/pipeline/free_span/`):
  `SpanFatigueDamage` calculates annual damage for one direction using a
  C203 S-N curve. `FreespanVIVFatigue.assess` sums the in-line and cross-flow
  results.
  Sibling modules cover onset screening, natural frequency, VIV response,
  allowable length and ULS stress.
- **Buckling** (`src/digitalmodel/subsea/pipeline/`): `LateralBuckling` and
  `UpheavalBuckling` are configuration-driven workflows that write result
  frames. `LateralBuckling` names no method source in its docstrings. A
  separate closed-form Hobbs (1984) model lives in
  `src/digitalmodel/subsea/pipeline/global_buckling/hobbs_lateral.py`, and F110
  step 1a and 1b screens in the same package.
- **Pipelay** (`src/digitalmodel/orcaflex/pipelay_analysis.py`): analytical
  S-lay and J-lay geometry, stinger radius, overbend and sagbend stress and lay
  rate operability, without OrcFxAPI. It computes no dynamic response.
  `src/digitalmodel/installation/pipelay/lay_report.py` uses its pipe
  properties, and `src/digitalmodel/installation/pipelay/screening.py` applies
  the F101 pressure helpers in a static screen only.
- **Code checks** (`src/digitalmodel/orcaflex/code_check_engine.py`): riser
  (F201, 2RD) and mooring (2SK) utilisation. It holds no pipeline F101 check, so
  the issue's "DNV-OS-F101 code checks" label is stale.
- **Cathodic protection** (`src/digitalmodel/cathodic_protection/`):
  `design_cp_system` runs the B401 mass, initial and final current loop with
  cited table values. `iccp_anode_life` returns a number only with
  `experimental=True`, because its anode consumption data are provisional.
  ISO 15589-2 functions share kernels with the B401 path.
- **Scour** (`src/digitalmodel/geotechnical/pipeline_scour.py`): equilibrium
  scour depth from laboratory fits, with the KC range the paper checked. It
  does not check sediment mobility; `src/digitalmodel/geotechnical/scour.py`
  does.

No timed benchmark was found for any measured module.

## Integration diagram

```mermaid
graph LR
  XS[pipe_cross_section/calculator.py] -.weight inputs.-> OBS[on_bottom_stability/dnv_rp_f109.py]
  WT[wall_thickness_codes/dnv_st_f101.py] --> F101[code_checks/dnv_os_f101.py]
  PL[orcaflex/pipelay_analysis.py] --> PW[pipelay/workflow.py]
  PL --> LR[installation/pipelay/lay_report.py]
  LR --> SC[installation/pipelay/screening.py]
  SC --> F101
  DYN[dynamic lay response] -.missing.-> F101
  CC[orcaflex/code_check_engine.py] --> RM[riser and mooring checks]
  BC[subsea/pipeline/buckling_common.py] --> LB[lateral_buckling.py]
  BC --> UB[upheaval_buckling.py]
  FS[free_span/span_fatigue_damage.py] --> SN[C203 S-N curves]
  AS[cathodic_protection/anode_sizing.py] --> K[cathodic_protection/_kernels.py]
  ISO[cathodic_protection/iso_15589_2.py] --> K
```

Dotted lines mark a data hand-off done by the caller, or a missing link.

## Ranked gap list

1. **P0** Dynamic lateral stability (displacement-based) method of DNV-RP-F109 is absent; only the static check in `subsea/on_bottom_stability/dnv_rp_f109.py` exists.
2. **P0** No dynamic lay response feeds the F101 checks in `code_checks/dnv_os_f101.py`; the path through `installation/pipelay/screening.py` is static.
3. **P1** `PipeCapacity` is still defined in four files: `src/digitalmodel/structural/pipe_capacity/pipe_capacity.py`, `src/digitalmodel/structural/pipe_capacity/common/PipeCapacity.py`, `src/digitalmodel/structural/pipe_capacity/custom/PipeCapacity.py` and `src/digitalmodel/asset_integrity/custom/PipeCapacity.py`.
4. **P1** Two cathodic protection surfaces remain: `cathodic_protection/anode_sizing.py` and `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/cathodic_protection.py`, which keys B401 by edition separately.
5. **P1** `subsea/pipeline/lateral_buckling.py` names no method source and has the lowest statement coverage of the measured modules.
6. **P2** `cathodic_protection/iccp_design.py` anode life stays behind the experimental gate until material data are sourced.

## Citation contract conformance

Modules importing `digitalmodel.citations`, excluding `__init__.py`:

| Package | Modules | Importing |
|---|---|---|
| `src/digitalmodel/subsea/pipeline` | 50 | 0 |
| `src/digitalmodel/subsea/on_bottom_stability` | 10 | 3 |
| `src/digitalmodel/cathodic_protection` | 69 | 14 |
| `src/digitalmodel/structural/analysis/wall_thickness_codes` | 10 | 1 |
| `src/digitalmodel/structural/pipe_capacity` | 41 | 1 |
| `src/digitalmodel/structural/pipe_cross_section` | 4 | 0 |

Adoption has risen from the zero reported on 2026-05-13 to 19 of 184 modules.
Of the measured modules, only `anode_sizing.py` emits `Citation` records;
`dnv_st_f101.py` uses the edition-evidence warning only. The `subsea/pipeline`
package, including free span and buckling, has no adoption.

## Limitations

- Coverage counts only the direct suites listed; module-wide figures are higher.
- Standards refs were not checked against the standard text or edition.
- The workspace R1 and R2 inventories were not available in this repository, so
  claimed methods were not cross-checked against them.
- Ratings come from code reading and tests; no OrcaFlex solve was run.
