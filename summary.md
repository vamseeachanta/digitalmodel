# Oldest open issues · 22 December 2026

Reviewed the 25 oldest open issues by creation time against [main at 7924088fd](https://github.com/vamseeachanta/digitalmodel/commit/7924088fd72abb96115c007cb377964fb54003ca). **All 25 remain open.** GitHub changes made were 0 closures, 0 comments and 0 labels. The GitHub connector required approval that this job could not obtain, and the CLI could not reach GitHub.

The review identified **2 proposed closures**, **2 proposed `stale-candidate` labels** and **21 issues to leave unchanged**. Both label candidates would stay open. The table records recommendations.

| Issue | Action | Evidence |
| --- | --- | --- |
| [#9](https://github.com/vamseeachanta/digitalmodel/issues/9) Rigging | Keep open | `specialized/rigging/` covers slings, shackles and statics. The basic OrcaFlex model with component shapes remains unverified. |
| [#16](https://github.com/vamseeachanta/digitalmodel/issues/16) Shielding plots | Keep open | `test_synthetic_plot_example.py` explicitly excludes physical shielding. The paired input decks lack a verified comparison plot. |
| [#17](https://github.com/vamseeachanta/digitalmodel/issues/17) Angled discretization | Keep open | The H103 circular and rectangular configurations lack angle and subdivision inputs. The issue gives no reference axis or example. |
| [#20](https://github.com/vamseeachanta/digitalmodel/issues/20) Equal centres | Keep open | The migration note restores the title as scope. `buoy_base.py` lines 117–121 still read all three CoV coordinates and write the vector unconditionally. |
| [#28](https://github.com/vamseeachanta/digitalmodel/issues/28) Ship spectral fatigue | Keep open | The title governs after migration. `examples/workflows/rao-spectral-fatigue/input.yml` covers a riser. An independently checked ship case remains outstanding. |
| [#40](https://github.com/vamseeachanta/digitalmodel/issues/40) Silent batch failures | Close pending | [#4871](https://github.com/vamseeachanta/digitalmodel/pull/4871) and [#5252](https://github.com/vamseeachanta/digitalmodel/pull/5252) cover missing inputs, filenames and failed saves. All 25 relevant tests passed with solver doubles. Licensed confirmation remains outstanding. |
| [#41](https://github.com/vamseeachanta/digitalmodel/issues/41) Catenary | Keep open | `marine_analysis/catenary/solver.py` solves for span and length. Clamped end rotations and the OrcaFlex comparison remain unverified. |
| [#51](https://github.com/vamseeachanta/digitalmodel/issues/51) Equilibrium checks | Close pending | [#2474](https://github.com/vamseeachanta/digitalmodel/pull/2474) added all three rules requested at reopening. [#2850](https://github.com/vamseeachanta/digitalmodel/pull/2850) wired the helpers. All 30 focused tests passed. The [review at the merged head](https://github.com/vamseeachanta/digitalmodel/pull/2474#issuecomment-6165700207) was automated. The later triage note asks for a human review, which I could not verify. |
| [#59](https://github.com/vamseeachanta/digitalmodel/issues/59) Pipe capacity | Keep open | #4287 addressed external pressure and #2640 added documentation. The requested project regression and retirement of two legacy repositories remain unconfirmed. |
| [#65](https://github.com/vamseeachanta/digitalmodel/issues/65) Git Bash migration | Label pending | The requested `dev_tools/bash_tools` layout is gone. Both scripts survive under `scripts/bash/digitalmodel/tools/` and still reference the old directory. |
| [#79](https://github.com/vamseeachanta/digitalmodel/issues/79) Project tasks | Keep open | The tracker still lists load cases and QA work. The latest comment leaves completion to the project owner. |
| [#82](https://github.com/vamseeachanta/digitalmodel/issues/82) Postprocessing | Keep open | `opp_range_graph.py` exports CSV and `opp.py` supports parallel runs. No partial-duration warning or complete example set was verified. |
| [#87](https://github.com/vamseeachanta/digitalmodel/issues/87) AutoCAD | Keep open | LISP assets survive under `docs/domains/autocad/lisp/`. The macro error and Python round trip remain unverified. |
| [#88](https://github.com/vamseeachanta/digitalmodel/issues/88) AI presentation | Keep open | The discussion contains an outline. No matching lifecycle presentation and pair of recorded demonstrations were found on main. |
| [#92](https://github.com/vamseeachanta/digitalmodel/issues/92) FreeCAD macros | Keep open | `docs/domains/freecad/src/` contains ship geometry and a scaling macro. The four requested geometry and macro pairs are missing. |
| [#95](https://github.com/vamseeachanta/digitalmodel/issues/95) Drawing inventory | Keep open | `docs/domains/references/engineering_drawings.md` describes drawing practices. The request identifies no inventory or delivery record. |
| [#96](https://github.com/vamseeachanta/digitalmodel/issues/96) Target tension | Keep open | #5216 reads measured results. The loop in `orcaflex_custom_analysis.py` still adjusts a fixed umbilical section. Pipeline bottom-tension convergence remains unverified. |
| [#109](https://github.com/vamseeachanta/digitalmodel/issues/109) Agent architecture | Keep open | `AGENTS.md` uses the operator map and module registry. The proposed `.ai/` workflow awaits an adoption decision. |
| [#1650](https://github.com/vamseeachanta/digitalmodel/issues/1650) FreeCAD workflows | Label pending | The plan still targets archived `workspace-hub`. The local hydrostatics tests cover only part of the work. The FEM chain, STEP round trip and design studies remain active scope. |
| [#132](https://github.com/vamseeachanta/digitalmodel/issues/132) GIS timeline | Keep open | `gis/imagery/` supports historical imagery. The Blender scripts cover wells, routes and terrain. A property development progression remains unverified. |
| [#133](https://github.com/vamseeachanta/digitalmodel/issues/133) Installation campaigns | Keep open | `test_slay_execution.py` exercises a dry run. The S-lay campaign report records zero qualified results, and floating-tow execution remains unverified. |
| [#134](https://github.com/vamseeachanta/digitalmodel/issues/134) Side deployment | Keep open | `marine_ops/installation/splash_zone.py` calculates hook loads. The requested vessel-side campaign and structural load export remain unverified. |
| [#135](https://github.com/vamseeachanta/digitalmodel/issues/135) Mooring benchmark | Keep open | `worked_examples/calm_spm/README.md` documents synthetic arithmetic. No paired AQWA and OrcaFlex response comparison was found. |
| [#136](https://github.com/vamseeachanta/digitalmodel/issues/136) Hull response lookup | Keep open | #2524, #4060 and #4855 provide a documented 16-case, six-motion pilot and sweep tooling. The discussion leaves wider coverage undecided. The pilot explicitly limits design use. |
| [#137](https://github.com/vamseeachanta/digitalmodel/issues/137) Rigid jumpers | Keep open | `marine_ops/installation/rigid_jumper.py` varies depth and wave height. #4843 covers VIV screening. Combined stress and fatigue comparisons across jumper shapes remain unverified. |

## Proposed one-line comments

- **#40** Fixed on main in #4871 and #5252. Repeated runs now report missing inputs and failed saves and preserve each result’s filename. All 25 batch and position-save tests passed with solver doubles.
- **#51** Merged in #2474 (f60b9ad2) and #2850 (77bd33df). `src/digitalmodel/hydrodynamics/diffraction/equilibrium_checks.py` checks CoG against CoB, mass against displacement and input against output forces. [Claude’s automated review](https://github.com/vamseeachanta/digitalmodel/pull/2474#issuecomment-6165700207) at be84113c recorded 3,164 passed, 42 skipped and 2 expected failures. All 30 focused tests passed on 7924088fd.
- **#65** The remaining checks assume `dev_tools/bash_tools/`, which is absent on main. The scripts now live under `scripts/bash/digitalmodel/tools/` and still refer to that old path. Leaving open for review.
- **#1650** The plan names archived `workspace-hub` as a delivery target. Leaving this open to separate that obsolete target from the remaining FreeCAD, FEM and design-table work in digitalmodel.

## Verification

The selected pytest runs had **130 passes and 1 skip**. The OrcaFlex tests used stand-ins. The Capytaine integration module skipped because the solver was unavailable. The retained hull results, database readback and range documentation checks passed.
