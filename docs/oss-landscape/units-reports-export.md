# Open-source landscape: engineering units, reports and document export

## Update, 26 December 2026 (first Saturday scout)

**Answer.** One addition is recommended. LibreOffice Calc (MPL-2.0), run headless as an external program, should be added as a second formula engine for the Excel check workbooks ([#8511](https://github.com/vamseeachanta/digitalmodel/issues/8511)). On the fender design workbook, LibreOffice and the `formulas` package agree on all 201 formula cells in each of four cases. The largest relative difference is 5.0e-15. Both reproduce the UFC 4-152-01 Eq. 5-2 hand case at 823.72 kNm (hand value 823.7 kNm), and both carry `#N/A` from a refused input to every design energy. No other package in this domain replaces what the repository already uses.

Pint 0.26 is not reachable today. It requires NumPy 2.0 or later, and the core dependencies pin `numpy<2.0.0`. It is therefore WATCH, not an upgrade.

### 1. What this repository already does

- **Units.** pint (BSD-3-Clause), `>=0.25.3,<1.0.0`, locked at 0.25.3. Six modules under `src/` import it.
- **Excel.** openpyxl 3.1.5 (MIT) is used in 45 source files. xlsxwriter (BSD-2-Clause) is locked at 3.1.9 and used by `pd.ExcelWriter`. The fender design example writes a workbook of live formulas (`examples/hydrodynamics/fender_design/build_fender_workbook.py`).
- **Formula evaluation.** The fender workbook tests and `scripts/fender_design/compare_workbook_cells.py` recompute formulas with the `formulas` package, as an optional test tool. `subsea/jumper_tools/workbook_formulas.py` only extracts formulas and reports `NOT_EVALUATED`.
- **Word and PDF.** python-docx 1.2.0 (MIT) and jinja2 3.1.6 are used. WeasyPrint 70.0 (BSD-3-Clause) is an optional dependency for PDF. `reporting/calc_report.py` renders HTML calculation reports.

**Gap.** Every evaluated check workbook relies on one formula engine. The licence of `formulas` (EUPL-1.1+) is not in the repository's list of dependency licences (MIT, BSD, Apache-2.0, MPL, LGPL). It is acceptable only as an optional test tool and must not become a required dependency.

### 2. Candidates

Versions and licences were read from PyPI on 26 Dec 2026.

| candidate | version, date | licence | fit | verdict |
|---|---|---|---|---|
| LibreOffice Calc, headless (`soffice`) | 24.2.7 in this sandbox | MPL-2.0 | Second engine for xlsx formulas, run as an external program | **ADD** (#8511), pilot below |
| formulas | 1.3.4, 2026-03-11 | EUPL-1.1+ | Already in use as an optional test tool | keep optional; do not make required |
| pycel | 1.0b30, 2021-10-13 | GPL-3.0 | Formula engine; inactive since 2021 | SKIP |
| pint | 0.26.2, 2026-10-19 | BSD-3-Clause | Units, in use. 0.26 requires NumPy 2.0 or later and drops Python 3.11 | WATCH; upgrade with the NumPy 2 move |
| unyt | 3.2.0, 2026-10-19 | BSD-3-Clause | Units on NumPy arrays; would duplicate pint | SKIP |
| forallpeople | 4.0.0, 2026-11-18 | Apache-2.0 | SI units for hand calculations; would duplicate pint | SKIP |
| handcalcs | 2.4.0, 2026-12-23 | Apache-2.0 | Renders Python calculations as LaTeX in notebooks | WATCH; overlaps `reporting/calc_report.py` |
| efficalc | 1.2.7, 2024-12-06 | MIT | Calculation report builder; little activity | SKIP |
| docxtpl | 0.20.2, 2025-11-13 | LGPL-2.1-only | Jinja templates inside .docx | WATCH; only if a client .docx template is required |
| docxcompose | 2.2.0, 2026-06-02 | MIT | Joins .docx files | WATCH |
| typst (Python binding) | 0.15.2, 2026-11-05 | Apache-2.0 | Typst to PDF with no browser engine; PDF/A option | WATCH; an alternative to WeasyPrint for calculation-report PDFs |
| xlsxwriter | 3.3.7, 2026-12-19 | BSD-2-Clause | In use, locked at 3.1.9 | routine lock bump, no decision needed |
| python-calamine, fastexcel | 0.11.0 and 0.22.0, Dec 2026 | MIT | Fast readers of cached values only; no formula evaluation | SKIP |
| pandoc and pypandoc | pypandoc 1.17 | GPL-2.0 (pandoc), MIT (pypandoc) | Markdown to .docx conversion | SKIP as a dependency; pandoc only as an external program |

### 3. Pilot: LibreOffice as a second engine on the fender workbook

Script: `scripts/oss_pilots/libreoffice_recalc_crosscheck.py`. Test: `tests/scripts/test_oss_pilot_libreoffice_recalc.py`. The test skips when `soffice` is not on `PATH`, and the engine comparison also skips without `formulas`. LibreOffice is never imported. It runs as `soffice --headless --convert-to xlsx` in a throwaway user profile.

**Recalculation setting.** By default, headless LibreOffice keeps the cached value stored in a file. In a test file where `=2+3` held a stale cached value of 99, the default profile returned 99. The pilot's profile sets `OOXMLRecalcMode = 0` (always recalculate) and returned 5. The test `test_forced_profile_recomputes_a_stale_cache` keeps this counterexample. Workbooks written by openpyxl hold no cached values, so the default setting is harmless for them. For workbooks that Excel has saved, a recalculation without the forced profile is not evidence.

| case | formula cells | disagreements | max relative difference | check against Python or the hand value |
|---|---|---|---|---|
| generic | 201 | 0 | 4.7e-15 | 8 design energies, max rel. diff. 2.0e-15 |
| changed inputs | 201 | 0 | 5.0e-15 | 8 design energies, max rel. diff. 2.9e-15 |
| UFC hand case | 201 | 0 | 4.1e-15 | Cm 3.87552, design energy 823.72 kNm |
| refused displacement, M = -1 t | 201 | 0 (91 cells `#N/A` in both) | 4.1e-15 | 8 of 8 design energies `#N/A` |

Table: LibreOffice 24.2.7.2 compared with `formulas` 1.3.4, cell by cell. The "changed inputs" case uses the same inputs as `CHANGED` in `tests/hydrodynamics/fender_design/test_workbook.py`. Both engines kept all 201 formulas. An empty text result read back as `None` from the LibreOffice file is counted as equal to `""`.

Time per workbook: LibreOffice 0.71 to 0.80 s, including start-up; `formulas` 1.15 to 1.66 s.

Two engines that evaluate the same formula text check the implementation and the formula transcription. They do not validate the berthing-energy method. The method's evidence remains the hand cases and the code clauses cited in the fender module.

### 4. Recommendation and risks

- Add LibreOffice as an optional engine where check workbooks are recomputed (#8511), always with the forced-recalculation profile. Keep `formulas` optional. Its EUPL-1.1+ licence rules it out as a required dependency.
- LibreOffice and Excel differ on some functions and on error text. Agreement on the fender workbook does not establish agreement on workbooks that use other functions. Each new workbook needs its own comparison.
- Whether the PR gate's runners have LibreOffice is not established; no job checks for it. The new test skips wherever `soffice` is absent.
- Pint 0.26 should be scheduled with the NumPy 2 migration. The 0.26.2 change to context-aware comparisons and `to_reduced_units()` needs a check of the six modules that import pint.

### Sources

- LibreOffice licence (MPL-2.0): https://www.libreoffice.org/about-us/licenses
- formulas (EUPL-1.1+): https://pypi.org/project/formulas/
- Pint changelog: https://pint.readthedocs.io/en/stable/changes.html
- typst-py: https://github.com/messense/typst-py
- handcalcs: https://github.com/connorferster/handcalcs
- PyPI JSON metadata for every package in the table, read on 26 Dec 2026.
