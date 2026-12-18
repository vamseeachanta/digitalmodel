# OCIMF MEG3 / MEG4 Coefficient Corpus — Data Routing

Map of where the real OCIMF wind and current coefficient data lives across the
ecosystem, what schema it uses, and how digitalmodel consumes it.

## TL;DR

The real OCIMF MEG3/MEG4 coefficient corpus is **off-repo** at
`<licensed-codes-root>/OCIMF/` and `<licensed-codes-root>/OCIMF (MEG 4)/`. It is
NOT in this repository (vendor-licensed standard, correctly routed off-repo).
Digitized Annex A tables landed in the **private `knowledge base repository`** repo
on 2026-05-20 at `wikis/marine-engineering/wiki/datasets/ocimf-meg4-annex-a/`
(commit `707af307`). The in-repo sample CSV here is synthetic test data, not the
real corpus.

## Citation env-var contract (#617)

The calc-citation resolver in `digitalmodel.citations.resolver` looks up the
wiki base directory using a 6-level precedence chain:

1. Explicit `override=Path(...)` kwarg
2. `LLM_WIKI_PATH` env var — **the documented contract surface**
3. `DIGITALMODEL_REPO_ROOT` env var — legacy alias, emits `DeprecationWarning`
4. Bounded parent walk (cap=8) from `__file__` for workspace-hub overlay
5. Local knowledge-base checkout (`~/.local/share/digitalmodel/knowledge`)
6. Fail-closed with an actionable error message naming the env var, the
   private repo URL (https://api.github.com/repositories/1230228585), and the
   routing-rule pointer

**External `pip install digitalmodel` users**: the wiki is private as of
2026-05-20, so the resolver fails closed unless you set `LLM_WIKI_PATH` to a
local clone you have authorized access to. Example:

    git clone "$DIGITALMODEL_WIKI_URL" knowledge-base
    export LLM_WIKI_PATH=$(pwd)/knowledge-base

**Canonical citation `wiki_path` form**: `wikis/<domain>/...` (no `knowledge/`
prefix). The resolver detects layout — standalone knowledge-base repos use
`<base>/wikis/...`; workspace-hub overlay uses `<base>/knowledge/wikis/...` —
and joins accordingly.

Routing rule: [workspace-hub:.claude/rules/codes-standards-data-routing.md §4](https://github.com/vamseeachanta/workspace-hub/blob/main/.claude/rules/codes-standards-data-routing.md).

## Canonical sources

| Artifact | Location | Role |
|---|---|---|
| MEG3 (2008) full PDF | `<licensed-codes-root>/OCIMF/OCIMF - 2008 - Mooring Equipment Guidelines.pdf` | Canonical published 3rd-edition standard |
| MEG4 (2018) full PDF | `<licensed-codes-root>/OCIMF (MEG 4)/Mooring Equipment Guidelines - MEG4.pdf` | Canonical published 4th-edition standard |
| **Digitized lookup (master)** | **`<licensed-codes-root>/OCIMF/OCIMF Coef.xlsx`** | **17 sheets, 3 data + 14 chart; covers Annex A A5-A19** |
| Alternative WPD digitization | `<licensed-codes-root>/OCIMF 3rd ed/Digitizer/` | WebPlotDigitizer extraction for A5-A9 only — cross-validation reference |
| Figure PDF extracts (15 files) | `<licensed-codes-root>/OCIMF/Figures/` | Per-figure extracts of the published curves |
| Project-bundled MEG4 extracts | `<private-data>/ocimf/` | 8 PDFs covering A13-A21 + worked examples |
| MEG4 justification commentary | `<licensed-codes-root>/OCIMF (MEG 4)/Mooring Equipment Guidelines (MEG4) justification.pdf` | Update commentary for MEG3 → MEG4 transition |
| LNG-specific wind coefficients (separate file, not in master) | `<licensed-codes-root>/OCIMF 3rd ed/old & other/LNGC Coeficients.xlsx` | Supplementary LNG-focused coefficients |
| Tandem mooring guideline | `<licensed-codes-root>/OCIMF/OCIMF-Tandem Mooring and Offloading Guidelines for Conventional Tankers at FPSO Facilities.pdf` | Specialized guideline (not coefficient data) |

## In-repo references

| Artifact | Path | Role |
|---|---|---|
| Synthetic sample CSV | `docs/domains/charts/phase2/validation/temp_ocimf_db.csv` | 117 data rows, VLCC/Suezmax/Aframax, SYNTHETIC label header (NOT real corpus) — see companion `temp_ocimf_db.csv.README` |
| Interactive HTML explorer | `docs/domains/charts/phase2/ocimf/ocimf_coefficient_explorer.html` | Visualizes the real corpus, 15 interactive Plotly figures |
| Cross-project prompt template | `docs/domains/charts/phase2/ocimf/PROMPT_TEMPLATE.md` | Reusable LLM prompt for retrieving coefficients in another project |
| Build script | `scripts/python/digitalmodel/ocimf/build_coefficient_explorer.py` | Generates the HTML explorer from the real corpus |
| OCIMF module | `src/digitalmodel/marine_ops/marine_engineering/environmental_loading/ocimf.py` | `OCIMFDatabase`, `EnvironmentalForces` — currently uses synthetic sample |
| OCIMF module (deprecated alias) | `src/digitalmodel/marine_ops/marine_analysis/environmental_loading/ocimf.py` | Deprecated alias of `marine_engineering/environmental_loading/ocimf.py` (#1823). |
| Hydrodynamics OCIMF | `src/digitalmodel/hydrodynamics/ocimf_loading.py` | Alternative MEG4 implementation with simplified hardcoded coefficients |
| Validator | `src/digitalmodel/data_systems/data_scraping/validators/validate_ocimf_data.py` | Generic CSV validator |
| Extraction script | `src/digitalmodel/marine_ops/marine_analysis/extraction/extract_ocimf.py` | Reads an Excel workbook (Windows path hardcoded; non-portable) |
| Tests | `tests/marine_ops/marine_engineering/environmental_loading/test_ocimf.py` | Uses synthetic sample fixture |
| Citation helper | `src/digitalmodel/citations/ocimf_meg.py` | `get_ocimf_meg_reference` for MEG3 and MEG4; no coefficient data. |
| Citation registry | `src/digitalmodel/citations/registry.py` | DNV-OS-E301 pilot; workbook adapter wiring pending #563. |

## Schema mismatch summary

| Axis | `OCIMFDatabase` schema (current) | `OCIMF Coef.xlsx` schema (real) |
|---|---|---|
| Primary | `heading` (deg) | ✅ same |
| Secondary | `displacement` (tonnes) | `WD/T ratio` (water-depth / draft) |
| Vessel taxonomy | `vessel_type` column | Sheet-block partition (Tanker Loaded / Tanker Ballast 40%T / Gas Carrier Prismatic / Gas Carrier Spherical) |
| Coefficient set | `CXw, CYw, CMw, CXc, CYc, CMc` per row | Per-figure: tankers carry CURRENT only (A5-A14), gas carriers carry WIND only (A17-A19) |
| Vessel geometry | `vessel_name, loa, beam, draft` columns | NOT in coefficient corpus — caller-supplied |

This mismatch is the scope of the `OCIMFExcelAdapter` ingestion path tracked at
[digitalmodel#563](https://github.com/vamseeachanta/digitalmodel/issues/563).

## Coverage gaps

- **Figure A15 absent** from the digitization (sheet naming jumps Data 10a-14a → Data 16a-19a)
- **Tanker wind coefficients NOT in this corpus** — separately published in OCIMF
  1994 "Prediction of Wind and Current Loads on VLCCs", which is NOT digitized
  in the ecosystem
- **Gas carrier current coefficients NOT in this corpus** — MEG4 recommends
  using tanker current tables with gas-carrier-specific reference area
- **Vessel classes other than tankers and gas carriers** — outside OCIMF MEG
  scope; need vessel-specific wind-tunnel data
- **Loading states other than loaded and ballast-40%-T** — interpolate or use
  the closest digitized condition

## Citation contract

Per `.claude/rules/calc-citation-contract.md`:
- Any standards-derived constant from OCIMF MEG3/MEG4 emitted by a calc module
  must produce a `Citation` sidecar binding to a wiki standards page.
- Target wiki pages: `wiki/standards/ocimf-meg3.md` and
  `wiki/standards/ocimf-meg4.md` — both tracked at
  [workspace-hub#2284](https://github.com/vamseeachanta/workspace-hub/issues/2284).
- Precedent: `src/digitalmodel/orcaflex/mooring_design.py::check_mbl_with_safety_factor`
  (DNV-OS-E301 pilot, workspace-hub#2685).

## Related issues

| Issue | Scope |
|---|---|
| [digitalmodel#556](https://github.com/vamseeachanta/digitalmodel/issues/556) | Coefficient interpolation produces unphysical values from synthetic data |
| [digitalmodel#557](https://github.com/vamseeachanta/digitalmodel/issues/557) | Boundary-warnings not firing on out-of-range queries |
| [digitalmodel#561](https://github.com/vamseeachanta/digitalmodel/issues/561) | Combined environmental forces test premise |
| [digitalmodel#563](https://github.com/vamseeachanta/digitalmodel/issues/563) | OCIMF database performance + real-corpus ingestion (the `OCIMFExcelAdapter` scope) |
| [digitalmodel#564](https://github.com/vamseeachanta/digitalmodel/issues/564) | Environmental forces total |
| [workspace-hub#2284](https://github.com/vamseeachanta/workspace-hub/issues/2284) | Wiki promotion of MEG3/MEG4 (provides citation target pages) |
| [workspace-hub#2278](https://github.com/vamseeachanta/workspace-hub/issues/2278) | MEG fragments reconcile (closed 2026-05-20) |
| [workspace-hub#2625](https://github.com/vamseeachanta/workspace-hub/issues/2625) | Marine-engineering domain regressions umbrella |
