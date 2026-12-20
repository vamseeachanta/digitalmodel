# Worked examples in the documents, checked on main (20 December 2026)

Issue #5416. More than a hundred corrections merged after 18 December 2026, so the worked
numbers in the documents were run again on main (`fa091a012`). The selection is every
document under `docs/` or a package `docs/` folder that has a worked-example heading and
names a module changed since 18 December, plus every Markdown file whose examples are
doctests or Python blocks with a stated result: 56 documents in all. Agent packs are not in
the list; their worked examples already carry test node IDs.

Each stated value was compared with the code at the precision the document prints.
`tests/docs/test_worked_examples_nightly.py` repeats the comparison: one module per document
under `tests/docs/worked_examples/` and a doctest run of seven documents. The test is marked
`slow`, so the pull request fast gate leaves it out and the nightly full run keeps it.

## Differences

| Document | Stated | Main | Change that caused it | Side | Action |
| --- | --- | --- | --- | --- | --- |
| `docs/domains/structural/STRUCTURAL_ANALYSIS_IMPLEMENTATION.md`, use case 1 (column, EN 1993-1-1 curve b) | 287.4 MPa, utilisation 0.697, PASS | 33.1 MPa, utilisation 6.041, FAIL | None after 18 December; the stated numbers do not follow from the document's own formulas (λ̄ = 3.10, χ = 0.093) | Unsafe: lower utilisation, PASS | Document corrected |
| Same document, use case 2 (plate, DNV-RP-C201 as implemented) | 412.8 MPa, utilisation 0.548, PASS | 170.8 MPa, utilisation 1.389, FAIL | None after 18 December; 412.8 MPa is above fy = 355 MPa, which the Johnson-Ostenfeld correction cannot give | Unsafe: higher capacity, PASS | Document corrected |
| `docs/domains/catenary/catenary_port_summary.md`, force case (F = 500000 N, w = 981 N/m, d = 500 m) | W = 254.75e6 N, legacy text S = d(2F/w − d) | S = 509.592 m, W = 499909.7 N | Before the history reset of 23 November 2026; the legacy text omitted the square root | Higher weight stated, not unsafe | Document corrected |
| Same document, drop-in and migration examples (F = 1000 N, w = 50 N/m, d = 100 m) | Run as legacy | Refused: F must exceed w·d = 5000 N | Same | Not a number | Examples use F = 10000 N; import path updated |
| `docs/domains/installation/hanging-monopile-lowering.md`, published swing period check | 0.15 % | 0.1428 %, printed 0.14 % | None; document rounding | Larger difference stated, not unsafe | Document corrected |

Table 1. Worked examples whose stated values differ from main. The code is right in each case.

## Matches

The other 53 documents agree with main at their printed precision, or state no runnable number (see Not run). The doctest documents are
`src/digitalmodel/thermal/README.md`, `src/digitalmodel/drilling_riser/global_model/docs/agent-pack.md`,
`src/digitalmodel/subsea/riser/docs/trajectory-clearance.md`,
`src/digitalmodel/naval_architecture/docs/compliance-inputs-example.md`, `docs/bha_database.md`,
`docs/domains/materials/grade-matrix-validation-2026-06-28.md` and
`docs/domains/geotechnical/mudmat-input-validation.md`. The module list in
`tests/docs/worked_examples/` names every document compared.

## Not run

- The native MYSTRAN table in `src/digitalmodel/solvers/mystran/docs/cantilever-bar-example.md` needs the MYSTRAN binary.
- The riser getter values in `docs/riser_database.md` (10.0, 1.0, 1.05, 0.96) need the private standards wiki; the module defaults that the getters return equal the stated values.
- `docs/domains/orcaflex/wind/fowt-worked-example/README.md` needs licensed OrcaFlex models; `docs/hf-atlas-publishing.md` needs a Hugging Face upload.
- Three documents state no number: `docs/domains/reporting/design-data-layout.md`, `docs/domains/workflows/workflow_automation/README.md` and `docs/domains/risers/campaign-interface-references.md`.

## Pinned documents

These documents match main and are pinned by a review record, so they were not changed:
`docs/reports/modules/passing_ship/README.md` and
`src/digitalmodel/structural/parachute/docs/worked-synthetic-canopy-drag.md` and
`src/digitalmodel/subsea/capping_stack/docs/worked-static-containment.md` (module report
manifests), and `docs/domains/asset-integrity/b31g-validation-2026-06-27.md` (named by path in
the pipeline FFS manifest). `docs/riser_database.md` is listed in
`docs/audits/knowledge-pack-acceptance.json` with a digest that no longer matches the file;
that record is stale and is left to its owner.

## Remaining

The other 58 documents with a worked-example heading (plans, audits and specifications
left out) name no module changed since 18 December. Their check is not established by this record.
