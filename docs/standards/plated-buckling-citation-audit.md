# Plated-buckling standards citation audit

The six-input inventory of the plated-structure buckling family records 42 literal citation occurrences, one literal edition year and 41 occurrences without a local year. No version conflict, implausible clause pattern or divergent threshold is established. Two modules stamp DNV-RP-C201 labels without an edition, and the register does not list one of the family's C201 modules; both are deferred to a maintainer decision. Existing formulae, thresholds, labels and register entries are retained. This audit is citation evidence only, not engineering qualification of any method.

## Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 1 | 2026-12-05 | Extend the citation audit of issue 272 to the plated-buckling family, the next modules that import `digitalmodel.codes`, to record their citation evidence for review. |

## Evidence and coverage

[plated-buckling-citation-audit.json](plated-buckling-citation-audit.json) contains exact source anchors, literal spellings, editions, clauses, register keys, intended-use status and finding dispositions. IDs A–F identify the inputs below; occurrence suffixes distinguish mentions. Lines locate the recorded base; tests check live anchors, not line numbers. The digests record provenance at base commit `e5a81f7d7ff8c28e98434f59f695d1e5c584b893` and are not asserted.

| Input | Repository path | Base SHA-256 |
|---|---|---|
| A | `src/digitalmodel/structural/structural_analysis/buckling.py` | `35e67cad5c88e25789efa702fc13ac7c8ef1ac89a8b1155ce90070a9bb943615` |
| B | `src/digitalmodel/structural/structural_analysis/capacity.py` | `47f00ff3cb79744360ebe97528f51232fd84e4285b66b4d19ac4719aa4be2ec1` |
| C | `src/digitalmodel/structural/structural_analysis/grillage_buckling.py` | `89c1837f553e9ca9ce89ba46976e52b2523804412c6f099fdf1adaaad6976aa8` |
| D | `src/digitalmodel/structural/structural_analysis/panel_buckling.py` | `2d0107e4ce9966d5b52aafee83059f684b7209e73495af00132224d0a45f115a` |
| E | `src/digitalmodel/structural/structural_analysis/girder_web_frame.py` | `6e6eb85cc1b5811daa7b8de1c3faad1ff8c7fb95874b69e1e63512a5a46c0928` |
| F | `src/digitalmodel/structural/structural_analysis/plate_metal_loss_ffs.py` | `e133d3483b3edf6503ef7d925cd23bebb85d71f9f08988c99bb50f882855e9bb` |

Table 1. Inputs and their digests at the base commit.

Register coverage is 4/6 unique designations (66.7%), against the register parsed from `src/digitalmodel/codes.py`. Eurocode 3 maps to EN 1993-1-1 through the existing alias; API 579-1 and ASME FFS-1 both map to the composite `API_579` entry. Two designations are unmatched and keep explicit dispositions: DNV CN 30.1, which the register lists without an edition, and the bare "API 579" spelling in an "API 579-style" comment. No alias is added to raise coverage, so the riser counts are unchanged. Every literal spelling in the six files was listed before coverage was computed.

## VERSION CONFLICT

| ID | Observed evidence | Action and rationale |
|---|---|---|
| V01 | D005: the comment example "DNV-RP-C201 (2010)" is the only literal year in the six inputs. | No conflict established: it equals the register's DNV-RP-C201 2010, and no other edition year is stated. |

## IMPLAUSIBLE CLAUSE

| ID | Screening evidence | Action and rationale |
|---|---|---|
| I01 | C: Sec. 7.3-7.4 (C001, C003, C006); D: Sec. 7.5.2 (D003, D008, D009); E: Sec. 7 (E003) and Sec. 7.5.2 (E002, E007). | NOT_EVALUATED: the locators are well-formed section references; whether each matches the implemented method in the cited edition needs the document. |

## MISSING VERSION

| ID | Coverage: occurrences with no local year | Action and rationale |
|---|---|---|
| M01 | C005 `GRILLAGE_CODE_REFERENCE = "DNV-RP-C201"`; E005 and E006 `CODE_REFERENCE = "DNV-RP-C201 / DNV CN 30.1"`. | Deferred: these modules stamp C201 labels without an edition, while A, D and F stamp `codes.DNV_RP_C201.label` (2010). Whether C and E adopt the register label is a maintainer decision; no label a caller sees is changed. |
| M02 | C005, E004, E006. | Deferred: the register's DNV-RP-C201 row omits `grillage_buckling.py`, and its DNV CN 30.1 row has no edition; `codes-register.md` is unchanged. |
| M03 | The remaining 37: docstrings, comments and result strings across A to F. | Deferred: no edition is stated at the literal occurrence, and an edition carried by an imported label elsewhere in the module is not inferred for it. |

Each listed occurrence has a finding ID, action and rationale in JSON. Null means no year at the literal occurrence, not necessarily an absent year elsewhere in its module. All 41 are retained without invented years.

## DIVERGENT THRESHOLD

| ID | Source symbols and comparison conditions | Action and rationale |
|---|---|---|
| T01 | A plate check `gamma_m` default 1.15 (DNV-RP-C201, 2010) versus A column check `gamma_m` default 1.0 (EN 1993-1-1, 2005); both dimensionless. | NON_COMPARABLE: designation, limit state, condition and method differ. |
| T02 | A plate check `gamma_m` default 1.15 (DNV-RP-C201, 2010) versus E `check_girder_tripping` `gamma_m` default 1.15 (unversioned label); both dimensionless. | NON_COMPARABLE: the girder edition is unverified, and the limit state and method differ. |

Every DNV-RP-C201 `gamma_m` default in the family is 1.15 (A, C, D, E for web-frame shear and girder tripping, and F). No divergent threshold is established. Comparisons carry designation, edition, parameter, units, limit state, condition and method; an unknown edition is recorded as unverified and does not qualify a comparison.

## Limits and validation

The inventory is a manually reviewed lexical slice of the six files; other modules were not inspected. Later slices remain for the five `asset_integrity` modules, `structural/analysis/wall_thickness.py` and the other standards-citing modules in the issue's scope. Clause checks are syntax screening only, and no standards text or table is reproduced. Edition decisions stay deferred to a document holder. As in the riser audit, transfer-ledger coverage is not established: no standards-transfer ledger is tracked in this repository. The report destination named in the issue (`specs/wrk/WRK-662/`) does not exist, so this report sits beside the riser audit under `docs/standards/`, pending a maintainer decision.

Offline validation checks the exact input manifest, occurrence counts, a one-to-one claim of every source match through its anchor, aliases, live anchors, clause locator sets, register membership, recomputed coverage and dispositions. Synthetic negative cases reject an omitted occurrence, a stale anchor, an unversioned occurrence left out of every MISSING VERSION finding, and an occurrence redirected to another genuine anchor of the same literal.
