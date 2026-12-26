# Riser database knowledge pack

| Header | Value |
|---|---|
| Module / repository | `riser_database` / `digitalmodel` |
| Package | `src/digitalmodel/riser_database` |
| Pack revision | 6, 2026-12-25 |
| Code revision | `1dba289c5dc1bc8dc82d72e4bfe02f8dcfc22c23` |
| Analysis family | Reference-data calculations supporting OrcaFlex riser and mooring; routing family `EC` |
| Quality role | Engineering calculations quality manager; independent provider required |
| Status | DRAFT; second-provider clearance pending |
| Implementation-map ref | `1dba289c5dc1bc8dc82d72e4bfe02f8dcfc22c23` (pack code pin); map data revision `270c8759c374b67a7f032953e7fcdb14e0224461` |

Accuracy update, 2026-12-18: statements marked `main 205ab782a` were checked against that revision; all other citations keep the code pin above.

Accuracy update, 2026-12-24: statements marked `main cbf060eea` were checked against that revision (the #6723 loader checks of #6898); they follow the same rule.

Accuracy update, 2026-12-24: statements marked `main 89cff93dd` were checked against that revision (the #6723 getter override checks of #6860, rows S13–S17 and the getter override input row); they follow the same rule.

Accuracy update, 2026-12-24 (revision 4): citations marked `main 0b9b2b7d6` (#6841, implementation map) and `main 13d91af31` (#6837, private-read record) were checked against those revisions; they follow the same rule. RDB-11 now resolves every citation at its own revision.

Accuracy update, 2026-12-25 (revision 5): the getters.py citations and site labels of S05 and S12 are marked `main 31ec08556` (#5745, DFF by safety class) and those of S13–S17 `main 89cff93dd` (#6860, override domains), the revisions they were written at; at the pin those lines hold other getters. RDB-11 also reports a citation to a directory as a file absent (follow-up to #7205).

Accuracy update, 2026-12-25 (revision 6): the loader column-domain checks of #7545 (rows S22–S24, S26, S27, S29–S34, S36 and S37) are cited by symbol, as S18–S20 are, because they are not on main at any marked revision; their line citations keep the pin.

## 1. Purpose and scope

`RiserDatabase` loads five keyed reference tables, checks their fingerprints and column sets, and exposes typed rows and exact-key lookups; citation getters return scalar factors with a `Citation` rather than performing a riser response analysis. [src/digitalmodel/riser_database/loader.py:L162-L168] [src/digitalmodel/riser_database/loader.py:L183-L214] [src/digitalmodel/riser_database/loader.py:L235-L289] [src/digitalmodel/riser_database/getters.py:L122-L141]

The package scope includes all three Python files and no excluded subpackage; its public exports include the loader, five row classes, seven getters and the bundled citation helper. On main the package has a fourth Python file, `code_check_getters.py`, and exports an eighth getter, `get_dnv_safety_class_factor`, which takes a `low`, `normal` or `high` selector, raises `ValueError` for any other value and never falls back to a standalone default [src/digitalmodel/riser_database/__init__.py:L8-L48] (main 205ab782a) [src/digitalmodel/riser_database/code_check_getters.py:L30-L50] (main 205ab782a). [src/digitalmodel/riser_database/__init__.py:L8-L48]

Registry maturity is `development`; the initial documentation's three-table and two-getter description is historical rather than a current inventory. [docs/registry/module-routing.yaml:L484-L489] [docs/riser_database.md:L3-L6] [src/digitalmodel/riser_database/loader.py:L162-L168] [src/digitalmodel/riser_database/__init__.py:L40-L47]

Configuration envelopes, standards locators, material references, stack-up handles and rig-interface records are the supported data products; exact joint-by-joint source values remain outside the public stack-up row schema. [src/digitalmodel/riser_database/loader.py:L60-L141]

No geometry applicability envelope, water-depth applicability envelope, solver version or engineering acceptance verdict is enforced by this loader: numeric cells must be finite plain decimals inside their column domain (`loader.py::_check_row_domains`: positive, whole counts of at least 1, flex-joint angle in (0, 90] deg, wall thinner than the radius; the drill-floor elevation finite only), and unknown keys raise instead of selecting a nearby record. [src/digitalmodel/riser_database/loader.py:L50-L71] (main cbf060eea) [src/digitalmodel/riser_database/loader.py:L183-L214] [src/digitalmodel/riser_database/loader.py:L282-L289]

### Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 1 | 2026-10-17 | Initial package inventory and gate evidence. |
| 2 | 2026-10-19 | Route schema checks through loaded rows and replace G1 suite totals with asserted package output, addressing part of #2742. |
| 3 | 2026-12-24 | Withdraw the 83/0-skip totals as evidence, make RDB-11 (G5) executable and route open items to #6723–#6726 (#2742 items 1, 2 and 4). |
| 4 | 2026-12-24 | RDB-11 resolves each citation at its marked revision or the pin, not the working tree; mark the #6837 and #6841 citations, restore the RDB-07 stack-up range to the pin and drop the closed #6725 row (follow-up to #6729). |
| 5 | 2026-12-25 | Mark the S05 and S12–S17 getters.py citations and site labels with the revisions they were written at; RDB-11 reports a citation to a directory as file absent (follow-up to #7205). |
| 6 | 2026-12-25 | Record the loader column-domain checks (S22–S24, S26, S27, S29–S34, S36, S37) as resolved, keep S35 finite only, and correct the numeric-cell, manifest-parser and `continue` statements (#6723, #7545). |

The code pin above applies to the original inventory and line citations. Revision 2 names current test nodes explicitly; its inventory expectations use the public manifest at `6476218e`. Historical suite totals in section 10 do not qualify the revised G1 check or establish private-source reproducibility.

## 2. Inputs and outputs

### Inputs

| Input | Unit / convention | Allowed range / default | Source and contract |
|---|---|---|---|
| `RiserDatabase.load(root)` | directory; UTF-8 CSV and YAML | Default `data/riser_database`; exactly five named tables; per-file cap 5,242,880 bytes | [src/digitalmodel/riser_database/loader.py:L33-L37] [src/digitalmodel/riser_database/loader.py:L171-L208] [src/digitalmodel/riser_database/loader.py:L235-L256] |
| Manifest | SHA-256 hexadecimal digests; whole-number row counts | No repeated keys; table set must match; each table's loaded row count must equal its declared `rows` (at least 1) | [data/riser_database/manifest.yaml:L1-L25] [src/digitalmodel/riser_database/loader.py:L98-L111] (main cbf060eea) [src/digitalmodel/riser_database/loader.py:L331-L359] (main cbf060eea) |
| Configuration numeric cells | `water_depth_m` in m; `od_mm`, `wt_mm` in mm | Empty cell becomes `None`; other cells must be finite plain decimals greater than zero, and `wt_mm` less than `od_mm`/2 when both are held (`loader.py::_check_row_domains`) | [src/digitalmodel/riser_database/loader.py:L50-L71] (main cbf060eea) [src/digitalmodel/riser_database/loader.py:L200-L209] |
| Stack-up identifiers and envelope | `rsu_id`, topology, operation, coarse depth band; `riser_od_in` in inches | No guessed depth; rig reference may be empty; typed numeric cell may be `None` | [src/digitalmodel/riser_database/loader.py:L97-L111] [tests/riser_database/test_stackup_rig.py:L143-L155] |
| Rig capability cells | counts; capacity in kips; strokes, moonpool and floor dimensions in ft; moment in kN·m; angle in degrees | Empty cell becomes `None` (none or unknown); a held count is whole and at least 1, the angle in (0, 90] deg, the floor elevation finite only, every other cell greater than zero (`loader.py::_check_row_domains`); rated moment/angle documented as initially empty | [src/digitalmodel/riser_database/loader.py:L114-L141] [src/digitalmodel/riser_database/loader.py:L144-L159] |
| Getter `override`, `repo_root` | scalar in getter output units; optional wiki root | `override=None` selects named code constant; supplied override is converted by `float`, still citation-validated. On main a supplied override must also be a finite real scalar in the getter's domain, else `ValueError` or `TypeError`: SCF and f_wt positive, f_bt and the von Mises design factor in (0, 1], flex-joint angle in (0, 90] degrees (S13–S17) | [src/digitalmodel/riser_database/getters.py:L122-L141] [src/digitalmodel/riser_database/getters.py:L246-L276] [src/digitalmodel/riser_database/getters.py:L197-L199] (main 89cff93dd) [src/digitalmodel/riser_database/getters.py:L307-L309] (main 89cff93dd) |
| Flex-joint `kind` | categorical | `mean` or `max`; default `max`; other strings raise `ValueError` | [src/digitalmodel/riser_database/getters.py:L246-L276] |
| Envelope `mode` and wiki criteria | category key; UTF-8 page with fenced YAML | Required mode, stated `category` text and three finite value fields: design factor in (0, 1], angles in (0, 90] degrees (#6723) | `getters.py::get_amjig_envelope_criteria`, `getters.py::_amjig_criteria_payload`, `getters.py::_AMJIG_FIELD_RANGES` (line citations follow once #6931 is on main) |

### Outputs

| Output | Unit / convention | Shape / default | Source |
|---|---|---|---|
| `config`, `crosswalk`, `material`, `stackup`, `rig` | Units above; references are identifiers | Frozen dataclass rows; unknown key raises `RiserDatabaseError` | [src/digitalmodel/riser_database/loader.py:L60-L141] [src/digitalmodel/riser_database/loader.py:L267-L289] |
| Collection properties | records | Tuples of rows from the loaded mappings | [src/digitalmodel/riser_database/loader.py:L291-L309] |
| `iter_public_rows()` | text for inspection, not a numeric interchange format | `(table, key, flattened text)`; missing numerics flatten to empty text | [src/digitalmodel/riser_database/loader.py:L311-L328] |
| DFF, SCF, weight, buoyancy and equivalent-stress design factors | dimensionless | `CitedValue(value, citation, units)` | [src/digitalmodel/riser_database/getters.py:L122-L243] |
| Flex-joint limits | degrees | One `CitedValue` per selected kind | [src/digitalmodel/riser_database/getters.py:L246-L276] |
| Envelope criteria | dimensionless design factor; angles in degrees | Frozen object with criteria set, category and three cited quantities | [src/digitalmodel/riser_database/getters.py:L113-L119] [src/digitalmodel/riser_database/getters.py:L344-L359] |
| `riser_citations()` | keyed cited values | Five keys on success; empty mapping on any caught resolution failure, with first warning only; on main only exhausted wiki discovery (`resolver_unconfigured:`) with no explicit root returns an empty mapping, with a one-shot warning, and any other resolution error is raised [src/digitalmodel/riser_database/getters.py:L366-L403] (main 205ab782a) | [src/digitalmodel/riser_database/getters.py:L377-L395] |

Vector axes and RAO phase are NOT_APPLICABLE to the scalar and identifier outputs; no vector, motion or complex response is returned. [src/digitalmodel/riser_database/loader.py:L60-L141] [src/digitalmodel/riser_database/getters.py:L113-L119]

UNVERIFIED: the datum and positive direction for `drill_floor_elev_ft` are not established by the row schema; #6723. [src/digitalmodel/riser_database/loader.py:L130-L132]

## 3. Method and governing standards

Loading is implemented as bounded file read → SHA-256 equality → exact CSV column order → non-ragged rows → optional-float conversion → unique keys; the column-domain check (`loader.py::_check_row_domains`) runs on each row after optional-float conversion; manifest parsing uses a safe YAML loader that refuses a repeated mapping key (S25). [src/digitalmodel/riser_database/loader.py:L171-L214] [src/digitalmodel/riser_database/loader.py:L242-L256] [src/digitalmodel/riser_database/loader.py:L73-L95] (main cbf060eea)

The table generator, outside the package, extracts geometry from the unified examples and from pipe configurations, using explicit conversion rules and filename tokens; a missing depth token produces an unknown cell rather than a physical estimate. [scripts/riser_database/build_tables.py:L98-L145] [scripts/riser_database/sources.yml:L10-L17] [scripts/riser_database/sources.yml:L41-L51]

| Method / reference named in source | Edition and locator as implemented | Implementation and citation sidecar |
|---|---|---|
| Riser design fatigue factor; allowable damage described as reciprocal DFF | DNV-OS-F201, Dynamic Risers, 2010, design fatigue factors | `get_riser_dff`, `CitedValue.citation`; clause text not checked against the licensed copy. [src/digitalmodel/riser_database/getters.py:L45-L50] [src/digitalmodel/riser_database/getters.py:L122-L141] |
| Legacy safety-class resistance factors; engine values retained | DNV-OS-F201, Dynamic Risers, 2010, Sec.5 (safety class resistance factors) | `get_dnv_safety_class_factor`; clause text not checked against the licensed copy; metadata validation does not independently validate the factors. [src/digitalmodel/riser_database/code_check_getters.py:L30-L67] (main 205ab782a) |
| Stress concentration methodology; neutral default is a code convention | DNV-RP-C203, Fatigue Design of Offshore Steel Structures, 2021, stress concentration factors | `get_riser_scf`; clause text not checked against the licensed copy. [src/digitalmodel/riser_database/getters.py:L52-L59] [src/digitalmodel/riser_database/getters.py:L144-L169] [tests/citations/fixtures/knowledge/wikis/engineering-standards/wiki/standards/dnv-rp-c203.md:L1-L18] |
| Weight and buoyancy tension factors | API RP 16Q, Drilling Riser Systems (fixture title), first edition 1993, tension factors | `get_tension_weight_factor`, `get_buoyancy_tension_factor`; clause text not checked against the licensed copy. [src/digitalmodel/riser_database/getters.py:L61-L69] [src/digitalmodel/riser_database/getters.py:L172-L219] [tests/citations/fixtures/knowledge/wikis/engineering-standards/wiki/standards/api-rp-16q.md:L1-L18] |
| Equivalent-stress design factor; allowable described as factor × SMYS | API STD 2RD, Dynamic Risers (fixture title), second edition 2013, dynamic riser design criteria | `get_von_mises_design_factor`; clause text not checked against the licensed copy. [src/digitalmodel/riser_database/getters.py:L71-L78] [src/digitalmodel/riser_database/getters.py:L222-L243] [tests/citations/fixtures/knowledge/wikis/engineering-standards/wiki/standards/api-std-2rd.md:L1-L18] |
| Flex-joint operating angle selection | API RP 16Q, first edition 1993, operating limits; numeric clause locator not given | `get_flexjoint_angle_limit`; clause text not checked against the licensed copy. [src/digitalmodel/riser_database/getters.py:L246-L276] |
| Legacy API RP 2RD name | Recorded as former designation, not a second implemented edition in this crosswalk | `api-std-2rd` row and getter template; no RP-specific getter. [data/riser_database/standards_crosswalk.csv:L4-L4] [src/digitalmodel/riser_database/getters.py:L71-L78] |
| DNV-OS-E301 | Named only as the mooring-getter pattern, not as this package's factor basis | No package E301 getter or crosswalk row. [src/digitalmodel/riser_database/getters.py:L1-L17] [data/riser_database/standards_crosswalk.csv:L1-L6] |
| Additional envelope-criteria reference | AMJIG drilling-riser integrity management guideline, revision 2 (2000), criteria by operating category | `get_amjig_envelope_criteria` reads wiki-side values; clause text not checked against the licensed copy. [src/digitalmodel/riser_database/getters.py:L80-L89] [src/digitalmodel/riser_database/getters.py:L310-L359] |

The API RP 16Q crosswalk still carries `public-metadata-required-before-citation-use`, whereas the getter and documentation select 1993; this is a metadata defect, not an inferred edition correction, tracked as #6724. [data/riser_database/standards_crosswalk.csv:L3-L3] [src/digitalmodel/riser_database/getters.py:L61-L69] [docs/riser_database.md:L70-L79]

`validate_citation` checks page existence and `code_id`, `publisher`, `revision` metadata, but explicitly does not validate clause locators; a successful fixture-based getter test therefore establishes metadata behavior rather than independent standards correctness. [src/digitalmodel/citations/schema.py:L141-L180] [tests/riser_database/test_citations.py:L27-L30]

UNVERIFIED: standards correctness and complete edition/title/locator provenance beyond the code's own labels remain unestablished without the licensed sources; #6724.

## 4. Validated worked examples

Validated examples: 0; the selected cases below assert repository fixtures, catalogue expectations or defensive behavior, and supply no independent engineering benchmark. [tests/riser_database/test_loader.py:L61-L91] [tests/riser_database/test_citations.py:L256-L281]

| Case / class | Source and input | Expected result, unit and tolerance basis | Existing test node ID | Last offline result |
|---|---|---|---|---|
| Catalogue counts / regression | Pinned public tables and manifest | 27 configurations, 5 crosswalk rows, at least 2 material rows; exact counts (records), repository assertion | `tests/riser_database/test_loader.py::test_row_counts_pinned` | PASS, BASE and AFTER. [tests/riser_database/test_loader.py:L61-L66] |
| Unified example / regression | `examples/riser_input/riser_scr.yml` → `data/riser_database/config_catalog.csv` | Water depth 1500.0 m; OD 273.100 mm; depth exact and OD `pytest.approx` defaults, test convention | `tests/riser_database/test_loader.py::test_config_row_values_scr` | PASS, BASE and AFTER. [tests/riser_database/test_loader.py:L69-L75] |
| Pipe conversion / regression | `config/pipe/pipe_py_21OD_0875in_5000ft_upper_riser.yml` → catalogue | Depth 1524.0 m; OD 533.400 mm; wall 22.225 mm; `pytest.approx` defaults, test convention | `tests/riser_database/test_loader.py::test_config_row_pipe_filename_derivation` | PASS, BASE and AFTER. [tests/riser_database/test_loader.py:L78-L85] |
| Missing depth / regression | `config/pipe/pipe_py_21OD_0875in_Drilling_Riser.yml` → catalogue; no depth token | Exactly 1 unknown depth (`None`), not zero m | `tests/riser_database/test_loader.py::test_config_row_drilling_variant_has_no_depth` | PASS, BASE and AFTER. [tests/riser_database/test_loader.py:L88-L91] |
| Handle-table counts / regression | `data/riser_database/riser_stackup.csv` and `rig_riser_interface.csv` | Exactly 84 stack-up records and 10 rig records | `tests/riser_database/test_stackup_rig.py::test_row_counts_pinned` | PASS, BASE and AFTER. [tests/riser_database/test_stackup_rig.py:L88-L93] |
| Missing-wiki wrapper / regression | Temporary no-wiki fixture | Empty mapping both calls; exactly 1 warning; first call <0.5 s | `tests/riser_database/test_citations.py::test_pip_no_wiki_helper_warns_once_and_degrades` | PASS, BASE and AFTER. [tests/riser_database/test_citations.py:L261-L271] |

The installed pytest 8.4.2 tolerance calculation gives the section-4 approximate assertions a relative tolerance of 1e-6 with an absolute floor of 1e-12; this is a test convention, not an independently established engineering accuracy (pytest, `pytest.approx`, version 8.4.2, tolerances; calculated during the offline check).

The documentation's worked loader and getter snippets map to the catalogue and citation regression paths, not a solver result or a published benchmark. [docs/riser_database.md:L30-L59] [tests/riser_database/test_loader.py:L69-L75] [tests/riser_database/test_citations.py:L274-L281]

## 5. QA gates

AQG r0, sections 4–10, supplies the family gate requirements; `EC` records the package's reference-data calculation role, while downstream OrcaFlex riser and mooring obligations are recorded separately in section 9. The module inventory groups this package with OrcaFlex riser/mooring by consuming domain, as recorded in the [quality-manager review](https://github.com/vamseeachanta/digitalmodel/pull/2633#issuecomment-6233074070). This pack deliberately retains `qa_family: EC` for the loader, scalar lookups and conversion-output checks; it does not qualify a consuming solver model. The review's EC option is applied consistently to the quality role and G1/G3 rows. [src/digitalmodel/riser_database/loader.py:L162-L168] [src/digitalmodel/riser_database/loader.py:L267-L289]

| Gate | Applicability / observed status | Check IDs and boundary |
|---|---|---|
| G0 inputs | Applicable; package checks offline | RDB-01–RDB-07: table integrity, lookup coverage, conversion conventions, citation failure behavior and publication boundaries |
| G1 imports/tests | Applicable; public package-output regression | RDB-08: call `RiserDatabase.load()` and assert returned counts for every table; historical suite totals are separate evidence |
| G2 hand calculation | Applicable; PASS offline at the code pin on 2026-10-17 | RDB-09: compare `RiserDatabase.config` output with exact SI unit conversions |
| G3 short dynamics | NOT_APPLICABLE under EC | No package time-domain solver or dynamic response output; consumer obligations are in section 9. [src/digitalmodel/riser_database/loader.py:L60-L141] |
| G4 diffraction | NOT_APPLICABLE to catalogue-only outputs; conditional when a consumer introduces newly computed vessel data | No vessel/mesh/RAO fields in these row types. [src/digitalmodel/riser_database/loader.py:L60-L141] |
| G5 evidence appendix | Applicable; executable pack self-check, downstream signed appendix absent | RDB-11: named test nodes and line citations must resolve and no open item may lack a filed issue; #6726 for analysis appendix |

| Check | Module-specific executable route | Numeric pass criterion and unit | Evidence / status / gate |
|---|---|---|---|
| RDB-01 | `tests/riser_database/test_loader.py`: load, absent root/table, modified hash, columns, duplicate key and cap cases | 0 unexpected successful loads in negative cases; 5 known tables; 0 missing row classes (counts) | Pytest outcomes; G0. [tests/riser_database/test_loader.py:L54-L58] [tests/riser_database/test_loader.py:L121-L185] |
| RDB-02 | `test_schema.py`: schema and content checks consume `RiserDatabase.load()` rows; `test_loaded_schema_rejects_added_column` supplies a re-fingerprinted extra column to each table; `test_stackup_rig.py`: vocabulary and joins | Exact declared columns; every added-column case raises `RiserDatabaseError` for the modified table; nonempty rig joins resolve | Pytest outcomes; G0. Current schema nodes: `test_config_catalog_columns_exact`, `test_standards_crosswalk_columns_exact`, `test_material_sn_scf_dff_columns_exact` and `test_loaded_schema_rejects_added_column`. [tests/riser_database/test_stackup_rig.py:L118-L148] |
| RDB-03 | Four section-4 loader fixtures and `test_every_seed_file_has_a_row` | Missing seeds 0 records; relative conversion error ≤1e-6 (dimensionless) with absolute floor 1e-12 m or mm under `pytest.approx`; missing depth remains 1 `None` | Pytest outcomes; G0. [tests/riser_database/test_loader.py:L69-L103] |
| RDB-04 | `test_citations.py`: missing-page, no-wiki, valid override, bundle-key, angle-kind and selection regressions | Direct missing-page exceptions 1 per call; bundle keys on success 5; standalone warnings 1; resolution <0.5 s; valid-override mismatches 0 (counts) | Pytest outcomes; does not test configured-wiki wrapper rejection; G0. [tests/riser_database/test_citations.py:L156-L195] [tests/riser_database/test_citations.py:L211-L222] [tests/riser_database/test_citations.py:L256-L281] |
| RDB-05 | `test_code_editions.py` and `test_material_refs.py` | Edition-label discrepancies 0 in tested surfaces; unresolved curve/getter references 0 records | Pytest outcomes; no claim of licensed-text validation; G0. [tests/riser_database/test_code_editions.py:L48-L76] [tests/riser_database/test_code_editions.py:L99-L136] [tests/riser_database/test_material_refs.py:L22-L38] |
| RDB-06 | `test_layer_a_public_rows_structurally_clean`, schema no-value-column test, stack-up de-identification tests | Structural findings 0; bare numeric cells in standards-reference tables 0; exact unit-bearing stack-up disclosures 0 (counts) | Shipped pytest checks; G0. [tests/riser_database/test_leak_gate.py:L48-L60] [tests/riser_database/test_schema.py:L112-L132] [tests/riser_database/test_stackup_rig.py:L179-L216] |
| RDB-07 | Private registry reconciliation and provenance tests, when authorized reference data are present | Unmatched handle sets 0 records; provenance matches 0 findings | Availability-dependent; missing private data gives NOT_RUN, never PASS; G0. [tests/riser_database/test_stackup_rig.py:L237-L260] [tests/riser_database/test_provenance_tripwire.py:L241-L305] |
| RDB-08 | `tests/riser_database/test_schema.py::test_loaded_public_table_counts` calls `RiserDatabase.load()` and asserts every returned table count | Exact public inventory: configurations 28, crosswalk 5, materials 3, stack-ups 84, rigs 10; counts from `data/riser_database/manifest.yaml`, revision `6476218e`, `tables.*.rows` | Executable public regression; G1. No private reference is needed. Expected inventory is independent of the loader and recorded in the test docstring; private-context qualification remains separate. |
| RDB-09 | Hand check `RiserDatabase.load().config("pipe_py_21OD_0875in_5000ft_upper_riser")`; existing node `tests/riser_database/test_loader.py::test_config_row_pipe_filename_derivation` asserts all three outputs | 5000 ft × 0.3048 = 1524.0 m; 21 in × 25.4 = 533.4 mm; 0.875 in × 25.4 = 22.225 mm. Require relative error ≤1e-6 for each output (dimensionless); the existing test also has an absolute floor of 1e-12 in each output unit | PASS: 1 passed, 0 failed, 0 skipped on 2026-10-17 at the code pin with Git-exact table bytes; G2. This checks returned converted data, not conversion arithmetic inside the loader; extraction is external. [tests/riser_database/test_loader.py:L78-L85] [src/digitalmodel/riser_database/loader.py:L267-L271] [scripts/riser_database/build_tables.py:L119-L145] |
| RDB-10 | Package dynamics applicability audit | Dynamic response outputs 0; time-domain solve routes 0 (counts) | NOT_APPLICABLE under EC; consumer dynamics procedure moved to section 9. [src/digitalmodel/riser_database/loader.py:L60-L141] |
| RDB-11 | `tests/riser_database/test_agent_pack_evidence_2742.py` reads this pack and checks every named test node and every `[path:La-Lb]` citation at its own revision (the `(main <sha>)` marker after it, else the code pin), from a recorded line-count fixture so the check runs in CI | Missing test nodes 0; citations to a file absent at their revision or past its last line there 0; open items without a filed issue 0 (counts) | Executable public pack self-check; G5. Downstream appendix/signatures NOT_RUN (#6726). AQG r0, section 9, QA appendix. |

Current public evidence (2026-10-19): the module suite passes with private-reference cases skipped; the G1 inventory assertion and every added-column rejection case pass. Private-context qualification remains NOT_RUN. The source for inventory counts is the public manifest, revision `6476218e`, `tables.*.rows`.

RDB-08 defines a public package-output check rather than accepting a suite total. RDB-02 now exercises loader schema validation, including deliberate added-column failures. RDB-11 makes the G5 pack self-check executable; private-source provenance is tracked in #6726. RDB-09 covers the conversion-output boundary; RDB-10 records EC dynamics non-applicability. Package-only test success cannot clear a consuming analysis under AQG r0, sections 5–9; the proposed consumer procedures are retained in section 9.

## 6. Known failure modes and pitfalls

Checkout hazard (#2677; update after the code pin): `core.autocrlf=true`
can convert LF CSV bytes to CRLF and trigger a fingerprint mismatch before
lookup. The `.gitattributes` rule `data/riser_database/** text eol=lf`
keeps the tables and manifest in LF form across checkout settings, as defined
by the [Git attributes manual, text and eol sections](https://git-scm.com/docs/gitattributes#_eol).
The regression `tests/riser_database/test_checkout_eol.py` applies Git's
checkout filters with `core.autocrlf=true`, `false` and `input`, compares the
resulting table hashes with the manifest, and loads the converted database.
Existing CRLF working copies need a fresh checkout of the database files;
adding the rule does not rewrite files already on disk. Preserve the manifest
digests when refreshing a checkout; do not regenerate them to accept conversion
drift. This addresses checkout conversion without relaxing the loader's
raw-byte integrity check.

sweep: 37 found

The sweep counts distinct source sites and individual unit-schema assumptions, including documented defaults; a hit is not automatically a defect. The complete package was inspected with these exact commands:

```bash
rg -n 'except|continue|return None|return \[\]|return \{\}|or \{\}|= 0(\.0)?\b|1970|0\.05' src/digitalmodel/riser_database --glob '*.py'
rg -n 'float\(|int\(|DEFAULT|FACTOR|LIMIT|\.get\(|units=|_m\b|_mm\b|_in\b|_ft\b|_kips\b|_deg\b|_kn_m\b|write|cache' src/digitalmodel/riser_database --glob '*.py'
```

| Site | Symptom / classification | Existing detection / gap | Tracking |
|---|---|---|---|
| S01 `getters.py:386–395` | Every `CitationResolutionError` becomes `{}`; later calls lose even the warning, including a configured but stale wiki (resolved in code on main: configured roots and page errors are raised, and `test_helper_rejects_stale_configured_wiki` and `test_helper_preserves_configured_page_errors` exist in `tests/riser_database/test_citations.py:L295-L355` (main 205ab782a); #2166 is still open for residual edition labels) | RDB-04 detects standalone degradation only; no detection check exists for configured-wiki rejection | #2166; [src/digitalmodel/riser_database/getters.py:L377-L395] |
| S25 `loader.py:333` (main cbf060eea) | Manifest parsing refuses a repeated mapping key at any level and reports unparseable YAML as a malformed manifest (resolved for #6723) | `test_duplicate_table_entry_in_manifest_refused`, `test_duplicate_field_in_manifest_refused` and `test_unparseable_manifest_refused` | #6723; [src/digitalmodel/riser_database/loader.py:L73-L95] (main cbf060eea) [src/digitalmodel/riser_database/loader.py:L331-L342] (main cbf060eea) |
| S02 `loader.py:50–51` | Empty numeric field becomes `None`; unknown is distinct from true zero | RDB-03 missing-depth fixture | [src/digitalmodel/riser_database/loader.py:L49-L57] [src/digitalmodel/riser_database/loader.py:L57-L60] (main cbf060eea) [tests/riser_database/test_loader.py:L88-L91] |
| S03 `loader.py:61` (main cbf060eea) | A numeric cell must be plain decimal text (optional sign, dot decimal, optional exponent; no grouping, underscores or padding) and finite through `validate.finite`; anything else raises (resolved for #6723) | `test_malformed_or_nonfinite_cell_refused` and `test_plain_decimal_cell_accepted` | #6723; [src/digitalmodel/riser_database/loader.py:L50-L71] (main cbf060eea) |
| S04 `loader.py:298` (main cbf060eea) | Each table's loaded row count must equal the manifest's `rows`, a whole number of at least one, so a header-only or truncated table with an authorised hash raises (resolved for #6723) | `test_header_only_table_refused_even_with_authorised_hash`, `test_truncated_table_refused_when_manifest_count_kept` and `test_malformed_manifest_row_count_refused` | #6723; [src/digitalmodel/riser_database/loader.py:L98-L111] (main cbf060eea) [src/digitalmodel/riser_database/loader.py:L298-L302] (main cbf060eea) |
| S05 `getters.py:95` (main 31ec08556) | Named DFF default 10.0 is the DNV-OS-F201 High safety class value; `get_riser_dff(safety_class=...)` returns Low 3.0, Normal 6.0 or High 10.0, and the citation note states the class used (#2742 item 3) | `tests/riser_database/test_dff_safety_class_2742.py` asserts each class and the default note | #2742; [src/digitalmodel/riser_database/getters.py:L95] (main 31ec08556) [src/digitalmodel/riser_database/getters.py:L124-L163] (main 31ec08556) [tests/riser_database/test_material_refs.py:L41-L47] |
| S06 `getters.py:96` | Neutral SCF default is a convention, not a resolved structural concentration | RDB-05 parity only | [src/digitalmodel/riser_database/getters.py:L144-L169] [tests/riser_database/test_material_refs.py:L41-L47] |
| S07 `getters.py:99` | Named weight-factor default enters a getter when override is absent | RDB-05/RDB-04 citation and parity, not independent standards correctness | #6724; [src/digitalmodel/riser_database/getters.py:L172-L193] [tests/riser_database/test_citations.py:L139-L150] |
| S08 `getters.py:102` | Named buoyancy-factor default is distinct from a rig tensioner reduction factor | RDB-05 parity only | #6724; [src/digitalmodel/riser_database/getters.py:L196-L219] [tests/riser_database/test_citations.py:L139-L150] |
| S09 `getters.py:106` | Named von-Mises design-factor default has a fixed operating basis | RDB-05 engine-default parity only | #6724; [src/digitalmodel/riser_database/getters.py:L222-L243] [tests/riser_database/test_citations.py:L245-L250] |
| S10 `getters.py:109` | Named mean-angle default is a fixed operating limit, not hardware capability | RDB-04 getter selection regression only | #6724; [src/digitalmodel/riser_database/getters.py:L246-L276] [tests/riser_database/test_citations.py:L211-L217] |
| S11 `getters.py:110` | Named maximum-angle default and default selector can be mistaken for a case-specific rating | RDB-04 selection and invalid-kind tests only | #6724; [src/digitalmodel/riser_database/getters.py:L246-L276] [tests/riser_database/test_citations.py:L211-L222] |
| S12 `getters.py:165` (main 31ec08556) | DFF override must be a positive finite number; booleans, zero, negatives, NaN and infinities raise `ValueError` (#2742) | `tests/riser_database/test_dff_safety_class_2742.py::test_invalid_override_raises` | #2742; [src/digitalmodel/riser_database/getters.py:L165-L171] (main 31ec08556) [tests/riser_database/test_citations.py:L168-L172] |
| S13 `getters.py:198` (main 89cff93dd) | SCF override must be a positive finite real scalar (`validate.positive`; #3272) | `tests/riser_database/test_citations.py::test_get_riser_scf_override_domain_3272` (main 89cff93dd) | #3272; [src/digitalmodel/riser_database/getters.py:L197-L199] (main 89cff93dd) |
| S14 `getters.py:223` (main 89cff93dd) | Weight-factor override must be a positive finite real scalar (`validate.positive`) | `tests/riser_database/test_citations.py::test_override_refuses_outside_domain_6723` (main 89cff93dd) | #6723; [src/digitalmodel/riser_database/getters.py:L222-L224] (main 89cff93dd) |
| S15 `getters.py:249` (main 89cff93dd) | Buoyancy-factor override must be a real scalar in (0, 1], a loss factor (`validate.in_range`) | `tests/riser_database/test_citations.py::test_override_refuses_outside_domain_6723` (main 89cff93dd) | #6723; [src/digitalmodel/riser_database/getters.py:L248-L250] (main 89cff93dd) |
| S16 `getters.py:273` (main 89cff93dd) | Design-factor override must be a real scalar in (0, 1] (`validate.in_range`) | `tests/riser_database/test_citations.py::test_override_refuses_outside_domain_6723` (main 89cff93dd) | #6723; [src/digitalmodel/riser_database/getters.py:L272-L275] (main 89cff93dd) |
| S17 `getters.py:308` (main 89cff93dd) | Angle override must be a real scalar in (0, 90] degrees (`validate.in_range`); no degrees/radians inference is performed | `tests/riser_database/test_citations.py::test_override_refuses_outside_domain_6723` (main 89cff93dd) | #6723; [src/digitalmodel/riser_database/getters.py:L307-L309] (main 89cff93dd) |
| S18 `getters.py::_amjig_criteria_payload` | Fences that parse to anything but a mapping (empty, list, text) are skipped; a malformed fence, a repeated key, a non-mapping criteria block or a second block raise `CitationResolutionError`; a blank-line fence no longer runs on into the next fence | `tests/riser_database/test_citations.py::test_empty_list_and_text_fences_are_skipped` `tests/riser_database/test_citations.py::test_non_mapping_block_is_refused_not_skipped` `tests/riser_database/test_citations.py::test_repeated_block_is_refused` `tests/riser_database/test_citations.py::test_malformed_fence_is_a_resolution_error` `tests/riser_database/test_citations.py::test_repeated_key_in_a_fence_is_refused` | #6723; `getters.py::_YAML_FENCE_RE`, `getters.py::_UniqueKeySafeLoader`, `getters.py::_amjig_criteria_payload` |
| S19 `getters.py::get_amjig_envelope_criteria` | Each criteria value must be a real finite YAML number (`validate.in_range`): design factor in (0, 1], mean and max angles in (0, 90] degrees; only a plain decimal is read as a number; text (including decimal-comma text), booleans, dates, null, NaN, infinities and the YAML 1.1 forms `1:30`, `010`, `0x1`, `0b1` and `4_5` raise `value_invalid` | `tests/riser_database/test_citations.py::test_criteria_value_outside_its_domain_is_refused` `tests/riser_database/test_citations.py::test_yaml_1_1_number_forms_are_refused` | #6723; `getters.py::_AMJIG_FIELD_RANGES`, `getters.py::_PLAIN_DECIMAL`, `getters.py::get_amjig_envelope_criteria` |
| S20 `getters.py::get_amjig_envelope_criteria` | `category` must be stated, non-blank text; it no longer falls back to the mode key | `tests/riser_database/test_citations.py::test_missing_or_non_text_category_is_refused` | #6723; `getters.py::get_amjig_envelope_criteria` |
| S21 `loader.py:325` | Flattening converts missing values to empty text; loses the typed `None` distinction | RDB-01 table coverage only; no detection check exists for unknown/empty text distinction | #6723; [src/digitalmodel/riser_database/loader.py:L311-L328] |
| S22 `loader.py:65` | `water_depth_m` carries the unit tag `m` in `COLUMN_UNITS`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted`; `test_every_numeric_column_has_unit_tag_matching_its_name` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L60-L70] |
| S23 `loader.py:107` | `riser_od_in` carries the unit tag `in`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted`; `test_every_numeric_column_has_unit_tag_matching_its_name` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L103-L111] |
| S24 `loader.py:124` | `n_tensioners` carries the unit tag `count`; a held value must be a whole number of at least 1 (resolved for #6723) | `test_non_whole_or_zero_count_refused` and `test_whole_count_accepted`; `test_every_numeric_column_has_unit_tag_matching_its_name` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L122-L132] |
| S26 `loader.py:66` | `od_mm` carries the unit tag `mm`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted`; `test_every_numeric_column_has_unit_tag_matching_its_name` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L66-L66] |
| S27 `loader.py:67` | `wt_mm` carries the unit tag `mm`; a held value must be greater than zero and, when `od_mm` is held, less than `od_mm`/2 (a wall within relative 1e-9 of the radius is refused) (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted`; `test_wall_at_or_past_radius_refused` and `test_wall_just_inside_radius_accepted`; `test_wall_without_od_is_not_cross_checked` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L67-L67] |
| S28 `loader.py:108` | `water_depth_band` assumes a coarse metre band, not an exact depth; its schema does not validate physical units or ranges | RDB-02 restricts the depth-band vocabulary; no exact-depth inference is permitted | [tests/riser_database/test_stackup_rig.py:L118-L123] [src/digitalmodel/riser_database/loader.py:L108-L108] |
| S29 `loader.py:126` | `tensioner_capacity_kips` carries the unit tag `kips`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L126-L126] |
| S30 `loader.py:127` | `tensioner_stroke_ft` carries the unit tag `ft`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L127-L127] |
| S31 `loader.py:128` | `tj_stroke_ft` carries the unit tag `ft`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L128-L128] |
| S32 `loader.py:129` | `n_tension_wires` carries the unit tag `count`; a held value must be a whole number of at least 1; an empty cell means none or unknown, so a rig with direct-acting tensioners leaves it empty (resolved for #6723) | `test_non_whole_or_zero_count_refused` and `test_whole_count_accepted` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L129-L129] |
| S33 `loader.py:130` | `moonpool_length_ft` carries the unit tag `ft`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L130-L130] |
| S34 `loader.py:131` | `moonpool_width_ft` carries the unit tag `ft`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L131-L131] |
| S35 `loader.py:132` | `drill_floor_elev_ft` carries the unit tag `ft` and is checked as finite only; elevation datum and sign convention are UNVERIFIED, so no range is assumed (kept open on purpose) | `test_drill_floor_elevation_finite_only` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L132-L132] |
| S36 `loader.py:137` | `conductor_moment_capacity_kn_m` carries the unit tag `kN*m`; a held value must be greater than zero (resolved for #6723) | `test_non_positive_length_or_capacity_refused` and `test_small_positive_value_accepted` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L137-L137] |
| S37 `loader.py:138` | `flexjoint_angle_rating_deg` carries the unit tag `deg`; a held value must lie in (0, 90] deg (`validate.in_range`), a quarter turn taken as a physical bound, not a code value (resolved for #6723) | `test_flexjoint_angle_outside_quarter_turn_refused` and `test_flexjoint_angle_on_or_inside_limits_accepted` | #6723; `loader.py::COLUMN_UNITS`, `loader.py::_check_row_domains`; [src/digitalmodel/riser_database/loader.py:L138-L138] |

The package has two `continue` statements: `loader.py::_unique_mapping` skips an unhashable manifest key, which `construct_mapping` then reports, and `loader.py::_check_row_domains` skips an empty cell (`None`, none or unknown). No `int()` conversion, zero/epoch/percentage fallback or persistent empty-result cache write is present in the inspected Python files; the only caught conversion error re-raises with table and column context rather than swallowing the record. [src/digitalmodel/riser_database/loader.py:L49-L57] [src/digitalmodel/riser_database/loader.py:L183-L214] [src/digitalmodel/riser_database/getters.py:L294-L307] [src/digitalmodel/riser_database/getters.py:L365-L395]

Additional confirmed pitfalls: API RP 16Q metadata differs between the crosswalk and getter (#6724); the brief historical three-table documentation omits later tables; and citation fixtures cannot verify clause text. [data/riser_database/standards_crosswalk.csv:L3-L3] [src/digitalmodel/riser_database/getters.py:L61-L69] [docs/riser_database.md:L3-L6] [src/digitalmodel/citations/schema.py:L141-L154]

## 7. Lessons log

Append-only record; no earlier entries are asserted.

| Date | Entry | Lesson and evidence | Pack change | Shared-log reference |
|---|---|---|---|---|
| 2026-10-16 | Initial pack | Treat standalone degradation and configured-wiki errors separately; the current helper catches both. [src/digitalmodel/riser_database/getters.py:L377-L395] | S01 and RDB-04 limit the fail-closed claim (at the pin; on main the helper is fail-closed for configured wikis) | #2166 |
| 2026-10-16 | Initial pack | An optional numeric cell is unknown, not zero, and a table hash does not validate physical input domains. [src/digitalmodel/riser_database/loader.py:L49-L57] [src/digitalmodel/riser_database/loader.py:L183-L214] | S02–S04, S12–S24 | #6723 |
| 2026-12-24 | Map classification | A name match is not membership: the buoyancy tension factor matched an on-bottom stability pattern but is a tension-factor lookup. [docs/registry/implementation-map.yaml:L58456-L58461] (main 0b9b2b7d6) | Section 9 implementation-map inventory now counts 12 rows | #6725 |

## 8. Maintainer

Required producing role: module contributor. Required family review: engineering calculations quality manager on a different provider. Proposed deputy: riser and mooring quality manager for downstream consumer obligations. Classification disagreements about further implementations are resolved by the family quality manager; merge clearance remains with the maintainer. Escalate a check unresolved after two attempts, ambiguous clauses, missing or contradictory inputs, and proposed tolerance/edition changes to the family quality manager; cross-family conflicts and rights, budget or outward-contact decisions go to the maintainer (Module agent lifecycle, revision 0, section 4, Escalation).

UNVERIFIED: a named deputy assignment and a prior clearance record are not established by the module's registry entry; #6726. [docs/registry/module-routing.yaml:L484-L489]

## 9. Dependencies

| Dependency / consumer | Relationship, text-only inspection |
|---|---|
| `data/riser_database` | Five CSV tables and manifest digests; 129 total records from 27 + 5 + 3 + 84 + 10. [data/riser_database/manifest.yaml:L5-L25] |
| `scripts/riser_database` | Externalized source specification, deterministic CSV generation and manifest writer. [scripts/riser_database/build_tables.py:L162-L212] |
| `citations.schema`, `citations.resolver`, generic standards wiki | Metadata validation and wiki resolution; fixture pages test the metadata contract. [src/digitalmodel/riser_database/getters.py:L135-L141] [src/digitalmodel/riser_database/getters.py:L279-L307] [tests/riser_database/test_citations.py:L27-L30] |
| `fatigue.sn_curves`, `riser_fatigue` | Material-row vocabulary is reconciled against the actual curve loader; getter-default parity is tested. [tests/riser_database/test_material_refs.py:L22-L55] |
| `drilling_riser.stackup`, `drilling_riser.envelope` | Weight/buoyancy getter consumers and envelope-criteria consumers named by the getters and docs. [src/digitalmodel/riser_database/getters.py:L172-L205] [src/digitalmodel/riser_database/getters.py:L222-L230] [docs/riser_database.md:L202-L216] |
| `orcaflex.code_check_engine` | Both package mentions are default-parity references, at getter lines 105 and 229, not solver-interface imports. [src/digitalmodel/riser_database/getters.py:L103-L106] [src/digitalmodel/riser_database/getters.py:L225-L243] |
| OrcaFlex references in module documentation | Citation-surface follow-up; downstream code-check and weather-window references; synthetic dynamic-tier stub and future licensed replacement. [docs/riser_database.md:L105-L110] [docs/riser_database.md:L202-L216] [docs/riser_database.md:L237-L268] |
| Private stack-up registry | Handle reconciliation and provenance tests need external reference data. The private data repository was not read when this pack was written, but the 83/0-skip totals in section 10 can only arise when those files were present; no revision or digest of them was recorded. Since #6726, each run of `tests/riser_database` that reads a private file writes the SHA-256 of every such file and the git revision of its checkout to `reports/riser_database/private-reads.json`. [tests/riser_database/conftest.py:L1-L15] (main 13d91af31) [tests/riser_database/test_stackup_rig.py:L237-L260] [tests/riser_database/test_provenance_tripwire.py:L241-L284] |


### Consuming-model obligations (outside package EC acceptance)

These proposed checks remain NOT_RUN; no target model or licensed solver output is supplied. They do not change the package EC gate results.

| Consumer check | Proposed route | Numeric criterion and unit | Evidence / status |
|---|---|---|---|
| Consumer load | Proposed consuming-model check: retain chosen `RiserDatabase.config` key and table digests; load the resulting model in its declared target OrcaFlex version through `LoadData` | Load errors 0, load warnings 0, referenced database keys absent 0 (counts) | NOT_RUN; no package model writer or existing detection check; #6726; consuming-model G1. [src/digitalmodel/riser_database/loader.py:L267-L289] |
| Consumer statics | Proposed consumer hand calculation: compare low-load top tension and angle to the consuming model, then check offsets | Tension difference ≤5.0 %; angle difference ≤1.0 degree; ≥6 offset steps; unconverged cases 0 | NOT_RUN; no package equilibrium solver or existing detection check; #6726; consuming-model G2. AQG r0, section 6, statics QA. |
| Consumer dynamics | Proposed consumer transient check with table-root digest, selected keys and getter criteria recorded | Stop time 1.0 s; nonfinite outputs 0; warnings 0; tension departure from statics ≤25.0 % | NOT_RUN; no package dynamics runner or existing detection check; #6726; consuming-model G3. AQG r0, section 7, short dynamics. |

### Implementation-map inventory and follow-up

The implementation map is read at the pack code pin; its data revision is the one recorded in the header. [docs/registry/implementation-map.yaml:L1-L6]

In-package implementation inventory: **12 rows in one family**, `riser-database-tables-and-lookups` (#6725): `_load_table` and its `RiserDatabase.load` delegate; `_riser_input_row` and `_pipe_row` in the external generator; seven cited factor lookups including `get_dnv_safety_class_factor`; and `get_amjig_envelope_criteria`. The file-level `loader.py` rejection for two other families stands, and the `get_buoyancy_tension_factor` name match under `dnv-rp-e305-on-bottom-stability` is now a rejected candidate with an API RP 16Q tension-factor reason. [docs/registry/implementation-map.yaml:L27705-L27841] (main 0b9b2b7d6) [docs/registry/implementation-map.yaml:L58456-L58461] (main 0b9b2b7d6)

Counted families: 1; counted-family grep: `git grep -n 'riser-database-tables-and-lookups' -- docs/registry`. The family's coverage is `partial`: its scope lists four source files, and name reconciliation does not establish map completeness. The family-selection audit uses `yaml.safe_load`, iterates `families` in file order, counts each `implementations[].path` with the package prefix, and sorts by descending count with map order as the tie-breaker; the two generator rows lie outside the package prefix and are not counted.

The whole-tracked-repository follow-up search, including hidden tracked files and `scripts/`, uses `git grep -n -E 'class RiserDatabase|def _opt_float|def get_riser_dff|def get_riser_scf|def get_tension_weight_factor|def get_buoyancy_tension_factor|def get_von_mises_design_factor|def get_flexjoint_angle_limit|def get_amjig_envelope_criteria|def riser_citations|def _riser_input_row|def _pipe_row' 1dba289c5dc1bc8dc82d72e4bfe02f8dcfc22c23 -- '*.py'`; the loader/getters and external table generator are the corresponding source definitions, the additional `_opt_float` definitions in `foam_system`, `vessel_stability_screening` and `field_development` are generic numeric adapters, not independent riser factor implementations. [src/digitalmodel/foam_system/workflow.py:L429-L431] [src/digitalmodel/vessel_stability_screening/workflow.py:L989-L991] [src/digitalmodel/field_development/benchmarks.py:L572-L579] [src/digitalmodel/riser_database/loader.py:L49-L57] [src/digitalmodel/riser_database/loader.py:L217-L263] [src/digitalmodel/riser_database/getters.py:L122-L276] [src/digitalmodel/riser_database/getters.py:L310-L395] [scripts/riser_database/build_tables.py:L98-L145]

Map follow-up (#6725): closed by the family above, which maps bounded table integrity/loading, unit-aware catalogue extraction, citation-emitting factor lookup and wiki-side category criteria lookup. The external generator also remains listed under the map's `effective-tension-riser-stack-up` and `sn-curves-and-miner-damage` families. Membership does not check factor values or clause text against the licensed standards. [src/digitalmodel/riser_database/loader.py:L209-L242] (main 0b9b2b7d6) [src/digitalmodel/riser_database/getters.py:L134-L396] (main 0b9b2b7d6)

## 10. Coverage and open items

Read scope: `__init__.py`, `loader.py`, `getters.py`; all nine `tests/riser_database/test_*.py` files; generator, seed specification, five public CSVs and manifest; matching consumer-test references and routing documents. [src/digitalmodel/riser_database/__init__.py:L8-L48] [src/digitalmodel/riser_database/loader.py:L162-L168] [data/riser_database/manifest.yaml:L1-L25]

Documentation discovery (`rg -l 'riser_database|riser.database' docs`, before this pack): `docs/riser_database.md`; `docs/maps/digitalmodel-operator-map.md`; `docs/registry/module-routing.yaml`; `docs/registry/implementation-map.yaml`; `docs/plans/2026-07-08-issue-1470-registry-batch-coverage.md`; `docs/plans/2026-08-04-issue-1961-protected-identifier-scanner.md`; `docs/plans/2026-08-05-issue-1970-artifact-generation-commit.md`; `docs/domains/data/DATA_REORGANIZATION_PLAN.md`; `docs/domains/project-docs/RISER_PHASE1_SUMMARY.md`. Matching passages are discovery context, not validation evidence; documentation reconciliation is #6724.

Tests listed: `test_loader.py`, `test_schema.py`, `test_crosswalk.py`, `test_material_refs.py`, `test_citations.py`, `test_leak_gate.py`, `test_provenance_tripwire.py`, `test_stackup_rig.py`, `test_code_editions.py`, all under `tests/riser_database/`; results are recorded below and section 4 selects six regression cases. [tests/riser_database/test_loader.py:L54-L185] [tests/riser_database/test_schema.py:L62-L132] [tests/riser_database/test_citations.py:L98-L281]

The totals in this paragraph are withdrawn as qualification evidence: zero skips means the private reference files were present, and their revision or digest was not recorded, so the result cannot be reproduced (#6726). A public checkout of `main` at `d35645322` on 2026-12-24 gives **241 passed, 0 failed, 11 skipped** for `tests/riser_database` (the skips are the private-reference cases); RDB-08 and RDB-11 are the public checks. At the code pin, the offline module suite records **83 run, 83 passed, 0 failed, 0 skipped, 0 NOT_RUN**. The combined module, consumer and contracts-domain command records **1,176 passed, 0 failed, 61 skipped** (1,236 collected items plus one module-level skip). The AFTER suite records **1,177 passed, 0 failed, 61 skipped**; all 1,176 BASE passing node IDs are retained, and the only added pass checks this pack's section-4 node IDs. The module subset remains **83 run, 83 passed, 0 failed, 0 skipped, 0 NOT_RUN**. [tests/riser_database/test_loader.py:L54-L185] [tests/riser_database/test_citations.py:L98-L281]

The command form is `PYTHONPATH=src uv run --no-sources --extra test python -m pytest <module, consumer and contracts-domain paths> -q -rA -p no:cacheprovider --basetemp=<scratch>`; the prescribed absolute executable was used, with unchanged repository addopts, one worker and the same project environment. The initial provisioning launch returned exit 141 after installing dependencies and supplied no pytest session; the completed BASE command above supplies the recorded results.


The 2026-10-17 RDB-09 rerun at the code pin returned **1 passed, 0 failed, 0 skipped** using Python 3.12.13 / pytest 8.4.2 and the existing node named above. The initial checkout-byte run failed before lookup because CRLF conversion changed the CSV fingerprints. Restoring the six table/manifest files in a disposable test copy to their exact code-pin Git blobs, without changing source, tests or manifest values, restored digest equality and the test passed. Preserve Git-exact table bytes when reproducing this check. Arguments: `tests/riser_database/test_loader.py::test_config_row_pipe_filename_derivation -q -p no:cacheprovider -p pytest_asyncio.plugin --basetemp=<scratch>`; plugin autoload was disabled and licensed-interface module entries were blocked before collection. The broader BASE/AFTER counts above are retained prior evidence, not a fresh full-suite run. [src/digitalmodel/riser_database/loader.py:L183-L194] [tests/riser_database/test_loader.py:L78-L85]

The 61 baseline skips comprise one unimplemented migration module, one unavailable catenary compatibility import and 59 obsolete layout/compatibility tests associated with #949; they are outside this package. [tests/test_apistd2rd_migration.py:L18-L26] [tests/compat/test_group_compat.py:L108-L119] [tests/test_module_reorganization.py:L1-L20] [tests/test_restructure_compat.py:L15-L30]

| Open item | Disposition / responsible review | Issue |
|---|---|---|
| S01 configured-wiki fail-open | Maintainer correction; current code confirms the existing incident (at the pin; fixed in code on main, see S01 above) | #2166 |
| Unverified elevation datum and sign (S35, finite only) and flattening loss (S21); S03, S04, S12–S20, S22–S27, S29–S34, S36 and S37 are resolved in code | Maintainer validation work | #6723 |
| API RP 16Q placeholder crosswalk, historical docs and standards-basis uncertainty | Maintainer metadata/documentation reconciliation; licensed clause text remains unchecked | #6724 |
| No independent response-analysis benchmark, target model/version or consuming-model G1–G3/G5 signed evidence | Riser/mooring consumer review; section-9 consumer checks remain NOT_RUN; package G1/G2 evidence is separate | #6726 |
| Deputy assignment and prior clearance (section 8) | Maintainer assignment and second-provider clearance | #6726 |
| Private-reference reproducibility | Each in-context run now records the SHA-256 and checkout revision of every private file it reads; no in-context run with such a record has yet been made, so the withdrawn 83/0-skip totals are not replaced. [tests/riser_database/conftest.py:L53-L168] (main 13d91af31) [tests/riser_database/test_private_read_record.py:L1-L5] (main 13d91af31) | #6726 |
| New OrcaFlex riser citation surface remains outside this package | Existing extension issue; not treated as an implemented getter | #1247 |

No client-derived value, private sidecar or solver result is introduced by this pack; the public-only table and reference boundary follows the loader schemas and the reference-table no-value test. [src/digitalmodel/riser_database/loader.py:L60-L141] [tests/riser_database/test_schema.py:L112-L132]
