# Edition labels: what was checked (#1588)

Audit of 20 Dec 2026, issue #1588 and the same fault elsewhere in `src/`.
A label shall name only an edition that the values were checked against.

## Answer

Thirteen labels named an edition that the values were not checked against. All
thirteen are corrected. No number changed: no constant, factor, table value or
calculated result moved; only edition labels, table IDs that follow the
labelled edition, docstrings and citation records changed.

| No. | File | Named | Checked | Correction |
|---|---|---|---|---|
| 1 | `fatigue/sn_curves.py` (module title) | DNV-RP-C203 (2021) | 2011 | names 2011; 2021 not checked |
| 2 | `fatigue/sn_library.py` (42 S-N records: `standard_edition`, notes, docstrings) | 2021, free corrosion Table 2-4 | 2011 | records name 2011 and Table 2-3; each note says the 2021 edition was not checked |
| 3 | `fatigue/sn_library_api.py` (references) | 2021 | 2011 | names October 2011 |
| 4 | `fatigue/assessment_export.py` (report standard label and basis) | 2021 | 2011 | names 2011; 2021 not checked |
| 5 | `fatigue/fatigue_reporting.py` (default report standard) | 2021 | 2011 | names 2011; 2021 not checked |
| 6 | `structural/fatigue/design_code_report.py` (references) | 2021, Table 2-4 | 2011 | names 2011, Table 2-3 |
| 7 | `fatigue/environmental_correction.py` (seawater reference, free-corrosion table) | 2021, Table 2-4 | 2011 | names 2011, Table 2-3 |
| 8 | `fatigue/spectral_fatigue.py` (`dirlik_damage` S-N example, curve D) | 2021 | 2011 | names October 2011 |
| 9 | `wall_thickness_codes/dnv_st_f101.py`, `edition=2021` | DNV-ST-F101 (2021) | DNV-OS-F101 (2013) | key kept; warns; result labelled DNV-OS-F101 (2013) |
| 10 | `wall_thickness_codes/dnv_st_f101.py`, `edition=2007` | DNV-OS-F101 (2007) | DNV-OS-F101 (2013) | key kept; warns that it is the row for other limit states of the 2013 table; result labelled DNV-OS-F101 (2013) |
| 11 | `codes.py`, `DNV_ST_F101` | DNV-ST-F101 (2021) | DNV-OS-F101 (2013) | name kept; reads DNV-OS-F101 (2013) |
| 12 | `structural/analysis/wall_thickness.py` (module docstring, `code_reference` example) | DNV-ST-F101 (2021) | DNV-OS-F101 (2013) | names October 2013 |
| 13 | `subsea/pipeline/pipeline_pressure.py` (design-constant header) | DNV-ST-F101 (2021) | DNV-OS-F101 (2013) | names October 2013 |

Table 1. Labels corrected; paths are under `src/digitalmodel/`.

The same S-N mislabel stood in two non-`src` texts, corrected with them: the
`dirlik_damage` row of `tests/contracts/mcp_candidate_functions.yaml` and the
docstring of `tests/fatigue/test_dirlik_damage_5061.py`.

## Case (a): DNV-RP-C203 S-N values

`fatigue/c203_sn_tables.py` records that the S-N parameters were checked
against DNV-RP-C203 (October 2011) Tables 2-1 to 2-3 (#2165), and
`tests/fatigue/test_c203_sn_values.py` asserts them. No record in the
repository checks them against the 2016, 2019, 2021 or 2024 editions.
The results named 2021 through `c203_editions.DNV_RP_C203_IMPLEMENTED_EDITION`.
They now name `DNV_RP_C203_RESULT_EDITION`, which is the verified edition.
`DNV_RP_C203_IMPLEMENTED_EDITION` keeps its name and value for existing callers
and is documented as the table-numbering layout recorded under #2161.

Not changed, because no edition has evidence for them: the method references
(hot-spot extrapolation, multiaxial, SCF appendices, zone factors, frequency
domain), the weld classification rules (Appendix A) and the riser SCF getter.
Their rows read "edition not established". The hot-spot module is the
exception: its test cites the 2021 Section 4.3 equations.

## Case (b): DNV-ST-F101 pressure factors

The desk reading stated that the factors labelled 2021 already stand in the
October 2013 text of DNV-OS-F101, and that the set labelled 2007 is the row for
the other limit states of the same table.

Confirmed from the repository:

- `structural/analysis/wall_thickness.py`, `DesignFactors`, cites DNV-OS-F101
  (October 2013) Table 5-3 for both rows: the pressure-containment row (the set
  labelled 2021) and the row "Other" (the set labelled 2007), and applies the
  latter to collapse and propagation buckling.
- `tests/structural/analysis/wall_thickness_codes/test_low_class_system_pressure_test.py`
  computes the pressure-containment limits with the 2021-labelled set and cites
  DNV-OS-F101 (October 2013) Table 5-3 note 2.
- `tests/subsea/pipeline/test_pipeline_pressure.py` cites the 2013 Tables 5-2
  and 5-3 for the material and medium safety-class factors.
- `test_collapse_code_values_5141.py` cites the 2013 Sec. 5 collapse equations.
- In `DnvStF101Strategy` the `gamma_SC` of `EDITION_FACTORS` is not used by any
  check; each check takes its factor from `DesignFactors`. The edition key
  therefore changed only the label, never a result: 2007 and 2021 gave the same
  numbers (`tests/test_wall_thickness_dnv_editions.py`).

Not confirmed: the text of the 2013 edition itself and of the 2007, 2010, 2017
and 2021 editions is not in the repository. Whether the 2021 edition keeps the
same factors is not established; whether a 2007 edition had a different
pressure-containment row is not established. The 2007 key is therefore
described as the 2013 row for other limit states, which is what its numbers
are, and not as a statement about the 2007 edition.

## Guard and record

`src/digitalmodel/citations/edition_evidence.yaml` records each checked
edition, what was checked and where (two records). The test
`tests/structural/test_edition_evidence.py` fails if a corrected result names an
edition that has no record.

| Record | Standard | Edition | Evidence |
|---|---|---|---|
| `dnv-rp-c203-2011-sn-tables` | DNV-RP-C203 | 2011 | #2165, `fatigue/c203_sn_tables.py`, `tests/fatigue/test_c203_sn_values.py` |
| `dnv-os-f101-2013-table-5-3` | DNV-OS-F101 / DNV-ST-F101 | 2013 | the three test files named under case (b) |

Table 2. Edition evidence records.

## Open items

- `mooring_fatigue/curves.py` names DNVGL-OS-E301 (July 2018). All four curves
  are asserted equal to the October 2008 Table F1; the 2018 label has a
  secondary quotation for one curve only. Not changed; an owner decision is
  needed on which edition the record names.
- `subsea/riser/riser_case_screening.py` and `wall_thickness_codes/dnv_st_f201.py`
  name DNV-ST-F201 (2021); the combined-loading clause they cite is the 2010
  DNV-OS-F201 one and the F201 pressure factors have no record. A follow-up is
  recommended.
- The other `CodeReference` editions in `codes.py` have no record in the
  repository; their rows read "edition not established".

## Method

`scripts/audits/edition_labels.py` lists every edition year that follows a DNV,
API, ISO, BS, ABS, NORSOK or EN designation in `src/` (Python, Markdown, YAML,
JSON, INI, SQL, HTML), including structured labels such as
`CodeReference("DNV-ST-F101", "2021")` and `"edition": "2018-07"` on the next
line. For each file, standard and year it looks for:

- a record in `edition_evidence.yaml`;
- a test that imports or names the module and names the same standard and year
  in a clause with a checking verb or a table, equation or section locator;
- a line of the same file that names the standard and year with a checking
  verb.

A clause that says an edition was not checked, verified, established or held
counts for nothing. A bare citation template or docstring label is a label,
not evidence. Pull requests are not searched. The screen misses labels whose
designation and year are far apart, and it can count a test that names an
edition for a different value; rows read by hand are marked "reviewed" and
listed in `scripts/audits/edition_labels_reviewed.yaml`. Unreviewed rows carry
the screen's result only. The "edition with evidence" column shows the
edition the screen or the review found evidence for; "none" means no edition.

Rebuild: `python scripts/audits/edition_labels.py --update-doc docs/audits/edition-labels-2026-12-20.md`.

## Inventory

<!-- edition-labels:begin (generated by scripts/audits/edition_labels.py) -->

424 rows: 30 reviewed, 67 evidence for named edition, 327 edition not established.

| File | Standard | Edition named | Edition with evidence | Result |
|---|---|---|---|---|
| `src/digitalmodel/ansys/fatigue_postprocessor.py:85,167` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/ansys/test_fatigue_postprocessor.py; test: tests/ansys/test_fatigue_thickness_by_class.py) |
| `src/digitalmodel/asset_integrity/api579_coverage.py:77` | API 579-1 | 2021 | none | edition not established |
| `src/digitalmodel/asset_integrity/applicability.py:42` | DNV-RP-F101 | 2010 | none | edition not established |
| `src/digitalmodel/asset_integrity/assessment/crack_fad.py:7,21,59,70,72,108` | BS 7910 | 2013 | 2013 | evidence for named edition (test: tests/asset_integrity/test_crack_fad.py) |
| `src/digitalmodel/asset_integrity/assessment/fe_crack_screen.py:4` | BS 7910 | 2013 | none | edition not established |
| `src/digitalmodel/asset_integrity/assessment/level2_engine.py:26` | API 579-1 | 2021 | none | edition not established |
| `src/digitalmodel/asset_integrity/common/BS7910_critical_flaw_limits.py:1,187,238` | BS 7910 | 2013 | none | edition not established |
| `src/digitalmodel/asset_integrity/common/docs/agent-pack.md:72` | API 579 | 2016 | none | edition not established |
| `src/digitalmodel/asset_integrity/common/docs/agent-pack.md:21,63,64,65,243,244...` | BS 7910 | 2013 | none | edition not established |
| `src/digitalmodel/asset_integrity/common/fad.py:3,25` | BS 7910 | 2013 | 2013 | evidence for named edition (test: tests/asset_integrity/test_crack_fad.py) |
| `src/digitalmodel/asset_integrity/common/fracture_mechanics_components.py:7,28,32` | BS 7910 | 2013 | none | edition not established |
| `src/digitalmodel/asset_integrity/custom/MaterialProperties.py:120` | DNV-OS/ST-F101 | 2013 | none | edition not established |
| `src/digitalmodel/asset_integrity/data/ffs_offering_catalog.yml:112` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/asset_integrity/data/ffs_offering_catalog.yml:56,96` | BS 7910 | 2013 | none | edition not established |
| `src/digitalmodel/asset_integrity/dnv_rp_f101.py:57,97,104,111,117,313...` | DNV-RP-F101 | 2010 | 2010 | evidence for named edition (test: tests/asset_integrity/test_dnv_rp_f101.py; test: tests/asset_integrity/test_ffs_published_examples.py) |
| `src/digitalmodel/asset_integrity/dnv_rp_f101.py:50,119` | DNV-RP-F101 | 2015 | 2015 | evidence for named edition (comment: line 119) |
| `src/digitalmodel/asset_integrity/docs/agent-pack.md:92` | BS 7910 | 2013 | none | edition not established |
| `src/digitalmodel/asset_integrity/ffs_acceptance_curves.py:62` | DNV-RP-F101 | 2010 | none | edition not established |
| `src/digitalmodel/asset_integrity/ffs_lookup.py:166` | DNV-RP-F101 | 2010 | none | edition not established |
| `src/digitalmodel/asset_integrity/riser_joint_ffs.py:12` | BS 7910 | 2013 | none | edition not established |
| `src/digitalmodel/asset_integrity/safety_case/mah_register.py:11` | ISO 17776 | 2016 | none | edition not established |
| `src/digitalmodel/base_configs/modules/installation_pamphlet/installation_pamphlet.yml:26` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/base_configs/modules/synthetic_rope_mooring_fatigue/synthetic_rope_mooring_fatigue.yml:5` | DNV-OS/ST-E301 | 2010 | none | edition not established |
| `src/digitalmodel/base_configs/modules/wind_energy/fixed_bottom_reference.yml:168` | API 2GEO | 2011 | none | edition not established |
| `src/digitalmodel/base_configs/modules/wind_energy/fixed_bottom_reference.yml:167` | DNV-OS/ST-J101 | 2007 | none | edition not established |
| `src/digitalmodel/bha_database/iso_table14.py:1,74,99,142` | ISO 10424-1 | 2004 | 2004 | evidence for named edition (test: tests/bha_database/test_table14_audit.py) |
| `src/digitalmodel/cathodic_protection/README.md:129` | DNV-RP-F103 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/_edition.py:30` | DNV-RP-B401 | 2005 | 2005 | reviewed: edition selector: the 2005/2010 keys use the 2005-with-2008-amendments datasets checked in tests/cathodic_protection/test_b401_tables.py (fixture CSVs, PROVENANCE.md); 2005 and 2010 share those tables. (test: tests/cathodic_protection/test_b401_tables.py) |
| `src/digitalmodel/cathodic_protection/_edition.py:31` | DNV-RP-B401 | 2010 | 2010 | reviewed: edition selector; tables checked against the 2010 fixture datasets in tests/cathodic_protection/test_b401_tables.py. (test: tests/cathodic_protection/test_b401_tables.py) |
| `src/digitalmodel/cathodic_protection/_edition.py:32` | DNV-RP-B401 | 2017 | 2017 | evidence for named edition (test: tests/cathodic_protection/test_b401_tables.py) |
| `src/digitalmodel/cathodic_protection/_edition.py:33,131,135` | DNV-RP-B401 | 2021 | 2021 | evidence for named edition (test: tests/cathodic_protection/test_b401_tables.py) |
| `src/digitalmodel/cathodic_protection/_edition.py:81` | DNV-RP-F103 | 2010 | 2010 | reviewed: edition selector; per-edition tables checked in tests/cathodic_protection/test_f103_tables.py and test_dnv_rp_f103.py. (test: tests/cathodic_protection/test_edition_crosswalk.py; test: tests/cathodic_protection/test_f103_tables.py) |
| `src/digitalmodel/cathodic_protection/_edition.py:179` | DNV-RP-F103 | 2016 | 2019 | reviewed: already scoped: edition '2016' warns that the July 2016 print is not on file and runs the September 2019 republication. (test: tests/cathodic_protection/test_edition_crosswalk.py; test: tests/cathodic_protection/test_f103_tables.py) |
| `src/digitalmodel/cathodic_protection/_edition.py:82,160,170` | DNV-RP-F103 | 2019 | 2019 | evidence for named edition (test: tests/cathodic_protection/test_edition_crosswalk.py; test: tests/cathodic_protection/test_f103_tables.py) |
| `src/digitalmodel/cathodic_protection/_evidence.py:8` | EN 50162 | 2004 | none | edition not established |
| `src/digitalmodel/cathodic_protection/_provisional.py:150` | ISO 18086 | 2019 | none | edition not established |
| `src/digitalmodel/cathodic_protection/abs_ships.py:1,220,247` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/cathodic_protection/abs_ships_layout.py:139` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/cathodic_protection/abs_ships_result.py:117` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/cathodic_protection/abs_ships_tables.py:1,15` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/cathodic_protection/anode_depletion.py:16` | DNV-RP-B401 | 2017 | 2021 | reviewed: edition not established for this module (reference list; no test checks its clauses against any edition). (test: tests/cathodic_protection/test_report_adapters.py) |
| `src/digitalmodel/cathodic_protection/anode_depletion.py:17` | ISO 15589-2 | 2004 | none | edition not established |
| `src/digitalmodel/cathodic_protection/anode_sizing.py:476,478,481,523,567,638...` | DNV-RP-B401 | 2010 | 2010 | evidence for named edition (test: tests/contracts/mcp_ported_functions.yaml) |
| `src/digitalmodel/cathodic_protection/b401_anode_families.py:130` | DNV-RP-B401 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/b401_tables.py:16` | DNV-RP-B401 | 2010 | 2010 | evidence for named edition (test: tests/contracts/mcp_ported_functions.yaml) |
| `src/digitalmodel/cathodic_protection/b401_tables.py:21` | DNV-RP-B401 | 2017 | 2017 | evidence for named edition (test: tests/cathodic_protection/test_b401_tables.py; test: tests/fixtures/test_vectors/cathodic_protection/datasets/PROVENANCE.md) |
| `src/digitalmodel/cathodic_protection/b401_tables.py:26,762` | DNV-RP-B401 | 2021 | 2021 | evidence for named edition (test: tests/cathodic_protection/test_b401_tables.py) |
| `src/digitalmodel/cathodic_protection/b401_tables.py:372` | DNV-RP-F103 | 2019 | 2019 | evidence for named edition (test: tests/cathodic_protection/test_edition_crosswalk.py; test: tests/cathodic_protection/test_f103_tables.py) |
| `src/digitalmodel/cathodic_protection/coating.py:207` | DNV-RP-F103 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/coating.py:29` | DNV-RP-F106 | 2003 | none | edition not established |
| `src/digitalmodel/cathodic_protection/corrosion_rate.py:14` | NORSOK M-506 | 2005 | none | edition not established |
| `src/digitalmodel/cathodic_protection/cp_monitoring.py:11` | DNV-RP-B401 | 2017 | none | edition not established |
| `src/digitalmodel/cathodic_protection/cp_monitoring.py:12` | ISO 13174 | 2012 | none | edition not established |
| `src/digitalmodel/cathodic_protection/cp_reporting.py:14` | API 1632 | 1996 | none | edition not established |
| `src/digitalmodel/cathodic_protection/cp_reporting.py:13` | DNV-RP-B401 | 2017 | 2021 | reviewed: edition not established (reference list; documentation clause only). (test: tests/cathodic_protection/test_report_adapters.py) |
| `src/digitalmodel/cathodic_protection/dnv_rp_b401.py:91` | DNV-RP-F103 | 2019 | 2019 | evidence for named edition (test: tests/cathodic_protection/test_dnv_rp_f103.py) |
| `src/digitalmodel/cathodic_protection/dnv_rp_f103.py:269` | DNV-RP-B401 | 2010 | 2010 | evidence for named edition (test: tests/cathodic_protection/test_dnv_rp_f103.py; test: tests/cathodic_protection/test_engine_adapter.py) |
| `src/digitalmodel/cathodic_protection/dnv_rp_f106.py:4` | DNV-RP-F106 | 2003 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:31,33,99,114,188,189...` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:32,190` | ABS | 2018 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:48` | API 1632 | 1996 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:180,181` | DNV-RP-B401 | 2005 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:44` | DNV-RP-B401 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:45,47,48,176,177,179` | DNV-RP-B401 | 2017 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:178` | DNV-RP-B401 | 2021 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:28,44,174,186,187,480` | DNV-RP-F103 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:175` | DNV-RP-F103 | 2016 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:44,49` | DNV-RP-F106 | 2003 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:41,591` | ISO 12473 | 2006 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:42,153,155,156,157,158...` | ISO 15589-1 | 2015 | none | edition not established |
| `src/digitalmodel/cathodic_protection/docs/agent-pack.md:45,115,154,196,197,595` | ISO 15589-2 | 2004 | none | edition not established |
| `src/digitalmodel/cathodic_protection/engine_adapter.py:1476,1481` | ABS | 2018 | none | edition not established |
| `src/digitalmodel/cathodic_protection/engine_adapter.py:660` | DNV-RP-B401 | 2010 | 2010 | evidence for named edition (test: tests/cathodic_protection/test_engine_adapter.py) |
| `src/digitalmodel/cathodic_protection/engine_adapter.py:1025` | DNV-RP-F102 | 2011 | none | edition not established |
| `src/digitalmodel/cathodic_protection/engine_adapter.py:38,63,153,154,1040,1501...` | DNV-RP-F103 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/f103_tables.py:107,615,1104,1158,1175,1253...` | DNV-RP-B401 | 2010 | 2010 | evidence for named edition (test: tests/cathodic_protection/test_dnv_rp_f103.py) |
| `src/digitalmodel/cathodic_protection/f103_tables.py:24` | DNV-RP-B401 | 2021 | 2021 | reviewed: comparison statement (F103 Table 6-3 equal to B401 2021 Table 8-6); the B401 2021 tables are fixture-checked in tests/cathodic_protection/test_b401_tables.py. (test: tests/cathodic_protection/test_dnv_rp_f103.py) |
| `src/digitalmodel/cathodic_protection/f103_tables.py:27,207,451,915,952,1036...` | DNV-RP-F102 | 2011 | none | edition not established |
| `src/digitalmodel/cathodic_protection/f103_tables.py:11,902,914,1103,1158` | DNV-RP-F103 | 2010 | 2010 | evidence for named edition (comment: line 10; test: tests/cathodic_protection/test_dnv_rp_f103.py) |
| `src/digitalmodel/cathodic_protection/f103_tables.py:21,108,607,616,836,901...` | DNV-RP-F103 | 2019 | 2019 | evidence for named edition (test: tests/cathodic_protection/test_dnv_rp_f103.py; test: tests/cathodic_protection/test_edition_crosswalk.py ...) |
| `src/digitalmodel/cathodic_protection/marine_structure_cp.py:150` | DNV-RP-B401 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/marine_structure_cp.py:27` | ISO 12473 | 2006 | none | edition not established |
| `src/digitalmodel/cathodic_protection/pipeline_anode_bank.py:98` | DNV-RP-B401 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/pipeline_cp.py:11` | ISO 15589-1 | 2015 | none | edition not established |
| `src/digitalmodel/cathodic_protection/report_adapters.py:155,156` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/cathodic_protection/report_adapters.py:299` | DNV-RP-B401 | 2017 | 2021 | reviewed: edition not established for this label; the adapter tests check the 2021 route. (test: tests/cathodic_protection/test_report_adapters.py) |
| `src/digitalmodel/cathodic_protection/report_adapters.py:299` | DNV-RP-F103 | 2019 | none | edition not established |
| `src/digitalmodel/cathodic_protection/stray_current.py:89` | DNV-RP-F103 | 2010 | none | edition not established |
| `src/digitalmodel/cathodic_protection/stray_current.py:93` | EN 50162 | 2004 | none | edition not established |
| `src/digitalmodel/cathodic_protection/stray_current.py:94` | ISO 18086 | 2019 | none | edition not established |
| `src/digitalmodel/citations/registry.py:65,92,146,38` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/citations/registry.py:68` | DNV-OS/ST-E301 | 2021 | none | edition not established |
| `src/digitalmodel/code_checks/dnv_os_f101.py:21` | DNV-OS/ST-F101 | 2013 | none | edition not established |
| `src/digitalmodel/code_checks/docs/agent-pack.md:75,76,77` | DNV-OS/ST-F101 | 2013 | none | edition not established |
| `src/digitalmodel/code_checks/docs/agent-pack.md:82` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/code_checks/storage_tanks/ifrt.py:403,429,492` | API 2000 | 2014 | none | edition not established |
| `src/digitalmodel/codes.py:71` | API 1111 | 2015 | none | edition not established |
| `src/digitalmodel/codes.py:102` | API 11B | 2018 | none | edition not established |
| `src/digitalmodel/codes.py:74,75` | API 2RD | 2013 | none | edition not established |
| `src/digitalmodel/codes.py:98` | API 5CT | 2018 | none | edition not established |
| `src/digitalmodel/codes.py:55` | BS 7910 | 2019 | none | edition not established |
| `src/digitalmodel/codes.py:79` | DNV-OS/ST-F101 | 2013 | 2013 | evidence for named edition (record: dnv-os-f101-2013-table-5-3) |
| `src/digitalmodel/codes.py:76` | DNV-OS/ST-F201 | 2021 | none | edition not established |
| `src/digitalmodel/codes.py:63` | DNV-RP-C201 | 2010 | none | edition not established |
| `src/digitalmodel/codes.py:47` | DNV-RP-F101 | 2021 | none | edition not established |
| `src/digitalmodel/codes.py:93` | EN 10025-2 | 2019 | none | edition not established |
| `src/digitalmodel/codes.py:65` | EN 1993-1-1 | 2005 | none | edition not established |
| `src/digitalmodel/codes.py:82` | ISO 13623 | 2017 | none | edition not established |
| `src/digitalmodel/codes.py:90` | ISO 3183 | 2018 | none | edition not established |
| `src/digitalmodel/corrosion_allowance/data/corrosion_basis_register.yml:66` | DNV-OS/ST-F101 | 2013 | none | edition not established |
| `src/digitalmodel/data_systems/data/legacy/PostgresContainer/1.1.common_data.sql:8` | API 16Q | 1993 | none | edition not established |
| `src/digitalmodel/data_systems/data/legacy/PostgresContainer/1.1.common_data.sql:7` | API 5L | 2004 | none | edition not established |
| `src/digitalmodel/drilling_riser/assembly.py:194` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/drilling_riser/docs/agent-pack.md:75,76` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/drilling_riser/docs/agent-pack.md:97` | API 16Q | 1993 | none | edition not established |
| `src/digitalmodel/drilling_riser/generic_tension.py:3,17,48` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/drilling_riser/global_model/method_provenance.py:114` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/drilling_riser/operability_configs.yml:16` | API 16Q | 1993 | none | edition not established |
| `src/digitalmodel/drilling_riser/operations_envelope.py:23,202` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/drilling_riser/operations_events.py:12` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/drilling_riser/operations_generic.yml:27,39` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/drilling_riser/postprocess/pressure.py:3,11` | API 2RD | 2013 | none | edition not established |
| `src/digitalmodel/drilling_riser/postprocess/stress_range.py:1,37,46` | API 16Q | 1993 | none | edition not established |
| `src/digitalmodel/drilling_riser/stackup.py:13,14` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/fatigue/_scf_details.py:35` | DNV-RP-C203 | 2011 | none | edition not established |
| `src/digitalmodel/fatigue/_scf_details.py:68` | DNV-RP-C203 | 2021 | none | edition not established |
| `src/digitalmodel/fatigue/basis/wikis/bs-7608.md:9` | BS 7608 | 2014 | none | edition not established |
| `src/digitalmodel/fatigue/c203_sn_tables.py:5,41` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (comment: line 5; record: dnv-rp-c203-2011-sn-tables ...) |
| `src/digitalmodel/fatigue/crack_growth.py:12` | BS 7910 | 2019 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:106` | ABS | 2023 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:86,97` | API 2A-WSD | 2014 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:89,98` | BS 7608 | 2014 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:87` | BS 7910 | 2019 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:86` | DNV-RP-C203 | 2011 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:82,83,84,85,86,89...` | DNV-RP-C203 | 2021 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:104` | EN 13445-3 | 2021 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:100,100` | EN 1993-1-9 | 2005 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:82,107` | ISO 19902 | 2020 | none | edition not established |
| `src/digitalmodel/fatigue/docs/agent-pack.md:86,101` | NORSOK N-004 | 2013 | none | edition not established |
| `src/digitalmodel/fatigue/environmental_correction.py:22` | API 2A-WSD | 2014 | none | edition not established |
| `src/digitalmodel/fatigue/environmental_correction.py:19,21,134,178,193,207...` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/fatigue/test_environmental_correction.py) |
| `src/digitalmodel/fatigue/environmental_correction.py:104` | DNV-RP-C203 | 2021 | 2011 | reviewed: edition not established for zone_factor (Section 2.4.3, line 104): no record checks the zone factors against any edition. The free-corrosion label of this file now names 2011 (Table 2-3), the checked edition. (test: tests/fatigue/test_environmental_correction.py) |
| `src/digitalmodel/fatigue/environmental_correction.py:23` | NORSOK N-004 | 2013 | none | edition not established |
| `src/digitalmodel/fatigue/fatigue_reporting.py:18,111` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (comment: line 111; record: dnv-rp-c203-2011-sn-tables) |
| `src/digitalmodel/fatigue/fatigue_reporting.py:20` | NORSOK N-004 | 2013 | none | edition not established |
| `src/digitalmodel/fatigue/fatlas_benchmark.py:578` | DNV-RP-C203 | 2011 | none | edition not established |
| `src/digitalmodel/fatigue/hotspot_stress.py:6,22,114,152,333` | DNV-RP-C203 | 2021 | 2021 | reviewed: test names the edition: tests/fatigue/test_hotspot_stress.py cites Section 4.3 of the 2021 edition and asserts the extrapolation coefficients; the source text is not in the repository, so the check rests on the test author's reading. (test: tests/fatigue/test_hotspot_stress.py) |
| `src/digitalmodel/fatigue/multiaxial_fatigue.py:10,21,137` | DNV-RP-C203 | 2021 | none | edition not established |
| `src/digitalmodel/fatigue/scf_library.py:303,344,378` | DNV-RP-C203 | 2011 | none | edition not established |
| `src/digitalmodel/fatigue/scf_library.py:19,119,149,168,252` | DNV-RP-C203 | 2021 | none | edition not established |
| `src/digitalmodel/fatigue/scf_library.py:21` | ISO 19902 | 2020 | none | edition not established |
| `src/digitalmodel/fatigue/sn_curves.py:2,4` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (record: dnv-rp-c203-2011-sn-tables; test: tests/riser_fatigue/test_fail_closed.py) |
| `src/digitalmodel/fatigue/sn_library.py:47,861,879,891` | ABS | 2023 | none | edition not established |
| `src/digitalmodel/fatigue/sn_library.py:506` | API 2A | 2014 | none | edition not established |
| `src/digitalmodel/fatigue/sn_library.py:38,458,516` | API 2A-WSD | 2014 | 2014 | evidence for named edition (comment: line 37) |
| `src/digitalmodel/fatigue/sn_library.py:12,39,523,526,530,552...` | BS 7608 | 2014 | 2014 | evidence for named edition (test: tests/fatigue/test_bs7608_sn_values.py; test: tests/fatigue/test_sn_constants_4265.py ...) |
| `src/digitalmodel/fatigue/sn_library.py:8,36,353,1176` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (record: dnv-rp-c203-2011-sn-tables; test: tests/fatigue/test_c203_citations.py ...) |
| `src/digitalmodel/fatigue/sn_library.py:814` | EN 13445 | 2021 | none | edition not established |
| `src/digitalmodel/fatigue/sn_library.py:18,45,801,1184` | EN 13445-3 | 2021 | none | edition not established |
| `src/digitalmodel/fatigue/sn_library.py:41,671,1180` | EN 1993-1-9 | 2005 | none | edition not established |
| `src/digitalmodel/fatigue/sn_library.py:21,48,904,1187,935,949...` | ISO 19902 | 2020 | none | edition not established |
| `src/digitalmodel/fatigue/sn_library.py:15,42,700,1181,726` | NORSOK N-004 | 2013 | none | edition not established |
| `src/digitalmodel/fatigue/sn_library_api.py:24` | API 2A-WSD | 2014 | none | edition not established |
| `src/digitalmodel/fatigue/sn_library_api.py:23` | BS 7608 | 2014 | 2014 | evidence for named edition (test: tests/fatigue/test_bs7608_sn_values.py; test: tests/fatigue/test_sn_constants_4265.py) |
| `src/digitalmodel/fatigue/sn_library_api.py:21` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (record: dnv-rp-c203-2011-sn-tables; test: tests/fatigue/test_c203_sn_values.py) |
| `src/digitalmodel/fatigue/spectral_fatigue.py:339` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/contracts/mcp_candidate_functions.yaml; test: tests/fatigue/test_dirlik_damage_5061.py) |
| `src/digitalmodel/fatigue/spectral_fatigue.py:28,218` | DNV-RP-C203 | 2021 | 2011 | reviewed: edition not established for the frequency-domain method (Section 4.6, lines 28 and 218). The S-N example of the dirlik_damage docstring was relabelled 2011 (curve D values are the 2011-checked ones); the 2021 edition was not checked. (test: tests/contracts/mcp_candidate_functions.yaml; test: tests/fatigue/test_dirlik_damage_5061.py) |
| `src/digitalmodel/fatigue/weld_classification.py:10,20` | BS 7608 | 2014 | none | edition not established |
| `src/digitalmodel/fatigue/weld_classification.py:8,17` | DNV-RP-C203 | 2021 | none | reviewed: edition not established for the Appendix A classification rules and the tubular T-curve table ID; the curve values it returns come from the 2011-checked tables. Not changed: no edition has evidence for the rules. |
| `src/digitalmodel/fatigue/weld_fatigue_quickcheck.py:42` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (comment: line 41; test: tests/fatigue/test_weld_fatigue_quickcheck.py) |
| `src/digitalmodel/field_development/data/screening_defaults.yml:9` | API 14E | 1991 | none | edition not established |
| `src/digitalmodel/geotechnical/crosscheck.py:50` | API 2GEO | 2011 | none | edition not established |
| `src/digitalmodel/geotechnical/docs/agent-pack.md:76,134` | API 2GEO | 2011 | none | edition not established |
| `src/digitalmodel/geotechnical/docs/agent-pack.md:134` | DNV-RP-C212 | 2021 | none | edition not established |
| `src/digitalmodel/geotechnical/docs/agent-pack.md:134` | DNV-RP-E303 | 2005 | none | edition not established |
| `src/digitalmodel/geotechnical/piles.py:113` | API 2GEO | 2011 | none | edition not established |
| `src/digitalmodel/geotechnical/py_curves.py:248,273` | API 2GEO | 2011 | none | edition not established |
| `src/digitalmodel/geotechnical/spudcan.py:370,712` | ISO 19905-1 | 2012 | none | edition not established |
| `src/digitalmodel/hull_wastage_screen/buckling.py:78` | DNV-RP-C201 | 2010 | none | edition not established |
| `src/digitalmodel/hydrodynamics/diffraction/report_builders_responses.py:269` | DNV-RP-C205 | 2021 | none | edition not established |
| `src/digitalmodel/hydrodynamics/fender_design.py:111,116,838,852,1232` | BS 6349-4 | 2014 | none | edition not established |
| `src/digitalmodel/hydrodynamics/fender_design.py:165` | ISO 17357-1 | 2014 | none | edition not established |
| `src/digitalmodel/hydrodynamics/parametric_hull_analysis/forward_speed.py:138` | DNV-RP-C205 | 2021 | none | edition not established |
| `src/digitalmodel/hydrodynamics/parametric_hull_analysis/shallow_water.py:65` | DNV-RP-C205 | 2021 | none | edition not established |
| `src/digitalmodel/hydrodynamics/rectangular_drag_grid.py:18` | DNV-RP-N103 | 2017 | none | edition not established |
| `src/digitalmodel/hydrodynamics/rectangular_h103_qualification.py:17` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/hydrodynamics/rectangular_surface_grid.py:23` | DNV-RP-N103 | 2017 | none | edition not established |
| `src/digitalmodel/hydrodynamics/sloshing.py:481` | API 650 | 2007 | none | edition not established |
| `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:1458,1464,1534,1648,1767,1878...` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:51,887,934,977,982,1030...` | ABS | 2018 | none | edition not established |
| `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:488` | DNV-RP-B401 | 2010 | none | edition not established |
| `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:36,37,82,84,86,88...` | DNV-RP-F103 | 2010 | none | edition not established |
| `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:647,708,729` | DNV-RP-F103 | 2016 | none | edition not established |
| `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/rectangular_body_method.md:42` | DNV-RP-N103 | 2017 | none | edition not established |
| `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/rectangular_body_properties.md:36` | DNV-RP-N103 | 2017 | none | edition not established |
| `src/digitalmodel/infrastructure/base_solvers/hydrodynamics/rectangular_drag_elements.py:12` | DNV-RP-N103 | 2017 | none | edition not established |
| `src/digitalmodel/installation/installation_pamphlet/calculations.py:272` | DNV-OS/ST-N001 | 2016 | 2016 | evidence for named edition (test: tests/installation/test_lift_dynamic_factor.py) |
| `src/digitalmodel/installation/installation_pamphlet/calculations.py:116` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/installation/installation_pamphlet/docs/agent-pack.md:18` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/installation/installation_pamphlet/docs/agent-pack.md:69` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/installation/jumper_installation/docs/agent-pack.md:31` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/installation/pipelay/ils/criteria.py:3` | DNV-OS/ST-F101 | 2012 | none | edition not established |
| `src/digitalmodel/installation/pipelay/lay_report.py:15,66,559,574` | DNV-OS/ST-F101 | 2012 | 2012 | evidence for named edition (comment: line 559) |
| `src/digitalmodel/installation/pipelay/lay_report.py:570` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/installation/pipelay/screening.py:330` | DNV-OS/ST-F101 | 2013 | 2013 | evidence for named edition (comment: line 329) |
| `src/digitalmodel/installation/pipelay/screening.py:17` | DNV-OS/ST-F101 | 2017 | 2013 | reviewed: edition not established: names the edition a cited paper documents (secondary source); not a check in this repository. (comment: line 329) |
| `src/digitalmodel/installation/pipelay/screening.py:334` | DNV-OS/ST-F101 | 2021 | 2013 | reviewed: named only to say no 2021 capacity is selected; inputs are caller-supplied. (comment: line 329) |
| `src/digitalmodel/lifting_lug/code_checks.py:4,135,140,201,202,204...` | DNV-OS/ST-N001 | 2016 | 2016 | evidence for named edition (test: tests/installation/test_lift_dynamic_factor.py) |
| `src/digitalmodel/lifting_lug/docs/agent-pack.md:20` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/lifting_lug/workflow.py:158` | DNV-OS/ST-E273 | 2016 | none | edition not established |
| `src/digitalmodel/lifting_lug/workflow.py:22,165,228` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/marine_operations/towing/README.md:86` | DNV-OS/ST-N001 | 2023 | none | edition not established |
| `src/digitalmodel/marine_operations/towing/bollard_pull.py:24` | DNV-OS/ST-N001 | 2023 | none | edition not established |
| `src/digitalmodel/marine_operations/towing/config_optimizer.py:78` | DNV-OS/ST-N001 | 2023 | none | edition not established |
| `src/digitalmodel/marine_operations/towing/design_checks.py:1` | DNV-OS/ST-N001 | 2023 | none | edition not established |
| `src/digitalmodel/marine_ops/artificial_lift/dynacard/evidence.md:22` | API 11L | 1988 | 1988 | evidence for named edition (comment: line 22) |
| `src/digitalmodel/marine_ops/installation/__init__.py:9` | DNV-OS/ST-N001 | 2021 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/__init__.py:10` | DNV-RP-C205 | 2021 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/__init__.py:8` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/docs/agent-pack.md:108` | API 2C | 1995 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/docs/agent-pack.md:20` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/docs/agent-pack.md:184,1254` | DNV-OS/ST-N001 | 2021 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/docs/agent-pack.md:104` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/go_no_go.py:104` | API 2C | 1995 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/go_no_go.py:19,178,187,247` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/go_no_go.py:22` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/jumper_installation.py:19` | DNV-OS/ST-N001 | 2021 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/jumper_installation.py:18` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/jumper_lift.py:124` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/manifest.yaml:22` | ABS | 2017 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/models.py:8` | DNV-OS/ST-N001 | 2021 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/models.py:7` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/motion_accelerations.py:3` | ABS | 2017 | 2017 | evidence for named edition (test: tests/marine_ops/installation/test_motion_accelerations.py) |
| `src/digitalmodel/marine_ops/installation/operability.py:10` | DNV-OS/ST-N001 | 2021 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/operability.py:11` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/realtime_feedback.py:8` | DNV-OS/ST-N001 | 2021 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/splash_zone.py:9` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/vessel_screening.py:7` | DNV-OS/ST-N001 | 2021 | none | edition not established |
| `src/digitalmodel/marine_ops/installation/vessel_suitability.py:41` | DNV-OS/ST-N001 | 2016 | 2016 | evidence for named edition (test: tests/installation/test_lift_dynamic_factor.py) |
| `src/digitalmodel/marine_ops/installation/vessel_suitability.py:11` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/marine_ops/jackup_failure_sequence.py:7,24` | ISO 19905-1 | 2012 | none | edition not established |
| `src/digitalmodel/marine_ops/marine_engineering/calm_buoy_fatigue.py:105` | API 2SK | 2005 | none | edition not established |
| `src/digitalmodel/marine_ops/marine_engineering/calm_buoy_fatigue.py:18,22,32,59,63,422...` | DNV-OS/ST-E301 | 2008 | 2008 | evidence for named edition (test: tests/marine_ops/marine_engineering/test_calm_buoy_fatigue.py) |
| `src/digitalmodel/mooring_fatigue/curves.py:40` | API 2SK | 2005 | none | edition not established |
| `src/digitalmodel/mooring_fatigue/curves.py:5,34` | DNV-OS/ST-E301 | 2018 | 2008 | reviewed: partly evidenced, not changed: all four curves are asserted equal to the October 2008 Table F1 (tests/marine_ops/marine_engineering/test_calm_buoy_fatigue.py:657); for the July 2018 label only the studless-chain curve has a secondary quotation (tests/fixtures/test_vectors/fatigue/worked_examples.yaml:153). Owner decision needed on which edition the record names. (test: tests/fatigue/test_mooring_fatigue_curves.py) |
| `src/digitalmodel/mooring_fatigue/docs/agent-pack.md:28` | API 2SK | 2005 | none | edition not established |
| `src/digitalmodel/mooring_fatigue/docs/agent-pack.md:28,89` | DNV-OS/ST-E301 | 2018 | none | edition not established |
| `src/digitalmodel/mooring_resilience/docs/agent-pack.md:65` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/mooring_resilience/docs/agent-pack.md:68` | DNV-OS/ST-E301 | 2018 | 2021 | reviewed: edition not established; descriptive pack line. (comment: line 66) |
| `src/digitalmodel/mooring_resilience/docs/agent-pack.md:66` | DNV-OS/ST-E301 | 2021 | 2021 | evidence for named edition (comment: line 66) |
| `src/digitalmodel/mooring_resilience/docs/agent-pack.md:69` | DNV-RP-E303 | 2005 | 2005 | evidence for named edition (comment: line 69) |
| `src/digitalmodel/mooring_resilience/screening.py:21` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/naval_architecture/barge_longitudinal_strength.py:3` | ABS | 2024 | 2024 | evidence for named edition (test: tests/naval_architecture/test_barge_longitudinal_strength.py) |
| `src/digitalmodel/naval_architecture/docs/gyradius.md:53` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/naval_architecture/effective_rotational_inertia.py:187,216` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/naval_architecture/gyradius.py:7` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/naval_architecture/seakeeping.py:88,172` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/naval_architecture/tank_gauging/free_surface.py:44` | EN 400 | 2020 | none | edition not established |
| `src/digitalmodel/orcaflex/code_check_engine.py:18` | API 2SK | 2005 | none | edition not established |
| `src/digitalmodel/orcaflex/code_check_engine.py:15` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/orcaflex/docs/agent-pack.md:79` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/orcaflex/docs/agent-pack.md:81` | API 2SK | 2005 | none | edition not established |
| `src/digitalmodel/orcaflex/docs/agent-pack.md:87` | DNV-RP-C205 | 2019 | none | edition not established |
| `src/digitalmodel/orcaflex/installation_analysis.py:120` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/orcaflex/mooring_design.py:16,559` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/orcaflex/mooring_workflow.py:6` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/orcaflex/viv_screening.py:100,121,189` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/orcaflex/viv_screening.py:13` | DNV-RP-C205 | 2019 | 2010 | reviewed: already scoped: the docstring says the lock-in band follows the October 2010 edition and that the 2019 edition is not held. |
| `src/digitalmodel/orcaflex/viv_screening.py:190,459` | DNV-RP-F105 | 2006 | none | edition not established |
| `src/digitalmodel/orcaflex/viv_screening.py:16` | DNV-RP-F105 | 2017 | none | reviewed: edition not established for this module; the 2006 evidence belongs to another route (free_span). |
| `src/digitalmodel/orcawave/docs/engineering-citations.md:17,52` | DNV-RP-C205 | 2014 | none | edition not established |
| `src/digitalmodel/orcawave/docs/engineering-citations.md:14,50` | ISO 2631-1 | 1997 | none | edition not established |
| `src/digitalmodel/orcawave/docs/engineering-citations.md:15,51` | ISO 8041 | 2005 | none | edition not established |
| `src/digitalmodel/orcawave/docs/offline-audit-example.md:85` | DNV-RP-C205 | 2014 | none | edition not established |
| `src/digitalmodel/orcawave/docs/offline-audit-example.md:116` | ISO 2631-1 | 1997 | none | edition not established |
| `src/digitalmodel/orcawave/motion_statistics.py:489,521` | ISO 2631-1 | 1997 | none | edition not established |
| `src/digitalmodel/orcawave/motion_statistics.py:461,522` | ISO 8041 | 2005 | none | edition not established |
| `src/digitalmodel/orcawave/wave_spectrum.py:279` | DNV-RP-C205 | 2014 | none | edition not established |
| `src/digitalmodel/parametric/docs/agent-pack.md:60` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:48` | API 2GEO | 2011 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:41` | API 2RD | 2013 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:58` | API 510 | 2014 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:59` | API 570 | 2016 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:60` | API 653 | 2014 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:39,40,52` | DNV-OS/ST-E301 | 2018 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:55` | DNV-OS/ST-H101 | 2011 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:50,61` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (comment: line 49) |
| `src/digitalmodel/parametric/refresh.py:54` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:51` | DNV-RP-C205 | 2021 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:57` | DNV-RP-C212 | 2021 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:49` | DNV-RP-E303 | 2005 | 2005 | evidence for named edition (comment: line 49) |
| `src/digitalmodel/parametric/refresh.py:43,44` | DNV-RP-F105 | 2006 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:53` | DNV-RP-F105 | 2017 | none | edition not established |
| `src/digitalmodel/parametric/refresh.py:56` | DNV-RP-H103 | 2014 | none | edition not established |
| `src/digitalmodel/process_piping/line_sizing.py:170` | API 14E | 1991 | none | edition not established |
| `src/digitalmodel/rao_spectral_fatigue/docs/agent-pack.md:64` | DNV-RP-C203 | 2021 | none | edition not established |
| `src/digitalmodel/riser_database/getters.py:62` | API 16Q | 1993 | none | edition not established |
| `src/digitalmodel/riser_database/getters.py:72` | API 2RD | 2013 | none | edition not established |
| `src/digitalmodel/riser_database/getters.py:53` | DNV-RP-C203 | 2021 | none | reviewed: edition not established: the SCF getter cites Sec. 2 methodology with the neutral default 1.0, not a tabulated value; the template revision follows the crosswalk and wiki page (owner decision C04). Not changed. |
| `src/digitalmodel/riser_fatigue/touchdown.py:14,106,167` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/riser_fatigue/test_fail_closed.py) |
| `src/digitalmodel/signal_processing/signal_analysis/fatigue/curves.py:56` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (comment: line 56) |
| `src/digitalmodel/solvers/calculix/docs/agent-pack.md:69` | BS 7910 | 2013 | none | edition not established |
| `src/digitalmodel/solvers/orcaflex/time_trace_processor.py:35,59,320` | DNV-RP-C203 | 2011 | none | edition not established |
| `src/digitalmodel/specialized/rigging/axial_response.py:25` | ABS | 2014 | none | edition not established |
| `src/digitalmodel/spectral_fatigue/docs/agent-pack.md:63` | DNV-RP-C203 | 2021 | none | edition not established |
| `src/digitalmodel/structural/analysis/wall_thickness.py:17` | API 1111 | 2015 | none | edition not established |
| `src/digitalmodel/structural/analysis/wall_thickness.py:16,92,211,265,277,306...` | DNV-OS/ST-F101 | 2013 | 2013 | evidence for named edition (record: dnv-os-f101-2013-table-5-3; test: tests/structural/analysis/wall_thickness_codes/test_dnv_st_f101.py ...) |
| `src/digitalmodel/structural/analysis/wall_thickness.py:17` | DNV-OS/ST-F101 | 2021 | 2013 | reviewed: corrected: module docstring and code_reference example now name DNV-OS-F101 (October 2013); 2021 is named only as not checked. (test: tests/test_wall_thickness_dnv_editions.py) |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/api_rp_1111.py:61` | API 1111 | 1999 | none | edition not established |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/api_rp_1111.py:62` | API 1111 | 2015 | none | edition not established |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f101.py:33` | DNV-OS/ST-F101 | 2007 | 2013 | reviewed: corrected: the set labelled 2007 is the row for other limit states of the 2013 Table 5-3, not another edition; edition=2007 still works, warns and is labelled DNV-OS-F101 (2013). The remaining mention says 2007 was not checked. (comment: line 121; comment: line 126 ...) |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f101.py:3,27,90,96,121,126` | DNV-OS/ST-F101 | 2013 | 2013 | evidence for named edition (comment: line 121; comment: line 126 ...) |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f101.py:33` | DNV-OS/ST-F101 | 2017 | 2013 | reviewed: named only as not checked (comment, line 33). (comment: line 121; comment: line 126 ...) |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f101.py:96` | DNV-OS/ST-F101 | 2021 | 2013 | reviewed: corrected: edition=2021 holds the pressure-containment row of the 2013 Table 5-3; it still works, warns and is labelled DNV-OS-F101 (2013); DNV-ST-F101 (2021) was not checked. The remaining mention says so. (test: tests/test_wall_thickness_dnv_editions.py) |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f201.py:109` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/manifest.yaml:41` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/manifest.yaml:41` | DNV-OS/ST-F201 | 2021 | none | edition not established |
| `src/digitalmodel/structural/analysis/wall_thickness_codes/pd_8010_2.py:112` | BS 8010-3 | 1993 | none | edition not established |
| `src/digitalmodel/structural/docs/agent-pack.md:69` | API 1111 | 2015 | none | edition not established |
| `src/digitalmodel/structural/docs/agent-pack.md:72` | API 2RD | 2013 | none | edition not established |
| `src/digitalmodel/structural/docs/agent-pack.md:70` | DNV-OS/ST-F101 | 2021 | none | reviewed: edition not established: the pack reports what an example README names and says the clause text was not checked. |
| `src/digitalmodel/structural/docs/agent-pack.md:68` | DNV-RP-C201 | 2010 | none | edition not established |
| `src/digitalmodel/structural/docs/agent-pack.md:72` | EN 1993-1-1 | 2005 | none | edition not established |
| `src/digitalmodel/structural/fatigue/design_code_report.py:41` | BS 7608 | 2014 | none | edition not established |
| `src/digitalmodel/structural/fatigue/design_code_report.py:29` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (record: dnv-rp-c203-2011-sn-tables; test: tests/fatigue/test_c203_citations.py ...) |
| `src/digitalmodel/structural/fatigue/docs/agent-pack.md:153` | BS 7608 | 2014 | none | edition not established |
| `src/digitalmodel/structural/fatigue/sn_curves.py:414,1185` | BS 7608 | 2014 | 2014 | evidence for named edition (test: tests/structural/fatigue/test_sn_curves.py) |
| `src/digitalmodel/structural/fatigue/sn_curves.py:141,355,435,603,666,1157` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/fatigue/test_c203_consumers.py; test: tests/structural/fatigue/test_sn_curves.py ...) |
| `src/digitalmodel/structural/fatigue/sn_definitions.py:10` | DNV-RP-C203 | 2011 | none | edition not established |
| `src/digitalmodel/structural/fatigue/worked_examples.py:350` | API 2SK | 2005 | none | edition not established |
| `src/digitalmodel/structural/fatigue/worked_examples.py:103,348,385,391,393` | DNV-OS/ST-E301 | 2018 | none | edition not established |
| `src/digitalmodel/structural/fatigue/worked_examples.py:260` | DNV-OS/ST-F101 | 2017 | none | edition not established |
| `src/digitalmodel/structural/fatigue/worked_examples.py:323` | DNV-OS/ST-F201 | 2018 | none | edition not established |
| `src/digitalmodel/structural/fatigue/worked_examples.py:54,61,83,258,318,322` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/test_spectral_fatigue_validation.py) |
| `src/digitalmodel/structural/fatigue/worked_examples.py:394` | DNV-RP-E301 | 2020 | none | edition not established |
| `src/digitalmodel/structural/fatigue_apps/README.md:207,208` | DNV-RP-C203 | 2011 | none | edition not established |
| `src/digitalmodel/structural/fatigue_apps/fatigue_damage.py:42,51,97` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/structural/fatigue_apps/test_legacy_dnv_presets.py) |
| `src/digitalmodel/structural/fatigue_apps/fatigue_damage_calculator.py:74` | ABS | 2020 | none | edition not established |
| `src/digitalmodel/structural/fatigue_apps/fatigue_damage_calculator.py:86,122` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/structural/fatigue_apps/test_legacy_dnv_presets.py) |
| `src/digitalmodel/structural/fatigue_apps/wikis/abs-gui-115-fatigue-offshore-2020.md:11` | ABS | 2020 | none | edition not established |
| `src/digitalmodel/structural/jacket_topside/damaged_member_screen.py:25` | ISO 19902 | 2007 | none | edition not established |
| `src/digitalmodel/structural/jacket_topside/docs/agent-pack.md:107` | API 2A-WSD | 2007 | 2007 | evidence for named edition (comment: line 106; comment: line 107) |
| `src/digitalmodel/structural/jacket_topside/hydrostatic_checks.py:191,196,221` | API 2A-LRFD | 1993 | none | edition not established |
| `src/digitalmodel/structural/jacket_topside/joint_checks.py:386,580,584` | API 2A-WSD | 2007 | none | edition not established |
| `src/digitalmodel/structural/mass_properties.py:14` | ISO 19901-5 | 2016 | none | edition not established |
| `src/digitalmodel/structural/offshore_container/docs/agent-pack.md:61,62,63,64` | DNV-OS/ST-E271 | 2017 | none | edition not established |
| `src/digitalmodel/structural/pipe_capacity/custom/DNV_OS_F101/DNV-OS-F101.ini:38` | DNV-OS/ST-F101 | 2013 | 2013 | evidence for named edition (test: tests/structural/pipe_capacity/test_rigid_pipe_f101.py) |
| `src/digitalmodel/structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:41` | DNV-OS/ST-F101 | 2012 | none | edition not established |
| `src/digitalmodel/structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:38,145,204,248,273,391...` | DNV-OS/ST-F101 | 2013 | none | edition not established |
| `src/digitalmodel/structural/pipe_capacity/custom/DNV_OS_F201/dnv_os_f201_lrfd_wsd.py:42` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/structural/pipe_capacity/custom/MaterialProperties.py:66` | DNV-OS/ST-F101 | 2013 | none | edition not established |
| `src/digitalmodel/structural/pipe_capacity/docs/agent-pack.md:49` | API 1111 | 2009 | none | edition not established |
| `src/digitalmodel/structural/pipe_capacity/docs/agent-pack.md:48` | API 2RD | 2013 | none | edition not established |
| `src/digitalmodel/structural/pipe_capacity/docs/agent-pack.md:51` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/structural/structural_analysis/abs_panel_buckling.py:63,91,123,133,180,226` | ABS | 2024 | none | edition not established |
| `src/digitalmodel/structural/structural_analysis/connection_scf.py:36` | DNV-RP-C203 | 2021 | none | edition not established |
| `src/digitalmodel/structural/structural_analysis/models.py:173` | EN 1993-1-1 | 2005 | none | edition not established |
| `src/digitalmodel/structural/structural_analysis/panel_buckling.py:19,149,430,454,564,592...` | DNV-RP-C201 | 2010 | none | edition not established |
| `src/digitalmodel/subsea/catenary_riser/docs/agent-pack.md:79` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/subsea/catenary_riser/docs/agent-pack.md:79` | DNV-RP-C203 | 2016 | none | edition not established |
| `src/digitalmodel/subsea/catenary_riser/docs/engineering-basis.md:38` | DNV-RP-C203 | 2016 | 2016 | reviewed: citation record (basis E5) with clause, equation and pages; criterion only. |
| `src/digitalmodel/subsea/catenary_riser/report.py:100,366,390,394,412` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/subsea/catenary_riser/report.py:157,385,387,412` | DNV-RP-C203 | 2016 | 2016 | reviewed: citation record: basis E5 of src/digitalmodel/subsea/catenary_riser/docs/engineering-basis.md cites the April 2016 edition, section 2.2, equation (2.2.1) with pages for the D <= 1/DFF criterion. Criterion only, no tabulated value. |
| `src/digitalmodel/subsea/mooring_analysis/README.md:356` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/subsea/mooring_analysis/__init__.py:8` | API 2SK | 2005 | none | edition not established |
| `src/digitalmodel/subsea/mooring_analysis/docs/agent-pack.md:61` | ABS | 2022 | none | edition not established |
| `src/digitalmodel/subsea/mooring_analysis/screening.py:96,237` | API 2SK | 2005 | none | edition not established |
| `src/digitalmodel/subsea/mooring_analysis/screening.py:169,210` | DNV-OS/ST-E301 | 2010 | none | edition not established |
| `src/digitalmodel/subsea/mooring_analysis/screening.py:111,135,246` | DNV-OS/ST-E301 | 2021 | none | edition not established |
| `src/digitalmodel/subsea/pipeline/api_rp_1111_installation.py:1,27,75,141` | API 1111 | 2009 | 2009 | evidence for named edition (test: tests/subsea/pipeline/test_api_rp_1111_installation.py) |
| `src/digitalmodel/subsea/pipeline/buckling_common.py:181` | API 1111 | 2009 | none | edition not established |
| `src/digitalmodel/subsea/pipeline/buckling_common.py:181` | DNV-RP-F110 | 2007 | none | edition not established |
| `src/digitalmodel/subsea/pipeline/docs/agent-pack.md:82` | DNV-OS/ST-F101 | 2013 | none | edition not established |
| `src/digitalmodel/subsea/pipeline/docs/agent-pack.md:82` | DNV-OS/ST-F101 | 2021 | none | reviewed: edition not established: descriptive pack line for pipeline_pressure.py; the checked locator it quotes is DNV-OS-F101 (October 2013). |
| `src/digitalmodel/subsea/pipeline/docs/agent-pack.md:18` | DNV-RP-F105 | 2006 | none | edition not established |
| `src/digitalmodel/subsea/pipeline/docs/agent-pack.md:87` | DNV-RP-F109 | 2021 | none | edition not established |
| `src/digitalmodel/subsea/pipeline/free_span/_bilinear_sn.py:5` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (comment: line 5; test: tests/fatigue/test_c203_consumers.py ...) |
| `src/digitalmodel/subsea/pipeline/free_span/span_allowable_length.py:4,69,70,171` | DNV-RP-F105 | 2006 | none | edition not established |
| `src/digitalmodel/subsea/pipeline/free_span/span_fatigue_damage.py:5` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (test: tests/subsea/pipeline/test_free_span_f105.py; test: tests/subsea/pipeline/test_free_span_sn_thickness_4274.py) |
| `src/digitalmodel/subsea/pipeline/free_span/span_natural_frequency.py:42,49,155` | DNV-RP-F105 | 2006 | none | edition not established |
| `src/digitalmodel/subsea/pipeline/pipeline_pressure.py:63,67,621,635,714,829...` | API 1111 | 2009 | 2009 | evidence for named edition (test: tests/subsea/pipeline/test_pipeline_pressure.py) |
| `src/digitalmodel/subsea/pipeline/pipeline_pressure.py:26,175,340` | DNV-OS/ST-F101 | 2013 | 2013 | evidence for named edition (comment: line 26; record: dnv-os-f101-2013-table-5-3 ...) |
| `src/digitalmodel/subsea/pipeline/pipeline_pressure.py:27` | DNV-OS/ST-F101 | 2021 | 2013 | reviewed: corrected: the design-constant header named DNV-ST-F101 (2021); it now names DNV-OS-F101 (October 2013), the edition its tests check, and says 2021 was not checked. (comment: line 26; record: dnv-os-f101-2013-table-5-3 ...) |
| `src/digitalmodel/subsea/pipeline/pipeline_pressure_dnv.py:32,67,145,278` | DNV-OS/ST-F101 | 2021 | none | reviewed: edition not established; the labels state that compliance with the 2021 clauses is NOT_EVALUATED or not qualified, so they claim no check. |
| `src/digitalmodel/subsea/pipeline/pipeline_pressure_workflow.py:51,54,107,179` | API 1111 | 2009 | 2009 | evidence for named edition (test: tests/subsea/pipeline/test_pipeline_pressure.py) |
| `src/digitalmodel/subsea/pipeline/span_rectification.py:3,18,99` | DNV-RP-F105 | 2006 | 2006 | evidence for named edition (test: tests/workflows/test_durable_workflows.py) |
| `src/digitalmodel/subsea/pipeline/upheaval_buckling.py:157` | DNV-RP-F110 | 2007 | none | edition not established |
| `src/digitalmodel/subsea/riser/riser_case_screening.py:377` | DNV-OS/ST-F201 | 2010 | none | edition not established |
| `src/digitalmodel/subsea/riser/riser_case_screening.py:377` | DNV-OS/ST-F201 | 2021 | 2010 | reviewed: not changed: the text names DNV-ST-F201 (2021) as formerly DNV-OS-F201 (2010) and the combined-loading clause cited in dnv_st_f201.py is the 2010 one; the F201 pressure factors have no edition record. Edition not established for 2021; follow-up recommended. |
| `src/digitalmodel/subsea/rov/intervention_sequence.py:63,70` | DNV-OS/ST-N001 | 2023 | none | edition not established |
| `src/digitalmodel/subsea/viv_analysis/README.md:26` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/subsea/viv_analysis/docs/agent-pack.md:89` | DNV-RP-C203 | 2011 | 2011 | evidence for named edition (comment: line 89) |
| `src/digitalmodel/subsea/viv_analysis/docs/agent-pack.md:93` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/subsea/viv_analysis/fatigue.py:37` | DNV-RP-C203 | 2011 | none | edition not established |
| `src/digitalmodel/subsea/viv_analysis/screening.py:29` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/subsea/viv_analysis/viv_tubular_members.py:117` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/synthetic_rope_mooring_fatigue/docs/agent-pack.md:71` | DNV-OS/ST-E301 | 2010 | none | edition not established |
| `src/digitalmodel/tug/bollard_pull.py:189` | DNV-OS/ST-C301 | 2012 | none | edition not established |
| `src/digitalmodel/tug/bollard_pull.py:190` | DNV-RP-H103 | 2011 | 2011 | evidence for named edition (test: tests/tug/test_required_bollard_pull.py) |
| `src/digitalmodel/tug/constants.py:10,82` | DNV-RP-H103 | 2011 | 2011 | evidence for named edition (test: tests/tug/test_required_bollard_pull.py) |
| `src/digitalmodel/tug/docs/agent-pack.md:126,277,318` | ABS | 2014 | none | edition not established |
| `src/digitalmodel/tug/docs/agent-pack.md:106` | DNV-RP-H103 | 2011 | none | edition not established |
| `src/digitalmodel/tug/towline.py:15,66,140` | ABS | 2014 | none | edition not established |
| `src/digitalmodel/viv_lock_in_bands.py:6` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/viv_screening/docs/agent-pack.md:72,73` | DNV-RP-C205 | 2019 | none | edition not established |
| `src/digitalmodel/viv_screening/docs/agent-pack.md:20` | DNV-RP-F105 | 2006 | none | edition not established |
| `src/digitalmodel/viv_screening/in_line_f105.py:1,11` | DNV-RP-F105 | 2006 | none | edition not established |
| `src/digitalmodel/viv_screening/workflow.py:35,299` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/viv_screening/workflow.py:300` | DNV-RP-C205 | 2019 | none | edition not established |
| `src/digitalmodel/viv_screening/workflow.py:36,301` | DNV-RP-F105 | 2017 | none | edition not established |
| `src/digitalmodel/well/barriers/docs/well-barrier-screening.html:164` | ISO 16530-1 | 2017 | none | edition not established |
| `src/digitalmodel/well/barriers/leak_path.py:102` | ISO 16530-1 | 2017 | none | edition not established |
| `src/digitalmodel/well/docs/agent-pack.md:62` | ISO 10400 | 2011 | none | edition not established |
| `src/digitalmodel/well/tubulars/design_envelope.py:28` | ISO 10400 | 2011 | none | edition not established |
| `src/digitalmodel/well/tubulars/docs/agent-pack.md:68` | ISO 10400 | 2011 | none | edition not established |
| `src/digitalmodel/wind/averaging.py:17` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/wind/data/wind_basis_register.yml:42` | EN 1991-1-4 | 2005 | none | edition not established |
| `src/digitalmodel/wind/loads.py:10` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/wind_energy/installation.py:134` | DNV-OS/ST-J101 | 2014 | none | edition not established |
| `src/digitalmodel/wind_energy/monopile_checks.py:19` | API 2GEO | 2011 | none | edition not established |
| `src/digitalmodel/wind_energy/monopile_checks.py:5,69` | DNV-OS/ST-J101 | 2007 | none | edition not established |
| `src/digitalmodel/wind_energy/waves.py:16` | DNV-RP-C205 | 2010 | none | edition not established |
| `src/digitalmodel/workflows/installation_full_report_pdf.py:188` | DNV-OS/ST-N001 | 2016 | none | edition not established |
| `src/digitalmodel/workflows/structure_hydrodynamic_candidate.py:127` | DNV-RP-H103 | 2011 | none | edition not established |

Table 3. Every standard edition year named in src/, one row per file, standard and edition.

<!-- edition-labels:end -->
