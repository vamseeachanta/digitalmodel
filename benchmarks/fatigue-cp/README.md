# Fatigue and corrosion protection benchmark (fatigue-cp)

**184 of 188 cases pass.** The 4 failures are 3 confirmed discrepancies, each with an open issue (label `benchmark-gap`):

| Case | Expected | Computed | Issue |
|---|---|---|---|
| `fat-env-temperature-derating-dnv-200c` | 0.93492 (DNV-RP-C203 Sec. 1.2.2) | 0.930 | [#5787](https://github.com/vamseeachanta/digitalmodel/issues/5787) |
| `fat-env-temperature-derating-dnv-300c` | 0.84242 | 0.860 (unconservative) | #5787 |
| `corr-norsok-m506-20c-1bar-ph4-6` | 4.79 mm/y (NORSOK M-506 K_t table) | 0.826 mm/y (unconservative) | [#5789](https://github.com/vamseeachanta/digitalmodel/issues/5789) |
| `cp-fuel-ground-bed-resistance` | 4.803 ohm (Sunde, multiple rods) | 5.405 ohm (over-predicts resistance) | [#5790](https://github.com/vamseeachanta/digitalmodel/issues/5790) |

```sh
python benchmarks/fatigue-cp/run.py            # every case, then the score
python benchmarks/fatigue-cp/run.py -k cp-b401 # case ids containing "cp-b401"
python -m pytest tests/benchmarks/test_bench_fatigue-cp.py
```

The pytest wrapper marks each `known_gap` case as a strict xfail. When a module is fixed, the case passes and the test fails until the mark is removed.

## Cases file

`cases.yaml` has one entry per case: `module` and `function` (the public API), `inputs` as `{value, unit}`, `output` (an expression on the result `r`), `expected` as `{value, unit}`, `tolerance` (`rel` or `abs`) and `source`.

Each `source.kind` is one of:

* `standard`: a value printed in a standard, cited by clause or table number. No text is copied from paid standards.
* `textbook`: a published paper, book or public standard.
* `hand`: an independent hand calculation, written out in `calc`. These were evaluated with plain arithmetic and never by calling the module under test.

Cases marked `hand` with "documented form" check that the code matches its own stated equation. No published value exists for them.

Tolerances are tight (1e-6 to 1e-9 relative) where the arithmetic is exact. They are wider only where a stated reason applies:

* 2.3e-3 on S-N lives from `get_sn_curve`. This is one unit in the last printed digit of log a. It covers the pyLife single-knee representation, which shortens computed life by up to 0.153 % (`fatigue/sn_curves.py`, #5433).
* 3e-3 on `fatigue_life`, which adds the histogram bin-centre offset.
* Up to 5 % where a published value is read from a chart-like fit or rounded constant. The case states the reason.

## Coverage

The benchmark covers 175 exported functions (matched by name):

| Package | Functions with a case | Exported functions |
|---|---|---|
| `digitalmodel.fatigue` | 55 | 69 |
| `digitalmodel.cathodic_protection` | 112 | 143 |
| `digitalmodel.corrosion_allowance` | 7 | 12 |
| `digitalmodel.corrosion.galvanic_screening` | 1 | 3 |

These exports have no case because they are not calculations, or because they only wrap functions that do have one:

* Catalogue and listing: `get_catalog`, `search_curves`, `list_standards`, `curve_count`, `summary_table`, `list_curves`, `list_dnv_detail_categories`, `allowance_table`, `bases_for`, `reference_spread`, `spread_summary`, `spread_table_markdown`, `compatibility_matrix`, `verdict_for_delta`.
* Edition, citation and provenance helpers: `normalize_edition`, `normalize_f103_edition`, `standard_for_edition`, `f103_standard_for_edition`, `edition_provenance`, `b401_edition_provenance`, `b401_edition_source`, `b401_table_label`, `citation_label`, `f103_edition_provenance`, `f103_edition_source`, `f103_b401_edition_for_f103`, `f103_temperature_bands`, `b401_anode_temperature_row`, `f103_linepipe_coating_row`, `f103_field_joint_coating_row`.
* Reports: `generate_report`, `report_to_markdown`, `report_to_dict`, `damage_barchart_data`, `inspection_recommendations`, `generate_assessment_report`.
* Caller-supplied factor with citation check: `select_design_fatigue_factor`.

These calculations are not benchmarked yet. Each needs a held published value or a longer hand calculation:

* `quick_frequency_domain_analysis` (a Dirlik wrapper with a bilinear curve).
* `b401_reinforcement_current_density` and `f103_field_joint_coating_constants` (no table value held outside the module).
* `f106_holiday_detection_result` and `f106_validate_thickness`.
* `pipeline_cp_current_demand`, `design_pipeline_cp`, `design_marine_cp` and `design_anode_bank_cp`.
* `anode_bed_design`, `analyze_cis_survey` and `assess_tank_bottom`.
* `select_reference_electrode`, `design_monitoring_system` and `set_alarm_thresholds`.

## Inventory of existing golden tests reused or cross-checked

| Test file | Function | Case | Value | Source |
|---|---|---|---|---|
| `tests/fatigue/test_c203_sn_values.py` | `get_library_curve`, `calculate_endurance`, `get_sn_curve` | B1 free corrosion at 100 MPa; D at 20 MPa; D seawater-CP at 60 MPa; W2 air at 15 MPa | 2.729e6; 6.080e7; 5.191e6; 9.216e7 cycles | DNV-RP-C203 (2011) Tables 2-1 to 2-3 |
| `tests/fatigue/test_scf_c203_eq313.py` | `scf_cruciform_joint_c203`, `scf_butt_weld_misalignment` | t (20, 20, 10, 10), delta 6; butt t 20, e 4 | 1.0424; 1.6 | DNV-RP-C203 (2010) Sec. 3.1.2 and 3.1.3 |
| `tests/fatigue/test_scf_library.py` | `efthymiou_ty_axial`, `efthymiou_k_axial`, `short_chord_factor_f1` | issue #5053 case; F1 at (0.5, 12, 5); K joint theta 60 | 6.466 / 6.655; 0.766; 2.7805 | DNV-RP-C203 App. B Tables B-1, B-3 |
| `tests/fatigue/test_short_chord_factors.py` | `short_chord_factor_f2`, `short_chord_factor_f3` | (0.5, 12, 5) | 0.8650; 0.9111 | DNV-RP-C203 App. B Table B-1 |
| `tests/fatigue/test_dirlik_damage_5061.py` | `dirlik_damage` | m0..m4 = 100, 60, 40, 20 with curve D | 1.8904e-9 per s | Dirlik (1985), hand form |
| `tests/fatigue/test_benasciutti_tovo.py` | `benasciutti_tovo_damage` | rectangular spectrum, m = 3, A = 1 | 4.2403 per s | Benasciutti and Tovo (2005) |
| `tests/fatigue/test_published_benchmarks_vibrationdata.py` | rainflow, spectral moments, Dirlik | Irvine tutorials RF, EP, SM, DX | published tables | vibrationdata.com tutorials (#4809) |
| `tests/fatigue/test_rainflow.py` and `rainflow_count` docstring | `rainflow_count` | ASTM E1049 Fig. 6 history | 3: 0.5, 4: 1.5, 6: 0.5, 8: 1.0, 9: 0.5 | ASTM E1049-85 Sec. 5.4.4 |
| `tests/cathodic_protection/test_published_values.py` | `compliance_check_potential`, `de_waard_milliams_co2`, `norsok_m506_co2` | ISO 15589-1 Table 1 potentials; 60 degC and 1 bar CO2; M-506 at 20 degC (xfail) | -0.85 / -0.95 / -0.75 / -0.65 V CSE; 4.647 mm/y; 4.762 mm/y | ISO 15589-1:2015; de Waard and Milliams (1975); NORSOK M-506 |
| `tests/cathodic_protection/test_dnv_rp_b401_doc_verified.py` | B401 resistance, current, mass | AFA1190 anode in 0.22 ohm m; flush 24 x 5 in anode in 31 ohm cm | 0.07247 ohm; 0.420853 ohm | B401 Table 10-7 hand forms (abstracted calcs in `docs/domains/cathodic_protection/examples`) |
| `tests/cathodic_protection/test_dnv_rp_f103.py` | `design_bracelet_cp`, `protected_length` | 10 km 12.75 in FBE flowline, 25 years | 957.54 kg, 24 anodes, PL 3234 m | DNV-RP-F103 (2010) Table 5-1, Table A.1, Eq. (14) |
| `tests/cathodic_protection/test_b401_tables.py`, `test_f103_tables.py` | table lookups | every edition | table values | B401 / F103 tables, checked against the licensed PDFs |
| `tests/cathodic_protection/test_issue_142_benchmarks.py` | jacket and riser-base design | issue 142 plan cases | printed design figures | `docs/domains/cathodic_protection/examples/calc-004`, `calc-010` |
| `tests/corrosion_allowance/test_corrosion_allowance.py` | `allowance_from_rate`, `reference_spread` | 0.3 mm/y x 25 years | 7.5 mm | hand |

This benchmark does not use the values in the abstracted client calculations (`calc-00x`). Where those tests use the same formula, the case here uses an independent hand calculation instead.

## Observations (no issue opened)

* `get_sn_curve` (pyLife) gives 1.45658e6 cycles for curve D at 100 MPa in air. Table 2-1 and the other three S-N APIs (`get_library_curve`, `get_curve`, `get_dnv_curve`) give 1.45881e6. The 0.153 % shorter life is a deliberate safe-side knee choice, documented in `fatigue/sn_curves.py` (#5433).
* `protected_length` omits the factor 2 that the exact uniform-drain integral gives. This follows DNV-RP-F103, which uses the conservative drop R' q L^2 (2019 Sec. 6.7, Eq. (15)), so it is not a discrepancy.
* `recommended_readout_distances(method="fine_mesh")` returns 0.4t, 1.0t and 1.5t. This set is not one of the IIW-2259-15 read-out sets, so it has no case.
