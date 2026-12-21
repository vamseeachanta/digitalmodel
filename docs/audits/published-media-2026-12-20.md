# Published media rebuilt on main (PRO-113)

This note answers #5439. It covers every committed result page, chart, table and media file under `docs/api`, `docs/reports`, `examples` and the demos that a script in this repository writes.

- **Method.** Each file was rebuilt on main `34395b3ad`. The numbers were compared, not the bytes:
  - Plotly traces and annotations were parsed.
  - PNG charts were compared by capturing the plotted arrays on the commit that last wrote each chart and again on main.
  - CSV, JSON and workbook cells were compared one by one.
- **Not stale.** A file whose only differences are timestamps, hashes, fonts, float round-off or a newer solver version is not stale.
- **Side.** A difference is on the unsafe side when the committed file shows a lower utilisation or demand, a higher capacity or life, or a more favourable verdict than main.

## Replaced

| File | Committed governing value | Main | Numbers changed | Side |
|---|---|---|---|---|
| `examples/domains/structural/output/wall_thickness/parametric_sweep.html` | max utilisation 1.62581 (propagation buckling); collapse 0.0664696; combined 0.152372 | 1.69653; 0.486589; 0.77555 | 43 of 1,360 | unsafe |
| `examples/domains/structural/output/wall_thickness/phase_analysis.html` | phase max 0.376271; collapse 0.0115561; T-M contour max 2.22244 | 0.389092; 0.126097; 2.24603 | 132,239 of 132,762 | unsafe |
| `examples/demos/gtm/results/demo_07_pipeline_cp_results.json` and its report | max anodes 1,456; anode output 0.425–2.124 A; anode resistance 0.1177 Ω | 1,959; 0.316–1.579 A; 0.1584 Ω | 672 | unsafe |
| `examples/demos/gtm/results/demo_06_marine_structure_cp_results.json` and its report | max anodes 305; max anode mass 60,813.87 kg; max final current 388.0 A; total anodes 9,646 | 308; 61,514.67 kg; 445.0 A; 9,715 | 1,280 | unsafe |
| `examples/demos/gtm/results/demo_09_cp_retrofit_remaining_life_results.json` and its report | max remaining life 33.19 years; max retrofit anodes 98, total 3,188; max retrofit mass 19,414.19 kg | 32.87 years; 101, 3,272; 20,009.87 kg | 5,600 | unsafe; inspection urgency was more severe in the committed file |
| `examples/marine_ops/mooring_resilience/README.md` and 4 PNG charts | baseline intact utilisation 0.8836, damaged 0.8213, foundation 0.5654; foundation chart max 2.8150; resilience chart max 0.8980 | 0.8928, 0.8299, 0.5713; 2.8444; 0.9108 | 2 printed values; 120, 40, 120 and 56 plotted values | unsafe: governing utilisations are higher on main. The intact-versus-damaged chart maximum falls on main (1.1492 to 1.1281), and 56 map cells move to a less severe band. |
| `examples/domains/artificial_lift/dynacard_comprehensive_report.html` | downhole peak load 8,640.85 lbf on three cards; verdicts GAS_INTERFERENCE, FLUID_POUND | 9,354.88 / 9,351.59 lbf; TUBING_MOVEMENT, PUMP_TAGGING_UP | 1,217 | unsafe, peak load 7.6 % low |
| `examples/domains/artificial_lift/field_health_dashboard.html` | all five wells GAS_INTERFERENCE with a placeholder fillage of 85.0 %; pump-card max 8,840.8 | TUBING_MOVEMENT ×2, DELAYED_TV_CLOSURE ×2, PUMP_TAGGING_UP; fillage 24.9–100.0 %; card max 7,019.4 | 3,655 | mixed; the verdicts were placeholders |
| `docs/reports/modules/fender_design/fender-design-generic.xlsx` | Methods!B6 clamps the ROM 2.0-11 velocity to the table edge: 0.45 m/s at 1,500 t | `#N/A`, as main's `rom_velocity` refuses below 2,000 t (#4979). The generic case gives 0.15 m/s and utilisation 1.0806961587921757 in both. | 1 formula | unsafe: a number where main refuses |

Table 1. Stale files replaced by their rebuilt copies.

Two changes to the builder were needed before the field-health dashboard could be rebuilt:
- **Fillage percentage.** `examples/domains/artificial_lift/field_troubleshooter.py` multiplied `pump_fillage` by 100, but `AnalysisResults.pump_fillage` is already a percentage (`dynacard/constants.py`). The rebuilt page would have shown 8,850 %.
- **Well order.** The well files are now read in sorted order, so the dashboard order no longer depends on the file system.

`config/report_template_consumers.json` records the bytes of the three cathodic-protection reports. It is refreshed with `scripts/maintenance/report_template_inventory.py --write`, as its docstring directs after an inspected change. It is an inventory snapshot, not a review record.

## Pinned, not changed

| File | Difference on main | Pin |
|---|---|---|
| `examples/structural/output/ship_panel_buckling_brief.pdf` | AH36 minimum plate at σx 150 MPa: 13.000 mm, not 11.000 mm. Grade A: 16.000 mm, not 12.500 mm. Allowable stress at 14.000, 16.000 and 18.000 mm: 150, 160 and 160 MPa, not 210, 210 and 220 MPa. The overall column can govern. Unsafe side. | `.legal-uninspectable-baseline.txt` line 302: "regenerate after reviewing the content" |
| `docs/api/cfd/cases/wave_excited_body/rao_reference_capytaine.csv` | Peak heave RAO 2.21464, not 2.20082 (+0.63 %). Capytaine 3.1.0, not 2.3.1; the solver version, not repository code. | Frozen reference of the non-rebuildable `wave-excited-body` pages (`PAGE_EXCLUSIONS`). Replacing it alone would put those pages out of step, so it is an owner decision. |
| `docs/reports/2026-10-09-compute-program/barge-capytaine.json` | Capytaine 3.1.0 against 3.0.0: B33 −0.42 % at ω 1.39 | sha256 in `docs/domains/hydrodynamics/parametric-rao/manifest.json`; dated evidence |
| `docs/reports/fowt-volturnus-mooring-analysis.html` | Full recompute: max utilisation +3.9e-9 relative (Capytaine round-off). The page's displayed numbers are identical. | `docs/audits/module-report-evidence.json` |
| `examples/ansys/{padeye,mudmat,pressure-vessel}/*.inp`, `examples/ansys/cylinder-benchmark/*` | Rebuilt numbers match; line endings differ | `examples/ansys/licensed-examples-manifest.json`; `cylinder_reference_provenance.py` |

Table 2. Files a review record or digest pins, with the difference found.

## Matching main

The following were rebuilt and match:
- **docs/api:** 47 generated pages and data files, byte-identical in a shadow run of `scripts/check_generated_html.py`.
- **docs/reports:** 92 rebuildable files, including all 10 module reports, the GIS and riser fatigue reports, the fender study pages and charts, the pipeline FFS page, the riser pipe comparison, the padeye page and the VIV screening.
- **GTM demos:** results 01–05, 08 and 10, with their reports, parametric cases and goldens; `calc_results.json`; the vessel comparison matrix.
- **Media:** the six GIF animations, whose recorded result digests match main.
- **examples, outside the demos:**
  - the jack-up failure sequence and soil sensitivity;
  - crack-growth scatter (10 CSVs);
  - the offshore container and mooring study charts;
  - the ANSYS and worked-calculation decks;
  - the report-pack data;
  - the pressure-vessel metal-loss outputs;
  - the floating-wind chain, riser-joint FFS and hull-wastage reports;
  - berth mooring, weld fatigue and the legacy FFS dashboard;
  - the wall-thickness quick-check caches;
  - the wind energy results;
  - roll damping;
  - the report evaluations (hull roll 15/15, sloshing 18/18, CP anode 73 match, plus 12 that need network sources).

## Not rebuildable from this repository

| Files | Reason | Proposal |
|---|---|---|
| CFD sloshing, KCS, McCamy-Fuchs and wave-excited-body run results and visualisations in `docs/api/cfd` | Need OpenFOAM runs or their work directories | keep |
| AQWA and OrcaWave RAO data; OrcaFlex and ANSYS records; solver-start, outlet-vent and paused-run records | Licensed or solved-run evidence | keep |
| Dated reports in `docs/reports` (2026-08 to 2026-11), review records, abstracted-hull and DWG plans | Dated evidence, pinned in `docs/audits/module-report-evidence.json` and `docs/plans/evidence` | keep |
| `docs/reports/2026-10-09-compute-program/*.html` (3) | `build_reports.py` needs run outputs and receipts held outside the repository | keep |
| `examples/reporting/*.html` (19) | Rendered by an external report skill; a test ties them to their YAML | keep |
| `examples/demos/gtm/results/structure_comparison_matrix.json`, GTM docs | Hand-kept; a test checks the matrix against the results | keep |
| `examples/installation/output/go_no_go_crane_curves.json` | Numbers match; the committed labels are anonymised by hand | keep |
| `examples/hydrodynamics/diffraction/decks/*` | Solver input decks. Main no longer writes the Sleipnir deck, and others gain fields. | regenerate in a separate reviewed change |
| `examples/domains/fatigue/advanced_examples/test_outputs/*.png` (4), `examples/domains/fea/riser_profiles/*.png` (2), `examples/domains/artificial_lift/dynacard_failure_modes.html`, `dynacard_report.html` | No script; already in `docs/archive/archive-candidates-2026-10-08.csv` | remove |
| Weather downtime study, jack-up screening inputs, NAIP imagery, OC4 retained runs, CalculiX benchmark | Need hash-pinned raw data, network sources, Gmsh or CalculiX | keep |

Table 3. Files no script in the repository can rebuild here, with the reason and a proposal.

## Issue #4389

The issue's work is on main:
- **Test.** The closed-form test (PR #4391) checks the Large PLV, 30 m, 24 in case against a hand calculation from the case inputs: combined stress 305.478 MPa, utilisation 0.94704, MARGINAL.
- **Media.** The demo media were re-rendered in `77f96c1f2`. The committed demo 04 GIF shows combined stress, with 85.5 %, 88.2 % and 85.2 % MARGINAL at 12, 16 and 20 in.
- **Digests.** `tests/pipelay/test_gtm_media_sources.py` ties each GIF to the current results digest.

What remains is closing the issue and the owner's decision on reissuing any published copy.

## Open

- **Ship panel brief.** The PDF needs a reviewed regeneration and `scripts/legal/check_identifiers.py --update-baseline`.
- **Dynacard classifier.** The rebuilt dynacard report classifies the SIM-NORMAL card as TUBING_MOVEMENT at 99.9 % confidence; the committed page called it GAS_INTERFERENCE. The classifier or the demo inputs on main need review.
- **Riser joint FFS README.** Its `engine(inputfile=...)` command raises `KeyError` from the repository root; `python -m digitalmodel input.yml` works.
- **Tests that rewrite committed files.** The GTM CLI and golden tests rewrite the committed demo 01–05 reports, `results/demo_01_freespan_results.json` and a parametric manifest in place when run.
