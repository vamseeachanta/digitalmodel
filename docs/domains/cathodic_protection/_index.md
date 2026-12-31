# Cathodic Protection

[Formula kernel module report](../../reports/modules/cathodic_protection/index.html): public `_kernels` API, a synthetic anode design worked by hand, sweeps and code-review findings.

## Report portfolio roadmap

The [report review index](reports/index.html), [reporting roadmap](reporting-roadmap.html) and
[issue plan](../../plans/2026-10-03-issue-2281-cp-review-report-portfolio.md)
will bring supported structure/mode reports and allowed benchmark A–E derivatives
into this repository under [#2281](https://github.com/vamseeachanta/digitalmodel/issues/2281).
Constructive implementation was authorized on 2026-10-03. Eleven structure/mode
packs are available as internal drafts; all five private benchmark packs remain
incomplete. Comprehensive human visual review remains deferred and distinct from
engineering acceptance. Reproduction and review constraints are in the
[portfolio guide](report-portfolio-guide.html).

## Benchmark evidence research

[Methodology, source inventory and applicability limits](research/benchmark-methodology.md)
retain evidence criteria for the five incomplete private benchmark packs.
They do not supply missing installed facts or release rights.

## Purpose

Design and assessment of galvanic (sacrificial anode) and impressed-current cathodic
protection for submarine pipelines, ship hulls, fixed offshore structures and subsea
equipment, against DNV-RP-B401, DNV-RP-F103, ABS Guidance Notes (ships, offshore),
ISO 15589-2 and API RP 1632. This directory holds the domain notes, the worked examples that
run through the code, the analysis notes and the technical reviews. The code lives in two
places (below); the worked examples are the contract between the two.

## Use status

Owner decisions 2026-09-27 (epic #2206, D1 revisited) and 2026-10-01 ([#2259](https://github.com/vamseeachanta/digitalmodel/issues/2259)).
The domain is approved for client use on the DNV-RP-B401 offshore, DNV-RP-F103 bracelet,
and rebuilt ABS ships routes, and only subject to an engineer-of-record (EOR) check of
every client deliverable. The four quarantined models stay experimental. The deprecated
ABS ships legacy alias retains the demand understatement identified by the
2026-09-27 benchmark ([#2259](https://github.com/vamseeachanta/digitalmodel/issues/2259),
[#1852](https://github.com/vamseeachanta/digitalmodel/issues/1852)). ABS offshore remains
legacy, uncited and not for client use without an independent check.

| Route / model | Status | Basis |
|---------------|--------|-------|
| `DNV_RP_B401_offshore` (engine adapter) | Client use with EOR check | Cited, edition-keyed B401 tables; seawater, buried and concrete-reinforcement zones; independent seawater/sediment anode families; mutually exclusive multi-component riser or phased riser-base modes; Sec. 7 initial / mean / final checks per component allocation and family; sequential temporary, wet-storage, operating and retrofit assessments |
| `DNV_RP_F103` (engine adapter; runs `design_data.edition`, default 2019) | Client use with EOR check | Cited, edition-keyed F103 tables (`f103_tables.py`); metallic-drop protected length per 2010 §5.6 Eq. (14) or 2019 §6.7 Eq. (16) |
| `DNV_RP_F103_2010` (engine adapter; deprecated alias of `DNV_RP_F103` pinned to edition 2010, `DeprecationWarning`; a different `design_data.edition` raises) | Client use with EOR check | As `DNV_RP_F103`, edition 2010; reproduces results from before the 2019 default |
| `DNV_RP_F103_anode_bank` | Engineering validation required; not for client use | Independent terminal banks; F103:2019 Sec. 6.7 Eq. (9)-(20) and Appendix D.8.5-D.8.10, or the 2010 Sec. 5.6 counterparts; B401 individual-anode resistance |
| `ABS_gn_ships_2018` (engine adapter; key is a documented date misnomer) | Client use with EOR check | New-package December 2017 ABS route converts coating percentages to fractional `fc`, uses cited alloy/current tables, depleted long-flush geometry, and output/layout checks. Owner decision 2026-10-01 accepts the arithmetic-mean coating treatment, depleted long-flush resistance reading, and explicit project dynamic bare-steel current-density input ([#2259](https://github.com/vamseeachanta/digitalmodel/issues/2259)). |
| `ABS_gn_offshore_2018` | Legacy, uncited: not for client use without an independent check | Legacy solver (`base_solvers/hydrodynamics/cathodic_protection.py`), tables not cited |
| `ABS_gn_ships_2018_legacy`, `DNV_RP_B401_offshore_legacy`, `DNV_RP_F103_2010_legacy` | Legacy, uncited: not for client use without an independent check | Deprecated legacy solver paths |
| Stray current (`stray_current.assess_stray_current` / `design_drainage_bond`), fuel-system protection check (`fuel_system_cp.check_protection`), galvanic corrosion (`corrosion_rate.galvanic_corrosion`), ICCP anode life (`iccp_design.anode_bed_design` `estimated_life_years`) | Experimental | Quarantined (#2209): the first three raise `ExperimentalModelError` and the ICCP life is `None` unless called with `experimental=True` |

The status is machine-visible: every engine-adapter route writes
`results["status"]["use_status"]` (`client-use-with-eor-check`,
`engineering-validation-required`,
or `legacy-uncited-independent-check-required`), and the `cathodic_protection.anode_design`
report states it in the Adequacy section and in the route's status detail, so every HTML/PDF
deliverable carries it. `docs/registry/module-routing.yaml` keeps `maturity: beta` (its scale
has no "client use with conditions" value).

For a phased riser-base assessment, add
`inputs.riser_base_assessment` to the existing `DNV_RP_B401_offshore` input.
Its `components[]` flatten to the same cited B401 zones and named anode families
as the ordinary route. `phases[]` consume each installed family's mass in order;
wet-storage consumption therefore reduces the usable mass entering operation.
`retrofit` reports remaining physical/usable mass and additional counts governed
by mass and initial/final output. Component grouping, phase duration/demand,
retrofit inference and an owner-accepted output shortfall are project-practice
inputs with non-empty reasons. Acceptance records never convert the engineering
result from `FAIL` to `PASS`.
Top-level `inputs.components[]` and `inputs.riser_base_assessment` select distinct
calculation modes and are mutually exclusive; combining them raises `ValueError`.

Evidence application (2026-09-29, [#2264](https://github.com/vamseeachanta/digitalmodel/issues/2264)):
provisional records and report provenance now show evidence class and source. EN 50162's
middle resistivity band includes 200 ohm-m; graphite lifetime requires measured mass.
The [verification checklists](standards-inventory.md#8-standards-verification-checklist--evidence-application)
record remaining gaps per value. These observations do not qualify experimental models.

## Module map

### `src/digitalmodel/cathodic_protection/` (package)

| Module | One line |
|--------|----------|
| `__init__.py` | Package entry; re-exports the edition helpers and the calculators below |
| `_edition.py` | DNV-RP-B401 (default 2021) and DNV-RP-F103 (`"2010"`, `"2019"`; default 2019 since 2026-09-27, was 2010) edition normalisation |
| `abs_ships.py` | ABS GN Ships December 2017 external-hull SACP demand, depleted anode, output, layout and governing checks |
| `abs_ships_result.py` | Stable result schema for the rebuilt ABS hull route |
| `abs_ships_tables.py` | Cited ABS GN Ships Tables 1/3/4/5 and alloy-property lookups used by the rebuilt route |
| `anode_depletion.py` | Anode consumption tracking, remaining-life and inspection-interval estimates |
| `anode_sizing.py` | Sacrificial anode sizing per DNV-RP-B401: stand-off, bracelet, flush-mount; McCoy and Dwight resistance |
| `b401_anode_families.py` | Independent B401 anode-family mass, resistance and initial/final output checks using each family's environment and electrolyte |
| `b401_family_route.py` | Engine mapping for named zone-to-family assignments, validation and overall governing margin |
| `b401_family_report.py` | Report tables for explicit zone area basis and per-family electrochemistry/checks |
| `b401_component_route.py` | Multi-component riser demand, electrical-continuity resolution, component allocations and governing checks |
| `b401_component_allocations.py` | Reciprocal allocation validation and component-level mass/current-output adequacy checks |
| `b401_component_connectivity.py` | Component-local environment validation and life-filtered electrical-continuity paths |
| `b401_component_report.py` | Component demand, hosted-family, allocation, continuity, reconciliation and citation report tables |
| `b401_component_zones.py` | Component-zone demand and fail-closed edition-specific F103 coating applicability |
| `b401_structures_phases.py` | Sequential installed-mass ledgers for temporary, wet-storage and operating phases, retrofit sizing, and fail-preserving accepted-shortfall records |
| `b401_structures_phases_retrofit.py` | Existing-system remaining-mass, depleted-output and combined existing-plus-proposed retrofit checks |
| `b401_structures_phases_schema.py` | Riser-base, foundation, mudmat and hatch-cover composition validation plus edition-specific B401 rule citations |
| `b401_structures_phases_report.py` | Report tables for component composition, phase balances, retrofit results and owner shortfall dispositions |
| `api_rp_1632.py` | API RP 1632 galvanic CP of underground tanks and piping |
| `coating.py` | Coating breakdown factors (initial, mean, final) and coating-life estimates: paint categories per DNV-RP-B401, linepipe coatings per DNV-RP-F103 |
| `corrosion_rate.py` | CO2 corrosion-rate models (de Waard-Milliams, Norsok M-506), a pitting-rate estimate and an experimental galvanic model |
| `cp_monitoring.py` | Reference electrodes, data loggers, remote monitoring and alarm thresholds |
| `cp_reporting.py` | CP assessment report generation: compliance checks, survey comparison, recommendations |
| `report_adapters.py` | `report:` consumers of the standard HTML/PDF engine (`anode_design` for every engine-adapter route, `assessment` for `CPAssessmentReport`); see [reporting/standard-report-engine.md](../reporting/standard-report-engine.md) (CP consumer section) |
| `cp_survey.py` | Survey data interpretation: potential mapping, attenuation curves, DCVG/ACVG, CIS |
| `dnv_rp_b401.py` | DNV-RP-B401 (2005 to 2021) sacrificial anode design chain incl. F103 protected length |
| `dnv_rp_f106.py` | DNV-RP-F106 factory-applied external pipeline coating selection and inspection subset |
| `fuel_system_cp.py` | Impressed-current CP for buried generator fuel piping (extends API RP 1632) |
| `iccp_design.py` | ICCP system design: rectifier sizing, anode beds, experimental anode life, cable sizing |
| `iso_15589_2.py` | ISO 15589-2 offshore pipeline galvanic CP design |
| `marine_cp.py` | Deprecated facade over `marine_structure_cp`: multi-zone inputs with B401 current densities by climatic region and depth band |
| `marine_structure_cp.py` | Zone-based CP for platforms, jackets, monopiles and subsea structures; retrofit assessment |
| `pipeline_cp.py` | Pipeline CP per NACE SP0169 / ISO 15589-1: current density, anode spacing, potential criteria. Separately, a holiday-detection voltage helper: FBE per NACE SP0490 section 5, other coatings delegated to `dnv_rp_f106.py` (DNV-RP-F106 Annex 1) |
| `pipeline_anode_bank.py` | Typed F103 terminal-bank design: grouped resistance, pipeline plus structure demand, conservative attenuation envelope, isolated-bank protected length (2010 §5.6 Eqs. (16)–(17), 2019 §6.7 Eq. (20)) and far-end potential check |
| `stray_current.py` | AC/DC interference assessment and mitigation (drainage bonds, polarisation cells) |

### Legacy solver (router used by the worked examples)

`src/digitalmodel/infrastructure/base_solvers/hydrodynamics/cathodic_protection.py` —
`CathodicProtection.router(cfg)` accepts exactly five `inputs.calculation_type` keys:

| Router key | Standard | Helper module |
|------------|----------|---------------|
| `ABS_gn_ships_2018` | ABS Guidance Notes on Cathodic Protection of Ships, December 2017 (key misnamed; not renamed) | engine adapter |
| `ABS_gn_ships_2018_legacy` | Deprecated legacy ABS ships path (uncited) | engine adapter |
| `DNV_RP_F103_2010` | DNV-RP-F103 October 2010 (the engine adapter maps 2016 to the 2019 republication with a warning); legacy-router key only, the engine-adapter key is `DNV_RP_F103` | in-file; `cp_DNV_RP_F103_2010.py` is an older standalone |
| `ABS_gn_offshore_2018` | ABS Guidance Notes on Cathodic Protection of Offshore Structures, December 2018 | in-file |
| `DNV_RP_B401_offshore` | DNV-RP-B401; `design_data.edition` selects 2005 / 2010 / 2017 / 2021 (requires #2207 or later); reports initial / mean / final demand, `governing_case`, `recommended_anode_count`, `provenance` and `citations` | `cp_DNV_RP_B401_2021.py` on `b401_tables.py` |

Related: `cp_sacrificial_anode_b401.py` (shared B401 sizing equations), `cp_astm_g42.py`,
`cp_astm_g80.py`. `digitalmodel.infrastructure.common.cathodic_protection` is a deprecated
import shim for the same class.

### Tables added by #2207

`src/digitalmodel/cathodic_protection/b401_tables.py` and `f103_tables.py` — cited,
edition-keyed DNV-RP-B401 (Tables 10-1 / 10-2 by climate × depth band, Table 10-3 / A-3 /
8-3 by reinforcement-steel area, Table 10-4 by category × depth band, Sec. 6.3 buried,
and Tables 10-6 / 10-7 / 10-8) and DNV-RP-F103 table modules. Concrete reinforcement
demand holds the single Table x-3 mean density constant across the three sizing phases;
the table does not provide separate initial/final values. Named anode families select the
Table x-6 capacity and closed-circuit potential by seawater/sediment environment and, for
2021, by anode surface temperature.

### Multi-component riser extension

`DNV_RP_B401_offshore` selects component mode when `inputs.components[]` is present.
Each component supplies its own `zones[]`, `environment` and `design_life_years`.
`inputs.anode_families[]` names the physical host through
`installed_on_component`; `inputs.allocations[]` assigns every protected component a
positive capacity fraction, normalized to one per family; and
`inputs.electrical_continuity[]` states each available connection and duration. Flat
`structure`, top-level `environment` and component inputs are mutually exclusive.

Coated riser joints may set a zone `coating.basis` to `f103_linepipe` or
`f103_field_joint`, with an explicit F103 `edition`; the result and report retain the
edition-specific table citation. Linepipe use is restricted to riser-pipe-joint
components and validates the requested concrete flag against the actual cited row.
Field-joint rows remain `NOT_EVALUATED` because the tabulated prose compatibility is not
yet a qualified linepipe-pair model. Component mode returns `results.mode =
"b401_components"`, per-component demand and allocation checks, physical family totals,
overall reconciliation, and the governing component/family/case. The standard
`cathodic_protection.anode_design` report renders those records.

## Worked examples (`examples/`)

Every ```python block in these files is executed by
`tests/cathodic_protection/test_worked_examples.py`; blocks tagged `# not-runnable: <reason>`
are skipped.

| File | One line |
|------|----------|
| [`example-01-pipeline-dnv-f103-2010.md`](examples/example-01-pipeline-dnv-f103-2010.md) | Submarine pipeline, 3LPE, 10 km, DNV-RP-F103:2010; Variant B: FBE 24-inch line with the anode spacing check |
| [`example-02-ship-hull-abs-gn-ships-2017.md`](examples/example-02-ship-hull-abs-gn-ships-2017.md) | FST hull, 100 % coated, ABS GN Ships 2017; Variant B: 95 % coated hull with the disbonding term |
| [`example-03-platform-abs-offshore-2018.md`](examples/example-03-platform-abs-offshore-2018.md) | Fixed jacket, tropical, 50 m, ABS GN Offshore 2018 |
| [`example-03-platform-dnv-b401-offshore.md`](examples/example-03-platform-dnv-b401-offshore.md) | Fixed jacket, temperate 0–30 m, Category III, 25 yr, `DNV_RP_B401_offshore` route |
| [`calc-001-abs-gn-ships-2017-fst-hull.md`](examples/calc-001-abs-gn-ships-2017-fst-hull.md) | Abstracted FST hull anode design, ABS ships method, 5-yr with 15/25-yr sensitivities |
| [`calc-002-dnv-f103-2010-anode-depth-salinity.md`](examples/calc-002-dnv-f103-2010-anode-depth-salinity.md) | Depth/salinity resistivity profile feeding calc-001 (not runnable; resistivity helper pending) |
| [`calc-003-dnvgl-f103-2016-flowline-flet-to-flet.md`](examples/calc-003-dnvgl-f103-2016-flowline-flet-to-flet.md) | Deepwater flowlines protected from FLET anode banks, DNVGL-RP-F103:2016 (routed through the 2010 route) |
| [`calc-004-dnvgl-b401-subsea-riser-base.md`](examples/calc-004-dnvgl-b401-subsea-riser-base.md) | Subsea riser base structures, DNVGL-RP-B401:2017, 27 yr |
| [`calc-005-dnvgl-b401-riser-base-foundation.md`](examples/calc-005-dnvgl-b401-riser-base-foundation.md) | Riser base foundations (mud mat + hatch covers), DNVGL-RP-B401:2017 |
| [`calc-006-dnvgl-b401-walking-mitigation.md`](examples/calc-006-dnvgl-b401-walking-mitigation.md) | Runnable de-identified mattress/pipe-clamp composition with seawater, reinforcement and buried zones plus separate seawater/sediment anode families |
| [`calc-007-dnvgl-b401-f103-design-basis-all.md`](examples/calc-007-dnvgl-b401-f103-design-basis-all.md) | Field CP design basis (B401:2017 + F103:2016 + ISO 15589-2); reference data, not routed |
| [`calc-008-dnv-b401-2005-slhr-deepwater.md`](examples/calc-008-dnv-b401-2005-slhr-deepwater.md) | Single-leg hybrid risers, DNV-RP-B401:2005, 22 yr, tropical |
| [`calc-009-dnv-b401-2005-fsr-temporary.md`](examples/calc-009-dnv-b401-2005-fsr-temporary.md) | Temporary free-standing riser, 6-month life, DNV-RP-B401:2005 / NACE SP0176 |
| [`calc-010-dnv-b401-2021-fst-design-philosophy.md`](examples/calc-010-dnv-b401-2021-fst-design-philosophy.md) | FST hull CP philosophy and SACP sensitivity, DNV-RP-B401:2021, 25/40 yr |
| [`calc-011-abs-gn-ships-2017-fst-cp-specification.md`](examples/calc-011-abs-gn-ships-2017-fst-cp-specification.md) | FST hull CP specification, ABS GN Ships 2017, 5 yr, 0.325 Ω·m |

## Domain notes

| File | One line |
|------|----------|
| [`literature.md`](literature.md) | Introduction, salinity/resistivity data, standards on file, references, vendors |
| [`abs_ship_sacrificial_anode.md`](abs_ship_sacrificial_anode.md) | Sacrificial anode methodology per the ABS ships Guidance Notes (sections 4–7) |
| [`ship_cp_requirements_abs.md`](ship_cp_requirements_abs.md) | Design-data checklist for ship CP per ABS (vessel, environment, coating, anodes, ICCP) |
| [`anode_material.md`](anode_material.md) | Aluminium vs zinc vs magnesium anodes and salinity |
| `cp_calculation.puml` / `.png`, `cp_highlevel_workflow.puml` / `.png`, `fst_cp_work.puml` / `.png` | Workflow diagrams |
| `cp_ship_typical_design_currents.PNG`, `sa_slender_anode.png`, `image.png` | Figures referenced by the notes |
| `references/` | Reference figures |

## Analysis notes (identifiers redacted under #2155 and #2167)

- Contractor CP comparison note: removed from the public tree under #2167 (a private copy is kept)
- [`COATING_COMPARISON_ANALYSIS.md`](COATING_COMPARISON_ANALYSIS.md)
- [`CP_ANALYSIS_FINDINGS.md`](CP_ANALYSIS_FINDINGS.md)
- [`cp_bug_fixes_summary.md`](cp_bug_fixes_summary.md)
- [`standards-inventory.md`](standards-inventory.md) (standards inventory)

## Reviews

- [`technical-quality-review-2026-09-24.md`](technical-quality-review-2026-09-24.md) — technical-quality review of the CP code and docs
- [`session-handoff-2026-09-27.md`](session-handoff-2026-09-27.md) — what the 2026-09 review and remediation delivered, current use status, open items
- [`session-handoff-2026-10-01.md`](session-handoff-2026-10-01.md) — 2026-09-27 to 2026-10-01: benchmarks, structures, ABS rebuild, evidence research; handover prompt for a Codex agent
  (section 6 is the source of the #2214 documentation work)
- [`technical-quality-review-2026-09-25-human-decisions.html`](technical-quality-review-2026-09-25-human-decisions.html) — owner decisions D1–D12 on that
  review (D11: brochure removed; D12: examples/index rework)

## Tests and fixtures

| Location | Covers |
|----------|--------|
| `tests/cathodic_protection/` | Package modules (one `test_<module>.py` each), B401 edition foundation and divergence baseline, multi-component and phased/retrofit route tests, `test_worked_examples.py` (this directory's examples) |
| `tests/fixtures/cathodic_protection/workflow_inputs/multi_component_riser.yml` | De-identified, rounded hybrid/free-standing riser component contract with stand-off, flush and bracelet families |
| `tests/fixtures/cathodic_protection/workflow_inputs/riser_base_phased.yml` | De-identified riser-base component, sequential phase and retrofit assessment contract |
| `tests/specialized/cathodic_protection/` | Legacy router: ABS ships and ABS offshore 2018 calculations; `conftest.py` fixtures |
| `tests/marine_ops/marine_engineering/test_cathodic_protection_dnv.py` | Legacy router: DNV-RP-F103:2010 (calibrated by `f1a1b05f`, #573) |
| `tests/benchmarks/test_cp_benchmarks.py` | CP benchmarks |
| `tests/fixtures/test_vectors/cathodic_protection/*.yaml` | Test vectors: B401 anode count/mass/resistance, coating breakdown, current demand, sacrificial anode; F103 protected length; ISO 15589-2 pipeline; API RP 1632; fuel-system CP |

## Plans

- [`docs/plans/2026-09-25-issue-2214-cp-docs-examples-index-brochure.md`](../../plans/2026-09-25-issue-2214-cp-docs-examples-index-brochure.md) (this rework)
- [`docs/plans/2026-05-05-issue-573-dnv-rp-f103-cathodic-protection-calibration.md`](../../plans/2026-05-05-issue-573-dnv-rp-f103-cathodic-protection-calibration.md) (closed)
