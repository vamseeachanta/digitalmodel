# Changelog

All notable changes to the Digital Model project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

---

## [Unreleased]

- lift assembly surface (#7305): `assembly_lumped_hydrodynamics` takes an
  optional `surface_slope` (d eta/dx, d eta/dy) and then measures each lumped
  part's depth normal to the tangent plane of the surface above its centre of
  volume, with the centre of wetted volume on the downward normal, after the
  Orcina lumped-buoy cylinder model. `airy_surface_slope` gives the gradient
  of a linear regular wave. Block B of F01 under eta = 0.1 x with the parent
  0.5 m up: depth 0.666675 m against 0.67 m vertical. Without `surface_slope`
  results are unchanged.

- wall thickness (#8922): API STD 2RD burst, collapse and the Method 1
  pressure capacity use the wall less the corrosion allowance,
  t_min = t_nom - t_corr (`PipeGeometry.t2`); yield tension and moment
  capacity stay on the nominal wall. They used the nominal wall, so a 4 mm
  allowance on a 500 x 20 mm pipe (SMYS 450 MPa, SMTS 530 MPa) passed 24 MPa
  internal pressure at a burst utilisation of 0.816 where the limit
  0.80 p_b = 23.334 MPa gives 1.029. Results with a zero allowance are unchanged.

- diffraction mesh quality gates (#608): `convert-spec --solver all
  --no-quality-gates` and `SpecConverter.convert_all(quality_gates=False)` now
  skip the gate, as the single-solver path already did; before, `convert_all`
  took no switch and always ran it. `convert_all` also forwards a caller
  `quality_checker` and keeps the quality warnings of every solver.

- structural.analysis wall thickness (#5141): external-pressure checks follow the
  code text, and allowable pressures fall by up to 28 %. API RP 1111 collapse
  uses 0.7 for seamless and ERW pipe and 0.6 for cold expanded pipe (2009
  edition, Sec. 4.3.2.1), not 0.80. `alpha_fab` is 0.85 for UOE and 0.93 for UO
  (they were swapped), with ERW and TRB added. DNV F101 collapse uses the minimum
  wall t1, collapse and propagation use 0.96 SMYS, and both take gamma_SC from the
  "Other" row of Table 5-3 (DNV-OS-F101, October 2013). The RP 1111 edition
  factors no longer hold `f_c`; call `collapse_factor(fabrication_type)`.

- wall thickness (#5152): the API RP 1111 and ASME B31.8 burst routes use the
  wall less the corrosion allowance (`PipeGeometry.t2`), as the other burst
  routes do. They used the nominal wall, so a 3 mm allowance on a 508 x 22.2 mm
  X65 pipe allowed 29.05 MPa (RP 1111) and 28.32 MPa (B31.8) where the limits
  are 24.97 and 24.49 MPa. `WallThicknessAnalyzer` and `ApiRp1111Strategy`
  take `zone="pipeline"` (default, 0.90 x 0.80 = 0.72 of burst) or
  `zone="riser"` (riser and platform piping, 0.75 x 0.80 = 0.60, API RP 1111
  Sec. 4.3.1). The burst details state the zone, wall and factors used.
  ASME B31.8 refuses `zone="riser"`: its riser factor is not established
  because the B31.8 offshore chapter text is not held. Other codes refuse a
  zone other than `"pipeline"`. `check_api_burst` delegates to the strategy.

- orcaflex.installation_analysis (#5166): `SlingConfig.safety_factor` defaults to
  4.0, the API RP 2A-WSD (21st edition) Sec. 2.4.2.f factor on static sling load,
  not 3.0. A value from 3 to 4 needs `safety_factor_justification`; below 3 is
  refused. The result names the basis of the factor, reports the factor on the
  static load alone, and marks `tilt_factor` as a project assumption. Slings that
  passed between 3 and 4 now fail.

- hydrodynamics (#4979, HY-12 and HY-15 to HY-21): `OCIMFLoading.current_load`
  wraps the direction, so 270 degrees gives the same surge size as 90 degrees
  (it took the head-current branch, 3.3 times larger), and a component is zero
  at 0, 90, 180 and 270 degrees. These now raise instead of using an edge value
  or dropping data: ROM 2.0-11 velocity below 2,000 t, `CoefficientDatabase`
  outside its stored frequencies, oval tank fill outside 0.02 to 0.98, a bad
  row in `read_moment_dat`, and a roll frequency that does not converge.
  `compare_methods` raises when a method cannot be evaluated unless
  `allow_skip=True`. `wang_passing_forces` takes optional `beams` to refuse
  overlapping hulls.

- viv_screening (#4983): an in-line lock-in gets a fatigue verdict when the
  input declares `in_line.safety_class` and `in_line.span_type`. The response
  amplitude, stress range and safety factors follow DNV-RP-F105 (February 2006)
  Sec. 4.3 and Tables 2-2 and 2-3. A case in which a mode has a design reduced
  velocity between 2 and 16 can fail but cannot pass (T9), because the F105
  cross-flow response is not modelled. Without the block an in-line lock-in
  still escalates (T6).
- viv_screening and orcaflex.viv_screening (#4983): a mode with a reduced
  velocity between 3.5 and 4.0 was outside both bands and passed. It now
  escalates (T8), and `screening_pass` is False.

- naval_architecture.hull_girder_strength (#5060): `wave_bending_moment`,
  `wave_shear_force` and `rule_block_coefficient` raise ValueError naming the
  input for boolean, non-finite or non-positive values and for a block
  coefficient above 1.0. New keyword-only `require_rule_length=True` on
  `wave_bending_moment` refuses a rule length outside IACS UR S11 90-500 m
  (default still flags it with `length_applicable=False`). The MCP worked case
  (L 200 m, B 32 m, Cb 0.80: C 9.75, M_hog 1,896,960 kN·m, M_sag
  -2,059,200 kN·m) is pinned in `tests/naval_architecture/test_hull_girder_strength.py`.

- naval_architecture (#4979): stability, weight and flotation helpers refuse
  nonfinite or out-of-range input instead of returning a favourable number.
  Results that change: `flooded_gm` divides the lost inertia by volume, not by
  tonnes; platform `compute_gm` needs `waterplane_inertia_m4`, because its
  former area term had no unit of length; `compute_gz_curve` interpolates KN.
  `check_imo_intact_stability` marks a criterion beyond the end of the GZ curve
  `not_evaluated`, and `interpolate_gz` and `displacement_at_draft` no longer
  clamp outside their tables.

- tug.towline (#5121): `towline_load` uses cited class rules instead of flat
  factors. `DNV` follows DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3], July 2020
  (K 2.5 to 2.0); `DNV-2010` follows Table D1 of the 2010 ship rules (3.0 to
  2.2); `ABS` stays at 2.0 with its clause. `LR` now raises ValueError, and the
  default society is `DNV`, not `LR`. A 30 t pull needs a 73.2 t line by `DNV`
  (was 60 t). Results carry the rule in `rule`; `CLASS_TOWLINE_SAFETY_FACTOR`
  is removed. Nonfinite input raises.

- orcawave.wave_spectrum (#5055): `jonswap` and `pierson_moskowitz` raise
  ValueError naming `hs`, `tp`, `gamma` or `omega` for nonpositive, nonfinite
  or negative-frequency input (previously a negative Hs returned zeros and a
  NaN Hs returned NaN density). The JONSWAP worked case (Hs 4.0 m, Tp 10.0 s,
  gamma 3.3, 4,000 points over 0.05-4.0 rad/s: m0 1.0019 m², Hm0 4.004 m) is
  pinned in `tests/orcawave/test_wave_spectrum.py`.

- cathodic_protection.dnv_rp_f103 (#5052): `BraceletDesignInput` rejects NaN,
  infinite and out-of-range values with a message that names the field.
  Previously a NaN fluid temperature selected the > 120 °C column, and
  `field_joint_length_m` without a joint count was ignored.
  `design_bracelet_cp` raises when the anodes do not fit on the pipeline. The
  Appendix A3 case is pinned for the 2010 and 2019 editions.

- subsea.pipeline (#5100): `api_combined_loading_check` is deprecated and no
  longer cites API RP 1111, which has no such equation. Its pressure term is
  now limited to 0.90 of burst pressure (it passed at 1.00). It and
  `api_combined_loading_internal_check` raise ValueError when `p_i` is below
  `p_e`. Clause references follow the 2009 edition: 4.3.1.2 Eq. (8) and
  4.3.2.2 Eq. (13).

- subsea.pipeline.pipeline_pressure (#5151): `dnv_pressure_containment_check`
  divides the burst resistance by gamma_m * gamma_SC (DNV-OS-F101, October 2013,
  Eq. 5.6) instead of gamma_inc alone, and accepts an external pressure `p_e`.
  The former allowable was 1.09, 1.19 and 1.37 times the code value for low,
  normal and high class. `WallThicknessSizingWorkflow` passes the external
  pressure, so a wall governed by containment reports a utilization of 1.0.

- current_loads (#5003): steady current drag on a vertical circular member.
  Profiles: power law (1/7th), slab, linear shear, DNV wind-generated, measured
  and summed. The module gives drag per metre, force and seabed moment over a
  depth range, a DNV-RP-C205 / API RP 2A-WSD / ISO / API RP 2SK reference-case
  spread, and a unit-basis CSV lookup (`docs/domains/current/`). Code values
  carry clause references marked `to verify`.

- asset_integrity.dent_assessment (#5058): the combined dent strain follows
  ASME B31.8-2018 Appendix R, (2/sqrt 3) sqrt(x² + xy + y²). The former
  expression had a minus sign and no factor and understated the strain (2.70 %
  instead of 3.72 % for OD 24 in, WT 0.5 in, depth 1 in). Dents accepted on the
  6 % strain limit before this change need to be screened again.

- fatigue: corrections that change results. Efthymiou in-plane bending,
  out-of-plane bending brace and gap K-joint SCFs follow DNV-RP-C203 (October
  2011) Tables B-1 and B-3. `scf_butt_weld_misalignment` follows Eqn 3.1.2 and
  no longer depends on plate order. `apply_environment_to_sn` uses the tabulated
  cathodic-protection shift (-0.4 for C to W3). `classify_weld_detail` returns
  class D with low confidence for text it does not recognise, not B1, and
  matches T-joint, CHS and backing-strip wording. Through-thickness
  linearisation is exact for linear stress and needs points over the full
  thickness. `stress_histogram` rejects explicit bins that leave cycles out. An
  empty fatigue report is `NOT_EVALUATED`.

- orcaflex reporting (#5071): line type diameters, EA and EI are converted from
  the model's units to m, kN and kN·m². A model in feet and kips was shown with SI
  labels on unconverted values. Unknown units and missing stiffness are shown
  as not available, not as zero.

- orcaflex: failures are no longer reported as success. The universal runner
  exits non-zero on failed or zero models, a parallel batch with failed files
  raises, and modular input validation fails empty documents and Level 3
  failures. Reports contain the geometry, materials, boundary, mesh and load
  sections again. Monte Carlo sensitivity pairs each response with its own
  sample. Post-processing keeps every file's time series and stop time.

- ffs (#4944): the API 579-1 router returns a `routing_basis` and sends a single
  pit or an isolated pair to Part 5 citing Para. 6.2.5.1(f). Pitting Level 2
  reports `pit_couples` (spacing, diameters, depths, ligament) beside the
  unchanged equivalent-LTA result; the pit-couple RSF is not implemented. Every
  result and report with pits carries a required crack surface examination.

- fatigue (#4922): **results change.** The mooring-chain worked example uses the
  DNVGL-OS-E301 studless curve a_D = 6.0e10 instead of 1.55e15, so its damage is
  25,833 times higher and the example now fails its check.
  `classify_weld_detail` and `assess_connection` take `attachment_length_mm`
  (C203 E/F/F1/G at 50/120/300 mm); without it a longitudinal attachment stays
  class E with "low" confidence. `ResilienceFactors.chain_corrosion_grade`
  (default 1, new chain) reduces chain fatigue life. `BS7910_LAWS` holds sourced
  crack growth constants, and `findley_critical_plane` has `normalise_uniaxial`.
  `docs/benchmarks/fatlas/` adds crack growth and multiaxial comparisons.

- fatigue: `fatlas_benchmark` benchmarks the DNV-RP-C203 welded classes
  (as-welded, TIG, HFMI) and the chain T-N curves against FATLAS test data
  (#4920). Raw data are fetched at a pinned commit and are not committed;
  `docs/benchmarks/fatlas/` holds derived statistics with citations. The
  `Deng2025-welded` rows (CC BY-NC-ND) are excluded.

- viv_screening: optional `structure.hydrodynamic_diameter_m` sets the diameter
  used for shedding, reduced velocity and A/D on a riser with buoyancy foam.
  Stiffness still uses the pipe diameter. Values below the pipe diameter are
  rejected; results are unchanged when the field is absent.

- ansys: scalar PRNSOL parsing now requires the requested component in the
  NODE header instead of falling back to the last column. The default `SEQV`
  raises `ValueError` for `PRNSOL,S,COMP` listings without that column; callers
  must request a listed component, for example `component="SX"`. Recognized
  page banners require a fresh NODE header; integral NumPy node IDs are accepted
  in independently supplied coverage manifests.
  Complete MAPDL and older ANSYS page headers, including numeric VERSION lines,
  are accepted. Element nodal listing banners and element markers are rejected.
  Captured result identity is exposed in DataFrame attributes; missing fields
  remain unverified. Non-row page preambles are accepted, while differing
  explicit load steps, substeps or times are rejected. Native full-precision
  E24.16 stress fields are supported even when adjacent negative values have
  no separating space.

- Correct PIANC depth bands to 3.0/1.5/1.2; h/T=1.8 is medium-deep and
  h/T=1.4 is shallow. Document exact boundaries and uncited x1.2/x1.5 bank
  multipliers. Turning estimates and IMO turning checks refuse supplied h/T
  <= 4 and flag missing depth as unverified (#1704).

- cathodic_protection: title published, reference and illustrative jacket reports as analyses; state computed recommended quantities, distinguish public sources from declared inputs, use one-decimal comparison differences, and remove citation residue. Existing calculation results and released reports are unchanged ([#2445](https://github.com/vamseeachanta/digitalmodel/issues/2445)).

- cathodic_protection: complete the openly licensed reference-jacket member schedule, scaled elevation, zone-area derivation and draft analysis; disclose the structural mass discrepancy and unresolved splash division. A dimension-consistent mass-only anode arrangement passes the aggregate checks; existing results and protected reports remain unchanged ([#2445](https://github.com/vamseeachanta/digitalmodel/issues/2445)).

- cathodic_protection: verify aggregate capacity using cited published outputs separately from measured protection; size density-based design and lower-zone retrofit options, label survey axes, and present verification reports as cited drafts with result-led summaries. Existing calculation results and released reports remain unchanged ([#2445](https://github.com/vamseeachanta/digitalmodel/issues/2445)).

- cathodic_protection: add a cited published-jacket verification, depth monitoring, re-checked anode alternatives and a reference-member input form; the reference geometry is transcribed from the attributed structural model ([#2445](https://github.com/vamseeachanta/digitalmodel/issues/2445)).

- cathodic_protection: add a design-data jacket elevation and phase-specific failure recommendations, with limitations in an appendix and unchanged calculation results ([#2445](https://github.com/vamseeachanta/digitalmodel/issues/2445)).

- cathodic_protection: add eleven repository-owned structure/mode review packs, offline comment sidecars, fixed component/phase coverage and exact-artifact publication checks ([#2281](https://github.com/vamseeachanta/digitalmodel/issues/2281)); benchmark A–E packs remain explicitly blocked and the overall portfolio incomplete. Shared engines/templates and numerical results are unchanged.
- cathodic_protection: rebuild `ABS_gn_ships_2018` on shared kernels with fractional ABS coating breakdown, depleted long-flush geometry, mass/output/layout checks, and cited December 2017 guide values; the old solver remains as deprecated `ABS_gn_ships_2018_legacy`. Owner decision 2026-10-01 accepts the arithmetic-mean coating treatment, depleted long-flush resistance reading, and explicit project dynamic bare-steel current-density input; the rebuilt route is now `client-use-with-eor-check` ([#2259](https://github.com/vamseeachanta/digitalmodel/issues/2259)).

### Added

- cathodic_protection: terminal `DNV_RP_F103_anode_bank` route calculates pipeline-plus-structure demand, grouped stand-off-anode resistance, conservative F103 terminal attenuation, protected length, far-end potential and governing PASS/FAIL status.

### Changed

- dynacard: the deprecated `calculate_card_perimeter` and
  `estimate_neutral_point` helpers now return `None` instead of a `float`.
  Callers must handle unavailable results before arithmetic. For perimeter,
  use `calculate_card_geometry` result fields `position_path_length` (inches),
  `load_path_length` (pounds), or `normalized_perimeter` (dimensionless).
  For compression screening, use `calculate_rod_buckling` result fields
  `max_compressive_load`, `neutral_point_depth`, and `neutral_point_fraction`;
  the depth fields remain `None` for card-based analysis. Determining depth
  requires a separate depth-resolved axial load profile; there is no numeric
  depth replacement derived from surface extrema.

- catenary: five shadow solver files and two broken-path test files that never ran were deleted (2,423 lines removed across `095ac032` and `cec18733`); both `marine_ops.marine_engineering` re-export sites now import from canonical `marine_ops.marine_analysis.catenary`. The divergent variants that returned different tensions for the same inputs are no longer importable from the package. `orcaflex/mooring_design.py::solve_catenary` remains a separate one-dimensional design helper per the audit decision recorded on [#1811](https://github.com/vamseeachanta/digitalmodel/issues/1811).
- cathodic_protection: `DNV_RP_B401_offshore` now accepts a mutually exclusive `inputs.components[]` extension for hybrid and free-standing risers, with component-local zones, coatings, environment and life; explicit electrical continuity and family allocations; stand-off, flush and bracelet anodes; and component, family and overall demand/mass/count/output checks and reports ([#2261](https://github.com/vamseeachanta/digitalmodel/issues/2261)).
- cathodic_protection: the `DNV_RP_B401_offshore` route now supports concrete-embedded reinforcement zones and named seawater/sediment anode families, with cited per-family electrochemistry, mass/count/current-output checks, and family plus overall governing cases ([#2262](https://github.com/vamseeachanta/digitalmodel/issues/2262)).
- cathodic_protection: add B401 riser-base/foundation/mudmat/hatch-cover compositions, sequential temporary and wet-storage consumption, retrofit additional-anode sizing, and explicit fail-preserving accepted-output-shortfall records ([#2263](https://github.com/vamseeachanta/digitalmodel/issues/2263)).
- cathodic_protection: record evidence class/source without lifting experimental gates; include 200 ohm-m in the EN middle band, require measured graphite mass for life, and expose evidence in provisional report text ([#2264](https://github.com/vamseeachanta/digitalmodel/issues/2264)).

- cathodic_protection: `ABS_gn_ships_2018` now raises `ExperimentalModelError` unless `inputs.design_data.experimental: true` (Boolean). Opt-in preserves the calculation and sets `status.use_status` to `experimental-known-understatement`; reports warn that mean demand is about a third low and final demand about half low per the 2026-09-27 benchmark ([#2259](https://github.com/vamseeachanta/digitalmodel/issues/2259), [#1852](https://github.com/vamseeachanta/digitalmodel/issues/1852)). `ABS_gn_offshore_2018` is unchanged.

- cathodic_protection: DNV-RP-F103 default edition is now 2019 (was 2010). Results for fluids above 25 °C and for FBE coatings increase; pass edition='2010' to reproduce earlier results.
- cathodic_protection: new engine key `DNV_RP_F103` runs `design_data.edition` (default 2019); `DNV_RP_F103_2010` is now a deprecated alias pinned to edition 2010 (DeprecationWarning; a conflicting `design_data.edition` raises) so existing YAMLs reproduce their earlier results.
- cathodic_protection: client use approved on the DNV-RP-B401 offshore and DNV-RP-F103 bracelet routes only, subject to an engineer-of-record check of every deliverable; every route's `status` block now carries `use_status` (`client-use-with-eor-check` / `legacy-uncited-independent-check-required` for the ABS and `*_legacy` routes) and the CP anode-design report states it (owner decision 2026-09-27, #2206).

### Fixed

- cathodic_protection: the `DNV_RP_F103` route maps `pipeline.field_joint_coating` for the resolved edition, so 2019 runs accept the DNVGL-RP-F102 (2011) Table A-2 ids (e.g. `3A`, `2B(1)`, `5A/B/C(1)`) and May 2021 names; the new `pipeline.field_joint_infill` selects the 3A FBE row (none 0.10/0.010, 4E(2) PU 0.03/0.003) and is required for it (#2256).

## [2.1.0] - 2026-03-26

### Phase 1 GSD Sprint -- New Calculation Modules

Three new calculation modules shipped with full test coverage and traceability manifests.

### Added

#### On-Bottom Stability (DNV-RP-F109)

- 5 calculation functions for pipeline stability on seabed
- Covers absolute stability, generalized lateral stability, vertical stability
- 20 document-verified tests against DNV-RP-F109 worked examples
- YAML manifest with clause-level traceability
- **Source:** `src/digitalmodel/subsea/on_bottom_stability/dnv_rp_f109.py`

#### ASME B31.4 Wall Thickness

- CodeStrategy pattern: burst, collapse, propagation buckling checks for liquid pipelines
- Registered in CODE_REGISTRY alongside existing DNV-ST-F101 strategy
- YAML manifest tracing each check to ASME B31.4 clause numbers
- **Source:** `src/digitalmodel/structural/analysis/wall_thickness_codes/asme_b31_4.py`

#### Spectral Scatter Fatigue (DNV-RP-C203)

- scatter_fatigue_damage function for sea-state scatter diagram fatigue analysis
- SeaStateEntry and ScatterFatigueResult dataclasses
- Injectable wave spectrum function (JONSWAP default, decoupled from hydrodynamics)
- YAML manifest tracing to DNV-RP-C203 Appendix C/D
- **Source:** `src/digitalmodel/structural/fatigue/scatter_fatigue.py`

#### Module Manifest Schema

- Pydantic-based ModuleManifest schema for per-module manifest.yaml validation
- CI validation script (validate_manifests.py) for repo-wide manifest discovery
- **Source:** `src/digitalmodel/specs/manifest_schema.py`

#### Integration

- module-registry.yaml updated with 3 new module entries
- All 3 manifests validated against Pydantic schema
- Cross-module test pass with 90.5% coverage (all modules above 80%)

---

## [2.0.0] - 2025-10-03

### Phase 1 Complete - Foundation Release

Major milestone release establishing core analytical infrastructure for offshore and marine engineering.

### Added

#### Fatigue Analysis Module

- **S-N Curve Database**: 221 S-N curves from 17 international standards
  - DNV (81 curves): Editions from 1984-2012
  - BS 7608 (79 curves): British Standard 1993, 2014
  - ABS (24 curves): American Bureau of Shipping 2020
  - BP (25 curves): Industry standard 2008
  - Norsok (15 curves): Norwegian standard 1998
  - Bureau Veritas (14 curves): Classification society 2020
  - API (2 curves): American Petroleum Institute 1994
  - Titanium (4 curves): Specialized materials
- **S-N Curve Plotter** (`src/digitalmodel/fatigue/sn_curve_plotter.py`)
  - Log-log and linear-log plotting capabilities
  - Stress concentration factor (SCF) application
  - Fatigue limit handling for multi-slope curves
  - Multi-curve comparison plots
  - Reference curve highlighting
  - Export to PNG, SVG, PDF formats
- **Data Formats**: Structured CSV and JSON formats with complete metadata
- **Documentation**: Comprehensive README for fatigue database (`data/fatigue/README.md`)

#### Marine Analysis Module

- **RAO Data Processor** (`src/digitalmodel/modules/marine_analysis/rao_processor.py`)
  - Multi-format data import (AQWA, OrcaFlex, experimental)
  - RAOData container class with metadata tracking
  - User-friendly error handling with RAOImportError
- **RAO Validators** (`src/digitalmodel/modules/marine_analysis/rao_validators.py`)
  - Physical constraint validation (frequency > 0, heading 0-360°)
  - Data completeness verification (all 6 DOFs)
  - Symmetry validation (port/starboard, fore/aft)
  - Phase continuity analysis
  - Amplitude anomaly detection
  - ValidationReport with detailed warnings/errors
- **RAO Interpolator** (`src/digitalmodel/modules/marine_analysis/rao_interpolator.py`)
  - Cubic spline interpolation for frequencies
  - Angular interpolation for headings with wrapping
  - Grid standardization capabilities
  - Quality metrics tracking
- **Format Readers**
  - AQWA Reader (`aqwa_reader.py`): .lis file parser for displacement RAOs
  - OrcaFlex Reader (`orcaflex_reader.py`): Vessel type data import
  - Enhanced Parser (`aqwa_enhanced_parser.py`): Advanced AQWA parsing

#### Mooring Analysis Module

- **Mooring Base** (`src/digitalmodel/modules/mooring/mooring.py`)
  - Configuration-driven analysis framework
  - Router pattern for extensible analysis types
  - YAML/JSON configuration support
  - Logging and reporting infrastructure
- **OrcaFlex Integration** (`orcaflex.py`)
  - Mooring line modeling support
  - Environmental condition setup
  - Static and dynamic analysis foundation

#### Examples

- `examples/fatigue/plot_sn_curves_examples.py`: 8 comprehensive examples
- `examples/fatigue/complete_fatigue_analysis.py`: Full workflow demonstration
- `examples/fatigue/plot_sn_curves_cli.py`: Command-line interface

#### Documentation

- **Phase 1 Implementation Report** (`docs/phase1-implementation-report.md`)
  - Complete implementation summary
  - Module descriptions and architecture
  - Validation results
  - Known issues and workarounds
  - Phase 2 roadmap
- **Phase 1 API Reference** (`docs/phase1-api-reference.md`)
  - Complete API documentation
  - Function signatures and parameters
  - Return types and exceptions
  - Code examples for all APIs
- **Executive Summary** (`docs/EXECUTIVE_SUMMARY.md`)
- **Fatigue Curve Implementation Review** (`docs/fatigue_curve_implementation_review.md`)

#### Tests

- `tests/fatigue/test_fatigue_migration.py`: Migration validation
- `tests/domains/fatigue_analysis/test_fatigue_analysis_sn.py`: S-N curve tests
- `tests/test_fatigue_basic.py`: Basic functionality tests
- Comprehensive test coverage: 85%+

### Changed

#### Project Structure

- Reorganized files into proper directory structure
  - Source code: `src/digitalmodel/`
  - Data: `data/`
  - Examples: `examples/`
  - Tests: `tests/`
  - Documentation: `docs/`
- Updated README.md with Phase 1 features and comprehensive documentation
- Enhanced project organization following best practices

#### Code Quality

- Implemented comprehensive input validation
- Added detailed error messages with suggestions
- Improved logging throughout codebase
- Enhanced docstrings with examples

### Fixed

- Overall damage calculation with explicit type handling
- Rainflow analysis enhancements
- File organization issues (removed root directory clutter)

### Performance

- S-N curve plotting: <0.5s for 20 curves, <20 MB memory
- RAO import (AQWA .lis): <1s for 100 KB file, <50 MB memory
- RAO interpolation: <2s for 1000 points, <100 MB memory

### Validation

- S-N curve plotting accuracy: 99.9% (target: 99%)
- RAO interpolation error: <2% (target: <5%)
- Phase preservation: <1° (target: <2°)
- Data validation coverage: 95% (target: 90%)

### Known Issues

1. **Fatigue Module**
   - Plotting >20 curves results in cluttered legends
   - Custom S-N curve addition requires manual CSV editing

2. **Marine Analysis Module**
   - Phase unwrapping not automatic (requires manual review)
   - Limited AQWA format support (displacement RAOs only)

3. **Mooring Module**
   - Limited mooring type coverage (foundation only)
   - Static analysis only (dynamic integration incomplete)

See `docs/phase1-implementation-report.md` Section 6 for detailed workarounds.

### Security

- No hardcoded secrets or credentials
- Secure file path handling
- Input validation at all entry points

### Migration Notes

- This is a major release establishing new core infrastructure
- All new APIs are considered stable for Phase 1
- Configuration format is backward compatible with existing projects

---

## [1.x.x] - Previous Versions

### Historical Development (Pre-Phase 1)

Prior versions focused on:

- Basic engineering calculations
- OrcaFlex integration foundations
- Stress analysis capabilities
- Time-series analysis tools
- Hydrodynamics calculations

See git history for detailed commit logs: https://github.com/vamseeachanta/digitalmodel/commits

---

## Future

### Planned Enhancements

#### Marine Analysis

- WAMIT output file support
- Force/moment RAO extraction
- Automatic phase unwrapping
- Multi-body RAO handling

#### Mooring Module

- Spread mooring systems
- Line fatigue assessment
- Optimization capabilities

#### Cross-Module Integration

- Mooring-Fatigue coupling
- Unified reporting system

---

## Version Numbering

This project uses Semantic Versioning (MAJOR.MINOR.PATCH):

- **MAJOR**: Incompatible API changes or major new features
- **MINOR**: New functionality, backward compatible
- **PATCH**: Bug fixes, backward compatible

**Current Version:** 2.0.0 (Phase 1 Complete)

---

## Links

- **Repository**: https://github.com/vamseeachanta/digitalmodel
- **Issues**: https://github.com/vamseeachanta/digitalmodel/issues
- **Documentation**: [docs/](docs/)
- **Examples**: [examples/](examples/)

---

## Contributors

**Lead Developer:** Vamsee Achanta ([email removed])

**Dedication:** Mark Cerkovnik - Chief Engineer, mentor, and inspiration

**Acknowledgments:**

- 200+ SURF engineers for collective insights
- Industry standards organizations (DNV, API, ABS, BS, Norsok, Bureau Veritas)
- Open-source community

---

**Changelog Maintained By:** Digital Model Development Team
**Last Updated:** March 26, 2026
