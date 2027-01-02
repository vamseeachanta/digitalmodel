# Offshore hydrodynamics coverage audit (R5)

**Fix the splash-zone load sum first.** A strict expected failure reproduces a second conversion of added-mass force to kN. The next risks are differences in spectrum normalization, natural-period assumptions and matrix interchange. Spectral moments already exist. Operability and resonance screening each have several narrower implementations.

[Issue #1802](https://github.com/vamseeachanta/digitalmodel/issues/1802) · [Domain #1797](https://github.com/vamseeachanta/digitalmodel/issues/1797) · 2026-12-17 · source `5bb297bb397c` plus the CSV-to-motion integration test in this change.

In the original audit snapshot, tests of the nine requested modules covered 1,204/1,271 statements (94.7%) and 357/414 branches (86.2%) across 463 distinct test calls. These measures include five expected failures. The nine rows of the table now sum to **1,327/1,425 statements (93.1%)** and **418/501 branches (83.4%)** because five rows were measured again later (see the coverage table). Test calls are not summed, since one case can reach several modules. One module meets the STRONG rubric for its stated task. Eight are PARTIAL. The audit also covers two overlapping spectral modules, ten adjacent implementations and two related public repositories.

## Rubric

- **STRONG** requires a direct suite, at least 80% of public names referenced there, a method source in the docstrings and no unresolved high-impact overlap or known failing acceptance case for the stated task.
- **PARTIAL** means there is working code but a criterion above is unmet, the implementation covers only part of the task, or the necessary integration evidence is missing.
- **GAP** means no implementation found for the specified capability in the audited paths. A dash means inapplicable or unmeasured. An absent capability has no executable statements to count.

**Standards refs are cited in code, not verified.** “None” means no DNV/API/ISO method identified. The [R1 inventory](../standards/hydrodynamics-inventory.yaml) records DNV-RP-H103 under DNV-RP-N103 (2017-07, amended 2021-09), DNV-ST-N001 (2023-12) and DNV-RP-C205 (2025-04, amended 2026-03). Older code citations retain their original dates. R1 flags C205 method detail as unverified. Neither R1 nor its [edition check](../standards/hydrodynamics-edition-verification.yaml) establishes clause compliance. ISO 2631-1, ISO 8041, F105 and E273 are outside R1. No ISO 19901-1, DNV-OS-C301 or DNV-RP-A203 implementation was established for these rows.

H numbers below point to the [R2 topic index](../research/hydrodynamics-academic-references.md#topic-to-source-cross-reference). The [OrcaWave equation notes](../../src/digitalmodel/orcawave/docs/engineering-citations.md) document separate local assumptions, worked values and qualification limits.

## Coverage table

The six OrcaWave rows were measured again for FIX 083 with Python 3.12.16 and the command below. The rerun had 1,483 passes, five skips and four expected failures. The `orcawave/hydro_coefficients.py` row was measured again on 2026-12-31 for #9112 with the same Python version and command, after its native excitation export was added. The other rows, the snapshot totals and ranked gaps describe the original audit snapshot.

Paths start at `src/digitalmodel/`. The **Direct** column counts primary test files / `test_*` definitions before parametrization. The **Names** column gives the fraction of public top-level functions and classes referenced as Python names or attributes in those files. Imports alone do not count. Methods are discussed below. The primary suite mirrors the module path under `tests/` with a `test_` filename prefix, except for the explicit mappings in [the audit test](../../tests/docs/test_hydrodynamics_coverage_audit.py).

The **Tests** column counts distinct pytest cases that executed code in that module during the call phase of the wider run. A case can reach several modules. Fixtures, imports and subprocesses can contribute to statement and branch coverage without adding a call. The last two percentages report covered / available statements and branches separately. Neither proves engineering correctness.

| Component | Module Path | Standards Refs | Direct | Names | Tests | Statements | Branches | Status |
|---|---|---|---|---|---|---|---|---|
| CSV and complex RAO interpolation | `orcawave/rao_processing.py` | None | 1/14 | 8/10 (80.0%) | 66 | 163/168 (97.0%) | 52/57 (91.2%) | STRONG |
| Response moments and extremes | `orcawave/motion_statistics.py` | ISO 2631-1, ISO 8041 for MSI | 1/17 | 7/12 (58.3%) | 62 | 159/186 (85.5%) | 53/77 (68.8%) | PARTIAL |
| Added mass, damping and excitation | `orcawave/hydro_coefficients.py` | None | 1/18 | 11/14 (78.6%) | 64 | 154/167 (92.2%) | 64/76 (84.2%) | PARTIAL |
| Angular spectra and moments | `orcawave/wave_spectrum.py` | DNV-RP-C205 (2014) §3.5.5 | 1/26 | 11/14 (78.6%) | 94 | 179/189 (94.7%) | 53/59 (89.8%) | PARTIAL |
| Vessel lookup and synthetic response | `orcawave/vessel_database.py` | None | 1/15 | 5/8 (62.5%) | 74 | 128/130 (98.5%) | 18/20 (90.0%) | PARTIAL |
| Natural periods and encounter frequency | `naval_architecture/seakeeping.py` | None | 1/15 | 7/10 (70.0%) | 52 | 64/64 (100.0%) | 21/22 (95.5%) | PARTIAL |
| Hull geometry inputs | `naval_architecture/hull_form.py` | None | 1/19 | 12/19 (63.2%) | 29 | 123/161 (76.4%) | 38/68 (55.9%) | PARTIAL |
| Lift and splash-zone response | `orcaflex/installation_analysis.py` | DNV-RP-H103, DNVGL-ST-E273, N001 | 1/60 | 6/8 (75.0%) | 63 | 235/237 (99.2%) | 78/80 (97.5%) | PARTIAL |
| Vortex-induced vibration (VIV) screen | `orcaflex/viv_screening.py` | DNV-RP-C205, DNV-RP-F105 | 1/19 | 6/9 (66.7%) | 65 | 122/123 (99.2%) | 41/42 (97.6%) | PARTIAL |
| Grid-normalized spectra | `hydrodynamics/wave_spectra.py` | DNV-RP-C205 §§3.5.1–2 | 3/104 | 1/3 (33.3%) | 179 | 130/132 (98.5%) | 22/24 (91.7%) | PARTIAL |
| Single-axis spectral operability | `hydrodynamics/seakeeping.py` | DNV-RP-C205 in module notes | 2/28 | 5/5 (100.0%) | 63 | 55/60 (91.7%) | 19/24 (79.2%) | PARTIAL |
| Shared encounter-based resonance margin | — | No verified criterion | — | — | — | — | — | GAP |
| Joint motion limits by vessel class and operation | — | No verified criterion | — | — | — | — | — | GAP |

### Adjacent implementations

| Component | Module Path | Standards Refs | Direct | Names | Tests | Statements | Branches | Status |
|---|---|---|---|---|---|---|---|---|
| Radiation and diffraction solve | `hydrodynamics/capytaine/solver.py` | DNV-RP-C205 §§7.1, 7.2.1 | 3/10 | 2/2 (100.0%) | 14 | 63/127 (49.6%) | 20/52 (38.5%) | PARTIAL |
| Coupled motion RAOs | `hydrodynamics/capytaine/rao.py` | DNV-RP-C205 §7.2.5 | 2/12 | 1/2 (50.0%) | 64 | 53/69 (76.8%) | 20/24 (83.3%) | PARTIAL |
| Load RAOs and coefficient extraction | `hydrodynamics/diffraction/solver/orcawave_data_extraction.py` | None | 1/26 | 4/4 (100.0%) | 39 | 207/214 (96.7%) | 67/78 (85.9%) | PARTIAL |
| Diffraction result screening | `hydrodynamics/diffraction/output_validator.py` | None | 1/23 | 2/2 (100.0%) | 40 | 191/198 (96.5%) | 98/108 (90.7%) | PARTIAL |
| Mean and slow drift | `orcawave/drift_forces.py` | None | 1/11 | 6/8 (75.0%) | 121 | 167/168 (99.4%) | 57/58 (98.3%) | PARTIAL |
| Per-axis vessel criteria | `vessel_seakeeping/workflow.py` | DNV-RP-C205 for spectra | 2/12 | 1/1 (100.0%) | 10 | 103/124 (83.1%) | 36/57 (63.2%) | PARTIAL |
| Crane-tip operating limits | `marine_ops/installation/operability.py` | DNV-RP-H103, DNV-ST-N001 | 1/52 | 3/4 (75.0%) | 92 | 107/107 (100.0%) | 56/56 (100.0%) | PARTIAL |
| Jumper lift decisions | `marine_ops/installation/go_no_go.py` | DNV-RP-H103, DNV-ST-N001 | 1/47 | 6/6 (100.0%) | 26 | 127/139 (91.4%) | 35/46 (76.1%) | STRONG |
| Rolling motion decisions | `motion_forecast/decision.py` | Per criterion configuration | 1/8 | 1/2 (50.0%) | 8 | 42/42 (100.0%) | 8/8 (100.0%) | PARTIAL |
| Wave-only weather windows | `orcaflex/weather_window.py` | C205, H103, N001, API RP 2MET | 1/28 | 6/7 (85.7%) | 76 | 126/126 (100.0%) | 40/42 (95.2%) | STRONG |

The wave-only weather window row was remeasured on 2026-12-23 with Python 3.12, after the input checks of #6210, using the focused suite below. The crane-tip operating limits row's Names was recounted on 2027-01-02 after #2131 added `submerged_hook_load_factor`, which is tested in `tests/marine_ops/installation/test_operability_hook_load_2131.py`, outside the direct suite; its Tests, Statements and Branches were not remeasured. The other rows retain the original audit results.

## Per-module review

The public names below are defined in the modules. Package exports are narrower, for example `wf_weighting` and `validate_spectral_grid` require module imports. The test filenames in this section supplement the direct suites. A search of `benchmarks/` and the measured tests found no timed benchmark for **any of the nine requested modules** or for `hydrodynamics/seakeeping.py`. Cost observations below come from code structure. The other spectral library has timed tests.

### `orcawave/rao_processing.py`

- `RAOEntry`, `RAOTable` and `RAOComparisonResult` describe a single degree of freedom (DOF). `read_rao_csv` and `rao_table_to_csv` transpose period rows into heading × period arrays and back. The header also mentions YAML, but the module exposes only CSV.
- `amplitude_phase_to_complex`, `complex_to_amplitude_phase` and `interpolate_rao` use complex values. Queries clamp positive periods and interpolate headings modulo 360°. Equivalent headings must have the same complex response at every period. The interpolator checks agreement and collapses duplicates before deciding coverage. On a 0–180° grid, even with a closing 360° copy, a query beyond 180° warns and assumes port-starboard symmetry. Reflection reverses sway, roll and yaw. The synthetic FPSO roll at 12 s is 3.099970 deg/m at both beam headings, with opposite signs.
- `combine_raos_multi_body` requires complete, identically ordered grids, matching units and a coupling factor in [0, 1]. A sum inherits the common reflection sign of its contributing terms. Two independent FPSO roll responses at 12 s and 270° sum to 6.199939 deg/m at 180° phase, using unrounded amplitudes. A sum of terms with different reflection signs needs full-circle data for the opposite side. `compare_raos` uses the exact grid intersection and wraps phase differences.
- The [executable convention note](../examples/rao-complex-conventions.md) and direct tests cover phase and CSV round trips. The motion integration test checks phases of ±120° and a nonuniform grid. `orcawave/qa_gates.py` checks long-period heave. The STRONG rating covers in-grid interpolation. Solver phase conventions and coupled-body physics require separate handling. `hydrodynamics/interpolator.py` interpolates amplitude and phase separately in frequency and direction.

### `orcawave/motion_statistics.py`

- `compute_response_spectrum` checks the wave grid, accepts complex response amplitude operators (RAOs) and integrates response moments m0, m2 and m4 into `ResponseSpectrum`. `short_term_statistics` returns `ShortTermStatistics` with RMS, single and double amplitudes, zero-crossing period, bandwidth and narrow-band maxima. For more than one and fewer than 300 cycles the mode and mean use the finite independent-peak distribution. `significant` is a deprecated single-amplitude alias.
- `rayleigh_exceedance`, `rayleigh_quantile` and `long_term_extreme` implement the peak model and return-level search. The latter combines `ScatterCell` time fractions with cycle rates and returns `LongTermResult`. It recalculates each cell spectrum and bisects 100 times. R2 H16/H28 cover the broader statistical setting.
- `wf_weighting` and `motion_sickness_incidence` return a weight and `MSIResult` respectively. Docstrings cite ISO 8041:2005 §5.6 and ISO 2631-1:1997 Annex D. Broadband input needs external weighting. `test_audit_p1.py` checks weighting ordinates, dose and one/two-cell extremes. `test_rayleigh_domain.py` checks invalid inputs. The short-duration rejection and some invalid spectra remain unexercised.

### `orcawave/hydro_coefficients.py`

- `HydroMatrix6x6.finite_matrix` enforces shape and finiteness. `to_numpy`, `ExcitationForceVector` and `HydroCoefficients` support `interpolate_matrix_at_frequency` (sorted matrices) and `interpolate_excitation_at_frequency` (complex forces at the closest heading within 0.5°). The latter filters and sorts for every query.
- `to_native_added_mass`, `from_native_added_mass` and `to_native_damping` handle dimensional rows. `to_wamit_added_mass`, `from_wamit_added_mass` and `to_wamit_damping` raise. The docstrings explain WAMIT 7.5 conventions and the principal-axis assumptions in `create_hydrostatic_restoring`. Only heave, roll and pitch diagonal restoring entries are populated.
- The [worked interpolation example](../examples/hydro-coefficient-interpolation.md), parser tests and `test_pack_gates.py` check affine matrices, bad rows, reciprocity and damping. `to_native_excitation` and `from_native_excitation` preserve the supplied rows, force and moment axes, units and signed phases. Tests cover sparse loads, incomplete rows, zero matrices, close frequencies and closely spaced excitation headings. R2 H3/H23/H24 concern generating coefficients. This module handles supplied values.

### `orcawave/wave_spectrum.py`

- `SpectrumParameters.explicit_components` checks bimodal inputs. `generate_spectrum` returns `SpectrumResult` from `pierson_moskowitz`, `jonswap`, `bretschneider`, `issc_spectrum`, `ochi_hubble` or `heuristic_two_peak`. The deprecated `torsethaugen` callable uses the heuristic. The dispatcher rejects the published model name.
- `validate_spectral_grid`, `compute_spectral_moments` and `spectral_periods` validate arrays, integrate once per order and derive periods and bandwidth. `SpectralMoments` requires m0 through m4 even when a lower `max_order` is requested.
- R2 H26/H27 cover PM and JONSWAP. The C205 normalization source is an inline comment. The equation notes and `test_audit_p2.py` check ordinates, alongside grid, scale and moment tests. Motion and drift tests consume these spectra. Several dispatcher branches, including ISSC, remain uncovered despite direct formula tests.

### `orcawave/vessel_database.py`

- `list_vessels`, `get_vessel` and `get_vessels_by_type` expose five synthetic records. `VesselParameters.displacement_consistency` checks mass within 1%. `get_representative_raos` generates `VesselRAOSet` amplitudes for surge, heave, roll and pitch on five headings and 14 periods. `generate_parametric_hull` builds `ParametricHull` waterline offsets for single hulls and rejects twin pontoons.
- The docstrings label the assumed oscillator inputs. The [installation pamphlet](../../src/digitalmodel/installation/installation_pamphlet/calculations.py) transposes the proxy arrays, converts periods to angular frequency and supplies zero phases. Its regression tests distinguish a proxy from an imported RAO artifact.
- Direct tests cover retrieval, heading effects and hull types. Four strict expected failures in `test_audit_acceptance_values.py` concern the proposed pitch/slope band at 25 s. The local equation notes explain why 25 s need not be the long-wave limit. This is an unresolved acceptance criterion.

### `naval_architecture/seakeeping.py`

- `natural_roll_period`, `natural_pitch_period` and `natural_heave_period` use rigid-body approximations. `natural_heave_period_cited` adds optional EN400 provenance. `encounter_frequency` uses deep-water dispersion with 0° following and 180° head seas. `simple_heave_rao` is a damped single oscillator. The module header overstates strip theory and coupled response (R2 H21).
- `significant_motion` sums rectangular bins at fixed spacing. Its `motion_sickness_incidence` takes acceleration in g and uses a heuristic, unlike the OrcaWave weighted SI dose calculation. Scalar period evaluation omits frequency-dependent added inertia.
- Docstrings cite PNA, EN400 and Journée & Massie. The [hull example](../../examples/workflows/hull-seakeeping/input.yml) reaches `run_hull_seakeeping` in `naval_architecture/workflow_calculations.py`. Citation, resonance and gyradius integration tests exercise missing references, undamped resonance and supplied radii. `resonance_margin` returns a `ResonanceMarginResult` for a natural period of stated basis (dry, added inertia or solver) against the encounter-shifted wave peak period; its own suite is `test_resonance_margin_9109.py`.

### `naval_architecture/hull_form.py`

- `block_coefficient`, `prismatic_coefficient`, `midship_coefficient`, `waterplane_coefficient`, `displacement_from_cb`, `froude_number`, `wetted_surface_denny_mumford`, `series_60_cr` and `lcb_from_cb` supply geometry and resistance estimates. PNA, EN400 and Todd appear in the header. The Series 60 guard accepts wider coefficient and Froude ranges than the docstring. `vertical_prismatic_coefficient` and `volumetric_coefficient` (PNA Vol. I, p. 19) were added after the audit and are not referenced in the direct test file.
- `rig_type_to_hull_form`, `estimate_rig_hull_dimensions` and `classify_rig_hull_geometry` support `validate_drilling_rig_hull_form`, `validate_drilling_rig_fleet` and `summarize_drilling_rig_hull_validation`. Results use `RigHullEstimate` and `RigHullValidation`. Each eligible record triggers a `HullLookup` in `hydrodynamics/hull_library/lookup.py`.
- Coefficient tests and `test_vessel_fleet_adapter.py` cover synthetic records, missing draft and geometry mismatches. Batch validation, its summary and several invalid input paths remain unexecuted. Four external-data tests skipped.

### `orcaflex/installation_analysis.py`

- `VesselType` and `LiftPhase` describe the operation. `VesselRAO.crane_tip_heave` combines scalar motions by root sum of squares. `crane_tip_velocity` assumes sinusoidal motion. `DAFInput.natural_period` and `calculate_daf` use an equivalent oscillator with capped amplification. Callers supply motion values directly. There is no call to `motion_statistics`.
- `SlingConfig.effective_skew_load_factor` and `calculate_sling_tension` handle load shares, including a small least-squares solve for two or three legs. The skew defaults cite DNVGL-ST-E273 (2016) §3.5.5 for portable units. The code distinguishes the N001 lift basis. DNV-OS-H101 appears in the header only. API RP 2A-WSD §2.4.2.f is cited in the sling safety-factor checks (`_API_SLING_REFERENCE`).
- `SplashZoneInput.calculate_splash_zone_loads` cites H103 §6. `WeightManagement` aggregates `WeightItem` via `total_dry_weight`, `total_submerged_weight`, `total_with_contingency`, `calculate_cog` and `generate_summary`. Tests cover geometry, skew, weights and clamp behavior. The component-sum check failed at the audited source; it passes since #6306. `lifting_lug/workflow.py` shares skew constants, without testing the full spectral-to-hook chain.

### `orcaflex/viv_screening.py`

- `VIVDirection`, `BoundaryCondition`, `strouhal_number` and `VIVScreeningInput` expose `reynolds_number`, `st`, `vortex_shedding_frequency`, `stability_parameter` and `check_reduced_velocity`. `BeamProperties` supplies `moment_of_inertia`, `bending_stiffness`, `boundary_constants`, `natural_frequency` and `natural_frequencies`.
- `viv_screening` loops over modes and returns `VIVScreeningResult` with the first critical mode. `estimate_response_amplitude` uses a fixed cross-flow band. `round_positive` rounds for presentation without turning a positive value into zero. Docstrings cite C205 (2019) §9, F105 (2017) §§4–5 and Blevins. R2 H34 frames the wider VIV problem.
- Domain and parametric tests cover invalid bands, a pinned-beam hand calculation and JSON/CSV output through `orcaflex/viv_screening_workflow.py`. The nonpositive natural frequency guard was missed. Full fatigue assessment belongs to Domain 4.

### `hydrodynamics/wave_spectra.py`

- `default_frequency_grid` and `WaveSpectra.generate_spectrum` dispatch `jonswap`, `pierson_moskowitz`, `bretschneider` and `issc`. `spectral_moment` supports inverse moments. `significant_height_from_spectrum`, `zero_crossing_period_from_spectrum`, `energy_period_from_spectrum`, `peak_frequency_from_spectrum`, `wave_power` and `spectrum_statistics` supply derived quantities.
- `SpectrumBandCoverageError` is raised instead of rescaling a sampled band that excludes the spectral peak or holds less than `MIN_BAND_ENERGY_FRACTION` (50 %, a screening choice of the module, not a sourced value) of the spectrum m0. `operability_analysis` marks such a sea state as not evaluated.
- Nonfinite or negative Hs, Tp and spectral density are refused, as is a JONSWAP gamma outside `JONSWAP_GAMMA_RANGE` (1 to 7).
- Grid docstrings quantify truncation errors. Tail tests check quadrature, power and downstream fatigue. In `tests/marine_ops/marine_engineering/test_wave_spectra.py`, 1,000-point JONSWAP generation and moment integration passed the respective 10 ms and 1 ms limits. These are local timing checks.
- **Observed overlap.** For Hs 4 m, Tp 10 s, gamma 3.3 and 21 equally spaced points from 0.2 to 1.2 rad/s, trapezoidal m0 was **1.0000 m²** here and **0.9421 m²** for `orcawave.wave_spectrum.jonswap`. This library scales the sampled band to Hs²/16. OrcaWave retains the analytical normalization and finite-band loss.

### `hydrodynamics/seakeeping.py`

- `compute_response_spectrum` squares real amplitudes, `spectral_moments` integrates requested orders, `significant_amplitude` returns twice RMS and `motion_exceedance` applies a Rayleigh law. Docstrings reference PNA and Journée & Massie. Closed-form tests check variance and scaling.
- `operability_analysis` generates a `WaveSpectra` grid per scatter cell from endpoints and count. Interior points of a nonuniform RAO grid can silently move. Exactly one criterion is required; none or more than one raises `ValueError`. A sea state whose sampled band misses the spectral peak is not evaluated and counts as not operable in `operability_pct`; `operability_upper_pct` counts it as operable. The [vessel workflow](../../examples/workflows/vessel-seakeeping/README.md) calls it separately for each DOF. Report tests exercise threshold equality. PM and Bretschneider dispatch here were missed.

### Solver, load and drift evidence

- `CapytaineSolver.solve` and `run_bem_analysis` build radiation and diffraction problems across frequencies, active modes and headings. The [solver notes](../../src/digitalmodel/hydrodynamics/capytaine/docs/agent-pack.md) describe coordinate ordering. Compatibility and synthetic dataset tests cover input and extraction. The optional sphere smoke test skipped.
- `compute_rao_manual` solves a coupled complex system for each frequency and heading, including six-DOF inputs. Tests cover damping sign, off-diagonal coupling, bad shapes and singular least squares. `compute_rao` delegates to Capytaine and was unexecuted. These implement frequency-domain response, short of the R2 H22 time-domain memory model.
- `OrcaWaveDataExtractor` reads load RAOs, added mass and damping through `extract_all_rao_data`, `extract_all_added_mass` and `extract_all_damping`. Tests mock OrcFxAPI. Unmatched entries can remain zero. The [conventions guide](../../src/digitalmodel/hydrodynamics/diffraction/docs/rao_conventions.md) helps distinguish excitation forces from motion transfer functions.
- `OutputValidator.run_all_validations`, `export_report` and `validate_results` check grids, equilibrium, symmetry, amplification and sharp peaks. Resonance tests inject spikes. A peak relative to its neighbors says little about separation from the operating sea.
- `compute_mean_drift_force`, `newman_approximation`, `full_qtf_slowly_varying` and `compute_wind_current_drift` cover mean loads, a difference-frequency spectrum, standard deviation from a supplied Hermitian quadratic transfer function (QTF) and drag. Pair summation grows quadratically. `test_drift_force_variance.py` compares pair weights and Monte Carlo results. R2 H35/H36 fit this scope. Sum-frequency generation (H38) and higher-order loads (H40) are outside these functions. See the [worked example](../../src/digitalmodel/orcawave/docs/offline-audit-example.md) for yaw-arm assumptions.

### Operating decisions

- `vessel_seakeeping/workflow.py` uses `router` to compare each axis's occurrence-weighted percentage with a common target. Every axis must pass. The minimum percentage can exceed the proportion of states in which all axes pass together. Report tests rebuild per-axis results.
- `marine_ops/installation/operability.py` searches Hs with `hs_limit_for_criterion`. `compute_operability` takes the lesser crane-tip heave and velocity limit per Tp, then applies a contingency factor. `weather_window_operability` weights the resulting envelope by scatter counts. Tests exercise both steps. Tilt is not applied. Hook load is applied only when `added_mass_kg` is given: `submerged_hook_load_factor` then limits the factor of a fully submerged lift on a rigid wire, so the boundary depends on the structure (#2131).
- `evaluate_go_no_go` and `print_decision` apply jumper-specific rules to lift results. Tests exercise warning bands, multiple failures and missing conditions. The documented default for omitted splash-zone Hs is zero. `rolling_decision` in `motion_forecast/decision.py` instead checks one forecast series and time to threshold using `motion_forecast/criteria_defaults.yml`. Its decision tests and criteria-loading tests cover separate steps.
- `ScatterDiagram`, `OperabilityInput` and `OperabilityTable` calculate wave-only occurrence. `analyse_persistence` returns `PersistenceResult` for consecutive windows. `SeasonalOperability` and `WoWEstimate` summarize availability and waiting time. `WoWEstimate.estimate_wow_hours()` and its alias `screening_wow_hours()` use the operability fraction. `replay_wow_hours` accepts equality at the Hs limit and excludes starts after the final feasible start. The [worked example](../../examples/solvers/orcaflex/wave_only_operability.py) and tests verify that joint wind/current limits are rejected. The API RP 2MET citation is attached to seasonal summaries.

## Integration diagram

Solid arrows show a code dependency or data consumed by a named routine. Dotted arrows require caller-supplied arrays or conversion. A motion RAO gives motion per wave amplitude. A load RAO supplies excitation to a response solve.

```mermaid
flowchart LR
  subgraph Input
    Fleet[worldenergydata records] --> H["naval_architecture/hull_form.py"]
    H --> HL[HullLookup]
    H -. dimensions .-> N["naval_architecture/seakeeping.py"]
    N --> HW[Hull workflow]
    V["orcawave/vessel_database.py"] --> Pam[Installation pamphlet]
  end
  subgraph Response
    B[Capytaine BEMResult] --> Solve[Coupled RAO solve]
    C["orcawave/hydro_coefficients.py"] -. matrices and excitation .-> Solve
    C --> Q[Hydrodynamic checks]
    Solve -. convert units and axes .-> R["orcawave/rao_processing.py"]
    R --> Q
    R -. period to rad per s .-> M["orcawave/motion_statistics.py"]
    W["orcawave/wave_spectrum.py"] -->|grid validation| M
    W -. density .-> D[Mean and slow drift]
  end
  subgraph Screens
    A["hydrodynamics/wave_spectra.py"] --> S["hydrodynamics/seakeeping.py"]
    S --> VS[Per-DOF vessel workflow]
    R -. scalar RAOs .-> I["orcaflex/installation_analysis.py"]
    I --> L[Skew defaults in lifting lug workflow]
    F["orcaflex/viv_screening.py"] --> X[Parametric VIV workflow]
  end
```

## Related public repositories

These are source comparisons at the linked revisions. Counts are `test_*` definitions in the linked suites. Execution percentages are unavailable because the runs stayed in this worktree. No runtime benchmark or DNV/API/ISO implementation was established for these interfaces.

- **PARTIAL — fleet geometry.** In worldenergydata `fde90f7`, [estimate_hull and populate_estimated_dimensions](https://github.com/vamseeachanta/worldenergydata/blob/fde90f753ecca54b5b7866703f7f6f1e149353a7/packages/worldenergydata-vessel_hull_models/src/worldenergydata/vessel_hull_models/rig_hulls/hull_estimator.py) label dimension confidence and fill wholly missing geometry ([30 tests](https://github.com/vamseeachanta/worldenergydata/blob/fde90f753ecca54b5b7866703f7f6f1e149353a7/tests/unit/vessel_hull_models/rig_hulls/test_hull_estimator.py)). `naval_architecture/ship_data.py` adapts fleet records. Hull validation skips estimated/generic records but can estimate a missing draft from depth in feet. A live export-to-validation check remains open.
- **PARTIAL — wave data.** The same revision's [WaveSpectra](https://github.com/vamseeachanta/worldenergydata/blob/fde90f753ecca54b5b7866703f7f6f1e149353a7/packages/worldenergydata-metocean/src/worldenergydata/metocean/statistics/wave_spectra.py) documents Hz and m²/Hz, delegates JONSWAP and Torsethaugen to metocean-stats and plots spectra ([19 tests](https://github.com/vamseeachanta/worldenergydata/blob/fde90f753ecca54b5b7866703f7f6f1e149353a7/tests/unit/metocean/statistics/test_wave_spectra.py)). For the OrcaWave grid use ω = 2πf and divide density by 2π to preserve variance. No automatic handoff or equivalence to the local two-peak heuristic was established.
- **PARTIAL — unit provenance.** The assetutilities pin `dcae00f` provides [TrackedQuantity](https://github.com/vamseeachanta/assetutilities/blob/dcae00f/src/assetutilities/units/quantity.py) with conversion and provenance round trips ([15 tests](https://github.com/vamseeachanta/assetutilities/blob/dcae00f/tests/unit/test_quantity.py)). `hydrodynamics/passing_ship/calculator.py` uses it in `from_imperial`. The nine primary modules still pass numerical values and unit labels independently.

## Ranked gap list

Priority follows observed incorrect results first, then silent changes in interpretation and finally incomplete validation.

1. **P0 — Correct the splash-zone sum.** In `orcaflex/installation_analysis.py`, added mass is divided by 1,000 inside the sum and again with the total. With default inputs, 500 + 88.9 + 52.3 + 59.3 gives about 700.5 kN versus 641.2 kN returned. Convert the sum once and make `test_hook_load_equals_force_component_sum` pass without its expected-failure marker. Done in #6306.
2. **P1 — Make spectral conventions explicit (G2).** Reconcile band normalization in `orcawave/wave_spectrum.py` and `hydrodynamics/wave_spectra.py`. Test m0, m2 and m4 on shared grids, including truncated spectra. Preserve nonuniform bins or reject them in `hydrodynamics/seakeeping.py`. Use the existing moment APIs.
3. **P1 — Qualify natural periods and resonance margins (G1).** `hydrodynamics/diffraction/report_computations.py` picks the nearest added-mass intersection. `hydrodynamics/capytaine/screening.py` iterates on interpolated inertia and has a fixed ±20% drag band. `hydrodynamics/aqwa/aqwa_analysis_raos.py` reads solver periods. `hydrodynamics/diffraction/roll_damping.py` uses total roll inertia. Record the basis and compare like-for-like periods to encounter peaks with an explicit operating margin.
4. **P1 — Preserve solver data across representations.** `hydrodynamics/coefficient_database.py` validates with `HydrodynamicMatrix` from `hydrodynamics/models.py`, then stores lists under six-decimal frequency keys. Distinct nearby frequencies can collide. Round-trip a coupled matrix and complex load across storage and `orcawave/hydro_coefficients.py` with units, axes and missing values checked. Repeat against native evidence.
5. **P1 — Combine operating criteria by sea state (G3).** Extend `vessel_seakeeping/workflow.py` with explicit class/operation limits and joint occurrence. Test disjoint axis failures. `hydrodynamics/parametric_hull_analysis/passing_ship_sweep.py` already checks both sway and yaw, a different decision.
6. **P2 — Close synthetic and fleet evidence gaps.** Resolve the four pitch-band cases in `tests/orcawave/test_audit_acceptance_values.py` against the intended period regime. Exercise fleet summaries, partial dimensions and rejected records in `naval_architecture/hull_form.py`.
7. **P2 — Keep pipelay ownership explicit (G4).** `orcaflex/pipelay_analysis.py` already supplies S-lay, J-lay and `LayOperability`. Define the vessel-motion inputs there with Domain 3 before adding dynamic coupling. Keep the VIV boundary in Domain 4.

## Limitations

The focused run returned **1,154 passed, 5 skipped, 5 expected failures**. One skip was the optional Capytaine smoke module and four required external fleet CSVs. Both requested OrcaFlex modules run analytically. There was no licensed solver run. The VIV workflow and subsea regression suites passed separately (190 cases) and are excluded from the table. This sample does not measure the entire repository.

Static name coverage can miss indirect use and count coincidental names. An execution hit can come from a validation error. Rerun after changing code, tests or dependency versions. The table uses Python 3.11.14, NumPy 1.26.4, pytest 8.4.2, pytest-cov 4.1.0 and coverage.py 7.3.2. Counts use coverage.py defaults with branch tracing limited to the listed files, without repository-wide exclusions or thresholds.

### Reproduce from the repository root

Use Bash in the test environment. The data file is specific to this audit. The output gives module path, test calls, covered and total statements, then covered and total branches.

```bash
set -e
export PYTHONPATH=src COVERAGE_FILE=.coverage-r5
{
  printf '[run]\nbranch = True\ninclude =\n'
  awk -F'`' '/^\| .* \| `[^`]+\.py` \|/ {print "    src/digitalmodel/" $2}' \
    docs/field-development/offshore-hydrodynamics-coverage-audit.md
} > .r5-coveragerc
python -m pytest -q -rxs --cov --cov-config=.r5-coveragerc --cov-context=test \
  --cov-report= --hypothesis-seed=1802 -p no:randomly \
  tests/orcawave/test_{rao_processing,motion_statistics,hydro_coefficients,wave_spectrum,vessel_database,audit_083,audit_acceptance_values,audit_p1,audit_p2,pack_gates,rayleigh_domain,drift_force_validation,drift_force_variance,drift_forces}.py \
  tests/naval_architecture/test_{seakeeping,seakeeping_citations,gyradius_seakeeping_integration,heave_rao_resonance,hull_form,na_fundamentals,vessel_fleet_adapter}.py \
  tests/orcaflex/test_{installation_analysis,viv_screening,viv_input_domains,viv_parametric_screening_inputs,weather_window,operability_limits}.py \
  tests/hydrodynamics/test_seakeeping{,_closed_form}.py \
  tests/marine_ops/installation/test_{operability,go_no_go}.py \
  tests/hydrodynamics/capytaine/test_{rao_manual_input_contract,rao_manual_sign,result_coordinates,solver_compatibility,solver_smoke}.py \
  tests/hydrodynamics/diffraction/test_{solver_orcawave_data_extraction,output_validator,output_validator_equilibrium,output_validator_resonance}.py \
  tests/installation/test_installation_pamphlet.py \
  tests/reporting/test_{seakeeping_report_contract,vessel_seakeeping_module_report}.py \
  tests/motion_forecast/test_{decision,criteria}.py \
  tests/unit/hydrodynamics/test_wave_spectra_{extended,tail}.py \
  tests/marine_ops/marine_engineering/test_wave_spectra.py
python -m coverage json --rcfile=.r5-coveragerc --show-contexts -o .r5-results.json
python - <<'PY'
import json
from pathlib import Path
report = json.loads(Path(".r5-results.json").read_text())
for path, file in report["files"].items():
    calls = {c for contexts in file["contexts"].values()
             for c in contexts if c.endswith("|run")}
    s = file["summary"]
    print(path, len(calls), s["covered_lines"], s["num_statements"],
          s["covered_branches"], s["num_branches"])
PY
```
