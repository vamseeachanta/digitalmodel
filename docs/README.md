# digitalmodel documentation

Start with the [mission](../.claude/product/mission.md) and the [road map](../ROADMAP.md).
Use the [calculation guide](vision/CALCULATIONS-VISION.md) to show what changes
the decision in a project report, article or public MCP answer.

## Routing surfaces

| Surface | Use |
|---|---|
| [AGENTS.md](../AGENTS.md) | Repo rules, test command and PR check |
| [README.md](../README.md) | Overview, installation and testing |
| [docs/domains/README.md](domains/README.md) | Layout of the domain docs |
| [docs/maps/digitalmodel-operator-map.md](maps/digitalmodel-operator-map.md) | Module, source, tests, docs and issue routing for every package |
| [docs/registry/module-routing.yaml](registry/module-routing.yaml) | Machine-readable module routing |
| [Engineering analysis criteria](standards/analysis-parametric-lookup-criteria.html) | Criteria for new or revised analyses, parametric studies and lookup datasets |
| [Signed residual operators](standards/signed-residual-operators.html) | Signed values, absolute residuals, relative errors and zero references |
| [Engineering analysis workflow](standards/engineering-analysis-workflow.html) | Stages, evidence handoffs and exit conditions; [ANSYS](domains/ansys/analysis-workflow.html) and [AQWA](domains/aqwa/analysis-workflow.html) mappings |

## Where to start by issue type

| Issue type | Source | Tests | Docs |
|---|---|---|---|
| Engineering calculation | `src/digitalmodel/<domain>/`, from the operator map | `tests/<domain>/` | `docs/domains/<domain>/`; [analysis criteria](standards/analysis-parametric-lookup-criteria.html) and [common workflow](standards/engineering-analysis-workflow.html) |
| Solver integration | `src/digitalmodel/solvers/`, `src/digitalmodel/orcaflex/`, `src/digitalmodel/orcawave/` and the bridge rows in the operator map | `tests/solvers/`, `tests/orcaflex/`, `tests/orcawave/` and integration tests | Solver and domain docs, the operator map and the [analysis criteria](standards/analysis-parametric-lookup-criteria.html) |
| Validation, traceability or standards | The domain source, plus `src/digitalmodel/citations/` for citation metadata | Domain tests, `tests/citations/` and `tests/engineering_validation/` | Domain docs and the registry entry; [analysis criteria](standards/analysis-parametric-lookup-criteria.html) |
| Infrastructure, configuration or workflow routing | `src/digitalmodel/infrastructure/`, `src/digitalmodel/workflows/` or `src/digitalmodel/data_systems/` | Matching tests and integration tests | Domain docs and this page |
| Documentation and indexes | This page, `docs/domains/README.md`, the operator map and the registry | `tests/docs/test_digitalmodel_routing_contract.py` | This page |

New and materially revised analyses shall meet the [parametric-analysis and lookup-dataset criteria](standards/analysis-parametric-lookup-criteria.html): explicit acceptance criteria, justified range coverage, independently verified responses and revision-bound lookup outputs. Existing workflow and source-data contracts still apply. Adoption is recorded per analysis. This page does not certify past analyses.

## Curated and raw surfaces

Curated routing surfaces are small, reviewed and kept current, so they govern issue work:

- `AGENTS.md`, `README.md`, `docs/README.md` and `docs/domains/README.md`
- `docs/maps/digitalmodel-operator-map.md` and `docs/registry/module-routing.yaml`
- [Analysis criteria](standards/analysis-parametric-lookup-criteria.html), [common analysis workflow](standards/engineering-analysis-workflow.html), [ANSYS workflow](domains/ansys/analysis-workflow.html) and [AQWA workflow](domains/aqwa/analysis-workflow.html)
- [Welded-padeye parametric demand analysis](domains/lifting/welded-padeye.html): offline demands, exact lookup and a worked example; the historical reproduction is not verified
- The focused tests that check these surfaces

The criteria and workflow pages are documents. They do not change the routing registry, and the routing tests do not enforce them.

Raw inventory surfaces (generated indexes, old reports, logs, cached outputs and large extracted inventories) help locate files. They do not replace the curated surfaces.

The [solver-reference export contract](domains/data_systems/solver-reference-exports.md) covers offline reference interchange: strict readers, state rules, an adapter audit and a worked example.

## Where files belong

The placement rule is repo-vs-bulk-artifact-store. Source, tests, small curated docs, operator maps and routing registries stay in the repo. Large, generated, binary, cached, raw-crawl or fast-growing files go to a bulk artifact store. One implementation example is the shared workspace store at `${ACE_DATA_ROOT}/data`.

## Runbooks

| Runbook | Covers |
|---|---|
| [Solver queue](solver/README.md) | Inbox submissions, host scheduling and recovery |
| [Support artifacts in metadata-only codes sweeps](runbooks/codes-sweep-support-artifacts.md) | Handling matrix, Wave 1 and 2 examples and report checks ([#1784](https://github.com/vamseeachanta/digitalmodel/issues/1784)) |
| [Codex exec standard input](runbooks/codex-exec-stdin.md) | Disconnect inherited input when only a prompt argument is given, or supply finite stdin on purpose |
| [Detached commands over SSH](runbooks/ssh-detached-launch.md) | Stream redirection, Linux session separation and completion checks |

## Knowledge pack review evidence

Cite Python source in pack prose and tables with the [Python source locator convention](standards/python-source-locators.md). It sets formatter-stable inline code and the document-scoped citation check.

The [pipelay review and clearance index](registry/pipelay-review-clearance.json) links lesson entries, review responsibilities and the C01 to C07 evidence to the analytical knowledge pack. Assignments and clearance are `NOT_EVALUATED`. Offline regression does not establish native installation clearance, and the index holds no executed review receipt.

## Module reports

| Report | Contents |
|---|---|
| [Flexible-pipe module analysis](reports/modules/flexible_pipes/index.html) | Synthetic full-wall geometry and mass example from `subsea/flexible_pipes`, independent radius-based check, CPython 3.11 and 3.12 rebuild goldens and `NOT_EVALUATED` structural and API 17J limits |
| [Planing hull module analysis](reports/modules/planing_hull/index.html) | Synthetic below-chine wedge hydrostatic force against an independent pressure integral, generated force/depth curve, source register and `NOT_EVALUATED` motion and experimental qualification |
| [Offshore resilience module analysis](reports/modules/offshore_resilience/index.html) | Draft for maintainer review: public-method inventory, synthetic weight, depth-midpoint and checklist examples against independent arithmetic and `NOT_EVALUATED` regulatory, cost, sensor and lifecycle criteria |
| [On-bottom stability module analysis](reports/modules/on_bottom_stability/index.html) | Synthetic concrete-coated pipe through submerged weight, diameter-mean current, peak loads and the no-slip check against hand calculations, concrete sweep, non-number input fix and `NOT_EVALUATED` table selection |
| [Wind-assisted propulsion module analysis](reports/modules/wind_propulsion/index.html) | Synthetic wing sail and rotor through the Circ.896 height correction, apparent wind, forces, CFx route and steady heel against hand calculations, non-finite input fix and `NOT_EVALUATED` rig polars and `performance` |
| [Capping-stack scalar module analysis](reports/modules/capping_stack/index.html) | Public API inventory, synthetic pressure boundaries, buoyancy ratio and limits |
| [Mooring analysis module: grounded catenary and line-strength screen](reports/modules/mooring_analysis/index.html) | Grounded catenary hand derivation, stiffness cross-checks, scalar line-strength screen, CLI catalog fix and `NOT_EVALUATED` standards limits |
| [Parachute module analysis](reports/modules/parachute/index.html) | Existing methods, synthetic drag and elastic cantilever arithmetic, independent checks and `NOT_EVALUATED` qualification limits |
| [Passing-ship force calculator module analysis](reports/modules/passing_ship/index.html) | Public API inventory, closed-form abeam sway check, Wang (1975) scaling finding, review fixes and `NOT_EVALUATED` finite-depth and validation limits |
| [Well tubulars module analysis](reports/modules/well_tubulars/index.html) | Public `well/tubulars` API inventory, synthetic 5.5 in P110 production-casing checks against hand arithmetic, open findings F1 (triaxial load case) and F2 (VME envelope roots) and `NOT_EVALUATED` limits |
| [BEMRosetta module analysis](reports/modules/bemrosetta/index.html) | Module inventory, code-review findings, causality indicator, GDF mesh area and symmetry flags, coefficient-validator tolerance; parsed-coefficient accuracy not established |
| [AQWA module analysis](reports/modules/aqwa/index.html) | `hydrodynamics/aqwa` readers and damping utilities: deck-6 grid units, harmonic viscous damping (E2/E3), damping shares, resonance and critical damping ratio with constant and frequency-dependent added mass, LIS transform fix (F1), open findings F2 to F4; agreement with a licensed AQWA run not established |
| [Wall-thickness code-check module analysis](reports/modules/structural_analysis/index.html) | Public `structural/analysis` check API inventory, synthetic DNV-ST-F101 and API RP 1111 pressure checks against hand arithmetic, open findings and `NOT_EVALUATED` limits |
| [River currents module analysis](reports/modules/river_currents/index.html) | Public `hydrodynamics/river_currents` API inventory, profile, bank, extreme and towing values against hand calculations, review fixes F1 to F3 and `NOT_EVALUATED` validation limits |
| [Offshore container module report](reports/modules/offshore_container/index.html) | Public `structural/offshore_container` API inventory, DNVGL-ST-E271 offshore-lift screen worked by hand, single pad eye fix (F1), open findings F2 to F7 and `NOT_EVALUATED` certification limits |
| [Structural FE module report](reports/modules/structural_fe/index.html) | Public `structural/fe` API inventory, synthetic cantilever and fixed-free and pinned-pinned Euler columns against hand arithmetic, bending-stress, load-direction and inclined-member fixes (F1 to F3), open findings F4 to F8 and `NOT_EVALUATED` frame and code-check limits |
| [Pipe cross-section module report](reports/modules/pipe_cross_section/index.html) | Public `structural/pipe_cross_section` API inventory, steel section properties and coated-pipe buoyancy worked by hand and by independent integration, input-validation fix (F1), section properties added (F2), open findings F3 to F6 and `NOT_EVALUATED` code-check limits |
| [Riser study export post-processing module report](reports/modules/riser_study/index.html) | `subsea/riser_study` `results_exchange` and `riser_strength_runs` inventory, twelve-case synthetic export batch worked by hand (U1, wall and touchdown deltas, excursion ratio), input fixes (F1, F2), open findings F3 and F4 and `NOT_EVALUATED` limits |
| [Jumper installation module report](reports/modules/jumper_installation/index.html) | Core `installation/jumper_installation` load screen: public API inventory, five installation phases (lift-off, in-air bending, splash zone, lowering, tie-in) of a synthetic jumper worked by hand, Hs and water-depth sweeps, negative-depth and zero-Hs fix (F1), open findings F2 to F8 and `NOT_EVALUATED` dynamic-lift and code-check limits |
| [Signal-processing core module report](reports/modules/signal_processing/index.html) | Public `signal_processing/signal_analysis/core` API inventory, ASTM E1049-85 rainflow example counted by hand and by an independent counter, three-tone FFT and statistics worked by hand, off-bin leakage sweep, zero-rate and detrend refusals (F1, F2), open findings F3 to F5 and `NOT_EVALUATED` limits |
| [Well barriers module report](reports/modules/well_barriers/index.html) | Public `well/barriers` API inventory; pressure-test and cement-bond acceptance worked by hand with four sweeps, P&A plug-placement intervals worked by hand (revision B), permanent-envelope screen worked by hand for four envelopes and three holding variants (revision C), no code defect found, open findings F1 to F4, the other two sub-modules left to follow-up reports |
| [Materials module report](reports/modules/materials/index.html) | Public `materials` grade matrix and API 5L line-pipe catalog inventory, X52 NPS 10 STD geometry and plain-end weight worked by hand, NPS 10 wall sweep, boolean-size and non-API-grade fixes (F1, F2), weight-coefficient docstring fix (F3), open findings F4 to F8 and `NOT_EVALUATED` code-check limits |
| [Production engineering module report: inflow performance](reports/modules/production_engineering/index.html) | Public `production_engineering` IPR model inventory, linear, Vogel, Fetkovich and composite inflow worked by hand, IPR curve sweep, ESP sizing by TDH worked by hand (rev B), ESP governing-check fix (F8), non-finite rate fix (F1), composite below-bubble-point fix (F2), open findings F3 to F7 and `NOT_EVALUATED` field-validation limits |
| [Process piping module report](reports/modules/process_piping/index.html) | Public `process_piping` hydraulics and pump-suction API inventory, laminar friction, minor loss, fixed-f pipe head loss, NPSHa and margin and pump TDH worked by hand, B31.3 pressure wall thickness and hydrostatic test target worked by hand (rev B), water, two-phase and gas line sizing worked by hand (rev C), Hazen-Williams underflow fix (F1), bare-string schedule refusal (F2) and `NOT_EVALUATED` limits |
| [Hull wastage screen module report](reports/modules/hull_wastage_screen/index.html) | Core `hull_wastage_screen/screen.py`: public API inventory, IACS CSR BC&OT renewal and substantial-corrosion screen and IACS UR Z7 75 % screen worked by hand, governing decision with missing checks, measured-thickness sweep, pitting-intensity screen (`pitting.py`) worked on four 20-cell grids, open findings F1 to F4 and `NOT_EVALUATED` limits |
| [Reservoir module report](reports/modules/reservoir/index.html) | Public `reservoir` API inventory, volumetric OOIP and recovery, petrophysical cutoffs on an unevenly sampled log and formation-top isochores worked by hand, porosity-cutoff sweep, `pay_zones` edge fix (F1), open findings F2 to F5 and `NOT_EVALUATED` plots and reserves limits |
| [Floating wind module report: LCOE and TOTEX economics](reports/modules/floating_wind/index.html) | Public `floating_wind/economics` API inventory, a synthetic 100 MW project worked by closed-form annuities, the packaged base case, discount-rate sweep, boolean-count and non-finite input fixes (F1, F2), open findings F3 to F5; reliability and scaling drivers worked by hand with scale and boolean input fixes (F6, F7, rev B) and `NOT_EVALUATED` sub-modules |
| [Drilling riser module report: tension chain, heave and riser travel](reports/modules/drilling_riser/index.html) | Public `drilling_riser/stackup`, `assembly`, `heave_response` and `motion_clearance` API inventory, minimum slip-ring tension, minimum top tension with one tensioner lost and the rig capacity check worked by hand, mud-weight sweep, heave period with risers, stroke budget, riser travel at the tensioner and deck clearance against heave worked by hand, input fixes (F1, F2, F7), open findings F3 to F6 and `NOT_EVALUATED` modules and limits |
| [Geotechnical module report: pile capacity and resistance components](reports/modules/geotechnical/index.html) | Public `geotechnical/pile_capacity`, `geotechnical/piles` and `geotechnical/pile_resistance` API inventory, single-layer and three-layer clay pile, clay over sand profile and rigid-pile resistance components worked by hand, open-ended tip check, Su/sigma_v' and dense-sand sigma_v' sweeps, diameter, layer-thickness, tip-input and overflow fixes (F1, F2, F7, F11 to F13), open findings and `NOT_EVALUATED` modules and limits |
| [Thermal module report: data-centre air side, engine-room ventilation, subsea vessel and resistance networks](reports/modules/thermal/index.html) | Public `thermal/datacenter`, `thermal/iso8861`, `thermal/natick` and `thermal/lumped_network` API inventory, rack air flow, RCI, RTI, ISO 8861 ventilation air, the subsea vessel heat balance and a duct and fin-array network worked by hand, liquid-cooling, internal-convection, current and duct Reynolds-number sweeps, `rci` non-finite inlet fix (F1), `natick` impossible-input fix (F6), `lumped_network` boolean and infinite-result fix (F9), open findings and `NOT_EVALUATED` modules and limits |
| [Weather window module report](reports/modules/weather_window/index.html) | Public `weather_window` API inventory, persistence windows, calm hours and workability, forecast window start and a two-vessel O&M trade-off worked by hand, Hs-limit sweep, forecast sample check fix (F1), open findings F2 to F6 and `NOT_EVALUATED` limits |
| [HIPPS module analysis](reports/modules/hipps/index.html) | Public `subsea/hipps` API inventory, synthetic 1oo1 and 1oo2 PFD and SIL bands, closure envelope, liquid surge against the Joukowsky rise and valve sizing worked by hand, input-validation fixes F1 and F2, open findings F3 to F6 and `NOT_EVALUATED` API 17O and IEC 61508/61511 qualification |
| [Jacket and topside module analysis](reports/modules/jacket_topside/index.html) | Public `structural/jacket_topside` API inventory, a synthetic API RP 2A-WSD tubular member (column, bending and combined checks) and a T/Y joint (Sec. 4.3, Supplement 3) worked by hand, open findings F1 to F3 and `NOT_EVALUATED` clause verification |
| [Pipelay stress and integrity module analysis](reports/modules/pipelay/index.html) | Public `installation/pipelay` stress and integrity API inventory, synthetic S-lay overbend, sagbend, crushing, tension, route-radius and weld-repair values against hand calculations, review fix F1 and `NOT_EVALUATED` limits |
| [Subsea pipeline module analysis](reports/modules/subsea_pipeline/index.html) | Public `subsea/pipeline` pressure and local-buckling screen, free-span natural frequency and free thermal growth: synthetic values against hand calculations, observations O1 to O4 and `NOT_EVALUATED` limits |
| [Subsea trees and connectors](reports/modules/subsea_trees_connectors/index.html) | Compare a synthetic tree flow and connector bending stress with explicit limits, hand calculations and outstanding qualification checks |
| [Vertical riser module report](reports/modules/vertical_riser/index.html) | `subsea/vertical_riser` joint-property methods: synthetic riser, buoyancy and auxiliary-line joints worked by hand, auxiliary-line bore area fix (F1), unknown Weight Method refused (F2), open findings F3 to F8 and `NOT_EVALUATED` stack-up and solver-builder limits |
| [Structural fatigue module analysis](reports/modules/fatigue/index.html) | Public `structural/fatigue` S-N, rainflow, damage and spectral API inventory, a synthetic S-N, ASTM E1049 rainflow, Miner and narrow-band worked example against hand calculations, open finding F1 (single-slope cycle cap) and `NOT_EVALUATED` standard-curve limits |
| [Fatigue applications module analysis](reports/modules/fatigue_apps/index.html) | Public `structural/fatigue_apps` load-scaling, tension-stress, rainflow and damage API inventory, a synthetic reference-to-damage chain against hand calculations, fixes F1 (no invented tension-stress table) and F3 (SCF location, unit and extrapolation checks), open finding F2 and `NOT_EVALUATED` validation limits |
| [Pipe capacity module analysis](reports/modules/pipe_capacity/index.html) | Public `structural/pipe_capacity` pressure-capacity API inventory, API RP 1111 and modified Barlow burst and required walls and the collapse-wall inverse against hand calculations, fix F1 (burst functions refuse an impossible wall), open findings F2 and F3 and `NOT_EVALUATED` code routes |
| [Parametric hull analysis module analysis](reports/modules/parametric_hull_analysis/index.html) | Public `hydrodynamics/parametric_hull_analysis` API inventory, dispersion, encounter frequency, PIANC depth classes and the shallow-water factor against hand calculations, fix F1 (`wave_number` refuses a non-physical g), open findings F2 to F4 and `NOT_EVALUATED` BEM limits |
| [Structural analysis buckling and capacity module analysis](reports/modules/structural_analysis_buckling/index.html) | Public `structural/structural_analysis` stress, plate and column buckling and member capacity API inventory, a synthetic S355 case against hand calculations, fixes F1 (unknown EC3 curve refused) and F2 (hogging moment counted), open findings F3 and F4 and `NOT_EVALUATED` clause limits |
| [Plate capacity module analysis](reports/modules/plate_capacity/index.html) | Public `structural/plate_capacity` closed-form API inventory: square and rectangular elastic plate buckling and the Perry-Robertson first-yield strut against hand calculations, open findings F1 (booleans accepted) and F2 (legacy calculators not covered) |
| [Current loads module report](reports/modules/current_loads/index.html) | Public `current_loads` API inventory, #5003 reference case (slab, 1/7 power law, DNV wind-generated current) worked by hand, tidal-plus-wind sum against a closed form, code-basis spread, speed and depth sweeps, nested-sum and zero-current fixes (F1, F2), open findings F3 to F7 and `NOT_EVALUATED` limits |
| [Marine engineering module analysis](reports/modules/marine_engineering/index.html) | Public `marine_ops/marine_engineering` spread-mooring screen: a synthetic four-line chain spread, intact and with the worst line lost, against an independent closed-form catenary; open findings F1 (no check that the offset stays inside the anchor pattern) and F2 (other sub-packages not covered) |
| [FOWT quasi-static module report](reports/modules/fowt_quasi_static/index.html) | `marine_ops/fowt_quasi_static` public API inventory, VolturnUS-S pretension and displacement against the published platform, mass excess shown as a fixed-draft reaction, intact and line-removed equilibrium under rated thrust, catenary and narrow-band hand checks and `NOT_EVALUATED` panel-solution and code-check limits |
| [Cathodic protection formula kernel module report](reports/modules/cathodic_protection/index.html) | Public `cathodic_protection/_kernels` API inventory, a synthetic sacrificial-anode design (demand, mass, stand-off, flush and bracelet resistance, output and counts) worked by hand, resistivity and L/r sweeps, anode-count fix (F1), open findings F2 to F5 and `NOT_EVALUATED` table-value limits |
| [VIV analysis vortex shedding module report](reports/modules/viv_analysis/index.html) | `subsea/viv_analysis` `VortexSheddingAnalyzer` API inventory, Strouhal frequency, Reynolds number and a linear current profile against hand calculations, fixes F1 (profile surface condition passed through) and F2 (booleans refused), open findings F3 to F5 and `NOT_EVALUATED` lock-in and fatigue limits |
| [Process diagrams (P&ID) module report](reports/modules/process_diagrams/index.html) | Public `process_diagrams` tag, line-number, pipe-run, connected-sheet and sheet-lint API inventory, a synthetic example worked by hand, fixes F1 (switch letter before a bare H, L, HH or LL) and F2 (zero line size refused), open findings F3 to F5 and `NOT_EVALUATED` ISA-5.1 table and symbol limits |
| [Safety-case module report](reports/modules/safety_case/index.html) | Public `asset_integrity/safety_case` ALARP, gross-disproportion, MAH register, scenario-helper and bow-tie LOPA API inventory, individual risk, region, GDF disposition, register entries and a two-threat bow tie with the required SIF worked by hand, IRPA, cost and tolerable-frequency sweeps, overflow fix (F1), open findings F2 to F6 and `NOT_EVALUATED` criteria limits |
| [Flange analysis module analysis](reports/modules/flange_analysis/index.html) | Public `structural/flange_analysis` ASME VIII-1 Appendix 2 integral-flange API inventory, the PVEng (2008) example worked by hand (gasket width, bolt loads, moments) and against its published stresses, bolt-spacing correction, pressure sweep to the operating hub-stress limit, fix F1 (boolean temperature, oversized numbers and non-mapping input refused), open findings F2 to F4 and `NOT_EVALUATED` qualification and leakage limits |
| [Installation pamphlet splash-zone module report](reports/modules/installation_pamphlet/index.html) | `installation/installation_pamphlet` public inventory and its closed-form splash-zone Hs limit: a synthetic structure worked by hand, Tp and submerged-weight sweeps and the combined vessel limit, fixes F1 (linear case returned 0 m) and F2 (non-physical inputs refused), open findings F3 to F5 and `NOT_EVALUATED` dynamic-lowering limits |
| [Riser results exchange module report](reports/modules/riser_results/index.html) | Public `riser_results` API inventory, dynamic extreme and static functional strength documents, rainflow histogram and FAT80 screening damage worked by hand, validator refusals of tampered documents, integer-overflow fix (F1), boolean case-row refusal (F2), open findings F3 to F6 and `NOT_EVALUATED` limits |

[Combined environmental loads](domains/environmental-loads/combined-loads.md) composes the `wave_loads`, `current_loads` and `wind` engines; tests live in `tests/wave_loads/test_combined.py`.

[Low-frequency damping of moored ships and barges](domains/hydrodynamics/low-frequency-damping.md)
screens sway, surge and yaw damping against keel clearance
([HTML version](domains/hydrodynamics/low-frequency-damping.html)); tests live in
`tests/hydrodynamics/test_low_frequency_damping.py`.

[Pretension of a ship at a berth](domains/mooring/berth-pretension.md) holds the ship at its berth position and balances each line's pretension inside a stated range of MBL; tests live in `tests/subsea/mooring_analysis/test_berth_pretension.py`.
[Berth stiffness and natural periods for different ropes](domains/mooring/berth-stiffness.md) gives line, surge, sway and yaw stiffness and natural periods for PP/PET and HMPE lines, with a worked example; tests live in `tests/subsea/mooring_analysis/test_berth_stiffness.py`.
[Berth mooring worked example](domains/mooring/berth-worked-example.md) runs a generic Supramax-size bulk carrier at breasting dolphins and spudded barges through every berth module, with a one-page calculation report; tests live in `tests/subsea/mooring_analysis/test_berth_worked_example.py`.
[Berth mooring line limits across codes](domains/mooring/line-limit-code-spread.md) compares the working limit and pretension guidance of one line under OCIMF MEG4, UFC 4-159-03 and PIANC WG 153B; tests live in `tests/code_sensitivity/test_berth_line_codes.py`.
[Corroded pipe allowable pressure across methods](domains/asset-integrity/corroded-pipe-code-spread.md) compares ASME B31G original and modified with DNV-RP-F101 Part B on one defect; tests live in `tests/code_sensitivity/test_corroded_pipe_codes.py`.
[Tubular column in compression across codes](domains/structural/tubular-column-code-spread.md) compares API RP 2A-WSD and EN 1993-1-1 on one tube; tests live in `tests/code_sensitivity/test_tubular_column_codes.py`.
[Berthing energy across codes](domains/mooring/berthing-energy-code-spread.md) compares the fender rated energy one ship needs under PIANC 2002 and WG211, BS 6349-4, EAU, ROM and UFC; tests live in `tests/code_sensitivity/test_berthing_energy_codes.py`.
[Lift-point member in tension across codes](domains/lifting/lift-point-tension-code-spread.md) compares DNVGL-ST-N001, DNV 2.7-3 and API RP 2A-WSD on one 40 t lift; tests live in `tests/code_sensitivity/test_lift_point_codes.py`.
[Tug towline breaking load across class rules](domains/marine_ops/towline-mbl-code-spread.md) compares the required minimum breaking load of one 60 t bollard pull under DNVGL-RU-SHIP 2020, the DNV 2010 ship rules and ABS 2014; tests live in `tests/code_sensitivity/test_towline_codes.py`.
[Splash-zone corrosion allowance across codes](domains/corrosion/splash-allowance-code-spread.md) compares the allowance one 25-year carbon-steel structure needs under NORSOK M-001 and the DNV-OS-J101 rate range; tests live in `tests/code_sensitivity/test_splash_allowance_codes.py`.
[Bracelet anode mass across DNV-RP-F103 editions](domains/cathodic_protection/bracelet-anode-code-spread.md) compares the net anode mass of one coated pipeline under the 2010 and 2019 tables; tests live in `tests/code_sensitivity/test_bracelet_anode_codes.py`.
[Unstiffened plate buckling across DNV methods](domains/plate-buckling/plate-longitudinal-code-spread.md) compares one plate in longitudinal compression under DNV Classification Note 30.1 (as recorded) and DNV-RP-C201; tests live in `tests/code_sensitivity/test_plate_buckling_codes.py`.

[Mooring wind basis](domains/wind/mooring-wind-basis.md) compares what each mooring and offshore code asks for on wind averaging, gusts and spectra; tests live in `tests/wind/`.

[Dynamic unit check](domains/environmental-loads/dynamic-check.md) applies seeded wind and wave-current forces through the existing seismic SDOF solver, with period and damping lookups; tests live in `tests/wave_loads/test_dynamic.py`.
