# digitalmodel Operator Map

Updated: 2026-04-27
Purpose: canonical repo-wide routing map for digitalmodel source, tests, docs,
and common issue surfaces.
Traceability: workspace-hub issue #2462 and tier-1 indexing contract #2460.

Historical narrow slice: workspace-hub
`docs/maps/digitalmodel-orcawave-orcaflex-operator-map.md` remains useful for
older OrcaWave/OrcaFlex reconciliation context. This repo-wide map is the
canonical active routing surface for digitalmodel and links that slice instead
of duplicating its detailed issue history.

## OrcaFlex execution and model qualification

The ecosystem methodology and execution runbook (`orcaflex-execution-runbook.html`)
and the qualified model-family strategy (`2026-09-09-orcaflex-fea-strategy.html`)
were kept in workspace-hub, which is no longer public; they are named here as
references without a link. The runbook distinguishes
implemented capability from planned deployment controls.

The first repair is tracked by [the batch reliability plan](../plans/2026-09-09-issue-2051-batch-reliability.md)
for [#1564](https://github.com/vamseeachanta/digitalmodel/issues/1564) and
[#2051](https://github.com/vamseeachanta/digitalmodel/issues/2051). Keep schema validity,
native load/run proof, numerical qualification and engineering approval separate.
Resolve issues using their full repository-qualified URL; solver code remains here,
licensed execution transport outside this repo, and cross-repository deployment in the fleet operations repository.

### Generic turret-moored FPSO readiness

**Ready for forward YAML generation on C03** ([#1788](https://github.com/vamseeachanta/digitalmodel/issues/1788)).
The [regression](../../tests/solvers/orcaflex/modular_generator/test_c03_fpso_semantic_proof.py)
builds [spec.yml](../domains/orcaflex/library/model_library/c03_turret_moored_fpso/spec.yml),
follows `master.yml` into a single native YAML file and checks all 13 sections
against the monolithic export. The [semantic diff](../domains/orcaflex/library/model_library/c03_turret_moored_fpso/semantic_diff.yml)
allows five saved view omissions (C1), 37 exact integer-to-float conversions (C2)
and one dormant constant-wind field (C3). Reference failures, validation errors
and any further differences block readiness. This evidence covers the C03 inputs
only. Native loading, statics, dynamics and reverse extraction remain outside the proof.

```sh
PYTHONPATH=src python -m pytest tests/solvers/orcaflex/modular_generator/test_c03_fpso_semantic_proof.py
```

## Source / Tests / Docs Routing

| Module | Source | Tests | Docs | Issue routing | Key dependencies |
|---|---|---|---|---|---|
| `ansys` | `src/digitalmodel/ansys/` | `tests/ansys/` | `docs/domains/ansys/` | ANSYS automation, APDL/WBJN parsing, pressure-vessel and weld checks | ANSYS file formats, engineering standards |
| `aqg` | `src/digitalmodel/aqg/`, offline API `src/digitalmodel/aqg/diffraction.py` | `tests/unit/hydrodynamics/test_aqg_diffraction.py` | `docs/domains/diffraction/g4-evidence.html` | Diffraction G4 evidence records; source qualification and native acceptance evidence remain pending | Python standard library; no solver dependency |
| `asset_integrity` | `src/digitalmodel/asset_integrity/` | `tests/asset_integrity/` | `docs/domains/README.md` | Fitness-for-service, API 579, BS 7910, RSF, fracture mechanics | NumPy, pandas, matplotlib |
| `lookup` | `src/digitalmodel/lookup/` | `tests/lookup/` | [F101 lookup pilot](../lookup/f101/README.md) | Analysis as lookup tables (pilot c143): grid sweep with adaptive refinement, interpolation with outside-grid and flag-boundary warnings, neighbour spread, invariant checks; worked DNV-RP-F101 Part A table | Python standard library; optional pyarrow for Parquet |
| `benchmarks` | `src/digitalmodel/benchmarks/` | `tests/benchmarks/` | `docs/domains/README.md` | Benchmark inventory, model comparison, reproducibility metrics | pytest-benchmark |
| `cad` | `src/digitalmodel/cad/` | `tests/cad/` | `docs/cad-reader/guide.html`, `src/digitalmodel/cad/README.md` | DXF, STL and OBJ ingestion with explicit units; DWG through a caller-configured converter | Optional ezdxf, meshio; NumPy |
| `cathodic_protection` | `src/digitalmodel/cathodic_protection/` (engine entry: `engine_adapter.run_cathodic_protection`, `basename: cathodic_protection`; keys `DNV_RP_B401_offshore`, `DNV_RP_F103` (edition from `design_data.edition`, default 2019), `ABS_gn_ships_2018`, `ABS_gn_offshore_2018`; deprecated: `DNV_RP_F103_2010` (alias pinned to edition 2010) and the `*_legacy` keys) | `tests/cathodic_protection/` (adapter regression inputs in `tests/fixtures/cathodic_protection/workflow_inputs/`), `tests/specialized/cathodic_protection/` | `docs/domains/cathodic_protection/` | CP design, anode sizing, coating/current demand, PASS/FAIL adequacy status; no demo workflows (retired 2026-09-25, D5) | DNV/API/ISO CP standards |
| `citations` | `src/digitalmodel/citations/` | `tests/citations/` | `docs/domains/README.md` | Standards citation schema and registry support | PyYAML |
| `data_models` | `src/digitalmodel/data_models/` | `tests/` | `docs/domains/README.md` | Shared engineering data structures and curves | pydantic/dataclasses |
| `data_systems` | `src/digitalmodel/data_systems/` | `tests/data_systems/` | `docs/domains/data_systems/` | Data catalogs, config loading, procurement/scraping support | pandas, SQL/file formats |
| `drilling_riser` | `src/digitalmodel/drilling_riser/` | `tests/drilling_riser/` | `docs/domains/README.md` | Drilling riser stackup, damping, operability, tool passage | marine engineering standards |
| `economics` | `src/digitalmodel/economics/` | `tests/field_development/test_energy_tech_screen_8068.py`, `tests/field_development/test_ppa_vs_grid_screen_8068.py`, `tests/field_development/test_interconnection_queue_screen_8068.py`, `tests/field_development/test_lng_terminal_cost.py`, `tests/field_development/test_lng_export_economics.py`, `tests/field_development/test_pipeline_cost_model.py` | `docs/domains/README.md` | Technology LCOE, PPA against grid, interconnection queue, LNG terminal capital cost, LNG export economics, pipeline cost | NumPy; all prices, costs and queue records are caller inputs or cited public projects |
| `fatigue` | `src/digitalmodel/fatigue/` | `tests/fatigue/` | `docs/domains/fatigue/` | S-N curves, rainflow, spectral fatigue, weld classifications | NumPy, fatigue standards |
| `fea` | `src/digitalmodel/fea/` | `tests/solvers/fea/` and `tests/structural/mesh_machine/` | [Tension patch](../domains/fea/tension-patch.md), [nozzle and hole](../domains/fea/nozzle-and-hole.md), [nozzle pilot](../domains/fea/nozzle-pilot.md), [plate cases](../domains/fea/plate-case.md) and [straight stress classification lines](../domains/fea/straight-scl.md) | Solid displacement transfer, plate inputs and bending, uniform pressure, mesh convergence, synthetic nozzle utilization, review evidence, full-wall tensor linearization and reviewed stress categories | CAD units, NumPy, Pint, Pydantic, CalculiX, Gmsh |
| `field_development` | `src/digitalmodel/field_development/` | `tests/field_development/` | `docs/domains/README.md` | Concept selection, CAPEX/OPEX, timelines, architecture patterns | pandas, economic models |
| `geotechnical` | `src/digitalmodel/geotechnical/` | `tests/geotechnical/` | `docs/domains/README.md` | Pile capacity, soil/scour/anchor calculations | geotechnical standards |
| `gis` | `src/digitalmodel/gis/` | `tests/gis/` | `docs/domains/README.md` | CRS transforms, spatial queries, GeoJSON/QGIS/Blender export | pyproj, shapely/geospatial formats |
| `hydrodynamics` | `src/digitalmodel/hydrodynamics/` | `tests/hydrodynamics/` | `docs/domains/hydrodynamics/` | Wave spectra, RAOs, [paired AQWA and OrcaWave diffraction inputs](../domains/diffraction/README.md#paired-benchmark-inputs), hull library, solver bridges | NumPy, SciPy, OrcaWave/AQWA context |
| `corrosion_allowance` | `src/digitalmodel/corrosion_allowance/` | `tests/corrosion_allowance/` | `docs/domains/corrosion/README.md` | Corrosion allowance and remaining life (#5003): allowance rules across DNV-OS-F101, DNV-RP-B401, DNV-OS-J101, NORSOK M-001, API RP 1111, ASME B31.4 / B31.8; reference-case spread; API 570 remaining life and API 579 FCA via `asset_integrity.inspection_planning`; CSV lookup by zone, service and design life | register of code values with clause and status (`src/digitalmodel/corrosion_allowance/data/corrosion_basis_register.yml`) |
| `current_loads` | `src/digitalmodel/current_loads/` | `tests/current_loads/` | `docs/domains/current/README.md` | Current drag on unit members (#5003): power-law (1/7th), slab, linear-shear and measured profiles; drag per metre, force and seabed moment over a depth range; DNV-RP-C205, API RP 2A-WSD / ISO 19901-1 and API RP 2SK reference-case spread; CSV lookup table | NumPy; register of code values with clause and status (`src/digitalmodel/current_loads/data/current_basis_register.yml`) |
| `wave_loads` | `src/digitalmodel/wave_loads/` | `tests/wave_loads/` | `docs/domains/wave/README.md`; [combined environmental loads](../domains/environmental-loads/combined-loads.md); [dynamic unit check](../domains/environmental-loads/dynamic-check.md) | Wave and wave-plus-current Morison loads on unit members (#5003): Airy (Wheeler) and stream-function kinematics, selection-chart rule, Doppler shift, Cd/Cm by roughness and KC; DNV-RP-C205 and API RP 2A-WSD / ISO 19901-1 reference-case spread of base shear and overturning moment; CSV lookup (height x period x depth) | NumPy, SciPy; current profiles from `current_loads`; register of code values with clause and status (`src/digitalmodel/wave_loads/data/wave_basis_register.yml`) |
| `infrastructure` | `src/digitalmodel/infrastructure/` | `tests/infrastructure/` | `docs/domains/infrastructure/` | Base configs, services, validators, transformations | YAML configs, shared services |
| `marine_ops` | `src/digitalmodel/marine_ops/` | `tests/marine_ops/` | `docs/domains/marine_ops/` | Marine operations, RAO readers, installation and operational analysis. [Vessel point accelerations](../../src/digitalmodel/marine_ops/installation/motion_accelerations.py) from ABS design cases, harmonic motions or complex RAOs with JONSWAP/PM | metocean and vessel data |
| `marine_operations` | `src/digitalmodel/marine_operations/` | `tests/marine_ops/marine_engineering/test_towing.py` | `src/digitalmodel/marine_operations/towing/README.md` | Single-tug towing: bollard pull, drift force, towline analysis, dynamics and design checks | vessel and metocean data |
| `floating_wind` | `src/digitalmodel/floating_wind/` | `tests/floating_wind/` | `docs/domains/README.md` | Floating-wind global sizing & concept screening (semi/spar/TLP/barge); `floating_wind_sizing` workflow | hydrostatics, parametric sweeps, OrcaWave/OrcaFlex (solver tier) |
| `wind_energy` | `src/digitalmodel/wind_energy/` | `tests/wind_energy/` | `docs/domains/wind/bottom-up-farm-workflow.md` | Bottom-up wind farm workflow from shared physics layers: wind profile, Weibull resource, power curve, Jensen and Gaussian wakes, Airy and Morison wave load, screening monopile, weather-limited installation, bottom-up capex and LCOE | NumPy; NDBC metocean; IEA 15 MW reference turbine; NREL ORBIT unit rates; reuses `weather_window`, `floating_wind.economics` and the free-span dispersion solver |
| `wind` | `src/digitalmodel/wind/` | `tests/wind/` | `docs/domains/wind/README.md` | Wind-load module and cross-code variation study (#4974): averaging-period conversion by several models, power-law and log-law profiles, velocity pressure and force, circular-cylinder vortex-shedding check, comparison runner with max/min spread, four benchmark structures (`docs/domains/wind/benchmark-structures.md`) | Register of code values with document and locator (`src/digitalmodel/wind/data/wind_basis_register.yml`); reuses `wind_energy.atmosphere` profiles |
| `hydrostatics` | `src/digitalmodel/hydrostatics/` | `tests/hydrostatics/` | `docs/domains/README.md` | Fluid-column hydrostatics; seabed/hydrostatic pressure and offshore pressure-unit conversions | NumPy |
| `mooring_resilience` | `src/digitalmodel/mooring_resilience/` | `tests/` | `docs/domains/README.md` | Mooring-system resilience screening (intact/damaged tension, foundation, fatigue) over pre-computed atlases | mooring atlases, API RP 2SK / DNV-OS-E301 |
| `motion_forecast` | `src/digitalmodel/motion_forecast/` | `tests/motion_forecast/` | `docs/domains/README.md` | Short-horizon vessel/structure motion forecast, operability go/no-go (#1358) | NumPy, RAO/hydrodynamics |
| `naval_architecture` | `src/digitalmodel/naval_architecture/` | `tests/naval_architecture/` | `docs/domains/README.md` | Stability, hull form, compliance, gyradius calculations, loading computer (#1035), [barge longitudinal strength](../../src/digitalmodel/naval_architecture/barge_longitudinal_strength.py) (#4668) with still-water bending, midship section modulus and inertia utilisation and [inclining experiment reduction](../../src/digitalmodel/naval_architecture/inclining_experiment.py) for lightship displacement, VCG and LCG (ASTM F1321, USCG NVIC 17-91) | naval architecture standards, ABS Steel Barges (2024) 3-2-1 |
| `reporting` | `src/digitalmodel/reporting/` | `tests/reporting/` | `docs/domains/README.md` | Shared report block library / backbone (report-as-backbone, #1018) | pydantic, HTML rendering |
| `nde` | `src/digitalmodel/nde/` | `tests/nde/` | `docs/domains/README.md` | Non-destructive examination workflows and checks | inspection standards |
| `orcaflex` | `src/digitalmodel/orcaflex/` | `tests/orcaflex/` | `docs/domains/orcaflex/` | Public OrcaFlex APIs, reporting, model and post-processing utilities | OrcFxAPI where licensed, YAML |
| `orcawave` | `src/digitalmodel/orcawave/` | `tests/orcawave/` | `docs/domains/orcawave/` | OrcaWave package utilities, reporting, hydrodynamic inputs/outputs | OrcaWave, hydrodynamics |
| `power` | `src/digitalmodel/power/` | `tests/power/` | `docs/domains/README.md` | Generator controls, microgrid EMS, protection relays | IEEE/NFPA power standards |
| `process_diagrams` | `src/digitalmodel/process_diagrams/` | `tests/process_diagrams/` | `docs/domains/README.md` | P&ID authoring to ISA-5.1 — symbol set, pipe runs with line-crossing jumps, instrument-tag and line-number grammar, sheet frame and title block, drafting lint | standard library only |
| `process_piping` | `src/digitalmodel/process_piping/` | `tests/process_piping/` | `docs/domains/process-piping/index.html` | B31.3 thickness/hydrostatic targets, bolt-up screens and liquid/gas/two-phase line sizing | Explicit material/joint inputs; public method citations |
| `production_chemistry` | `src/digitalmodel/production_chemistry/` | `tests/production_chemistry/` | `docs/domains/README.md` | Mineral-scale saturation indices (Oddo-Tomson), brine mixing/waterflood compatibility | NumPy, pandas |
| `production_engineering` | `src/digitalmodel/production_engineering/` | `tests/production_engineering/` | `docs/domains/README.md` | Well testing, nodal analysis, production quality scoring | petroleum engineering models |
| `provider_data` | `src/digitalmodel/provider_data/` | `tests/provider_data/` | `docs/domains/README.md` | Vendor specification schema, provenance and YAML validation; companion library data follows the approved second stage of [#1820](https://github.com/vamseeachanta/digitalmodel/issues/1820) | PyYAML; no licensed solver dependency |
| `reservoir` | `src/digitalmodel/reservoir/` | `tests/reservoir/` | `docs/domains/reservoir/` | Reservoir engineering and production-support calculations | reservoir engineering models |
| `residual` | `src/digitalmodel/residual/` | `tests/residual/` | `docs/domains/README.md` | Transparent, bounded residual-correction spine for the hybrid digital twin (#1374) | NumPy |
| `seismic` | `src/digitalmodel/seismic/` | `tests/seismic/` | `docs/domains/README.md` | Strong-motion accelerogram preprocessing and response-spectrum workflow scaffolding | NumPy, SciPy, pandas, Plotly |
| `signal_processing` | `src/digitalmodel/signal_processing/` | `tests/signal_processing/` | `docs/domains/signal_processing/` | Signal analysis, filters, time-series utilities | NumPy, SciPy |
| `solvers` | `src/digitalmodel/solvers/` | `tests/solvers/` | `docs/domains/solvers/` | Solver adapters, OrcaFlex/OrcaWave/AQWA workflows, batch execution | solver-specific APIs |
| `specialized` | `src/digitalmodel/specialized/` | `tests/specialized/` | `docs/domains/specialized/` | Specialized/non-core modules pending routing cleanup; `manufacturing.tolerance_stackup.tolerance_stackup_1d` (worst case, RSS, Monte Carlo, Cp/Cpk) and `manufacturing.dfm_check.cad_feature_feasibility_check` (Protolabs DFM limits; tests `tests/specialized/manufacturing/`) | mixed utilities |
| `specs` | `src/digitalmodel/specs/` | `tests/specs/` | `docs/domains/README.md` | Runtime package specs and structured metadata helpers | PyYAML |
| `structural` | `src/digitalmodel/structural/` | `tests/structural/` | `docs/domains/structural/` | Structural analysis, wall thickness, fatigue bridges, pipe capacity | structural standards |
| `subsea` | `src/digitalmodel/subsea/` | `tests/subsea/` | `docs/domains/subsea/` | Pipeline, riser, mooring, on-bottom stability, VIV and free-span work | DNV/API subsea standards |
| `visualization` | `src/digitalmodel/visualization/` | `tests/visualization/` | `docs/domains/visualization/` | Dashboards, design tools, rendering and visual outputs | frontend/CAD/rendering tools |
| `web` | `src/digitalmodel/web/` | `tests/web/` | `docs/domains/README.md` | Web-facing calculator and app support | web framework assets |
| `well` | `src/digitalmodel/well/` | `tests/well/` | `docs/domains/README.md` | Well engineering, drilling hydraulics, tubular design | API well standards |
| `workflows` | `src/digitalmodel/workflows/` | `tests/workflows/` | `docs/domains/workflows/` | Multi-step issue workflows and agent/solver orchestration | repo workflow conventions |
| `base_configs` | `src/digitalmodel/base_configs/` | `tests/` | `docs/domains/README.md` | Shared base configuration scaffolding for module configs | PyYAML |
| `code_checks` | `src/digitalmodel/code_checks/` | `tests/code_checks/` | `docs/domains/README.md` | Engineering code-check helpers and standards verification | engineering standards |
| `code_sensitivity` | `src/digitalmodel/code_sensitivity/` (`code_sensitivity(module, inputs, code)`; workflow `basename: code_sensitivity`) | `tests/code_sensitivity/` | `examples/workflows/code-sensitivity/README.md` | One case through every code a module holds: value, verdict, ratio to the chosen code and the step that differs; registry of codes, shared inputs and what is not comparable (#5488) | calls `structural.analysis.wall_thickness`, `fatigue.sn_library`, `subsea.mooring_analysis.screening`, `cathodic_protection` |
| `common` | `src/digitalmodel/common/` | `tests/common/` | `docs/domains/README.md` | Shared assumption-ledger and spec-authoring helpers | PyYAML |
| `contract_validation` | `src/digitalmodel/contract_validation/` | `tests/contracts/` | `docs/plans/2026-07-16-issue-1602-riser-data-orcaflex-hf-plan.md` | Solver-neutral engineering contract validation | PyYAML |
| `corrosion` | `src/digitalmodel/corrosion/` | `tests/corrosion/` | `docs/domains/README.md` | Galvanic (dissimilar-metal) compatibility screening, MIL-STD-889 anodic index | NumPy, pandas |
| `materials` | `src/digitalmodel/materials/` | `tests/materials/` | `docs/domains/README.md` | Material grades and line-pipe property data | NumPy, pandas |
| `workflow_api` | `src/digitalmodel/workflow_api/` | `tests/workflow_api/` | `docs/domains/README.md` | Workflow runner, provenance and golden-output API | repo workflow conventions |
| `compare_tool` | `src/digitalmodel/compare_tool/` | `tests/compare_tool/` | `docs/domains/README.md` | Result/model comparison utilities across runs and tools | pandas, NumPy |
| `riser_reporting` | `src/digitalmodel/riser_reporting/` | `tests/reporting/test_riser_fatigue_view.py` | `docs/domains/risers/riser-fatigue-report-view.md` | Provenance-bound presentation of supplied riser fatigue results; screening only (#814) | reporting backbone |
| `report_pack` | `src/digitalmodel/report_pack/` | `tests/report_pack/test_report_pack.py` | `docs/domains/reporting/standard-report-pack.md` | Standard marine engineering report pack (md + self-contained html + optional pdf + citations + provenance manifest) | PyYAML, optional pdf renderer chain |
| `alt_fuel_ship_sizing` | `src/digitalmodel/alt_fuel_ship_sizing/` | `tests/naval_architecture/test_alt_fuel_ship_sizing.py` | `docs/domains/ship-design/alt-fuel-lh2-sizing.md` | Alternative-fuel (LH2) concept sizing: fuel chain + boil-off, wind-assist thrust matrix, endurance/fuel-cost trade study, ITC 69 tonnage | published LH2 data, ITC 69 |
| `wind_propulsion` | `src/digitalmodel/wind_propulsion/` | `tests/naval_architecture/test_wind_propulsion.py` | `docs/domains/ship-design/wind-assisted-propulsion.md` | Wind-assisted propulsion: square rig, wing and rotor sail thrust, side force and heel from apparent wind; speed against hull resistance; route power and fuel saved; MEPC.1/Circ.896 f_eff P_eff (#5012) | IMO MEPC.1/Circ.896 |
| `dynmoor_mooring` | `src/digitalmodel/dynmoor_mooring/` | `tests/subsea/mooring_analysis/test_dynmoor.py` | `docs/domains/mooring/dynmoor-legacy-mooring.md` | Legacy DYNMOOR static mooring (catenary tables, pretension, restoring forces) + passing-ship forces | mooring engineering |
| `fatg_spectral_fatigue` | `src/digitalmodel/fatg_spectral_fatigue/` | `tests/fatigue/test_fatg.py` | `docs/domains/fatigue/fatg-legacy-spectral-fatigue.md` | Legacy FATG closed-form spectral fatigue (RAO x Bretschneider x scatter x S-N Miner) | fatigue standards |
| `foam_system` | `src/digitalmodel/foam_system/` | `tests/fire_safety/test_foam_system_sizing.py` | `docs/domains/fire_safety/foam-system-sizing.md` | Foam/fire-suppression sizing screening (cited criteria demand, concentrate + reserve, proportioner duty, tree-network hydraulics) | config-cited standards (NFPA 11 / SOLAS FSS / ABS MODU) |
| `technical_safety` | `src/digitalmodel/technical_safety/` | `tests/technical_safety/` | `docs/domains/fire_safety/technical-safety-screens.html` | Ship-impact energy, fire heat-flux and emergency move-off screening from edition-cited criteria; screening only, not design acceptance | config-cited standards (NORSOK S-DP-001), PyYAML |
| `thermal` | `src/digitalmodel/thermal/lumped_network.py` | `tests/thermal/test_lumped_network.py` | `src/digitalmodel/thermal/README.md` | <a name="thermal"></a>Steady-state thermal resistance networks for electronics cooling and CFD temperature hand checks | Python standard library |
| `passing_ship_forces` | `src/digitalmodel/passing_ship_forces/` | `tests/hydrodynamics/test_wang_passing_ship.py` | `docs/domains/hydrodynamics/wang-passing-ship-forces.md` | Wang (1975) passing-ship surge/sway/yaw forces on a moored vessel (legacy VBA/MathCAD port, image-method finite depth) | NumPy, slender-body theory |
| `hull_wastage_screen` | `src/digitalmodel/hull_wastage_screen/` | `tests/asset_integrity/hull_wastage_screen/` | `docs/domains/ship-design/hull-wastage-screen.html` | Representative thickness wastage screening, section properties and elastic plate arithmetic; class acceptance is not established | shared FFS decisions, hull-girder section properties, plate metal-loss solver |
| `hull_girder_screening` | `src/digitalmodel/hull_girder_screening/` | `tests/naval_architecture/test_hull_girder_screening.py` | `docs/domains/ship-design/hull-girder-strength-screening.md` | Hull-girder still-water SF/BM screening vs allowable curves, IACS UR S11 wave BM/SF + total (sw+wave) utilisation, section-modulus check (box / Bonjean-table / direct buoyancy); report-pack demo in `examples/workflows/hull-girder-report-pack/` | NumPy, PNA/Hughes longitudinal strength, IACS UR S11 |
| `installation` | `src/digitalmodel/installation/` | `tests/` | `docs/domains/installation/` | Offshore installation analysis, lift/lay operability, weather windows | marine engineering standards |
| `lifting_lug` | `src/digitalmodel/lifting_lug/` | `tests/` | `docs/domains/README.md` | Lifting-lug/padeye sizing and closed-form structural checks | structural standards |
| `mooring_fatigue` | `src/digitalmodel/mooring_fatigue/` | `tests/` | `docs/domains/README.md` | Mooring-line fatigue analysis and parametric atlases | fatigue standards, NumPy |
| `parametric` | `src/digitalmodel/parametric/` | `tests/parametric/` | `docs/domains/README.md` | Parametric atlas build and query (sweep-built surrogate serving) | NumPy, pandas |
| `parametrics` | `src/digitalmodel/parametrics/` | `tests/parametrics/` | `docs/domains/README.md` | Parametric sweep bridging into atlases and query handlers | NumPy, pandas |
| `pipelay` | `src/digitalmodel/pipelay/` | `tests/pipelay/` | `docs/domains/README.md` | Pipelay analysis, lay tension and configuration checks | marine/subsea standards |
| `pipelines` | `src/digitalmodel/pipelines/` | `tests/pipelines/` | `docs/domains/README.md` | Onshore steel pipeline road and railway crossings: API RP 1102 stress combination, effective stress against F x SMYS and Barlow hoop stress pD/(2t) against F x E x T x SMYS (fatigue checks not evaluated); earth and live-load stresses are inputs for now (#4670) | `common.validate`, `common.limits` |
| `rao_spectral_fatigue` | `src/digitalmodel/rao_spectral_fatigue/` | `tests/` | `docs/domains/README.md` | RAO-driven spectral fatigue workflow (closed-form) | fatigue/hydrodynamics standards |
| `bha_database` | `src/digitalmodel/bha_database/` | `tests/bha_database/` | `docs/bha_database.md` | Synthetic BHA catalogue, provenance, assembly rules and SI sections | Pydantic, Pint, PyYAML |
| `riser` | `src/digitalmodel/riser/effective_tension.py` | `tests/riser/test_effective_tension.py` | `docs/domains/risers/risers.md` | Effective tension and elastic buckling screens for vertical pipe inside a riser or BOP bore | `digitalmodel.drilling_riser.section` |
| `riser_bom` | `src/digitalmodel/riser_bom/` | `tests/riser_bom/` | `docs/domains/risers/bom-costing.html` | Riser bill-of-materials costing with external rate tables | Citation contract, Decimal, YAML |
| `riser_database` | `src/digitalmodel/riser_database/` | `tests/riser_database/` | `docs/domains/README.md` | Public riser reference tables (config catalog, materials, crosswalk) | PyYAML, pandas |
| `riser_results` | `src/digitalmodel/riser_results/` | `tests/riser_results/` | `docs/domains/risers/results-exchange/README.md` | Solver-independent results exchange and validation; native qualification outstanding | JSON schema, caller-supplied native adapter |
| `riser_configuration_screen` | `src/digitalmodel/riser_configuration_screen/` | `tests/riser_configuration_screen/` | `examples/workflows/riser-configuration-screen/` | SCR and lazy-wave static configuration screening; provisional SCREEN candidates under [#1947](https://github.com/vamseeachanta/digitalmodel/issues/1947) and [#815](https://github.com/vamseeachanta/digitalmodel/issues/815) | NumPy, SciPy, catenary kernels |
| `riser_fatigue` | `src/digitalmodel/riser_fatigue/` | `tests/riser_fatigue/` | `docs/domains/README.md` | Riser fatigue analysis and automation | fatigue standards, NumPy |
| `riser_frame` | `src/digitalmodel/riser_frame/` | `tests/riser_frame/` | `docs/domains/risers/riser-frame-matrix.md` | Common riser frame: load cases, one result row per type, case and station, and adapters over the static solvers of ten riser types; static screening tier | PyYAML, jsonschema, riser solvers |
| `riser_study` | `src/digitalmodel/riser_study/` | `tests/subsea/riser_study/` | `src/digitalmodel/riser_study/README.md` | Export validation and three-state fatigue benchmark damage | jsonschema, standard library |
| `spectral_fatigue` | `src/digitalmodel/spectral_fatigue/` | `tests/` | `docs/domains/README.md` | Spectral (frequency-domain) fatigue calculation | fatigue standards, SciPy |
| `synthetic_rope_mooring_fatigue` | `src/digitalmodel/synthetic_rope_mooring_fatigue/` | `tests/` | `docs/domains/README.md` | Synthetic-rope mooring fatigue analysis | fatigue standards, NumPy |
| `tug` | `src/digitalmodel/tug/` | `tests/tug/` | `docs/domains/README.md` | Tug/towage analysis: bollard pull, fendering, girting stability, towline mechanics, emissions | NumPy, engineering standards |
| `uncertainty` | `src/digitalmodel/uncertainty/` | `tests/uncertainty/` | `docs/domains/README.md` | Monte Carlo uncertainty quantification: priors, LHS DoE, evaluator harness, sensitivity ranking, percentile analytics | NumPy, pandas, SciPy, PyYAML, pydantic |
| `usecase_registry` | `src/digitalmodel/usecase_registry/` | `tests/test_usecase_registry.py` | `docs/domains/README.md` | Registry of runnable use cases and routing metadata | PyYAML |
| `vessel_seakeeping` | `src/digitalmodel/vessel_seakeeping/` | `tests/` | `docs/domains/README.md` | Vessel seakeeping response and operability analysis | hydrodynamics standards |
| `vessel_stability_screening` | `src/digitalmodel/vessel_stability_screening/` | `tests/naval_architecture/test_vessel_stability_screening.py` | `docs/domains/ship-design/vessel-stability-screening.md` | Intact + damage stability screening: hydrostatic-table loading condition (KG + free-surface correction, trim), GZ/KN criteria (IMO IS Code 2008 Part A, 46 CFR 170.170 weather, 46 CFR 173 lifting heel), max-KG limits, damage cases (added-weight flooding or supplied damaged hydrostatics; 46 CFR 174 / IMO MODU Code 2009 survival criteria) | cited criteria config (IMO IS Code / 46 CFR / MODU Code), stability fundamentals |
| `viv_screening` | `src/digitalmodel/viv_screening/` | `tests/workflows/test_viv_screening_workflow.py`, `tests/workflows/test_durable_workflows.py` | `examples/workflows/riser-viv-screening/README.md` | Riser VIV lock-in screening and cross-flow damage-rate estimate; corpus validation deferred | VIV and fatigue cores, pandas, PyYAML |
| `water_pipelines` | `src/digitalmodel/water_pipelines/` | `tests/water_pipelines/` | `docs/domains/pipelines/water/scope.md` | Onshore water mains and sewers: rising-main head loss (Colebrook-White, Hazen-Williams), system curve, pump duty point, Korteweg wave speed and Joukowsky surge screen | `common.hydraulics`, `subsea.hipps.pressure_surge` |
| `weather_window` | `src/digitalmodel/weather_window/` | `tests/` | `docs/domains/README.md` | Weather-window/operability assessment for marine operations | metocean data, statistics |
| `well_access` | `src/digitalmodel/well_access/` | `tests/well_access/` | `docs/domains/README.md` | Well-access/intervention analysis and operability | well engineering standards |

## Common Routing Rules

- Start from this map when an issue names a domain, package, solver, or common
  engineering workflow.
- Use `docs/registry/module-routing.yaml` for machine-readable resolution.
- If a domain docs folder is missing, route through `docs/domains/README.md`
  and the module row here before creating new docs.
- Keep large generated outputs, raw crawls, solver result dumps, caches, and
  binary artifacts out of the repo unless a plan explicitly approves a small
  curated artifact.
