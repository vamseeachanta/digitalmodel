# Onshore water pipelines: scope of routine calculations

**Answer.** Seven routine calculation groups cover rising mains, long gravity mains and storm overflow schemes.
digitalmodel already covers parts of three: friction factor, surge wave speed and pressure-wall checks, all from offshore and process-piping work.
This change adds `digitalmodel.water_pipelines.rising_main` for rising-main hydraulics and surge screening, checked against public worked values.
The largest gaps are buried-pipe structural design, thrust restraint, air valves and gravity sewer/overflow sizing.
The [pilot proposal](pilot.md) sets the next three modules and a decision date of 26 Feb 2027.

Public repository: no client names, client data or licensed standard text appear here.
Formulas given are the textbook forms; clause numbers are not quoted.

## 1. Governing documents

Each title and edition below was checked against a publisher or official listing on 22 Dec 2026, unless marked **assumed**.

| Document | Title | Edition checked | Source of check |
|---|---|---|---|
| BS EN 805 | Water supply. Requirements for systems and components outside buildings | 2025 (current; supersedes BS EN 805:2000, withdrawn) | [BSI Knowledge, BS EN 805:2025](https://knowledge.bsigroup.com/products/water-supply-requirements-for-systems-and-components-outside-buildings-1), [ANSI/BSI webstore, 805:2000](https://webstore.ansi.org/standards/bsi/bsen8052000) |
| BS EN 752 | Drain and sewer systems outside buildings. Sewer system management | 2017 (current). Amendment A1 is proposed only: draft 25/30512315 DC (EN 752:2017/prA1), publication planned for 2027 per the BSI project record | [ANSI/BSI webstore, 752:2017](https://webstore.ansi.org/standards/bsi/BSEN7522017), [BSI draft 25/30512315 DC](https://knowledge.bsigroup.com/products/bs-en-752-2017-a1-drain-and-sewer-systems-outside-buildings-sewer-system-management), [BSI project 2025-01056](https://standardsdevelopment.bsigroup.com/projects/2025-01056) |
| BS EN 1295-1 | Structural design of buried pipelines under various conditions of loading. General requirements | 2019 (supersedes 1997) | [BSI Knowledge](https://knowledge.bsigroup.com/products/structural-design-of-buried-pipelines-under-various-conditions-of-loading-general-requirements-1) |
| BS 9295 | Guide to the structural design of buried pipes | 2020+A1:2025 | [BSI Knowledge](https://knowledge.bsigroup.com/products/guide-to-the-structural-design-of-buried-pipes-1) |
| Water UK DCG | Sewerage Sector Guidance, Appendix C: Design and Construction Guidance for foul and surface water sewers (Part D covers pumping stations and rising mains) | v2.3, 11 Nov 2023 (exact title wording **assumed**) | [Water UK](https://www.water.org.uk/sites/default/files/2023-11/SSG%20Appendix%20C%20-%20Design%20and%20Construction%20Guidance%20v2-3_0.pdf) |
| WRc SRM | Sewerage Rehabilitation Manual, now Sewerage Risk Management (online) | 4th edition 2001; website revised 2014 per WRc publication history (no 5th edition found) | [WRc publication history](https://srm.wrcplc.co.uk/srm-publication-history.aspx) |
| WIS 4-08-02 | Water Industry Specification: bedding and sidefill materials for buried pipelines; guidance in IGN 4-08-01 Issue 4 | Amendment Nov 2008 (WIS 4-08-02A); review concluded Mar 2023 | [WUK Standards Board](https://standards-board.water.org.uk/document/ign-4-08-01-issue-4-bedding-and-sidefill-materials-for-buried-pipelines/) |
| Other WIS (PE, DI, fittings) | Product specifications | **assumed**; not checked | — |
| AWWA M11 | Steel Pipe: A Guide for Design and Installation | 5th edition (approved 2016, published 2017) | [AWWA store](https://store.awwa.org/M11-Steel-Pipe-A-Guide-for-Design-and-Installation-Fifth-Edition) |
| AWWA M23 | PVC Pipe: Design and Installation | 3rd edition (2020) | [AWWA store](https://store.awwa.org/product/2722), [ASCE Pipelines 2021 paper](https://ascelibrary.com/doi/10.1061/9780784483619.049) |
| AWWA M45 | Fiberglass Pipe Design | 3rd edition (2014); 4th edition listed as M45-2026 | [ANSI webstore, 3rd ed. preview](https://webstore.ansi.org/preview-pages/AWWA/preview_30045_M45_ed3.pdf), [ANSI webstore, M45-2026](https://webstore.ansi.org/standards/awwa/awwam452026) |
| AWWA M55 | PE Pipe: Design and Installation | 2nd edition (2020) | [ANSI webstore](https://webstore.ansi.org/standards/awwa/awwam552020) |
| ASCE MOP 119 | Buried Flexible Steel Pipe: Design and Structural Analysis | 2009 | [ANSI webstore](https://webstore.ansi.org/standards/asce/ascemop1192009) |

Product standards (BS EN 545 ductile iron, BS EN 12201 PE, BS EN ISO 1452 PVC-U, BS EN 1074-4 air valves, AWWA M41 and M51) are named below as **assumed** references; their editions were not checked.

## 2. Calculations

"Existing" names digitalmodel functions or Deckhand MCP tools (aceengineer.com) that already cover part of the calculation.
"Gap" names what is missing.

### 2.1 Hydraulics: head loss, system curve, duty point, velocity

| | |
|---|---|
| UK | BS EN 805 (hydraulic design of supply systems); Water UK DCG Part D (rising-main velocities); BS EN 752 (sewer hydraulics) |
| US | AWWA M11, M23, M45, M55 (hydraulics chapters) |
| Inputs | Flow range; bore; length; roughness k_s or Hazen-Williams C; fittings K; static lift (min and max wet-well level); pump curve; velocity limits from the employer's specification |
| Outputs | Velocity, Reynolds number, friction factor, friction and minor head loss; system curve H(Q) for new and aged pipe; duty point (Q, H); velocity screen |
| Existing | **New:** `water_pipelines.rising_main` (Colebrook-White, Hazen-Williams, `SystemCurve`, `pump_duty_point`, `velocity_screen`). `common.hydraulics.swamee_jain_friction_factor`; `process_piping.line_sizing.evaluate_line` (Darcy line sizing with velocity limits) |
| Gap | Multiple pumps in parallel, variable-speed affinity laws, NPSH; roughness and C values for aged mains (left as inputs) |

Water UK DCG v2.3, D6.3(1), gives 0.75 to 1.8 m/s while pumping for the rising mains it covers; that is the UK sewerage criterion. Outside that scope a maximum near 3 m/s is a common general assumption (**assumed**; the employer's specification governs).
The module takes limits as inputs and sets no default.

### 2.2 Surge and water hammer

| | |
|---|---|
| UK | BS EN 805 (surge in maximum design pressure, MDP); Water UK DCG Part D |
| US | AWWA M11, M23, M45, M55 (surge allowances and cyclic surge for plastics) |
| Inputs | Length; bore; wall; pipe modulus and Poisson's ratio; axial support; liquid density and bulk modulus; velocity change; valve closure or pump run-down time; steady and allowable head at each point along the main; steady friction head |
| Outputs | Wave speed a (Korteweg); pipe period 2L/a; Joukowsky rise ΔH = aΔV/g; rapid or slow closure; maximum and minimum head; flag for full transient analysis |
| Existing | **New:** `water_pipelines.rising_main.surge_screen`, `korteweg_wave_speed`, `joukowsky_head_rise`. These call `subsea.hipps.pressure_surge.wave_speed` and `joukowsky_rise` (offshore HIPPS work). `subsea.hipps.pressure_surge.simulate_surge` is a frictionless single-reach method-of-characteristics solver |
| Gap | Friction, pump inertia and check-valve models, column separation, air valves and surge vessels in a transient solver |

The screen flags a full transient analysis when any check fails or cannot be made: a missing steady head, allowable head or friction head (pass 0 for frictionless); down-surge below the cavitation margin at the lowest steady head; up-surge above the allowable head at the point of least margin, with the steady and allowable heads given point by point along the profile (`head_profile`); friction head above 10% of the Joukowsky head; a slow-closure estimate above half the Joukowsky value; or a limit breached by the bounding head. The bound adds the steady friction head to the rise (line packing raises the head after a downstream closure and lowers it at the inlet after an upstream stop; the event direction is not an input, so both limits are checked). The rise in the bound is the full Joukowsky value for a slow closure whose effective time is not verified for the valve law. In the 3 km ductile-iron review cases (E 170 GPa, the default before issue #6182; dH = 125.640 m, friction 10 m, below the 10% trigger of 12.564 m), method-of-characteristics runs with friction reach 283.137 m against a 280 m limit (rapid closure, 150 m steady), −8.137 m against the −5 m limit (upstream stop, 125 m steady) and 280.646 m against 280 m (unverified 60 s two-stage closure, 150 m steady); the bounds 285.640 m, −10.640 m and 285.640 m flag all three. Reported maximum and minimum heads exclude friction. `closure_verified` accepts only `True` or `False`; any other value raises `TypeError`.
A pump trip on a rising main is normally a rapid event; the TU Delft lecture notes advise valve manipulations slower than about five pipe periods.

### 2.3 Buried-pipe structural design

| | |
|---|---|
| UK | BS EN 1295-1:2019 with BS 9295:2020+A1:2025 (UK method: rigid, semi-rigid and flexible pipes); WIS 4-08-02 (bedding and sidefill); WRc SRM (rehabilitation) |
| US | AWWA M11 and ASCE MOP 119 (steel); M23 (PVC); M45 (fibreglass); M55 (PE) |
| Inputs | Cover depth; trench width; soil unit weight; native and embedment soil modulus; groundwater level; traffic load model; pipe stiffness (SN or EI); wall; internal vacuum |
| Outputs | Earth and traffic load; rigid pipes: required crushing strength or bedding class; flexible pipes: ring deflection, wall strain, buckling resistance and factor of safety, flotation check |
| Existing | `subsea.pipeline.pipeline_pressure.api_elastic_collapse_pressure` (unsupported ring buckling, no soil support); `api_ovality_reduction_factor`; `structural.ovality`; Deckhand `pipe_collapse`, `ovality_collapse`; Deckhand `submerged_pipe_weight` and `stability_weight` (`subsea.on_bottom_stability.dnv_rp_f109`) for buoyancy of an empty main below the water table |
| Gap | Soil prism and trench loads, wheel-load distribution, modified Iowa deflection, soil-supported buckling (Luscher form), rigid-pipe bedding factors. No code found for any of these |

### 2.4 Pressure class and wall-thickness selection

| | |
|---|---|
| UK | BS EN 805 (design pressure DP, maximum design pressure MDP, system test pressure STP; component PFA, PMA, PEA); product standards BS EN 545, BS EN 12201, BS EN ISO 1452 (**assumed**) |
| US | AWWA M11 (steel hoop stress against working and transient allowables); M23 and M55 (pressure class, surge allowance, cyclic fatigue); M45 |
| Inputs | Steady and surge pressures from 2.1 and 2.2; test pressure; material strength (SMYS or MRS); design factor; temperature derating; corrosion allowance |
| Outputs | Required wall or SDR; selected pressure class (PN or AWWA class); utilisation for working, surge and test cases |
| Existing | `process_piping.b31_wall_thickness.compare_b31_wall_thickness` (B31.4 liquid pipeline hoop thickness); `process_piping.pressure.pressure_thickness`, `hydrotest_pressure`; `subsea.pipeline.pipeline_pressure.dnv_wall_thickness`; Deckhand `pipe_wall_thickness`, `pipe_burst` |
| Gap | EN 805 pressure terms, PE/PVC SDR and PN selection, cyclic surge derating for plastics |

### 2.5 Thrust restraint at bends, tees and blank ends

| | |
|---|---|
| UK | BS EN 805 (thrust from test pressure); Water UK DCG v2.3 Part E: [E5.7(1), PDF p. 131](https://www.water.org.uk/sites/default/files/2023-11/SSG%20Appendix%20C%20-%20Design%20and%20Construction%20Guidance%20v2-3_0.pdf#page=131) (thrust blocks at bends and branches in rising mains, except where self-anchoring joints are used) and [E7.2(1), PDF p. 135](https://www.water.org.uk/sites/default/files/2023-11/SSG%20Appendix%20C%20-%20Design%20and%20Construction%20Guidance%20v2-3_0.pdf#page=135) (anchorage of bends, branch outlets and ends before testing) |
| US | AWWA M11 (steel), M23, M45, M55; restrained-joint length method per AWWA M41 (**assumed**) |
| Inputs | Design or test pressure (usually STP governs); bore; bend angle; branch and reducer sizes; allowable soil bearing; soil friction and cover |
| Outputs | Thrust: blank end T = pA; bend T = 2pA sin(θ/2); tee T = pA_branch; reducer T = p(A1 − A2). Thrust-block bearing area or restrained length |
| Existing | `subsea.pipeline.thermal_expansion.free_thermal_expansion` and Deckhand `thermal_growth` (axial movement and end load); `geotechnical` bearing capacity for foundations |
| Gap | Thrust force and thrust-block sizing; restrained-joint length. No code found |

### 2.6 Air valves and washouts

| | |
|---|---|
| UK | BS EN 805 (location and provision); BS EN 1074-4 (air valves, **assumed**) |
| US | AWWA M11, M55; AWWA M51 Air Valves (**assumed**) |
| Inputs | Longitudinal profile (chainage, level); hydraulic gradient; filling and draining rates; burst-flow scenario |
| Outputs | Locations (high points, gradient changes, long uniform runs); air-release and vacuum-break sizes; washout sizes and drain times |
| Existing | None |
| Gap | Profile scan for high and low points against the hydraulic gradient; orifice sizing for air inflow and outflow |

### 2.7 Gravity sewers and storm overflows: basic sizing

| | |
|---|---|
| UK | BS EN 752; Water UK DCG (gravity sewers, self-cleansing); WRc SRM (hydraulic performance of existing sewers) |
| US | ASCE MOP 60 / WEF MOP FD-5, Gravity Sanitary Sewer Design and Construction (**assumed**; not in the requested list) |
| Inputs | Dry-weather and design flows; gradient; pipe size and k_s; overflow pass-forward setting; weir geometry; storage volume target |
| Outputs | Full-bore and part-full capacity and velocity (Colebrook-White); self-cleansing check; overflow weir head-discharge; pass-forward flow; storage volume |
| Existing | `solvers.openfoam.gravity_conduit` (tank-to-tank orifice flow, not open-channel); `water_pipelines.rising_main.colebrook_white_friction_factor` (full-bore) |
| Gap | Part-full circular-pipe geometry, weir equations, storage sizing, spill-count screening |

## 3. Module delivered in this change

`src/digitalmodel/water_pipelines/rising_main.py`, tests in `tests/water_pipelines/test_rising_main.py` (79 tests).

| Check | Public source | Value checked | Result |
|---|---|---|---|
| Korteweg wave speed, steel, 797 mm bore, 8 mm wall, E = 210 GPa, c_s = 1481 m/s | COMSOL 6.3 Application Library, "Water Hammer" verification model | a = 1037 m/s | 1037.2 m/s |
| Joukowsky Δp = ρ a u₀, Q₀ = 0.5 m³/s | Same | ρ × 1037 × 1.0022 | within 0.1% |
| Colebrook-White, fully rough limit, k/D = 0.01 | Colebrook (1939), J. ICE 11(4):133-156 | f = 0.037904 | within 1e-6 |
| Colebrook-White, smooth pipe, Re = 10⁶ | Prandtl smooth-pipe law | constant 0.8 vs 0.7993 | within 0.2% |
| Colebrook-White vs Swamee-Jain, Re 5e3 to 1e8, k/D 1e-6 to 1e-2 | Swamee & Jain (1976), J. Hydraulics Div. 102(5):657-664 | independent explicit form | worst 2.8% |
| Hazen-Williams, 1000 m, 0.20 m, 0.050 m³/s | [Autodesk Water blog, 18 Dec 2026](https://www.autodesk.com/blogs/water/2026/12/18/hazen-williams-equation-explained-hydraulic-modeling/) | 14.9 m (C = 120), 11.2 m (C = 140) | 14.87 m, 11.18 m |
| Hazen-Williams SI vs foot-second constant | [Hazen-Williams equation](https://en.wikipedia.org/wiki/Hazen%E2%80%93Williams_equation) | 10.67 (SI) vs 4.73 (ft, ft³/s) | within 0.5% |
| Wave-speed formula and pipe period | [TU Delft OCW CT5550 waterhammer lecture](https://ocw.tudelft.nl/wp-content/uploads/CT5550_Waterhammer.pdf) | c = 1/√(ρ(1/K + c₁D/(eE))), 2L/c | same form |

Material moduli in `MATERIALS` (steel 207 GPa, ductile iron 172 GPa, PVC-U 3.0 GPa, PE100 1.0 GPa short-term) are typical values marked **assumed**; use the manufacturer's value in design. The ductile-iron modulus and the PVC Poisson's ratio (0.45) follow Bentley HAMMER help Table 14-2 and Sydney Water D0002125 v1 Table 1.
The surge screen is a screen, not a design check: its friction allowance is a bound, not a model, and it has no column separation or pump model.

## 4. Continual improvement

- Replace each **assumed** edition with a publisher-confirmed one as projects cite them; record the check date in the table.
- Add a worked rising-main case from a public textbook (for example Chaudhry, *Applied Hydraulic Transients*) when a public excerpt with full inputs is found; the COMSOL case is steel only, so PE and PVC wave speeds lack a published numeric check.
- Measure engineer time per scheme during the pilot and revise the module order from the results.
- Port `surge_screen` and `pump_duty_point` to Deckhand MCP once the pilot confirms the inputs engineers use, and add them to `tests/contracts/mcp_ported_functions.yaml`.
