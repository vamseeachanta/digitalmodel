# AIC-13 CFD problem catalogue: chip, package and server

Issue #5855, work package AIC-13 of the AI compute infrastructure research programme. Levels L0 (chip and package) and L1 (server and tray). Checked 22 December 2026. Sources: [aic-13-cfd-catalogue-chip-server.sources.yaml](aic-13-cfd-catalogue-chip-server.sources.yaml). Full catalogue rows: [aic-13-cfd-catalogue-chip-server.records.yaml](aic-13-cfd-catalogue-chip-server.records.yaml).

## Executive summary

Fourteen CFD problems at chip, package and server level are catalogued. Four map to cases in the CFD case matrix: HT-03, HT-05, HT-06 and HT-11. Ten are proposed as new cases, CS-01 to CS-10. Each row gives the physics, inputs, KPIs, solver, mesh, open validation data and effort.

1. **Single-phase liquid cooling is the problem to solve first.** Single-phase direct-to-chip cooling is reported to hold 55 % of the liquid-cooling market in 2026 [C17]. Two-phase immersion growth has stalled since 3M stopped making Novec fluids [C16][C17].
2. **The design point has moved.** Accelerators are reported at up to 1 400 W for the GB300 variant [C13]. The OCP test specification sets the coolant at 45 °C ± 2 °C [C7]. A cold plate at 0.020 K/W then puts a 1 400 W case at 73 °C (computed: 45 + 1 400 × 0.020). That is above the 60 °C case temperature that the OCP OAI guideline gives for 1 kW at 30 to 37 °C coolant [C11].
3. **Open measured data exist for most chip-level physics.** They cover micro-channels [C1], micro-pin fins [C23], flow boiling in micro-channels [C2], pool boiling of HFE-7100 [C18], cold plates in immersion fluid [C6], HBM layer conductivity [C20] and spreading resistance [C19]. None exists for a production GPU cold plate or a full server tray [R1].
4. **Do these four new cases next:** CS-01 (package stack with a hot-spot power map), CS-03 (micro-pin fins), CS-07 (in-silicon manifold micro-channels) and CS-08 (the coolant network of a server tray). They need about 17 solver-hours on M3 in total (computed in Table 2). Each has open data or a known answer.
5. **Defer the two-phase cases.** CS-05 (flow boiling) needs about 141 solver-hours on M3 for one grid triplet (computed). CS-06 (two-phase immersion) has a shrinking market [C17]. Both need phase-change solvers whose OpenFOAM validation is published only for customised solvers [C24][C25].

The case ids CS-01 to CS-10 are proposals. This note does not edit the case matrix.

## Findings

### F1. Design envelope at chip and server level (L0, L1)

- The OCP OAI group put the air-cooling limit of an OAM module at 450 W, with some designs pushed to about 600 W. It took liquid cooling up to 700 W and planned for 1 000 W [C11].
- A 1 kW thermal test vehicle used a 30 mm × 30 mm foil heater, so 111 W/cm2 [C11].
- For a 1 000 W OAM, 70 to 80 % of the power comes from the main chip. That gives roughly 60 to 80 W/cm2 [C11].
- NVIDIA states up to 288 GB of HBM3e per Blackwell Ultra GPU in a liquid-cooled rack [C12]. A secondary source reports the GB300 variant at up to 1 400 W, up from 1 200 W [C13]; that figure is a report, not an NVIDIA specification.
- The OAI guideline gives a chassis flow of 4 to 16 L/min and 1.25 to 2.0 L/min per kW for a 7.5 to 12 K coolant rise. A 10 K rise, or 1.5 L/min per kW, is the typical target [C11]. As a check: 1 kW over 10 K takes 1.45 L/min of water and 1.51 L/min of PG25 (computed; cp 4 180 and 3 900 J/kg K, density 993 and 1 020 kg/m3, both assumed).
- The OAI guideline gives interface targets: cold-plate flatness under 0.1 mm, package warpage under 0.2 mm, TIM conductivity over 5 W/m K and mounting pressure over 40 psi [C11].
- Measured case-to-inlet resistance of one cold plate on the 1 kW vehicle was below 0.020 K/W with PG25, and 0.015 to 0.016 K/W with water at high flow [C11].

### F2. Facility water classes set the coolant temperature (L1)

- ASHRAE TC 9.9 renamed the facility water classes: W17, W27, W32, W40 (new), W45 and W+. All classes have a 2 °C lower limit [C9].
- ASHRAE expects higher-power products to need W32 or even W27, so facility water goes colder as socket heat flux rises [C9].
- In one ASHRAE case study, W27 supports up to 500 W per CPU and 12 W per DIMM. At W45 the capacity falls to about that of air cooling [C9].
- ASHRAE also names chip-level supply classes S20 to S50 [C10]. Only one research solicitation was located, and its text was not read, so the S classes are "assumed" here.
- Preheat in a shared loop, from memory and other parts, sets the highest usable facility water temperature [C9]. This makes the server coolant network (CS-08) a CFD problem in its own right.

### F3. Metrics need one definition (L0, L1)

- The OCP Cold Plate Test Specification defines resistance as R = (Ts − Tl)/P. Ts is the cold-plate base or sink temperature and Tl is the fluid inlet temperature [C7].
- The test uses water or a stated fluid at 45 °C ± 2 °C. Pressure drop is measured at no fewer than six flows from 25 % to 150 % of rated flow. It is reported as a curve fit with coefficients A and B [C7].
- Martinez et al. show that cold-plate resistance is ambiguous when it is based on case temperature. Their proposed method treats the cold plate as a compact heat exchanger [C8].
- Junction-to-case resistance has its own standard, JESD51-14 (transient dual interface method) [C21].
- **Rule for every case below.** Report R_base-inlet as in [C7], R_case-inlet as in [C11], and R_junction-inlet. Give the pressure-drop curve at the OCP flow points. A CFD result then lines up with a vendor test.

### F4. Existing cases: state and proposed solution

| Problem | Case | State | Proposed solution |
|---|---|---|---|
| P01 Micro-channel heat sink, water, copper | HT-03 | Run; limits not met: temperature rise up to +14 %, pressure drop +23 to +29 % [R2] | Model the inlet and outlet plenums, or use the paper's contraction and expansion losses with stated coefficients [C1]. Check the thermocouple depth and the heat-loss correction in the paper before changing the solver |
| P02 GPU cold plate, 700 W | HT-05 | Coarse grid run; fine grid stopped at iteration 3 465 of 4 000 [R3] | Finish the grid study first. Then add 1 000 W and 1 400 W, at 30, 37 and 45 °C inlet, and report the three resistances (F3). Compare R_case-inlet with the 0.015 to 0.020 K/W measured on the 1 kW vehicle [C11] |
| P03 Production-pitch cold plate with manifold | HT-06 | Not run [R2] | Run the OCP flow points (six flows, 25 to 150 % of rated) and fit A and B [C7]. Fit the porous model coefficients from the resolved run. Report the manifold flow split |
| P04 Single-phase immersion: cold plate in dielectric fluid | HT-11 | Not run [R2] | Use the published set-up: EC-100, 40 °C inlet, 3 L/min, 400 W heater, TIM 8 W/m K, natural convection outside [C6]. Values come from figures only |

Table 1. Problems mapped to existing cases.

### F5. Proposed new cases

| Id | Problem | Level | Solver | Validation | M3 hours (computed) | Priority |
|---|---|---|---|---|---:|---|
| CS-01 | Package stack: die with hot-spot power map, TIM1, lid, TIM2, cold-plate base | L0 | chtMultiRegionSimpleFoam, solids only; contact layers by thickness and conductivity [C22] | Known answer: spreading resistance of isoflux rectangles on two-layer channels [C19] | 2.0 | 1 |
| CS-02 | HBM stack beside the logic die: anisotropic conduction | L0 | As CS-01, anisotropic solid | Measured effective conductivity: 100 W/m K in-plane, 7 W/m K through-plane [C20] | 1.4 | 2 |
| CS-03 | Micro-pin-fin array, single phase | L0, L1 | chtMultiRegionSimpleFoam, laminar | Kong et al. 2019: 31 to 131 rows, pin diameter 45 to 100 µm, spacing 74 to 298 µm, R245fa [C23] | 6.3 | 1 |
| CS-04 | Jet-impingement and split-flow cold plate | L1 | chtMultiRegionSimpleFoam, k-omega SST or laminar | Split-flow analysis (numerical, no measurement) [C15]; microjet thesis located but not read [C27] | 8.0 | 3 |
| CS-05 | Two-phase cold plate: flow boiling in micro-channels | L0, L1 | Custom VOF with phase change, or Eulerian two-fluid with wall partitioning [C24][C25] | Qu and Mudawar 2003: 21 channels of 231 × 713 µm, water, 135 to 402 kg/m2 s, inlet 30 and 60 °C, outlet 1.17 bar [C2] | 141 | Defer |
| CS-06 | Two-phase immersion: pool boiling on a chip lid | L1 | Not recommended in OpenFOAM now; screen with a correlation | HFE-7100 on copper with surface changes [C18] | Not estimated | Defer |
| CS-07 | In-silicon manifold micro-channels (embedded cooling) | L0 | chtMultiRegionSimpleFoam, periodic unit cell | Heat flux above 1.7 kW/cm2 with 0.57 W/cm2 of pumping power, abstract values [C5] | 4.0 | 1 |
| CS-08 | Server tray coolant network: cold plates in parallel and series, manifolds, quick disconnects | L1 | 1D network in Python, with simpleFoam for manifold and QD loss curves | OAI 4 × 2 loop on 1 kW vehicles, with flow maldistribution noted (figures only) [C11] | 5.0 | 1 |
| CS-09 | Air side of a hybrid tray: DIMMs, VRMs, NICs and fans | L1 | chtMultiRegionSimpleFoam; fans as pressure jumps; OpenFOAM `cpuCabinet` tutorial as template [R1] | None open; ASHRAE case study gives 12 W per DIMM at W27 [C9] | 11.3 | 2 |
| CS-10 | Power step at the die: transient response | L0, L1 | chtMultiRegionFoam, transient, HT-05 medium grid | Known answer: RC network fitted to the steady case; JESD51-14 shows the method [C21] | 20.0 | 2 |

Table 2. Proposed new cases. Hours use the case-matrix rates on M3: steady_cht 0.6, steady_simple 1.0, transient_interfoam 1.45 and transient_buoyant 4.5 µs per cell-iteration [R2]. Grids and iteration counts are in the records file. Hours are planning estimates, good to about a factor of two [R2].

### F6. Two-phase and embedded cooling: claims and evidence

- **Microsoft (claim).** Lab tests of channels etched into the back of the chip removed heat "up to three times better than cold plates". The maximum silicon temperature rise in a GPU fell by 65 %. Both figures depend on workload and set-up [C3].
- **EPFL (published).** Co-designed manifold micro-channels in the same substrate extracted heat fluxes above 1.7 kW/cm2 with 0.57 W/cm2 of pumping power [C5]. The group's start-up is Corintis [C4].
- **Two-phase jet on the die (published).** R1233zd(E) impinging on the bare silicon of a V100 GPU, with no TIM, gave 0.056 °C/W junction to coolant. The conventional air-cooled cold plate it was compared with gave 0.1709 °C/W [C14].
- **Pool boiling (published).** HFE-7100 on copper: rougher surfaces and nucleation sites raised the heat-transfer coefficient, but every surface change lowered the critical heat flux [C18].
- **PFAS (evidence).** 3M said in December 2022 that it would stop making PFAS by the end of 2025 [C16]. The 3M release itself was located but not read [C26]. Schneider Electric says this, with PFAS rules, has halted the growth of two-phase immersion. Two-phase cold plates using Novec are also affected [C17].

## Engineering view

- **Thin layers decide the result.** At 1 kW, each 0.005 K/W of TIM or contact resistance adds 5 K (computed). That is a quarter of the 20 K budget between a 37 °C inlet and a 57 °C case [C11]. CS-01 should therefore model TIM1 and TIM2 as contact layers with stated thickness and conductivity [C22]. Their values should be varied across the OAI targets [C11].
- **Mesh needs.** Laminar channels need at least 10 cells across the smallest gap (assumed, from HT-03 practice [R2]). Interface layers are modelled as contact resistance, not as meshed regions. Hot-spot maps need cells no larger than a quarter of the hot-spot side (assumed).
- **Solver choice.** Steady chtMultiRegionSimpleFoam covers 10 of the 14 problems. The exceptions are CS-05 and CS-06 (phase change), CS-08 (network model with simpleFoam) and CS-10 (transient). Phase change in OpenFOAM is published with customised VOF solvers [C25] and with the Eulerian two-fluid model in OpenFOAM 8 [C24]. Neither is a ready v2606 solver for this programme.
- **Porous models.** HT-06 turns a resolved fin field into Darcy-Forchheimer coefficients. CS-03 and CS-07 should produce the same pair for their geometries. CS-08 then uses those coefficients to model whole trays.
- **Warpage is not a CFD problem.** It changes the bond line and so the TIM resistance [C11]. Take it as a CS-01 sensitivity case and leave the structural analysis out.

## Economic view

- **Cost of these runs.** The four priority-1 new cases need about 17 M3 hours (computed: 2.0 + 6.3 + 4.0 + 5.0). That is roughly a tenth of the 150 hours in the first ten runs [R1]. Priority 2 adds 32.7 hours (computed: 1.4 + 11.3 + 20.0).
- **Value of a validated resistance.** Each 0.005 K/W cut at 1 400 W gives 7 K more margin (computed). That margin can raise the coolant temperature by one ASHRAE step, for example from W32 to W40 [C9]. More hours without chillers then follow.
- **Two-phase is a poor investment now.** CS-05 needs 141 hours and a custom solver. Its fluids face PFAS limits [C17], and single-phase direct-to-chip holds the largest market share [C17].
- **No licence is needed.** All proposed cases run in OpenFOAM, in line with the programme decision [R1].

## Open questions

1. Does the OCP specification define Ts as the base of the cold plate or the case of the vehicle? It names both in one paragraph [C7]. The answer sets which resistance to quote.
2. Can the van Erp supplementary data give a geometry and measured points for CS-07? Only the abstract was read [C5].
3. Is a public vendor curve available for a GB200 or GB300 cold plate? None was found [R1].
4. Do the jet-array data in the MIT thesis [C27] give tabulated points for CS-04?
5. Which non-PFAS fluids are now used in two-phase cold plates, and are boiling data for them public?

## Continual improvement

- **Check next:** HT-05 fine grid; the OCP Ts definition; the van Erp supplementary data; the MIT jet thesis; the ASHRAE S-class values.
- **What would change the conclusions:**
  - A public production cold-plate curve would make HT-06 a validation, not a comparison of two models.
  - Non-PFAS two-phase fluids with open boiling data would bring CS-05 forward.
  - A proven OpenFOAM v2612 `multiphysicsFoam` [R1] could replace the multi-region set-up for CS-01 to CS-03.
  - If HT-03 still fails after the plenum losses are added, CS-03 and CS-07 would need the same review before any of them is run.
