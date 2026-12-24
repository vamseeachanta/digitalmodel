# AIC-13 CFD problem catalogue: chip, package and server

Issue #5855, work package AIC-13 of the AI compute infrastructure research programme. Levels L0 (chip and package) and L1 (server and tray). Checked 22 December 2026. Sources: [aic-13-cfd-catalogue-chip-server.sources.yaml](aic-13-cfd-catalogue-chip-server.sources.yaml). Full catalogue rows: [aic-13-cfd-catalogue-chip-server.records.yaml](aic-13-cfd-catalogue-chip-server.records.yaml).

## Executive summary

Fourteen CFD problems at chip, package and server level are catalogued. Four map to cases in the CFD case matrix: HT-03, HT-05, HT-06 and HT-11. Ten are proposed as new cases, CS-01 to CS-10. Each row gives the physics, inputs, KPIs, solver, mesh, open validation data and effort.

1. **Single-phase liquid cooling is the problem to solve first.** Single-phase direct-to-chip cooling is reported to hold 55 % of the liquid-cooling market in 2026 [C17]. Schneider Electric reports that growth of two-phase immersion has halted since 3M's PFAS exit, which ended Novec production [C16][C17].
2. **The design point has moved.** Accelerators are reported at up to 1 400 W for the GB300 variant [C13]. The OCP test specification gives a typical test coolant of 45 °C ± 2 °C [C7]. A cold plate with a **case-to-inlet** resistance of 0.020 K/W (assumed: a rounded planning bound, since the OAI 1 kW vehicle measured below 0.020 K/W with PG25 and 0.015 to 0.016 K/W with water [C11]; not an exact measured maximum) then puts a 1 400 W case at 73 °C (computed: 45 + 1 400 × 0.020 = 73). If 0.020 K/W were a base-to-inlet resistance, 73 °C would be the cold-plate base and the interface drop to the case would come on top. The OAI guideline says the tested design is potentially able to keep 1 kW cases under 60 °C at 30 to 37 °C coolant [C11]; that statement is conditional, not a measured limit.
3. **Open measured data exist for most chip-level physics.** They cover micro-channels [C1], micro-pin fins [C23], flow boiling in micro-channels [C2], pool boiling of HFE-7100 [C18] and cold plates in immersion fluid [C6]. Spreading resistance has an analytical known answer, not measurements [C19]. No usable HBM conductivity source was found: the one located was withdrawn by its authors [C20]. The R1 search found no public curve for a production GPU cold plate; that is a search gap, not proof that none exists. For a tray, the OAI guideline gives one prototype result (17 psi QD to QD at 8 L/min, staged heater loading, flow uniformity inferred from case temperatures) [C11, section 6.3]; branch flows were not measured.
4. **Do these four new cases next:** CS-01 (package stack with a hot-spot power map), CS-03 (micro-pin fins), CS-07 (in-silicon manifold micro-channels) and CS-08 (the coolant network of a server tray). They need about 17.3 solver-hours on M3 in total (computed: 2.0 + 6.333 + 4.0 + 5.0 = 17.333). Each has open data, a known answer or, for CS-08, a prototype tray result.
5. **Defer the two-phase cases.** CS-05 (flow boiling) needs about 141 solver-hours on M3 for one grid triplet (computed: 3.5 M cells × 100 000 steps × 1.45 µs / 3 600 = 140.97). CS-06 (two-phase immersion) serves a segment whose growth has halted [C17]. The published OpenFOAM routes have limits: the standard OpenFOAM 8 Eulerian solver needed tuned closure parameters and the authors report that conventional-channel correlations do not carry to micro-channels [C24]; the VOF route uses the authors' own phase-change libraries on OpenFOAM v2106 [C25]. Cost and these model limits are the grounds for deferral.

The case ids CS-01 to CS-10 are proposals. This note does not edit the case matrix.

## Findings

### F1. Design envelope at chip and server level (L0, L1)

- The OCP OAI group put the air-cooling limit of an OAM module at 450 W, with some designs pushed to about 600 W. It took liquid cooling up to 700 W and planned for 1 000 W [C11].
- A 1 kW thermal test vehicle used a 30 mm × 30 mm foil heater, so 111 W/cm2 [C11].
- For a 1 000 W OAM, 70 to 80 % of the power, so 700 to 800 W, comes from the main chip. The guideline translates this to roughly 60 to 80 W/cm2 [C11, section 2.1]; it gives no die area, so that figure is quoted, not recomputed here.
- NVIDIA states up to 288 GB of HBM3e per Blackwell Ultra GPU in a liquid-cooled rack [C12]. A secondary source reports the GB300 variant at up to 1 400 W, up from 1 200 W [C13]; that figure is a report, not an NVIDIA specification.
- The OAI guideline gives a chassis flow of 4 to 16 L/min and 1.25 to 2.0 L/min per kW for a 7.5 to 12 K coolant rise. A 10 K rise, or 1.5 L/min per kW, is the typical target [C11]. As a check: 1 kW over 10 K takes 1.45 L/min of water and 1.51 L/min of PG25 (computed; cp 4 180 and 3 900 J/kg K, density 993 and 1 020 kg/m3, both assumed).
- The OAI guideline gives interface targets: cold-plate flatness under 0.1 mm, package warpage under 0.2 mm, TIM conductivity over 5 W/m K and mounting pressure over 40 psi [C11].
- Measured case-to-inlet resistance of one cold plate on the 1 kW vehicle was below 0.020 K/W with PG25, and 0.015 to 0.016 K/W with water at high flow [C11].

### F2. Facility water classes set the coolant temperature (L1)

- ASHRAE TC 9.9 renamed the facility water classes: W17, W27, W32, W40 (new), W45 and W+. All classes have a 2 °C lower limit [C9, PDF p. 8, printed p. 4].
- ASHRAE expects higher-power products to need W32 or even W27, so facility water goes colder as socket heat flux rises [C9].
- In one ASHRAE case study, W27 supports up to 500 W per CPU and 12 W per DIMM. At W45 the capacity falls to about that of air cooling [C9].
- ASHRAE also names chip-level supply classes S20 to S50 [C10]. Only one research solicitation was located, and its text was not read, so the S classes are "assumed" here.
- Preheat in a shared loop, from memory and other parts, sets the highest usable facility water temperature [C9]. This makes the server coolant network (CS-08) a CFD problem in its own right.

### F3. Metrics need one definition (L0, L1)

- The OCP Cold Plate Test Specification defines resistance as R = (Ts − Tl)/P. Ts is the cold-plate base or sink temperature and Tl is the fluid inlet temperature [C7].
- The test uses water or a stated fluid, typically at 45 °C ± 2 °C. Pressure drop is measured at least at six flows from 25 % to 150 % of rated flow, including 100 % of rated flow. It is reported as a curve fit whose coefficients A and B meet the product specification [C7, section 5.2, pp. 14-15]. The specification does not give the form of the fit; this catalogue uses dp = A Q + B Q² as its own choice.
- Martinez et al. show that cold-plate resistance is ambiguous when it is based on case temperature. Their proposed method treats the cold plate as a compact heat exchanger [C8].
- Junction-to-case resistance has its own standard, JESD51-14 (transient dual interface method) [C21].
- **Rule for every case below.** Report R_base-inlet as in [C7], R_case-inlet as in [C11], and R_junction-inlet. State which one a quoted temperature uses. Close the heat balance within 1 % [R1], or the tighter limit of the case where R2 sets one (HT-05: 0.5 %). Give the pressure-drop curve at six or more flows from 25 % to 150 % of rated flow, always including 100 %. A CFD result then lines up with a vendor test.

### F4. Existing cases: state and proposed solution

| Problem | Case | State | Proposed solution |
|---|---|---|---|
| P01 Micro-channel heat sink, water, copper | HT-03 | Run; limits not met on the fine grid: temperature rise up to +13.6 %, pressure drop +22.5 to +29.3 % [R2] | The reported pressure already includes the plenum contraction and expansion losses (at Re 890: (31 610.3 + 7 834.0) Pa / 30 500 Pa − 1 = 29.3 %, computed from the run results). If the plenums are meshed, they replace those loss terms rather than add to them [C1]. Check the thermocouple depth and the heat-loss correction in the paper before changing the solver |
| P02 GPU cold plate, 700 W | HT-05 | Coarse grid run; fine grid stopped at iteration 3 465 of 4 000 [R3] | Finish the grid study first. Then add 1 000 W and 1 400 W, at 30, 37 and 45 °C inlet, and report the three resistances (F3). Compare R_case-inlet with the 0.015 to 0.020 K/W measured on the 1 kW vehicle [C11]. The six added points cost about 15 M3 hours if every grid is repeated (computed: 6 × 2.5) |
| P03 Production-pitch cold plate with manifold | HT-06 | Not run [R2] | Run the OCP flow points (six or more flows, 25 to 150 % of rated, including 100 %) and fit A and B [C7]. Fit the porous model coefficients from the resolved run. Report the manifold flow split. Six flows cost about 34 M3 hours if both models repeat (computed: 6 × 5.667) |
| P04 Single-phase immersion: cold plate in dielectric fluid | HT-11 | Not run [R2] | Use the published set-up: EC-100, 40 °C inlet, 3 L/min, 400 W heater, TIM 8 W/m K, natural convection outside [C6]. Values come from figures only |

Table 1. Problems mapped to existing cases. The M3 hours in the records file are per operating point [R2].

### F5. Proposed new cases

| Id | Problem | Level | Solver | Validation | M3 hours (computed) | Priority |
|---|---|---|---|---|---:|---|
| CS-01 | Package stack: die with hot-spot power map, TIM1, lid, TIM2, cold-plate base | L0 | chtMultiRegionSimpleFoam, solids only; contact layers by thickness and conductivity [C22] | Known answer (analytical, not measured): spreading resistance of isoflux rectangles on two-layer channels [C19] | 2.0 | 1 |
| CS-02 | HBM stack beside the logic die: anisotropic conduction | L0 | As CS-01, anisotropic solid | None. Unvalidated pending a sound source; the one located was withdrawn [C20] | 1.4 | 2 |
| CS-03 | Micro-pin-fin array, single phase | L0, L1 | chtMultiRegionSimpleFoam, laminar | Kong et al. 2019: 31 to 131 rows, pin diameter 45 to 100 µm, spacing 74 to 298 µm, R245fa [C23] | 6.3 | 1 |
| CS-04 | Jet-impingement and split-flow cold plate | L1 | chtMultiRegionSimpleFoam, k-omega SST or laminar | Split-flow analysis (numerical, no measurement) [C15]; microjet thesis located but not read [C27] | 8.0 | 3 |
| CS-05 | Two-phase cold plate: flow boiling in micro-channels | L0, L1 | Custom VOF with phase change, or Eulerian two-fluid with wall partitioning [C24][C25] | Qu and Mudawar 2003: 21 channels of 231 × 713 µm, water, 135 to 402 kg/m2 s, inlet 30 and 60 °C, outlet 1.17 bar [C2] | 141 | Defer |
| CS-06 | Two-phase immersion: pool boiling on a chip lid | L1 | Not recommended in OpenFOAM now; screen with a correlation | HFE-7100 on copper with surface changes [C18] | Not estimated | Defer |
| CS-07 | In-silicon manifold micro-channels (embedded cooling) | L0 | chtMultiRegionSimpleFoam, periodic unit cell | Heat flux above 1.7 kW/cm2 with 0.57 W/cm2 of pumping power, abstract values [C5] | 4.0 | 1 |
| CS-08 | Server tray coolant network: cold plates in parallel and series, manifolds, quick disconnects | L1 | 1D network in Python, with simpleFoam for manifold and QD loss curves | Prototype only: OAI 4 × 2 loop, 17 psi QD to QD at 8 L/min, staged heater loading, uniformity inferred from case temperatures [C11, section 6.3]. No measured branch flows or production curves | 5.0 | 1 |
| CS-09 | Air side of a hybrid tray: DIMMs, VRMs, NICs and fans | L1 | chtMultiRegionSimpleFoam; fans as pressure jumps; OpenFOAM `cpuCabinet` tutorial as template [R1] | None open; ASHRAE case study gives 12 W per DIMM at W27 [C9] | 11.3 | 2 |
| CS-10 | Power step at the die: transient response | L0, L1 | chtMultiRegionFoam, transient, HT-05 medium grid | None yet. A steady fit cannot check a transient: it fixes R but not C. Needs independently specified R and C or a measured step trace. JESD51-14 measures junction-to-case resistance only [C21] | 20.0 | 2 |

Table 2. Proposed new cases. Hours use the case-matrix rates on M3: steady_cht 0.6, steady_simple 1.0, transient_interfoam 1.45 and transient_buoyant 4.5 µs per cell-iteration [R2]. Grids and iteration counts are in the records file. Hours are planning estimates, good to about a factor of two [R2]. Rows show one decimal; totals in this note are summed before rounding.

### F6. Two-phase and embedded cooling: claims and evidence

- **Microsoft (claim).** Lab tests of channels etched into the back of the chip removed heat "up to three times better than cold plates". The maximum silicon temperature rise in a GPU fell by 65 %. Both figures depend on workload and set-up [C3].
- **EPFL (published).** Co-designed manifold micro-channels in the same substrate extracted heat fluxes above 1.7 kW/cm2 with 0.57 W/cm2 of pumping power [C5]. The group's start-up is Corintis [C4].
- **Two-phase jet on the die (published).** R1233zd(E) impinging on the bare silicon of a V100 GPU, with no TIM, gave 0.056 °C/W junction to coolant. The conventional air-cooled cold plate it was compared with gave 0.1709 °C/W [C14].
- **Pool boiling (published).** HFE-7100 on copper: the heat-transfer coefficient rose with roughness from 0.480 to 7.564 µm. Nucleation holes did not always help: against a 0.480 µm bare surface, 1 mm holes at a pitch ratio of 2.5 gave the best coefficient, while 1 mm holes at 3.5 gave a worse one. Every tested enhancement lowered the critical heat flux [C18].
- **PFAS (evidence).** 3M said in December 2022 that it would stop making PFAS by the end of 2025 [C16][C26]. Schneider Electric says this, with PFAS rules, has halted the growth of two-phase immersion. Two-phase cold plates using Novec are also affected [C17]. This applies to fluorinated dielectric fluids, not to water-based boiling such as the CS-05 benchmark [C2].

## Engineering view

- **Thin layers decide the result.** At 1 kW, each 0.005 K/W of TIM or contact resistance adds 5 K (computed). That is a quarter of the 20 K budget between a 37 °C inlet and a 57 °C case [C11]. CS-01 should therefore model TIM1 and TIM2 as contact layers with stated thickness and conductivity [C22]. Their values should be varied across the OAI targets [C11].
- **Mesh needs.** Laminar channels need at least 10 cells across the smallest gap (assumed, from HT-03 practice [R2]). Interface layers are modelled as contact resistance, not as meshed regions. Hot-spot maps need cells no larger than a quarter of the hot-spot side (assumed).
- **Solver choice.** Steady chtMultiRegionSimpleFoam covers 10 of the 14 problems. The exceptions are CS-05 and CS-06 (phase change), CS-08 (network model with simpleFoam) and CS-10 (transient). Flow boiling in OpenFOAM is published with the authors' own phase-change libraries added to the built-in VOF method in v2106 [C25], and with the standard Eulerian two-fluid solver of OpenFOAM 8 after tuning its closure parameters, with micro-channel limits reported [C24]. Neither has been tested with v2606 for this programme.
- **Porous models.** HT-06 turns a resolved fin field into Darcy-Forchheimer coefficients. CS-03 and CS-07 should produce the same pair for their geometries. CS-08 then uses those coefficients to model whole trays.
- **Warpage is not a CFD problem.** It changes the bond line and so the TIM resistance [C11]. Take it as a CS-01 sensitivity case and leave the structural analysis out.

## Economic view

- **Cost of these runs.** The four priority-1 new cases need about 17.3 M3 hours (computed: 2.0 + 6.333 + 4.0 + 5.0 = 17.333). That is 11.6 % of the about 150 hours in the first ten runs [R1] (computed: 17.333 / 149.6). Priority 2 adds 32.8 hours (computed: (43 + 340 + 600) / 30 = 32.767, the CS-02, CS-09 and CS-10 hours). Extending existing cases costs more: six HT-06 flows about 34 hours and six HT-05 power and inlet points about 15 hours (Table 1).
- **Value of a validated resistance.** Each 0.005 K/W cut at 1 400 W gives 7 K more margin (computed: 1 400 × 0.005). With unchanged loop offsets that allows facility water up to 39 °C instead of 32 °C, which does not reach the next class: ASHRAE names classes by their upper supply temperature, so W32 to W40 needs 8 K, or a cut of 0.0057 K/W at 1 400 W (computed: 8 / 1 400 = 0.005714286; use the exact quotient in any threshold check, since 0.0057 gives 7.98 K) [C9, PDF p. 8]. Any chiller saving depends on site climate and is not estimated here.
- **Two-phase is a poor investment now.** CS-05 needs 141 hours, and its OpenFOAM routes need either tuned closures with reported micro-channel limits [C24] or added phase-change libraries [C25]. Single-phase direct-to-chip holds the largest market share [C17]. The PFAS constraint bears on dielectric two-phase products, not on the water benchmark itself [C2].
- **No paid licence is needed.** The CFD cases run in OpenFOAM, which is free under the GPL, in line with the programme decision [R1]. CS-08 adds a Python network and CS-06 is correlation-only.

## Open questions

1. Does the OCP specification define Ts as the base of the cold plate or the case of the vehicle? It names both in one paragraph [C7]. The answer sets which resistance to quote.
2. Can the van Erp supplementary data give a geometry and measured points for CS-07? Only the abstract was read [C5].
3. Is a public vendor curve available for a GB200 or GB300 cold plate? None was found [R1].
4. Do the jet-array data in the MIT thesis [C27] give tabulated points for CS-04?
5. Which non-PFAS fluids are now used in two-phase cold plates, and are boiling data for them public?
6. Is there a published, non-withdrawn measurement of HBM stack conductivity for CS-02?

## Continual improvement

- **Check next:** HT-05 fine grid; the OCP Ts definition; the van Erp supplementary data; the MIT jet thesis; the ASHRAE S-class values; a peer-reviewed HBM conductivity source to replace the withdrawn one; a measured junction step trace for CS-10.
- **What would change the conclusions:**
  - A public production cold-plate curve would make HT-06 a validation, not a comparison of two models.
  - Non-PFAS two-phase fluids with open boiling data would bring CS-05 forward.
  - A proven OpenFOAM v2612 `multiphysicsFoam` [R1] could replace the multi-region set-up for CS-01 to CS-03.
  - Recheck HT-03 after explicitly modelled plenums replace the analytical loss terms. If it still fails, CS-03 and CS-07 would need the same review before any of them is run.
