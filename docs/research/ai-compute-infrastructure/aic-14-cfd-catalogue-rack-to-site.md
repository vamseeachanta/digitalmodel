# AIC-14 CFD problem catalogue: rack, hall, enclosure, switchboard and site

Issue: #5855, work package AIC-14. Checked 22 December 2026. Sources: [aic-14-cfd-catalogue-rack-to-site.sources.yaml](aic-14-cfd-catalogue-rack-to-site.sources.yaml). Catalogue rows: [aic-14-cfd-catalogue-rack-to-site.records.yaml](aic-14-cfd-catalogue-rack-to-site.records.yaml). Case matrix: [cfd-programme-2026-12-cases.yaml](../../domains/cfd/cfd-programme-2026-12-cases.yaml).

## Executive summary

Ten problem areas from the rack to the site were catalogued: containment and rear-door heat exchangers, halls, CDU loop transients, switchboard heating, outdoor recirculation, seawater outfall plumes, the underwater pod, HVAC in a floating module, space radiator view factors and battery rooms. Seven of them map onto at least one existing case (HT-05 to HT-10, HT-13, HT-14, FS-05, WL-01, or the AIC-15 case SW-01); outfall plumes, space radiators and battery rooms have none. Eleven new cases are proposed, each with a proposed solution, solver, grid, run-hour estimate and pass rule. They use new prefixes (DC, CL, SW-02, EN, SS, FL, SP, BT) so that they cannot clash with the HT numbers that AIC-13 may propose in parallel. The yaml is not edited.

Counting rule: a case counts as having measured data when its pass rule scores the model against open measured values, whether the data are partial (figures only, or a qualitative trend) or reused from another case. By that rule seven of the eleven cases have measured data, from six data sets: DC-01 (field temperatures, figures only, a qualitative load-placement trend) [S1]; DC-03 and CL-01 (the same hybrid-cooled CRAH failure test, with time to the 85 °C case limit) [S2]; SW-02 (a switchboard heating test of about 2 h, air and disconnector-contact temperatures in a figure, no busbar sensor) [S3]; EN-01 (a 1:120 wind-tunnel study of hot-air recirculation at air-cooled condensers, figures) [S4]; EN-02 (four laboratory PIV-LIF buoyant-jet tests V1 to V4) [S35]; and BT-01 (a CC BY 4.0 data set of battery-gas dispersion and deflagration in a 6.1 m × 6.1 m × 3.1 m enclosure) [S15]. The other four have none: DC-02, SS-01 and FL-01, and SP-01, which is verification only: flat-plate radiator arithmetic with stated optical properties [S12] and analytic view factors [S30], no measurement. The highest rack density with open measured data is the [S2] three-rack test at 43 kW a rack on average; no open measured data were found for a 120 kW-a-rack hall, a CDU pump trip, an underwater pod interior or a module in motion. Those cases stay at "screening" status and rest on heat balances, grid studies and known-answer checks.

The cheapest first steps are SP-01 (radiator view factors, under one solver-hour) and CL-01 (a one-dimensional CDU loop model checked against the energy balance in [S2]). BT-01 (dispersion only, against [S15], 30 h on M3, eighth of eleven by M3 time) is the first measured-data case outside the rack and hall. The most expensive listed schedule is EN-02, the transient outfall plume, at about 88 solver-hours on M3 (estimate).

## 1. Scope and method

- Problems are tagged with the scale levels of PROGRAM.md rule 5: L2 rack, L3 row and pod, L4 hall and building, L5 campus, L6 alternative site.
- Run hours use the rates of the case matrix (`rates_microseconds_per_cell_iteration`) and the formula `cells in millions × iterations × rate in µs per cell-iteration / 3600` (equivalently raw cells divided by 3.6 × 10⁹). They are planning estimates, good to about a factor of two, as in the matrix.
- "Open validation data" means data that can be read without purchase. Data read only from figures are marked as such.
- Effort is person-days for geometry, set-up, runs and report, as an estimate.
- Computed numbers show their inputs. A vendor or company figure is labelled as a claim.

## 2. Map from problems to cases

| # | Problem | Level | Existing case | New case proposed | Open validation data |
|---:|---|---|---|---|---|
| 1 | Containment and rear-door heat exchangers (RDHx) | L2-L3 | HT-08 (containment, 2 kW) | DC-01 RDHx hall | Busby et al. field data, figures only [S1]; Kuzay set [S16] |
| 2 | Halls, air and liquid mixed | L3-L4 | HT-07, HT-09, HT-10 | DC-02 contained high-density pod; DC-03 CRAH partial failure, transient | DC-03: values in text of [S2]; DC-02: none |
| 3 | CDU loop transients | L2-L3 | HT-05, HT-06 supply the cold-plate resistance | CL-01 CDU loop network with pump and cooler trips | Energy balance and temperatures in [S2] |
| 4 | Switchboard Joule heating, natural convection, radiation | L3-L4 | SW-01 (AIC-15) | SW-02 full switchboard section | Geometry and test in [S3]; measured values in figures only |
| 5 | Recirculation at outdoor heat rejection | L5 | WL-01 (wind profile) | EN-01 heat-rejection yard in wind | Wind-tunnel recirculation [S4] |
| 6 | Seawater outfall plume | L5-L6 | none | EN-02 warm-water outfall | Laboratory PIV-LIF buoyant jets, four tests [S35]; OpenFOAM jet model [S24]; limits from [S6] |
| 7 | Underwater pod | L6 | HT-13, HT-14 | SS-01 pod interior with rack-back seawater coolers | None for the interior; size and power [S8] |
| 8 | HVAC in a floating module | L6 | HT-09 (room model), FS-05 (prescribed motion) | FL-01 module in roll and pitch | None found |
| 9 | View factors for space radiators | L6 | none | SP-01 radiator panel and view factors | Analytic factors [S30]; flat-plate balance [S12] |
| 10 | Battery rooms | L4 | none | BT-01 off-gas and hydrogen dispersion | FSRI/UL dispersion tests, CC BY 4.0 [S15] |

Table 1. Problems, scale levels and the case each maps to. SW-01 is the id that PROGRAM.md assigns to AIC-15; AIC-14 does not use it.

## 3. Findings by problem

### 3.1 Containment and rear-door heat exchangers (L2, L3)

- A published CFD study of a hall with 77 racks with active RDHx and three uncooled racks did not model the coil or the door fans. It imposed a back-of-rack temperature derived from measurements through a line-of-best-fit (see below), and a fan velocity, on five sections per rack [S1].
- Its average temperature error at the monitoring points was 1.83 % in one scenario, 3.00 % in another and 1.43 % in a third. The largest single deviation was 7.59 %, at the point nearest the uncooled racks [S1].
- The computed cooled back-of-rack temperature lay between 24.98 and 25.68 °C for every server case [S1]. The uncooled racks, not the cooled ones, set the error.
- The model did not predict the cooled exhaust. Each rack's back-of-rack temperature was the middle-of-rack temperature minus a difference taken from a line of best fit to measured ColdLogik data, applied as one temperature across all five fan sections (section 2.2) [S1]. Agreement at the cooled racks therefore does not test an RDHx model.
- The load-placement finding is separate from the uncooled racks. The conclusion (p. 29) states that clusters of three or more higher-loaded racks have a greater influence on the opposing front-of-rack temperatures than an isolated higher-loaded rack, whose exhaust diffuses more [S1]. Scenario B has no operated uncooled racks (Table 5) and shows the same effect (racks C1-C7 raise front-of-rack temperature at D2-D7) [S1]. Table 3 of [S1] lists server heatsink loading temperatures, not rack groupings.
- The measurements are in figures only; no data licence was found [S1].
- HT-08 (Kuzay et al.) already covers containment at about 2 kW. Its data set holds OpenFOAM 8 cases, the measured temperatures and a fictitious 15.5 kW working scenario, under CC BY 4.0 [S16].

**DC-01 RDHx hall: proposed solution.** buoyantSimpleFoam, k-epsilon (the room model chosen in HT-07). Racks are black boxes with flow and heat. Each RDHx is a porous zone with a Darcy-Forchheimer coefficient set from the door's published pressure curve, plus an effectiveness-based heat sink fed by the water-side inlet temperature and flow. Fans are a pressure jump. Grids 2 / 4 / 8 million cells, 6 000 iterations: about 28 h on M3 (computed from the steady_buoyant rate 1.2). Pass: heat balance within 1 %; rack exhaust within 1 K of an effectiveness-NTU hand calculation per door; load-placement effect of [S1] reproduced with the cooling status of every rack held fixed and no operated uncooled racks (as scenario B): a cluster of three high-load racks raises the opposing front-of-rack temperature more than one isolated high-load rack, with the same total load. The rack exhaust is predicted by the porous door model, not imposed from a fit as in [S1]. Status stays "screening" until a door with an open pressure and capacity curve is found.

### 3.2 Halls (L3, L4)

- A GB200 NVL72 rack is quoted at 120 kW [S18]. A vendor states CDUs of 2 MW at a 5 °C approach (claim) [S18].
- A consultancy cites AI racks of 25 kW and more, peaking near 75 kW [S5].
- A published hybrid test loaded three racks with 129 kW in total, 43 kW a rack (computed: 129 / 3), cooled by two liquid-to-air (L2A) in-row CDUs rated 63 kW each with a maximum flow of 90 L/min, on PG-25 [S2]. The L2A CDUs reject the liquid heat into the room air through their own fans and coil; the CRAHs then remove it [S2]. The room is in a data centre of 215.75 m² and 4.37 m height with two CRAHs of 7.79 and 8.165 m³/s maximum flow (Table 1) [S2].
- The CRAH supply set point was 20 °C and both CRAHs ran at full speed; coolant flow was about 8 L/min per loop [S2]. When one CRAH failed, the cold-aisle air readings in front of the CDUs rose from about 21 °C to 33 °C (the paper also states a 12 °C difference between the maximum and minimum readings), the CDU supply fluid from about 40 °C to 45.2 °C, CDU capacity fell by 4.8 kW (8 %), and the heater case temperature rose from about 80 °C to the 85 °C threshold in 15 minutes [S2].
- Table 3 of [S2] gives 41.35 kW picked up by the liquid in one rack with both CRAHs on (computed: 8.05 + 8.2 + 8.4 + 8.3 + 8.4). If the three racks are alike, the liquid carries 124.05 kW and about 5 kW goes directly to air (computed: 129 - 3 × 41.35 = 4.95 kW; equal racks assumed).
- HT-09 (Wibron et al.) is a 5.084 m × 6.484 m × 3.150 m module with ten racks and four coolers [S17]. That study found k-epsilon misses low-velocity regions and recommended a Reynolds-stress model [S17]; HT-07 in this repository chose standard k-epsilon on the Annex 20 room. The two do not agree, so HT-09 must run both.
- The Rack Cooling Index (RCI, high and low) and Return Temperature Index (RTI) are the usual hall metrics; RCI is a registered trademark of ANCIS [S20]. The recommended inlet band of 18 to 27 °C is taken from secondary sources only and is marked assumed.

**DC-02 contained high-density pod: proposed solution.** Extend HT-10 to a contained pod of 120 kW racks with a stated liquid share. The liquid fraction is removed from the rack heat before it enters the air (a sink term set by HT-06 or by a vendor share). Grids 1.0 / 2.5 / 6.0 million cells, 6 000 iterations: about 19 h on M3 (computed). Pass: heat balance within 1 %; grid uncertainty on rack inlet rise at most 10 %; RCI and RTI reported at liquid shares of 70, 80 and 90 %. Screening status: no measured hall at this density was found.

**DC-03 CRAH partial failure, transient: proposed solution.** buoyantPimpleFoam on the room of [S2]: three racks, two in-row L2A CDUs, two CRAHs, one switched off at t = 0. Heat signs: each rack adds its direct-to-air share to the room; the liquid share leaves the rack and each CDU adds the same heat back to the air at its coil, an equal and opposite pair of liquid and air terms. The room air therefore receives the full 129 kW (for example 4.95 kW direct + 2 × 62.025 kW through the CDUs at the Table 3 split). The 129 kW into the air is the initial steady balance; during the warm-up after the CRAH failure the heat reaching the air is 129 kW minus the rate of energy storage in the heaters and the liquid, and only the CRAHs remove heat from the room. The CDU coil is coupled to a one-dimensional liquid loop (as CL-01) with a lumped thermal mass for the TTV heaters, so the supply fluid and case temperatures are predicted, not imposed. The CRAHs are boundaries at their 20 °C set point and stated flow only; the cold-aisle air temperature is a result. About 1.5 million cells and 7 200 steps of 0.25 s (30 minutes simulated): about 14 h on M3 (computed). Pass, scored only on independently predicted outputs: cold-aisle air rise at the sensor grid within 2 K of the measured 12 K (21 to 33 °C); CDU supply fluid rise within 1 K of the measured 5.2 K (40 to 45.2 °C); time to the 85 °C case limit within 20 % of 15 minutes (12 to 18 min) [S2]. The tolerances are proposals. The geometry must be read from the paper's figures; this is the main uncertainty.

### 3.3 CDU loop transients (L2, L3)

- [S2] gives, per thermal test vehicle (TTV), the inlet and outlet temperatures and flows. At 7.9 to 8.25 L/min and a 15.0 to 15.3 K rise, each TTV took 8.05 to 8.4 kW with both CRAHs on [S2].
- Check (computed): 8 L/min × 1 020 kg/m³ × 3 900 J/(kg K) × 15.2 K = 8.06 kW. The PG-25 density and specific heat are assumed property values, not taken from [S2]. The table closes on itself. This check multiplies measured flow by measured rise, so it verifies the input table, not a model.
- A vendor paper states that chip temperatures rise within seconds of a CDU pump stop and that a drive trip can extend the outage beyond the electrical event (claim, search summary only) [S26].
- No public test of a CDU pump trip with chip temperature against time was found.

**CL-01 CDU loop network: proposed solution.** This is not a three-dimensional CFD problem. Model the secondary loop as a one-dimensional network: pumps with a coast-down curve, cold plates as lumped thermal masses with the resistance from HT-05 or HT-06, the CDU exchanger by effectiveness-NTU, pipes as transport delays. Write it in Python in the repository, or in OpenModelica (GPL / OSMC licence, check before use). Run seconds to minutes on any machine. Checks, labelled for what they test: (a) table verification, not validation: each of the ten [S2] TTV rows closes within 2 % using its own measured flow and temperature rise (with the assumed properties, the rows close within 1.2 %, computed); (b) transient rise check: the CRAH failure step of [S2] reproduces the 5.2 K supply rise (40 to 45.2 °C) within 1 K. Neither check tests an absolute temperature: shifting every model supply temperature by 10 K (40 → 45.2 °C to 50 → 55.2 °C) leaves both unchanged. CL-01 is therefore not a validated steady model. It becomes one only if it predicts an absolute steady supply temperature against a measurement not used to set the CDU coil UA; [S2] reports one steady state (both CRAHs on, about 40 °C), which would be used to set the UA, so no held-out steady value is available. Then predict time to the case limit after a pump trip, with and without a buffer tank, and state it as a prediction without validation.

### 3.4 Switchboard Joule heating (L3, L4)

- Szulborski et al. modelled a low-voltage switchboard 800 mm wide, 1 950 mm high and 300 mm deep, with 30 mm × 10 mm copper busbars at 630 A a phase [S3].
- They coupled an eddy-current solver for losses, a transient thermal solver and a CFD solver, and included radiation [S3]. Mesh sizes were 379 639, 513 304 and 331 140 elements for the three models [S3].
- The text read gives no numeric difference between measured and computed temperatures; the comparison is in a figure [S3].
- The heating test measured air and contact temperatures, not busbar temperatures: thermocouples sat in the contact space of each disconnector and one in the upper part of the switchgear above the disconnectors (section 5.2, Fig. 15, "air temperature measurement") [S3]. No busbar sensor is identified.
- Direct-current loss in one busbar (computed): 630² A² × 1.72 × 10⁻⁸ Ω m / (0.030 m × 0.010 m) = 22.8 W/m at 20 °C. The resistivity is an assumed handbook value; skin and proximity effects at 50 Hz add to it.
- The programme gives SW-01 (one compartment, IEC TR 60890 comparison if no experiment is usable) to AIC-15. IEC 61439 and IEC TR 60890 provisions are not restated here; they are AIC-06's subject.

- The heating test lasted about 2 h at about 630 A a phase (section 5.1, Fig. 15) [S3]. The paper's own thermal model is transient over 7 200 s with time steps of about 1 s (sections 4.2-4.3) [S3]. The text read does not state that the temperatures reached a steady plateau and gives no numeric final temperatures, and the trace labels of Fig. 15 could not be read (page summary; figure image not read) [S3].

**SW-02 full switchboard section: proposed solution.** Transient conjugate heat transfer (chtMultiRegionFoam), because the test is a heating transient with no demonstrated equilibrium and a steady solver gives no elapsed time: two systems with the same final temperature and different thermal masses give the same steady answer at any time into heating. Initial conditions: all regions at the ambient temperature at the start of the test (read from Fig. 15, assumed until digitised); the 630 A current switched on at t = 0 and held for 7 200 s. Copper, insulator and air regions; heat sources per busbar from the computed loss times a factor for 50 Hz resistance (from AIC-06 or a 2-D eddy-current run in the open code Elmer); radiation by the viewFactor model with emissivities stated. Geometry from [S3]. Grids 0.5 and 1.2 million cells, 7 200 steps of 1 s (the step of [S3]'s own model), PIMPLE outer correctors for the large Courant number: about 15 h on M3 (computed: 1.7 × 7 200 × 4.5 / 3 600 = 15.3 h, with the transient_buoyant rate, because the matrix has no transient CHT rate; solid cells are cheaper but extra outer correctors cost more, so the figure is an estimate). A 0.5 s time-step check on the 0.5 million grid adds 9 h (computed: 0.5 × 14 400 × 4.5 / 3 600) and is not in this figure. Pass: energy balance within 1 % including the rate of heat storage in each region; before scoring, confirm from the Fig. 15 legend which traces can be tied to a named sensor (each disconnector contact space, the upper air point above the disconnectors); predicted temperatures at those identified sensors within 5 K of the Fig. 15 values at 30, 60, 90 and 120 min after switch-on; radiation share of busbar heat loss reported. A trace that cannot be tied to a sensor is not scored. Busbar temperature is an output, not scored, because [S3] gives no measured busbar temperature. The 5 K tolerance is a proposal. Run after SW-01 passes.

### 3.5 Recirculation at outdoor heat rejection (L5)

- Gu et al. tested air-cooled condensers of a power plant at 1:120 scale in a boundary-layer wind tunnel, with methane as tracer and buoyancy set by the densimetric Froude number [S4]. Longitudinal turbulence intensity was 18 % at the reference height [S4].
- The worst recirculation came at full-scale wind speeds of 2 to 4 m/s at 10 m, with wind normal to the boiler house [S4]. Raising the platform from 31 to 34 m cut recirculation by about 30 % [S4]. At 1.5 m/s total recirculation fell to 6 % [S4]. At 65° incidence it was under 3 % [S4].
- A field programme on five utility-scale condensers found that loss of fan performance, not recirculation, was the main wind effect (search summary only) [S25].
- For data centres, a consultancy reports that crowded rooftop chillers and generator flues raise intake temperature. Its listed outputs are temperature uplift and recirculation percentage; mitigations are spacing, higher discharge and wind barriers [S5]. It quotes a chiller rated 1.2 MW at 35 °C that derates at higher intake temperature [S5]. No measured values are given.

**EN-01 heat-rejection yard in wind: proposed solution.** buoyantSimpleFoam with an atmospheric boundary-layer inlet (as WL-01), chillers or dry coolers as fan-driven porous blocks with heat release, a passive scalar marking discharged air. Validate first on the Gu geometry at 4 m/s, worst direction. Grids 3 / 6 / 12 million cells at the worst direction and two more directions on the 6 million grid, 4 000 iterations each: about 44 h on M3 (computed: 28 h + 2 × 8 h). The yard study below is not in this figure: 12 directions on a 6 million-cell model add 96 h on M3 per model (computed: 12 × 6 × 4 000 × 1.2 / 3 600). Pass: total recirculation within 3 percentage points of the [S4] figure values at three directions; profile kept along the empty domain within 5 % (WL-01 rule). Then a yard study: intake uplift at 12 directions × the ASHRAE design wind, reported against the chiller derating curve. Run after WL-01.

### 3.6 Seawater outfall plume (L5, L6)

- California's Thermal Plan, for new discharges of elevated-temperature waste to coastal waters, limits the discharge to 20 °F (11.1 K, computed) above natural, and the rise to 4 °F (2.2 K) at the shoreline, at the sea floor and at the surface beyond 1 000 ft (304.8 m) from the discharge, the surface limit holding for at least half of each tidal cycle (Specific Water Quality Objectives, 3.B(3) and 3.B(4)) [S6]. The plan was last revised 18 September 1975 [S7]. A second source gives the same two values (search summary) [S33]. The values are confirmed from the regulator's own text; other jurisdictions differ.
- The Central Valley Water Board's amended notice of applicability for the Nautilus floating data centre at the Port of Stockton (8 January 2024) states San Joaquin River cooling water at about 6.5 million gal/day and an effluent "not expected to increase more than 4°F" above intake [S34]. A trade report gives the raw-water flow as about 4 500 gal/min and 12 000 gal/min from eight pumps (search summary) [S36]; [S27] gives the 4 °F rise (per the second reader; the site refused automated reading here). 6.5 million gal/day is 4 514 gal/min (computed: 6.5 × 10⁶ / 1 440). At 4 500 gal/min (0.283906 m³/s) and 2.222 K (4 °F), the heat carried is 2.64 MW (computed with 1 000 kg/m³ and 4 186 J/(kg K)); at 12 000 gal/min (0.757082 m³/s) it is 7.04 MW, matching the 7 MW rating [S11]. This is consistency, not evidence of the actual rise.
- Bordbar et al. (2024) built an OpenFOAM hydro-thermal model of buoyant jets in shallow coastal water and validated it against laboratory horizontal buoyant jets in still water and inclined buoyant jets (abstract and search summary) [S24].
- García-Alba, Bárcena and García (2020) measured four positively buoyant jets interacting with the free surface by PIV-LIF (tests V1 to V4, 5 mm nozzle) and compared OpenFOAM with the integral models CORJET (the jet model of the CORMIX system) and VISJET; the integral models underestimated the trajectory and overestimated the dilution, while OpenFOAM reproduced all zones (abstract) [S35]. Table 1 lists the four tests (discharge 50 to 55 °C into water at about 22 °C); Fig. 8 plots measured centreline trajectory (x/D, y/D) and C/Cmax for each test against the three models; Table 2 gives R², RMSE, NRMSE and CE per model (page summary; the rendered tables and figures were not checked) [S35].

**EN-02 warm-water outfall: proposed solution.** Two steps. First a near-field jet: buoyantPimpleFoam with temperature-dependent density, k-omega SST, on the four PIV-LIF tests V1 to V4 of [S35], 1.0 and 2.5 million cells, 20 000 steps: about 88 h on M3 for one test (computed); the other three tests add 262.5 h (computed: 3 × 87.5 h) and are not in the catalogue total. Pass: for each of V1 to V4, NRMSE of the centreline trajectory (y/D against x/D) and of the centreline concentration C/Cmax at most 15 %, with NRMSE = 100 × RMSE / (max − min of the measured values) as in [S35] Eq. (7), and dilution compared as C/Cmax (Cmax is the initial concentration), not converted to a dilution ratio. [S35] Table 2 gives OpenFOAM NRMSE of 4.62 % for trajectory and 12.03 % for C/Cmax (CORJET 11.93 % and 16.00 %, VISJET 11.54 % and 20.65 %), read from a page summary and apparently pooled over the four tests (not confirmed). The 15 % tolerance is a proposal: looser than [S35]'s trajectory error and above its concentration error. Then a site case at intake and outfall: the 2.2 K isotherm against the 304.8 m rule at slack and peak tide, with a CORJET or VISJET check of the near field. Two tide states cannot show that the surface limit holds for half of each tidal cycle [S6], so the site case stays screening. Recirculation of warm water to the intake is the second output. Effort is the largest in this catalogue.

### 3.7 Underwater pod (L6)

- Natick Northern Isles: pressure vessel 12.2 m long and 2.8 m in diameter, 12 racks, 864 servers, 240 kW, one atmosphere of dry nitrogen [S8]. It lay 117 ft (35.7 m, computed) deep off Orkney from spring 2018 to summer 2020 [S9]. Its failure rate was one-eighth of the land control group (company statement) [S9]. The pages read do not describe the heat-exchanger design [S8][S9].
- Mean heat flux through the vessel wall (computed): 240 kW over π × 2.8 m × 12.2 m + 2 × π × (1.4 m)² = 119.6 m² gives 2.0 kW/m², assuming all heat leaves through the shell. If heat is rejected through dedicated exchangers the shell flux is lower.
- Highlander's Hainan cabins lie 35 m down, each with 24 racks for up to 500 servers, cooled by seawater pumped through radiators on the backs of the racks [S10]. The 40 to 60 % efficiency gain is a claim [S10].
- HT-13 covers the gas gap; HT-14 covers the outside in cross-current. Neither models the interior.

**SS-01 pod interior: proposed solution.** chtMultiRegionSimpleFoam with three regions: nitrogen at 1 bar (buoyant, k-omega SST), steel shell, and seawater outside (wall-resolved, as HT-14). Racks are black boxes; rack-back seawater coolers (the Hainan arrangement) are porous zones with an effectiveness-NTU sink fed by seawater at the ambient temperature. Two variants: passive (shell only) and pumped (rack-back coolers). Grids 1.0 / 2.5 / 6.0 million cells, 6 000 iterations: about 10 h on M3 (computed). Pass: heat balance within 1 %; outside heat-transfer coefficient h of the passive variant within 15 % of the HT-14 correlation (the total shell flux is fixed by the heat balance and is not a test). Output: the largest rack power the passive variant can hold under a stated inlet limit. Screening status.

### 3.8 HVAC in a floating module (L6)

- A 7 MW barge data centre in Stockton uses river water through a filtered intake and a heat exchanger to a closed fresh-water loop feeding rear-door coolers. The company states a PUE of 1.15 or lower and up to 100 kW a rack (claims) [S11].
- ABS published "Requirements for Data Centers for Marine and Offshore Applications" on 16 December 2026. It covers structure, stability, marine systems and safety, with added fire-protection and emergency-shutdown provisions for server spaces [S13]. The motion limits for IT equipment were not found in the news release and need the document itself (see #5850).
- No measured study of indoor airflow in a rolling vessel was found. Published motion work concerns ship airwakes outside the hull (search summary) [S31].

**FL-01 module in roll and pitch: proposed solution.** buoyantPimpleFoam in the module's frame, with gravity rotated in time (a prescribed roll and pitch, as the sloshing case FS-05 prescribes motion) and the rotational acceleration terms added through a source if the radius from the roll axis matters. Room as HT-09; a contained row with RDHx as DC-01. Grids 0.5 and 1.2 million cells, 20 000 steps: about 43 h on M3 (computed). Pass (known answers): zero motion reproduces the steady HT-09 result within 1 %; a constant tilt equals a steady run with rotated gravity; heat balance within 1 % averaged over a period. Output: change in rack inlet temperature and RCI against roll amplitude and period. No validation possible until measured data exist.

### 3.9 View factors for space radiators (L6)

- Starcloud's white paper assumes a radiator at 20 °C, emissivity 0.92, absorptivity 0.09, an Earth view factor of 0.25, Earth albedo 0.3 and solar irradiance 1 366 W/m². It finds 770.48 W/m² emitted from two sides, 122.94 W/m² absorbed from the sun, 14.46 W/m² from the Earth, and 633.08 W/m² net [S12].
- With those inputs (computed): 1 MW needs 1 580 m² at 20 °C, 1 413 m² at 300 K and 700 m² at 350 K. Without the solar and Earth loads it needs 1 298, 1 183 and 639 m². A trade press estimate of about 1 200 m² per MW (search summary) [S28] lies within this range.
- These figures assume each face sees only deep space. Fins, a sun shield or a neighbouring panel cut the view factor and raise the area; that is what SP-01 computes.
- The area does not scale as one over the retained emission when the absorbed loads stay. With 49 % of the emission retained and the [S12] loads fixed (computed): 20 °C, 0.49 × 770.48 - 122.94 - 14.46 = 240.14 W/m², 4 164 m² per MW (2.64 × 1 580); 300 K, 0.49 × 845.06 - 137.40 = 276.68 W/m², 3 614 m² (2.56 × 1 413); 350 K, 0.49 × 1 565.57 - 137.40 = 629.73 W/m², 1 588 m² (2.27 × 700). With no loads the factor is 1 / 0.49 = 2.04. Shields and fins also change the absorbed flux, so both terms are recomputed for each layout.
- Analytic view factors exist for simple shapes. For two equal parallel squares of side W at spacing H, F = 0.0686, 0.1998, 0.4153 and 0.6902 at W/H = 0.5, 1, 2 and 5 (computed from the closed-form expression in [S30]).
- OpenFOAM's view-factor generator has reported failures for closely spaced surfaces, and the viewFactor model solves on the master process in parallel runs (forum reports, not verified) [S23].

**SP-01 radiator panel and view factors: proposed solution.** chtMultiRegionSimpleFoam with solid regions only (panel, heat-pipe or fluid-channel strip as a fixed-temperature or heat-flux boundary) and the viewFactor radiation model, deep space as a 3 K boundary, sun and Earth as imposed fluxes. Step one: two parallel squares at W/H = 1 and 5 against the analytic values. Step two: a flat panel reproducing 633 W/m² [S12]. Step three: fin and sun-shield geometries. Grids 0.05 / 0.2 / 0.8 million cells, 2 000 iterations: under 0.2 h on M3 (computed with the steady_cht_small rate). Pass: view factors within 1 % of analytic; flat-plate net flux within 1 % of the hand value; row sums of the view-factor matrix within 0.1 % of 1. Cheapest case in this catalogue.

### 3.10 Battery rooms (L4)

- UL Research Institutes published dispersion and deflagration tests with synthesised lithium-ion off-gas in a 6.1 m × 6.1 m × 3.1 m enclosure: 13 flush pressure transducers at 20 kHz, four methane detectors at 0.2 kHz, release through a 2.5 cm orifice at 527 L/min, gas volumes of 310 to 10 008 L, under CC BY 4.0 [S15]. The NCA gas was 36.21 % CO, 22.16 % CO2, 32.89 % H2 and 8.74 % CH4 by volume; the LFP gas was 9.00, 20.00, 50.00 and 21.00 % [S15]. The readme text says 19 tests; its table lists 18 [S15].
- The tests followed garage experiments with prompt ignition, delayed ignition and an 18 kWh pack in thermal runaway [S14]. A second UL 9540A installation-level data set exists for container systems (search summary) [S29].
- A review states that explosion modelling of battery gas lacks real-world validation (search summary) [S32].
- For lead-acid and nickel-cadmium rooms, fire-code provisions limit hydrogen to 1 % of room volume, or require continuous ventilation of at least 1 cfm/ft² of floor (search summaries of trade articles) [S21][S22]. Marked assumed until read in the code text.

**BT-01 off-gas and hydrogen dispersion: proposed solution.** Dispersion only; deflagration is out of scope for the first pass. Multi-species buoyant transient flow (buoyantPimpleFoam with a passive multi-component mixture, or reactingFoam with chemistry off), or NIST FDS as a second code. Geometry and release from [S15]. Grids 0.4 and 1.2 million cells, 15 000 steps: about 30 h on M3 (computed). Pass: methane concentration at the three ceiling detectors within 20 % of the measured time history for two release volumes; mass balance within 1 %. Then a data-hall battery room with lead-acid boost charging: time to 1 % hydrogen with ventilation off and on. Deflagration (XiFoam or a dedicated code) is a later case once dispersion passes.

## 4. Engineering view

- The case classes of the CFD programme cover nine of ten problems. CL-01 needs a one-dimensional network, not CFD. SP-01 needs radiation in solids only.
- Five cases (DC-01, SS-01, FL-01, BT-01, EN-02) add four physics capabilities not yet in the repository: porous heat-exchanger sinks (DC-01, SS-01), moving gravity (FL-01), multi-species dispersion (BT-01) and long transient jets (EN-02).
- Run order proposed: SP-01 and CL-01 (cheap, known answers); DC-03 and BT-01 (open measured data); SW-02 after SW-01; EN-01 after WL-01; DC-01, DC-02 and SS-01 after HT-09 and HT-10; FL-01 and EN-02 last.
- Total solver time for the eleven listed grid schedules is about 289 h on M3 (computed: 289.47 h from the matrix rates before rounding SP-01 to 0.1 h; 289.5 h from the displayed M3 values of the records file), or about 12.1 days of continuous running (289.47 / 24 = 12.06). One round of repeats would double it to about 579 h. Coverage: one listed schedule per case; the EN-01 12-direction yard study (96 h per model), EN-02 tests V2 to V4 (262.5 h), the SW-02 time-step check (9 h) and the further settings named in DC-02 (three liquid shares), SS-01 (two variants) and BT-01 (two release volumes, two gases) are not included.

## 5. Economic view

- No licence cost arises: all proposed solvers are in OpenFOAM v2606, plus optional Elmer, FDS or OpenModelica, all free.
- The cost is machine time and person-days. Effort estimates total about 59 person-days (sum of the records file, estimate).
- The cases with the most decision value per hour are CL-01 (ride-through sets buffer-tank and UPS sizing for pumps), EN-01 (recirculation sets chiller derating and yard layout) and EN-02 (the outfall rule can stop a seawater-cooled site). This ranking is a judgement, not a calculation.

## 6. Open questions

1. Is there an open CDU pump-trip test with chip or case temperature against time?
2. What motion limits does the ABS document set for IT equipment, and what roll periods should FL-01 cover?
3. What open RDHx pressure and capacity curve can feed the DC-01 porous zone?
4. Do the ASHRAE W-class and recommended air-inlet values hold as given in secondary sources [S19][S20]?
5. Which outfall rule applies at a site outside California, and is a mixing-zone model accepted by that regulator?

## 7. Continual improvement

What to check next:

- Read the ABS requirements for motion and fire provisions (#5850) and set FL-01 conditions.
- Read IEC TR 60890 values through AIC-06 and add them to SW-02.
- Open the [S15] archive and confirm test count, sensor positions and file formats before setting up BT-01.
- Read the tables of [S35] for per-test trajectory and dilution, and the full papers behind [S24] and [S25], for numeric validation values.
- Confirm the 1 % hydrogen rule and the W-class limits in their code texts; replace "assumed".

What would change the conclusions:

- A published high-density hall data set would turn DC-02 from screening to validation.
- A measured CDU pump-trip transient would change CL-01 from a prediction to a validated model.
- If FL-01 shows rack inlet changes under 0.5 K at design motions, HVAC in floating modules needs no motion CFD and the case can be dropped.
- If SP-01 shows that practical fin and shield layouts cut the effective view factor to about half, the space radiator area per MW rises by more than the inverse of the view factor: 2.27 to 2.64 times at 49 % retained emission with the [S12] loads fixed (computed in section 3.9). AIC-10 areas are to be rescaled only after the absorbed and emitted flux are recomputed for each layout.
