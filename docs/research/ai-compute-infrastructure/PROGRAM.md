# AI compute infrastructure research programme: chip to campus

Issue: #5855. Started 23 Dec 2026.

## Executive summary

This programme builds a sourced, public research base on AI compute infrastructure. It runs from the chip to the gigawatt campus, and on to alternative sites at sea and in orbit. Each work package gives an engineering view and an economic view. Two packages turn the findings into a catalogue of CFD problems with proposed solutions. Two more run new CFD validation cases. All sources are public.

## Rules for every work package

1. **Scope.** Do one work package. Add only its own files. Change nothing else, except the CFD case matrix line named in AIC-15 or AIC-16.
2. **Files.** Write `docs/research/ai-compute-infrastructure/<slug>.md`. Beside it, write `<slug>.sources.yaml`. Put tables in `<slug>.records.yaml` when there are more than about ten rows.
   - The sources file follows the schema of `docs/research/mooring-industry-practice.sources.yaml`: `schema_version: 1`, `document`, `issue: 5855`, `checked` (date), and `sources` (each with `id`, `citation`, `url`, `status`).
   - Use `status: read` only for a page you actually read.
3. **Numbers.** Every number cites a source id in the text, for example `[S3]`. A computed number says so and shows its inputs.
   - A vendor claim is labelled as a claim. A projection states its basis.
4. **Standards and codes.** Give values and clause numbers only. Never copy licensed text.
   - Confirm each provision with two or three independent sources, such as regulators, change notes, vendor application guides or papers. If you cannot, mark it "assumed".
5. **Scale levels.** Tag each finding with one level:
   - L0 chip and package;
   - L1 server and tray;
   - L2 rack;
   - L3 row and pod;
   - L4 hall and building;
   - L5 campus;
   - L6 alternative site (seawater, underwater, floating, space);
   - L7 mega-project delivery and economics.
6. **Style.** Engineering report style:
   - The note opens with a standalone executive summary. It has no forward references to sections; one pointer line at most.
   - Then come findings in short plain sentences, an engineering view and an economic view, and open questions.
   - It closes with a section headed "Continual improvement", which gives what to check next and what would change the conclusions.
7. **CFD.** Cross-reference CFD items to `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`, where cases HT-01 to HT-14 already exist. Examples:
   - HT-03 micro-channel;
   - HT-05 GPU cold plate;
   - HT-06 production cold plate, not run;
   - HT-07 to HT-10 rooms and halls;
   - HT-11 immersion, not run;
   - HT-14 subsea vessel.
8. **No private data.** Include no project, client or company-internal data. Public sources only.
9. **Delivery.**
   - Work on a new branch from `main`.
   - Make one commit, or a few, whose first subject is `research(ai-compute): AIC-NN <short title>`, with `Refs #5855` in the body.
   - Open the pull request as a draft, because public numbers get a second reader before merge.
   - Run the repository checks that cover your files before pushing.

## Work packages

### AIC-01 Accelerator power and heat-flux progression, 2012-2028
Slug `aic-01-accelerator-power-heat-flux`. Cover the following, with year, process node, TDP, die and package area where public, HBM stacks and capacity, and the cooling mode shipped:
- NVIDIA V100 to Rubin Ultra;
- AMD MI100 to MI450;
- Google TPU v2 to v7;
- AWS Trainium 1 to 3;
- Intel Gaudi;
- Cerebras WSE-3.

Compute the average heat flux (W/cm2) and label it as computed. Put the table in `records.yaml`. State the basis of any projection to 2028. Levels: L0 and L1.

### AIC-02 Advanced packaging and AI-driven packaging trends
Slug `aic-02-advanced-packaging`. Cover:
- CoWoS-S/L/R, SoIC, EMIB and Foveros;
- chiplets and UCIe;
- HBM3E and HBM4;
- hybrid bonding, glass substrates and panel-level packaging;
- backside power delivery and integrated voltage regulators;
- co-packaged optics and wafer-scale parts.

For each, give the thermal consequences: hot spots, stacked-die resistance, warpage, TIM1 and TIM2, and lidless designs. Add capacity and cost signals. Level: L0.

### AIC-03 Chip and server cooling technologies and metrics
Slug `aic-03-chip-server-cooling`. Cover:
- air with vapour chambers;
- single-phase cold plates (microchannel, pin fin, jet impingement);
- two-phase cold plates;
- single-phase and two-phase immersion, including the exit of PFAS fluids;
- embedded microfluidics;
- TIMs.

Give metrics: thermal resistance, flow per kW, pressure drop, coolant, and facility water classes. Cover reliability: leaks and quick disconnects. Levels: L0 and L1.

### AIC-04 Rack, pod and hall thermal architecture
Slug `aic-04-rack-pod-hall-thermal`. Cover:
- rack density progression up to 600 kW and 1 MW;
- the split between air and liquid in hybrid cooling;
- CDUs (in-rack, in-row, facility), rear-door heat exchangers and containment;
- heat rejection by chillers, dry coolers, adiabatic coolers and towers;
- ASHRAE A and W classes, PUE and WUE;
- heat reuse;
- thermal ride-through during a pump or chiller trip.

Levels: L2 to L4.

### AIC-05 Power chain from utility to rack
Slug `aic-05-power-chain`. Cover:
- utility interconnection, MV switchgear, transformers and LV switchboards;
- UPS, BESS and busway;
- 54 V rack shelves;
- 800 VDC and +/-400 VDC architectures, and solid-state transformers;
- AI load swings and recorded grid events, and how they are mitigated;
- on-site generation;
- equipment lead times;
- efficiency at each stage.

Levels: L2 to L5.

### AIC-06 Switchboard and switchgear thermal design and codes
Slug `aic-06-switchboard-thermal-codes`. Cover:
- the IEC 61439-1/-2 routes to verify temperature rise: test, comparison with a reference design, and calculation by IEC TR 60890;
- UL 891, UL 1558 with ANSI C37.20.1, IEEE C37.20.2 and C37.20.3, and NEMA PB-2;
- busbar ampacity for copper and aluminium;
- derating for ambient temperature and altitude, and the effect of IP rating;
- component heat losses, and harmonics with skin and proximity effects;
- thermal monitoring;
- arc flash (IEEE 1584).

Compare calculation, thermal network models and CFD, and list published validation studies with measured data. Values only. Levels: L3 and L4.

### AIC-07 Seawater, lake and deep-water cooling on land
Slug `aic-07-seawater-lake-deepwater-cooling`. Cover:
- Google Hamina;
- Toronto Deep Lake Water Cooling;
- Cornell lake source cooling;
- seawater air conditioning (SWAC) in Bora Bora and Hawaii;
- OTEC cold-water pipes.

Treat intake pipes as risers: VIV, collapse, installation. Also cover titanium heat exchangers, biofouling, discharge permits and the temperature limits on discharge. Add economics: capex per MW of cooling and the saving against chillers. Levels: L5 and L6.

### AIC-08 Underwater and subsea data centres
Slug `aic-08-underwater-subsea-data-centres`. Cover:
- Microsoft Natick, phases 1 and 2;
- the Highlander units at Hainan and the wind-powered unit at Shanghai Lingang;
- Subsea Cloud and NetworkOcean.

Check whether a company or project called "Riser Cloud" exists, and say plainly what you found. For the engineering, cover:
- the pressure housing and the nitrogen atmosphere;
- passive against pumped heat rejection;
- retrieval, cables, permits and thermal plumes.

Separate claims from evidence. Add the economics. Level: L6.

### AIC-09 Floating and offshore data centres
Slug `aic-09-floating-offshore-data-centres`. Cover:
- the Nautilus barge at Stockton and the Keppel floating park;
- demonstrations in Japan;
- river and port concepts, and coupling with offshore wind;
- repurposed platforms, only if real projects exist;
- the ABS floating data centre guidance (see #5850).

For the engineering, cover motion limits for IT equipment, moorings, power cables, seawater cooling and fire. Draw the FPSO and FLNG analogies. Add the economics. Level: L6.

### AIC-10 Space data centres: the spacecraft thermal and power analysis
Slug `aic-10-space-data-centres`. Cover:
- Google Suncatcher, Starcloud and the Axiom orbital nodes;
- Lonestar and Aetherflux;
- ESA ASCEND;
- the Chinese computing constellation.

Work an example for 1 MW of IT load:
- radiator area by Stefan-Boltzmann at 300 to 350 K, with solar and Earth loads;
- solar array area;
- mass budget;
- radiation, and optical links.

Compare the trend in launch cost per kg with terrestrial cost per kW-year. Give the risks honestly. Levels: L6 and L7.

### AIC-11 Gigawatt campuses and mega-project delivery
Slug `aic-11-gigawatt-campuses`. Cover:
- Stargate at Abilene;
- Meta Hyperion and Prometheus;
- xAI Colossus;
- Microsoft Fairwater;
- AWS Rainier.

For each, give capex per MW, build time, and power and water. Compare with LNG trains, FPSOs, nuclear plants and offshore wind farms. Draw on published research on mega-projects. Levels: L5 and L7.

### AIC-12 Economics ladder and analogy matrix, unit to mega-project
Slug `aic-12-economics-analogy-matrix`. Cover:
- cost at each level from chip to campus;
- the levelized cost of compute;
- the shares of capex and opex taken by cooling and power;
- siting options compared, with TRL.

Build an analogy matrix to offshore, subsea, process and space engineering. It has engineering and economic columns, and says which digitalmodel modules apply. All levels.

### AIC-13 CFD problem catalogue: chip, package and server
Slug `aic-13-cfd-catalogue-chip-server`. For each problem, give:
- the physics, inputs and KPIs;
- the solver (for example OpenFOAM chtMultiRegionFoam);
- mesh needs;
- open validation data;
- effort.

Map the problems to HT-03, HT-05, HT-06 and HT-11, and propose new cases with a proposed solution for each. Levels: L0 and L1.

### AIC-14 CFD problem catalogue: rack, hall, enclosure, switchboard and site
Slug `aic-14-cfd-catalogue-rack-to-site`. Cover:
- containment and rear-door heat exchangers;
- halls, HT-07 to HT-10;
- CDU loop transients;
- switchboard Joule heating with natural convection and radiation;
- recirculation at outdoor heat rejection;
- seawater outfall plumes;
- the underwater pod, HT-14;
- HVAC in a floating module;
- view factors for space radiators;
- battery rooms.

Propose new cases, each with a proposed solution. Levels: L2 to L6.

### AIC-15 CFD case SW-01: LV switchboard compartment temperature rise
Joule-heated busbars, natural convection and radiation. Find an open published experiment with its geometry and measured temperatures. If none is usable, build a known-answer comparison against the IEC TR 60890 method, and label it as a calculation comparison.

Put the run in `docs/domains/cfd/runs/sw-01-switchboard-compartment/`, following the runs convention: `README.md`, `case.yaml`, `results.json`, `results.md`. Add an SW-01 entry to `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`. Use OpenFOAM 2606 with at most 4 cores. Levels: L3 and L4.

### AIC-16 CFD case HT-06: production-pitch cold plate with manifold
Run the cold plate twice, resolved and porous, and compare. Put the run in `docs/domains/cfd/runs/ht-06-production-cold-plate/`, following the runs convention. Update only the HT-06 status line in the case matrix. Use OpenFOAM 2606 with at most 4 cores. Level: L1.

## Continual improvement

- After the first notes land, a digest pass checks the notes against each other: the same number must give the same value in every note.
- Open questions go to follow-up issues.
- Two more passes are planned. One adds verified values for the standards provisions that are still marked "assumed". The other adds CFD cases proposed by AIC-13 and AIC-14 once validation data are found.
