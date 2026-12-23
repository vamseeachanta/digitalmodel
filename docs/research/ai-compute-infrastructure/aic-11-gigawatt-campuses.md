# AIC-11 Gigawatt campuses and mega-project delivery

Issue: #5855, work package AIC-11. Checked 22 Dec 2026. Levels L5 (campus) and L7 (mega-project delivery and economics).

## Executive summary

This note reviews eight AI campus sites (C1 to C8) under six headings from public sources: Stargate at Abilene, Meta Hyperion and Prometheus, xAI Colossus 1 and 2, Microsoft Fairwater (Wisconsin and Atlanta), and AWS Project Rainier. Six of the eight have a plan or an Epoch AI projection of 1 GW or more; Hyperion is planned at 5 GW. Colossus 1 (340 MW of IT power) and Fairwater Atlanta (636 MW of IT power) have no 1 GW plan in their cited records [S62, S35].

No sponsor publishes a cost per MW of IT power with a full scope. The independent tracker most often quoted, Epoch AI, gives 37.9 million USD per MW of IT power at every campus it prices. That ratio is Epoch AI's reference cost for a 1 GW AI data centre: 37.9 billion USD, of which servers and network take about 69 %. It is a model coefficient that includes the IT hardware. It is not a disclosed cost. Epoch AI's facility share alone is 11.4 million USD per MW. Four announced sponsor investments, divided by their planned power, give point estimates of 4.9 to 13.5 million USD per MW (Rainier, Wisconsin, Abilene, Hyperion joint venture); this span does not bound Hyperion's reported regional investment of more than 50 billion USD, which gives only more than 10 million USD per MW. Their scope and power basis differ: only the Hyperion joint venture states a scope that excludes the IT hardware. These ratios do not establish a facility-only cost range.

Build times depend on the milestone measured. Colossus 1 was built in a claimed 122 days; its power at that date is reported as 139 MW of IT power (Epoch AI), 150 MW (SemiAnalysis, 2026) or about 300 MW (TechTarget, which notes that reports conflict), so its build rate is not established. Abilene went from land clearing to its first operating building in about 16 months, to phase 1 (Buildings 1 and 2) in about 19 months, and to all eight buildings in about 29 months (Epoch AI estimates). Rainier went from ground-breaking to about 500,000 operating chips in seven buildings in about 13 months; that milestone is chip deployment, not phase 1 completion. Meta's first permanent Prometheus buildings took two to three years. A nuclear plant of similar size (Vogtle 3 and 4) took about 15 years. An LNG plant (Plaquemines) took about 30 months from final investment decision to first LNG.

Power is the likely schedule constraint (inference of this note). Finished buildings at Prometheus wait for a new gas plant [S18], and Epoch AI states that the wait at Fairwater Wisconsin is "probably due to power supply" [S34]. Most campuses build or contract dedicated gas generation. Fairwater Atlanta is the exception: it uses grid power with no on-site generation for the GPUs. Gas turbine order books run into 2029, and large transformers take up to four years. In Flyvbjerg's data on cost overruns, solar averages 1 %, transmission 8 %, wind 13 % and fossil plants 16 % [S56]; the source gives cost, not schedule, and ranks transmission second best. The judgment that the one-off gas plants and grid connections carry more delivery risk than the repeated buildings is an inference of this note, not a finding of the source.

Water use depends on the cooling choice. Closed-loop sites with air-cooled heat rejection (Abilene, Fairwater) report a one-time fill and small top-ups. Colossus 1's billed site water peaked at about 381,000 gal per day over one billing period. Rainier is air-cooled and uses open-loop cooling water on warm days, averaging about 0.8 million gal per day for its first phase. These are different measures and are not compared as cooling use.

**Source status.** The second pass read 60 of the 66 then-listed sources. The third pass added 5 sources: S69, S70 and S73 were read, and S71 and S72 rest on the second reader's check. The fourth pass adds 4 primary sources, all read (S74 to S77: the I&M tariff sheets, two GE Vernova documents and the Venture Global release). In all 67 of 75 are read and 8 are not; numbers that rest only on an unread source are marked "unverified" or "assumed". S44 was read as indexed text only and S25 as an excerpt.

Tables are in `aic-11-gigawatt-campuses.records.yaml`; sources are in `aic-11-gigawatt-campuses.sources.yaml`.

## Findings by campus

### Stargate, Abilene, Texas (L5)

- Construction began in June 2024. Phase 1 has two buildings, 980,000 sq ft, and more than 200 MW [S2, S3].
- Phase 2 adds six buildings. The campus then has eight buildings, about 4 million sq ft and 1.2 GW of total power [S2, S3].
- Crusoe and partners secured 11.6 billion USD for phase 2, within a 15 billion USD joint venture for the 1.2 GW campus [S3]. That is 12.5 million USD per MW of total power (computed: 15 / 1.2). The scope is not stated, but the chip owner is Oracle, so it is assumed to exclude the IT hardware [S6].
- Epoch AI dates land clearing for Buildings 1 and 2 to 31 May 2024. It estimates Building 1 operating around 26 September 2025, about 16 months later (computed: 483 days), and Building 2 on 24 December 2025 [S6]. Phase 1 is Buildings 1 and 2 [S6], so phase 1 took about 19 months (computed: 572 days, 18.8 months).
- Oracle stated on 10 September 2026 that six of eight buildings, 618 MW, had been delivered [S6]. That is 103 MW of IT power per building (computed: 618 / 6).
- Epoch AI estimates all eight buildings operating by 1 November 2026, at 824 MW of IT power and 31.2 billion USD [S6]. That is 37.9 million USD per MW (computed), and about 29 months from land clearing (computed: 884 days) for both phases. The 1 November 2026 date for Buildings 7 and 8 is an Epoch AI projection; Oracle gave no date for them [S6].
- Cooling is closed-loop and non-evaporative, with heat rejected by air-cooled chillers. This is the developer's statement [S4]. Epoch AI counts 640 Airedale air-cooled chillers, 1,125 MW in all [S6].
- The developer states a first fill of 1 million gal per building and about 50,000 gal per building per year for upkeep [S4]. The press reports 8 million gal of city water for the fill, against the city's average use of 22 million gal per day [S5]. Campus upkeep is about 400,000 gal per year (computed: 8 x 50,000).
- On-site gas turbines stand beside Building 2 [S6]. The developer describes them as backup power [S4].

### Meta Hyperion, Richland Parish, Louisiana (L5)

- Meta plans 2 GW by 2030, scaling to 5 GW "in several years" [S17]. Meta tied the 5 GW plan to an investment above 50 billion USD in July 2026 [S12].
- A joint venture funds "approximately 27 billion USD in total development costs for the buildings and long-lived power, cooling, and connectivity infrastructure". Blue Owl funds hold 80 % and Meta 20 % [S11]. The scope therefore excludes the IT hardware.
- The joint venture figure over the initial 2 GW gives 13.5 million USD per MW of planned campus power (computed: 27 / 2; stated scope, IT hardware excluded). The 50 billion USD figure is reported as Louisiana investment [S12]; its scope is not stated, so its ratio over 5 GW (more than 10 million USD per MW, computed) is not a facility cost.
- Epoch AI dates land clearing to 20 December 2024. It projects 1,117 MW of IT power by the end of 2028 and 2,064 MW and 78.2 billion USD by late 2029 [S10]. That is 37.9 million USD per MW (computed).
- The regulator approved three Entergy gas plants, 2,262 MW in all, in August 2025 [S15, S13]. That is 754 MW each (computed: 2,262 / 3). Their cost is "more than 3 billion USD" [S64]. That is more than 1.3 million USD per MW (computed). Two plants are due in late 2028 and one by the end of 2029 [S13]. The 3.2 billion USD figure in the first draft rests on unread pages and is unverified.
- On 16 December 2026 the regulator approved seven more combined-cycle plants, 5,278 MW, with published cost estimates of 10 to 12.9 billion USD [S15]. That is 1.9 to 2.4 million USD per MW (computed). The ten plants total about 7,540 MW [S15], which is 1.5 times the 5 GW campus load (computed).
- Water use is not established; no campus-specific figure was found.

### Meta Prometheus, New Albany, Ohio (L5)

- Meta planned the 1 GW cluster to come online in 2026 [S17].
- The campus mixes conventional buildings, colocation halls and fabric "rapid deployment structures" (tents) [S18]. The first five permanent buildings took two to three years. Five tents of about 125,000 sq ft each went up between April and June 2026 [S20, S21].
- Epoch AI estimates 833 MW of IT power and 31.6 billion USD in November 2026, rising to 1,421 MW and 53.8 billion USD by late 2028 [S18]. That is 37.9 million USD per MW (computed).
- Williams' Socrates South plant, 200 MW behind the meter, was placed in service in late July 2026, according to Epoch AI's reading of Williams' filings [S18]. The plan is two such sites of 200 MW each [S19].
- Williams reported about 1.6 billion USD for committed power generation and associated gas pipeline infrastructure, against 400 MW committed [S71, S20]. That is 4.0 million USD per committed MW (computed: 1,600 / 400), with the pipeline included. Williams later gave about 556 MW of expected ISO capacity [S72] (assumed; second reader's check, not re-read in this pass). The same 1.6 billion USD over 556 MW gives 2.88 million USD per rated MW (computed).
- Tents 16 to 21 were complete in August 2026 but waited for the Socrates North plant [S18].

### xAI Colossus 1 and 2, Memphis, Tennessee (L5)

- Colossus 1 was built in 122 days, by the company's claim, with 100,000 H100 GPUs online at launch [S27, S23]. Its power at the end of the build is reported in conflict, and TechTarget states that the reports conflict [S22]:
  - TechTarget: 300 MW during the 122-day build [S22]. SemiAnalysis (2025) gives about 300 MW, but beside about 200,000 H100/H200 and 30,000 GB200 GPUs, which is the later, expanded cluster [S23].
  - SemiAnalysis (2026): 150 MW in 122 days [S69].
  - Epoch AI: 139 MW of IT power on 2 September 2024 (100,000 H100s online) and 278 MW on 17 February 2025 [S62].
  - The build rate is therefore not established. The sources give 1.14 MW of IT power per day (computed: 139 / 122), 1.23 MW per day (computed: 150 / 122) or 2.46 MW per day (computed: 300 / 122). The "doubled in 92 more days" claim was not found on any page read and is unverified.
- The utility first had 8 MW available. xAI rented 14 truck-mounted generators of about 35 MW, then larger rented turbines [S22]. In September 2024 the utility had approved 50 MW and xAI had requested 100 MW more [S27].
- Epoch AI estimates Colossus 1 at 340 MW of IT power and 12.9 billion USD [S62]. That is 37.9 million USD per MW (computed).
- The utility projected 1 million gal of water per day and 150 MW at full capacity [S27]. Bills show a peak billed site water use of about 381,000 gal per day from 3 August to 4 September 2025 [S25]. The cooling share of that water is not stated.
- xAI planned a wastewater reuse plant. The utility's estimate of probable cost was 200 million USD; xAI had hoped for 80 million USD. Work was paused in April 2026 [S63]. The plant capacity of 13 million gal per day is unverified [S26].
- Colossus 2 began when xAI bought a 1 million sq ft warehouse on 7 March 2025. By 22 August 2025 the site had about 200 MW of cooling [S23].
- Its turbine site at Southaven, Mississippi, ran seven 35 MW turbines in September 2025 [S23]. That is 245 MW (computed). Mississippi permitted 41 permanent turbines in March 2026 [S22].
- Epoch AI estimates 1,246 MW of IT power and 47.2 billion USD in November 2026 [S24]. That is 37.9 million USD per MW (computed). It projects 1,776 MW by early 2027 [S24].

### Microsoft Fairwater, Wisconsin and Atlanta (L5)

- The first Wisconsin datacenter was a 3.3 billion USD pledge. A second of similar size adds 4 billion USD, for more than 7 billion USD in total [S28].
- The site covers 315 acres, with three buildings and 1.2 million sq ft under roof [S30].
- Equipment came online in April 2026. Construction was declared complete, ahead of schedule, on 23 June 2026, about two years after the May 2024 announcement [S29]. Epoch AI dates land clearing to July 2023 and operation to 16 April 2026 [S34].
- Epoch AI estimates 369 MW of IT power and 14.0 billion USD for Building 1 [S34]. That is 37.9 million USD per MW (computed). The 3.3 billion USD pledge over the same 369 MW gives 8.9 million USD per MW (computed, mixed sources). The pledge's scope is not stated; that it excludes the IT hardware is assumed.
- Epoch AI projects 2,347 MW and 88.9 billion USD by 2030 [S34]. Building 2 waits on new gas plants at Oak Creek (1,100 MW) and Paris (128 MW), due between 2027 and mid-2028 [S34].
- More than 90 % of the capacity uses closed-loop liquid cooling filled once. The rest uses outside air and water only on the hottest days [S28, S30]. The site has the second-largest water-cooled chiller plant in the world, by Microsoft's claim [S30].
- Racks run at about 140 kW, and rows at 1,360 kW [S31].
- Fairwater Atlanta began operation in October 2025 with the same design [S32]. Its first fill equals the annual use of 20 homes [S32]. Epoch AI estimates 636 MW of IT power and 24.1 billion USD, in four operational buildings [S35]. That is about 159 MW per building on average (computed: 636 / 4). No 1 GW plan is stated.
- Atlanta runs on grid power with no on-site generation, UPS or dual-corded supply for the GPU fleet [S31].

### AWS Project Rainier, New Carlisle, Indiana (L5)

- Phase 1 broke ground in September 2024 and drew first power in January 2025 [S41]. About 500,000 Trainium2 chips were operating in October 2025 [S37, S41]. That is about 13 months from ground-breaking to chip deployment (computed). The milestone is chip deployment in seven buildings [S38], not phase 1 completion: phase 1 has nine buildings, all operational by June 2026 [S41].
- The campus had seven buildings in October 2025 [S38]. The full plan is 32 buildings, about 6.5 million sq ft, 2.25 GW of grid draw and about 1.96 GW of IT power [S41]. Phase 1 buildings carry about 65 MW of IT power each [S41]. Full build-out is projected no earlier than late 2027 [S41].
- The investment is 11 billion USD [S38, S41]. Its scope is not stated. Over 2.25 GW of planned grid draw it gives 4.89 million USD per MW (computed: 11,000 / 2,250), and over about 1.96 GW of estimated IT power 5.61 million USD per MW (computed: 11,000 / 1,960). Neither is a facility-only cost or a bound.
- Epoch AI estimates 1,037 MW of IT power and 39.3 billion USD in October 2026, rising to 1,925 MW and 72.9 billion USD by early 2028 [S40]. That is 37.9 million USD per MW (computed).
- The buildings are air-cooled. They use no cooling water from October to March, and a few hours a day from April to September [S37, S41]. Phase 1 cooling-water discharge is permitted at 1.58 million gal per day and averages about 0.8 million gal per day; the water is returned to sewer, not evaporated [S41]. The campus PUE is estimated at 1.15 [S41]. AWS states a fleet water usage effectiveness of 0.15 L/kWh [S37].
- AWS pays for about 114 million USD of water and sewer works [S41]. The utility's large-load tariff (I&M, approved February 2025) sets an initial term of at least 12 years after any load ramp of up to five years, and a minimum monthly billing demand equal to the greater of 80 % of the contract capacity for that period and 80 % of the highest monthly billing demand in the preceding 11 months [S74, sheets 21.3 and 21.5; S70, S41]. With 100 MW contracted, a prior 11-month high of 110 MW and a current peak of 70 MW, the floor is 88 MW (computed: max(0.8 x 100, 0.8 x 110)). That is a floor on billed demand in kW, not a floor of 80 % on the invoice. This is the tariff provision; AWS's own contract and bills were not seen.

## Engineering view

- **Unit of delivery (L5).** Campuses are built as repeated buildings, but building size varies by campus. Rainier phase 1 runs at about 65 MW of IT power per building [S41], Abilene at about 103 MW (computed) [S6], Fairwater Atlanta at about 159 MW on average (computed: 636 / 4) [S35], and Epoch AI assigns 369 MW to Fairwater Wisconsin Building 1 [S34]. Colossus 2 reached about 200 MW of cooling in about six months [S23].
- **Power first.** Most campuses build or contract dedicated generation: rented turbines at Colossus 1 [S22], the Southaven turbine site for Colossus 2 [S23], two 200 MW behind-the-meter plants at Prometheus [S19], about 7,540 MW of utility gas plants for Hyperion [S15], new utility gas plants for Fairwater Wisconsin [S34], and on-site turbines at Abilene [S6]. Fairwater Atlanta and Rainier take grid power [S31, S41].
- **Buildings wait for power.** Prometheus tents 16 to 21 were complete in August 2026 but waited for the Socrates North plant [S18]. Fairwater Wisconsin Building 2 had its roof and most cooling by October 2026 but is not projected to operate until 2028; Epoch AI states that the wait is "probably due to power supply", with the gas plants due between 2027 and mid-2028 [S34]. Installed buildings and available power can diverge by a year or more.
- **Long-lead equipment.** In December 2025 GE Vernova expected to reach 80 GW of gas turbine backlog and slot reservation agreements combined by the end of 2025, stretching into 2029 [S75, S59]. The actual year-end figure was 83 GW: 40 GW of backlog and 43 GW of slot reservations [S76]. GE Vernova expects its turbine slots to be sold out through 2030 by the end of 2026, a forecast [S59]. Large power transformers take up to four years [S60]. A campus that needs new generation or a new 500 kV line has a schedule set by these items, not by the buildings.
- **Cooling and water (L5).** Closed-loop liquid cooling with air-cooled chillers gives a one-time fill and small top-ups. Abilene's developer expects routine cooling upkeep of about 1,100 gal per day for the whole campus (computed: 400,000 / 365) [S4]; this is an expectation, not a measurement. Colossus 1's billed site water peaked at about 381,000 gal per day in one billing period [S25]. Rainier phase 1 averages about 0.8 million gal per day of returned, non-evaporated cooling water [S41]. The three values measure different things (expected upkeep, peak billed site water, discharged cooling water), so their ratios do not compare daily cooling use.
- **Cooling as the capacity signal.** Epoch AI estimates IT power from the installed cooling equipment seen in satellite images [S6, S36]. Abilene's 640 chillers total 1,125 MW for 824 MW of IT power [S6], a ratio of 1.37 (computed). Hall and outdoor heat-rejection CFD addresses the margin between installed heat rejection and IT load: hall cases HT-07 to HT-10 and the outdoor recirculation item in AIC-14.
- **Rack density.** Fairwater racks at about 140 kW [S31] sit within the direct-to-chip range covered by the cold-plate cases HT-05 and HT-06 (AIC-03, AIC-13). Rainier's air-cooled Trainium2 racks draw about 27 kW [S41].
- **Energy at campus scale.** A 1 GW campus at full load uses 8.76 TWh per year (computed: 1 GW x 8,760 h). Hyperion at 5 GW would use 43.8 TWh per year (computed). That is 25 % of all United States data centre use in 2023, 176 TWh [S58, S67], and 11 % of world data centre use in 2024, 415 TWh [S57] (computed).

## Economic view

- **Two cost bases.** The Epoch AI model gives 37.9 million USD per MW of IT power at all eight campuses it prices [S6, S10, S18, S24, S34, S35, S40, S62] (computed). The ratio equals Epoch AI's reference capex for a 1 GW AI data centre, 37,883 million USD [S42]. These values are one model coefficient applied to estimated IT power. They are not independent evidence of cost.
- Epoch AI's reference capex splits into servers 21.2, facility 11.4, network 4.9, land 0.17 and utility works 0.16 billion USD per GW [S42]. Servers and network are about 69 % of the total (computed: 26.1 / 37.9). Its earlier split, 30 of 44 billion USD per GW of server power, gives 68 % (computed) [S36].
- Epoch AI annualises the IT equipment over 5 years and the facility over 14 years. The total cost of ownership is 8.5 billion USD per year per GW, of which servers take 60 % [S42].
- **Announced investment, by scope and power basis.** Announced sponsor figures differ in both numerator and denominator, so they are listed separately and not combined into a range:
  - Hyperion joint venture, 27 billion USD, stated scope of buildings and long-lived power, cooling and connectivity (IT excluded), over 2 GW planned: 13.5 million USD per MW (computed) [S11, S17].
  - Abilene joint venture, 15 billion USD, scope not stated (chips owned by Oracle), over 1.2 GW total power: 12.5 million USD per MW (computed) [S3].
  - Fairwater Wisconsin pledge, 3.3 billion USD, scope not stated, over Epoch AI's 369 MW of IT power: 8.9 million USD per MW (computed) [S28, S34].
  - Rainier, 11 billion USD, scope not stated: 4.89 million USD per MW of grid draw, or 5.61 million USD per MW of estimated IT power (computed) [S38, S41].
  - Hyperion, more than 50 billion USD of reported Louisiana investment, scope not stated, over 5 GW: more than 10 million USD per MW (computed) [S12].
- Epoch AI's facility share is 11.4 million USD per MW of IT power [S42]. Soben gives 8 to 10 million USD per MW for cloud halls and up to 17 million USD per MW for GW-scale AI [S44]; whether its GW-scale figure excludes the chips is not established in the passage read. AI data centres cost 7 to 10 % more to build than traditional ones of similar IT capacity in the United States [S43].
- **Power cost, as unit rates on their own bases.** Utility gas plants for Hyperion cost more than 1.3 million USD per MW of plant capacity for the first three and 1.9 to 2.4 million USD per MW for the next seven (computed) [S64, S15]. The Prometheus plants give 4.0 million USD per committed MW including the gas pipeline, or 2.88 million USD per rated MW on the 556 MW basis (computed) [S71, S72]. These rates are per MW of generating capacity. They are not converted into a premium on campus cost, because no campus cost with a matching capacity and scope, free of overlap with the power works, is established.

### Comparison with other mega-projects (L7)

| Project | Size | Cost (USD) | Cost per unit | Build time | Source |
|---|---|---|---|---|---|
| AI campus, Epoch AI model | per MW of IT power | - | 37.9 M/MW, IT included (computed) | Abilene: about 16 months clearing to Building 1, 19 months to phase 1, 29 months to all 8 buildings (Epoch AI) | [S42, S6] |
| AI campus, announced investment | per MW, basis varies by row in the text | 3.3 to 27 bn | 4.9 to 13.5 M/MW across four point estimates (Rainier, Wisconsin, Abilene, Hyperion joint venture); scope differs; not a facility-only range and not a bound on the >10 M/MW regional figure | Rainier: about 13 months ground-breaking to chip deployment; Prometheus: tents about 3 months, permanent halls 2 to 3 years | [S11, S3, S28, S38, S41, S20, S21] |
| Vogtle 3 and 4, nuclear | 2,228 MW (computed: two 1,114 MW units) | more than 30 bn; original 14 bn | at least about 13.5 M/MW (computed: 30,000 / 2,228 = 13.46; lower bound) | about 15 years, 2009 to April 2024 | [S45, S73, S68] |
| Plaquemines LNG | 20 mtpa full project; 13.33 mtpa phase 1 | 23.3 to 23.8 bn whole facility; phase 1 project financing 13.2 bn incl. Gator Express pipeline | about 1,165 to 1,190 per tpa of nameplate (computed); phase 1 financing about 990 per tpa (computed), phase 1 cost not established | about 30 months, FID to first LNG (computed: 934 days, 30.7 months) | [S65, S77, S47, S49] |
| Petrobras P-84 or P-85 FPSO | 225,000 bbl/d oil each | 4.1 bn each | about 18,200 per bbl/d (computed) | contract April 2024, first oil 2029 to 2030 | [S50, S66] |
| Hornsea 2 offshore wind | more than 1.3 GW, 165 turbines | not established | - | fully operational by 1 September 2022 | [S54] |
| United States fixed-bottom offshore wind (reference) | per kW | - | 4.6 (2022 USD) to 5.4 (2023 USD) M/MW | - | [S52, S53] |
| Utility gas plants for Hyperion, first three | 2,262 MW | more than 3 bn | more than 1.3 M/MW (computed) | approved 2025, online 2028 to 2029 | [S15, S64, S13] |

Table 1. AI campus cost and schedule against energy mega-projects. Ranges and computed values are described in the text above.

- Epoch AI's model gives 37.9 million USD per MW of IT power with the IT hardware included. Vogtle 3 and 4 cost at least about 13.5 million USD per MW (lower bound only). A lower bound cannot establish whether the nuclear cost is below 37.9 million USD per MW; the final cost on a stated money-year basis is needed (open question 5). The announced campus figures are not compared with nuclear or wind, because their scope is not established.
- First output: Abilene's first building took about 16 months from land clearing [S6] and Prometheus tents about 3 months [S21], against about 30 months from final investment decision (25 May 2022) [S65] to first LNG at Plaquemines (announced 14 December 2024) [S77, S47]. That is 934 days, or 30.7 months (computed, 365.25 / 12 days per month); the first cargo on 26 December 2024 was 946 days, or 31.1 months, after FID (computed) [S47]. Permanent halls at Prometheus took two to three years [S20], which overlaps the LNG figure. The fastest building phase is months; the slowest permanent build is comparable to an LNG train.
- Epoch AI annualises AI servers over 5 years [S42]. Industry sources put the server replacement cycle at 18 to 36 months [S22]. Both are far shorter than the plant lives of LNG, FPSO, nuclear and wind assets, so a capex-per-MW comparison alone understates the AI campus's annual capital charge.

### Megaproject research applied (L7)

- Flyvbjerg's "iron law of megaprojects" is: over budget, over time, over and over again [S55].
- In Flyvbjerg's database of about 16,000 projects, the average cost overrun is 120 % for nuclear, 75 % for hydro dams, 16 % for fossil plants, 13 % for wind, 8 % for transmission and 1 % for solar. The source ranks solar best and transmission second best, followed by wind and then fossil plants. It reports cost overruns only; it gives no schedule ranking. This comes from a secondary report of Flyvbjerg and Gardner (2023) [S56]. The book's own table should be checked.
- The same work recommends that projects plan slowly, act fast, and build in modules [S56]. Repeated campus buildings fit the modular pattern. Gas plants fall in the fossil class (16 %); transmission lines fall in a low-overrun class (8 %). The judgment that one-off gas plants, 500 kV lines and grid interconnections set the campus delivery risk is an inference of this note, drawn from the site waits at Prometheus and Fairwater Wisconsin [S18, S34], not from S56.
- Colossus 1 shows the speed of a modular build that accepts temporary power [S22]. The same project shows the permitting and community risk of temporary power: turbines, water and pollution became a public dispute [S27].
- The xAI water reuse plant shows an early overrun signal: 200 million USD by the utility's estimate against 80 million USD by xAI's, then a pause [S63].
- None of the AI campuses has a published final cost against a baseline. Their overrun record is not established.

## Open questions

1. Which sponsor figures include land, power plant, substations and IT hardware? Only the Hyperion joint venture states its scope [S11].
2. What IT power is installed and running at each campus at a stated date, measured rather than estimated? Oracle's 618 MW at Abilene [S6] is the only sponsor-stated value found.
3. What are the measured annual water withdrawals and consumption for Hyperion, Colossus 2 and Fairwater?
4. Which IT economic life does each sponsor use? Epoch AI assumes 5 years [S42].
5. What are the final costs of Hornsea 2 and Vogtle 3 and 4 on a common money-year basis?
6. Does Epoch AI's cost per MW change with GPU generation? Its reference model assumes GB200 NVL72 servers [S42], and every campus gives the same 37.9 million USD per MW.

## Continual improvement

**Check next.**

- Find readable copies of the unread sources, or replace them. The unverified values are: the 3.2 billion USD cost of the first three Hyperion plants, the 13 million gal per day reuse plant and the "doubled in 92 days" claim for Colossus 1. The second reader located published versions of all three (S&P Global, DatacenterDynamics, Tesla's ERCOT presentation); they are claims, and completion, actual flows and the date are not confirmed.
- Confirm the Williams 556 MW ISO capacity [S72] against the filing.
- Pull the sponsor filings that state scope: the Louisiana PSC docket U-37425 for Hyperion power, the Williams filings for Socrates, and the Georgia PSC final cost filing for Vogtle.
- Add cost per MW from Cushman & Wakefield and JLL indices, with their scope (shell and core, fit-out, IT).
- Track the Epoch AI entries: their IT power and cost values changed between April and December 2026.
- Reconcile these values with AIC-05 (power chain lead times) and AIC-12 (economics ladder) in the digest pass.

**What would change the conclusions.**

- A sponsor disclosure of cost and IT power with a stated scope would replace the model ratio of 37.9 million USD per MW.
- Measured water data showing evaporative cooling at Abilene or Fairwater would remove the closed-loop water finding.
- A completed campus with a published baseline and overrun would test whether the AI campus behaves like the modular classes (wind, solar) or the one-off classes (nuclear, hydro).
- A turbine and transformer supply that catches up with demand would move the schedule constraint back from power to buildings.
