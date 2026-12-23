# AIC-11 Gigawatt campuses and mega-project delivery

Issue: #5855, work package AIC-11. Checked 22 Dec 2026. Levels L5 (campus) and L7 (mega-project delivery and economics).

## Executive summary

Five AI campuses were reviewed from public sources: Stargate at Abilene, Meta Hyperion and Prometheus, xAI Colossus 1 and 2, Microsoft Fairwater, and AWS Project Rainier. Each is planned at 1 GW or more. Hyperion is planned at 5 GW.

No sponsor publishes a cost per MW with its scope stated. The independent tracker most often quoted (Epoch AI) gives the same ratio, 37.9 million USD per MW of IT power, for all four campuses it prices. That ratio is a model output that includes the IT hardware. It is not a disclosed cost. Disclosed sponsor figures that appear to exclude the IT hardware give about 5 to 14 million USD per MW. That range matches published facility cost benchmarks of 8 to 17 million USD per MW.

Build times are short when measured per building. Colossus 1 was claimed at 122 days and about 300 MW. Abilene had about 0.3 GW operating within about two years of the start of its build-out timeline. Rainier came online about 14 months after it was announced. A nuclear plant of similar size (Vogtle 3 and 4) took about 15 years. An LNG train took about 30 months from final investment decision to first LNG.

The schedule constraint is power, not buildings. Each campus brings its own gas generation or a dedicated utility build. Gas turbine order books run into 2029 and large transformers take up to four years. The buildings are modular and repeated. In the published megaproject data, modular classes (solar, wind, transmission) overrun least. The power plant and grid work are the non-modular part, and they carry the larger delivery risk.

Water use depends on the cooling choice. The closed-loop designs (Abilene, Fairwater) report a one-time fill and small top-ups. Evaporative or partly evaporative sites report hundreds of thousands to millions of gallons a day.

**Source limit.** No page was opened in full during this pass; the fetch tool could not reach any host. Every value comes from a search summary of the cited page. All sources are therefore marked `located_not_read`. A second reader shall confirm each value before merge.

Tables are in `aic-11-gigawatt-campuses.records.yaml`; sources are in `aic-11-gigawatt-campuses.sources.yaml`.

## Findings by campus

### Stargate, Abilene, Texas (L5)

- The campus has eight buildings, about 4 million sq ft, and 1.2 GW of total power [S2, S1].
- The first two buildings, 980,000 sq ft, support more than 200 MW of IT load for Oracle and OpenAI [S1].
- Epoch AI estimated that four of the eight buildings and about 0.3 GW were operating [S8]. Its timeline for the build-out starts on 31 May 2024 [S7].
- A financing of 11.6 billion USD covers six further buildings [S3]. That is about 1.9 billion USD per building (computed: 11.6 / 6).
- Epoch AI models the site at 31.2 billion USD for 824 MW of IT power [S6], which is 37.9 million USD per MW (computed).
- Cooling is closed-loop and direct to chip, with no evaporative towers. This is the developer's claim [S4, S1].
- The developer states a first fill of 1 million gal per building and about 50,000 gal per building per year for upkeep [S4]. The press reports 8 million gal of city water for the fill [S5]. Campus upkeep is about 400,000 gal per year (computed: 8 x 50,000).

### Meta Hyperion, Richland Parish, Louisiana (L5)

- Meta plans 5 GW in total [S17]. Press reports give 2 GW by 2030 and the full 5 GW around 2032 [S61].
- A joint venture of about 27 billion USD funds the buildings and infrastructure. Blue Owl funds hold 80 % and Meta 20 % [S11]. A later Meta statement puts the investment above 50 billion USD [S12].
- Epoch AI models the site at 78.2 billion USD for 2,064 MW of IT power [S10]. That is 37.9 million USD per MW (computed).
- The 50 billion USD figure over 5 GW gives at least 10 million USD per MW (computed). The scope of that figure is not stated.
- The regulator approved three gas turbine plants of 754 MW each, 2,262 MW in all, for 3.2 billion USD, in August 2025 [S13, S14]. That is 1.41 million USD per MW (computed). The plants are due online in 2028 and 2029 [S14].
- In December 2026 the regulator approved seven more plants, 5,278 MW [S15]. The ten plants total 7,540 MW (computed: 2,262 + 5,278), which is 1.5 times the 5 GW campus load (computed).
- An advocacy group estimates 5 million gal of water per day and states that the figure is hard to verify [S16]. Water use is not established from a sponsor source.

### Meta Prometheus, New Albany, Ohio (L5)

- The cluster is planned at 1 GW and online in 2026 [S17].
- Part of the capacity sits in rapid-deployment structures (tents) that take about three months to build [S21]. Six were reported [S20].
- A behind-the-meter gas plant, Socrates South, 200 MW, entered service in late July 2026, according to Epoch AI's reading of the builder's filings [S18, S19].
- The press reports two 200 MW plants for about 1.6 billion USD [S20]. That is 4.0 million USD per MW (computed). The scope is not stated.
- No campus capex figure was found. Capex per MW for Prometheus is not established.

### xAI Colossus 1 and 2, Memphis, Tennessee (L5)

- Colossus 1 reached its first 100,000 GPUs in 122 days, then doubled in about 92 more days. These are company claims [S22].
- A report cited by TechTarget gives about 300 MW at the end of the 122 days [S22]. That is about 2.5 MW per day (computed: 300 / 122).
- Rented gas turbines carried the load until the grid connection was built [S22]. The utility stated 150 MW of grid supply in 2024 [S27].
- The utility projected 1 million gal of water per day at full capacity [S27]. Bills show a peak of about 381,000 gal per day in August and September 2025 [S25].
- xAI is funding a recycled wastewater plant of up to 13 million gal per day [S26]. Its reported cost rose from 80 million USD to about 200 million USD [S25].
- Colossus 2 began when xAI bought its site on 7 March 2025 [S23]. A report gives 200 MW in about six months [S22].
- Its gas turbine site at Southaven, Mississippi, has seven operating turbines of about 245 MW in total [S23].
- Epoch AI estimates 1,246 MW of IT power and 47.2 billion USD [S24]. That is 37.9 million USD per MW (computed).
- In January 2026 Epoch AI stated that the site's cooling could not run 550,000 Blackwell GPUs at full power [S24]. The installed load against cooling capacity is therefore not established.

### Microsoft Fairwater, Wisconsin and Atlanta (L5)

- The first Wisconsin datacenter was a 3.3 billion USD pledge. A second, similar datacenter adds 4 billion USD, for more than 7 billion USD in total [S28].
- The site covers 315 acres [S33].
- The first building was operating in April 2026. Construction was complete in June 2026, ahead of schedule [S29, S34].
- Microsoft does not publish the site power. Capex per MW from disclosed figures is not established.
- Epoch AI forecasts more than 100 billion USD for Fairwater at completion, IT hardware included [S36].
- More than 90 % of the capacity uses closed-loop liquid cooling filled once. The rest uses outside air and water only on the hottest days [S28]. The site has the second-largest water-cooled chiller plant in the world, by Microsoft's claim [S30].
- Racks run at about 140 kW, and rows at 1,360 kW [S31].
- Fairwater 2 at Atlanta began operation in October 2025 with the same design [S32]. Epoch AI estimates 636 MW of IT power [S35].

### AWS Project Rainier, New Carlisle, Indiana (L5)

- AWS announced an 11 billion USD Indiana investment in April 2024 [S38]. The site came online in June 2025 [S39], about 14 months later (computed).
- Phase 1 ended with nearly 500,000 Trainium2 chips [S37].
- The full site is planned at 30 buildings and up to 2.2 GW [S39]. Full build-out is projected no earlier than late 2027 [S41].
- 11 billion USD over 2.2 GW gives 5.0 million USD per MW (computed). The 11 billion USD was announced before the 2.2 GW plan, so this ratio is a lower bound of unknown scope.
- Epoch AI priced the site at 15.1 billion USD for 398 MW of IT power in December 2025 [S40]. That is 37.9 million USD per MW (computed).
- Cooling uses outside air and no water-intensive methods, by AWS's claim [S39]. AWS states a fleet water usage effectiveness of 0.15 L/kWh [S39].

## Engineering view

- **Unit of delivery (L5).** Each campus is built as repeated buildings of about 70 to 250 MW. Abilene phase 1 delivered two buildings and about 200 MW [S1]. Colossus 2 delivered 200 MW in about six months [S22]. Rainier plans 30 buildings for 2.2 GW [S39], about 73 MW each (computed).
- **Power first.** Every campus reviewed builds or contracts dedicated generation: rented turbines at Colossus 1 [S22], a 245 MW turbine site at Colossus 2 [S23], a 200 MW behind-the-meter plant at Prometheus [S19], 7,540 MW of utility gas plants for Hyperion [S13, S15], and gas at Abilene [S2].
- **Long-lead equipment.** Gas turbine order books ran into 2029 at the end of 2025 [S59]. Large power transformers take up to four years [S60]. A campus that needs new generation or a new 500 kV line has a schedule set by these items, not by the buildings.
- **Cooling and water (L5).** Closed-loop liquid cooling with dry or chiller heat rejection gives a one-time fill and small top-ups. Abilene states about 1,100 gal per day for the whole campus (computed: 400,000 / 365) [S4]. Colossus 1 bills peaked at about 381,000 gal per day [S25]. The cooling choice moves daily water use by more than two orders of magnitude between these two sites (computed: 381,000 / 1,100).
- **Cooling margin.** Epoch AI's statement that Colossus 2 lacks the cooling for full GPU power [S24] shows that installed IT and installed heat rejection can diverge. Hall and outdoor heat-rejection CFD addresses this question: hall cases HT-07 to HT-10 and the outdoor recirculation item in AIC-14.
- **Rack density.** Fairwater racks at about 140 kW [S31] sit within the direct-to-chip range covered by the cold-plate cases HT-05 and HT-06 (AIC-03, AIC-13).
- **Energy at campus scale.** A 1 GW campus at full load uses 8.76 TWh per year (computed: 1 GW x 8,760 h). Hyperion at 5 GW would use 43.8 TWh per year (computed). That is 25 % of all United States data centre use in 2023, 176 TWh [S58], and 11 % of world data centre use in 2024, 415 TWh [S57] (computed).

## Economic view

- **Two cost bases.** The Epoch AI model gives 37.9 million USD per MW of IT power at Abilene, Hyperion, Colossus 2 and Rainier [S6, S10, S24, S40] (computed). The identical ratio shows that one model coefficient produced all four values. These numbers are not independent evidence of cost.
- Epoch AI's generic split is 44 billion USD per GW of server power: 30 billion USD of IT hardware and 14 billion USD of other cost [S8]. IT hardware is therefore about 68 % of the total (computed: 30 / 44).
- **Facility only.** The disclosed sponsor figures, when divided by planned power, give 5.0 (Rainier), at least 10 (Hyperion at 50 billion USD over 5 GW) and about 13.5 (Hyperion joint venture, 27 billion USD over the 2 GW 2030 phase) million USD per MW (all computed; scope assumed to exclude IT). Benchmarks give 8 to 10 million USD per MW for cloud halls and up to 17 million USD per MW for GW-scale AI [S44]. Liquid cooling adds 7 to 10 % for United States sites [S43, S42].
- **Power cost.** Utility gas turbine plants for Hyperion cost 1.41 million USD per MW (computed) [S13]. The press figure for the Prometheus behind-the-meter plants gives 4.0 million USD per MW (computed) [S20]. Dedicated generation therefore adds about 14 to 40 % to a facility-only cost of about 10 million USD per MW (computed: 1.41 / 10 and 4.0 / 10).

### Comparison with other mega-projects (L7)

| Project | Size | Cost (USD) | Cost per unit | Build time | Source |
|---|---|---|---|---|---|
| AI campus, Epoch AI model | per MW of IT power | - | 37.9 M/MW, IT included (computed) | 1 to 2 years per phase | [S6, S10, S24, S40] |
| AI campus, facility only | per MW | - | 5 to 17 M/MW | 3 to 14 months per building | [S44, S38, S21, S39] |
| Vogtle 3 and 4, nuclear | 2,228 MW (computed) | more than 30 bn; original about 14 bn | more than 13.5 M/MW (computed) | about 15 years, 2009 to 2024 | [S45, S46] |
| Plaquemines LNG | 20 mtpa nameplate | 23.3 to 23.8 bn | about 1,165 to 1,190 per tpa (computed) | about 30 months, FID to first LNG | [S47, S48, S49] |
| Petrobras P-84 or P-85 FPSO | not established | 4.1 bn each | not established | 36 to 40 months newbuild; 24 to 27 months on a standard hull | [S50] |
| Hornsea 2 offshore wind | 1.32 GW | not established | - | full operation August 2022 | [S54] |
| United States fixed-bottom offshore wind (reference) | per kW | - | 4.6 to 5.4 M/MW | - | [S52, S53] |
| Utility gas CT plants for Hyperion | 2,262 MW | 3.2 bn | 1.41 M/MW (computed) | approved 2025, online 2028 to 2029 | [S13, S14] |

Table 1. AI campus cost and schedule against energy mega-projects. Ranges and computed values are described in the text above.

- A GW-scale AI campus costs more per MW than a nuclear plant when the IT hardware is included (37.9 against more than 13.5 million USD per MW, computed). Without the IT hardware, the facility cost per MW is comparable to offshore wind and below nuclear.
- The AI campus is the fastest to first output of the projects compared. The building phase is months, not years.
- The economic life of the IT hardware is not established from the sources searched. It is much shorter than the plant lives assumed for LNG, FPSO, nuclear and wind assets, so a capex-per-MW comparison alone understates the AI campus's annual capital charge.

### Megaproject research applied (L7)

- Flyvbjerg's "iron law" states that megaprojects run over budget, over time and under benefits, again and again [S55].
- In a database of about 16,000 projects, the mean cost overrun is 120 % for nuclear, 75 % for hydro dams, 16 % for fossil plants, 13 % for wind, 8 % for transmission and 1 % for solar. This comes from a secondary report of Flyvbjerg and Gardner (2023) [S56]. The book's own table should be checked.
- The same work recommends that projects plan slowly, act fast, and build in modules [S56]. Repeated campus buildings fit the modular class. The dedicated gas plants, 500 kV lines and grid interconnections are one-off works, so they belong to the higher-overrun classes.
- Colossus 1 shows the speed of a modular build that accepts temporary power [S22]. The same project shows the permitting and community risk of temporary power: turbines, water and pollution became a public dispute [S27].
- None of the AI campuses has a published final cost against a baseline. Their overrun record is not established.

## Open questions

1. Which sponsor figures include land, power plant, substations and IT hardware? Without a stated scope, no disclosed cost per MW is comparable.
2. What IT power is installed and running at each campus at a stated date, measured rather than estimated?
3. What are the measured annual water withdrawals and consumption for Hyperion, Colossus 2 and Fairwater?
4. What is the economic life of the IT hardware used in each campus model, and what refresh capex follows?
5. What are the final costs of Hornsea 2 and Vogtle 3 and 4 on a common money-year basis?
6. What does a P-84-class FPSO produce, so that a cost per barrel per day can be computed?
7. Does the campus cost model in Epoch AI scale with GPU generation? The identical 37.9 million USD per MW suggests one fixed coefficient.

## Continual improvement

**Check next.**

- Open every source and confirm each value. Change `status` to `read` only after the page is read. This pass could not fetch any page.
- Pull the sponsor filings that state scope: the Louisiana PSC docket U-37425 for Hyperion power, the Williams filings for Socrates, and the Georgia PSC final cost filing for Vogtle.
- Add cost per MW from Cushman & Wakefield and JLL indices, with their scope (shell and core, fit-out, IT).
- Reconcile these values with AIC-05 (power chain lead times) and AIC-12 (economics ladder) in the digest pass.

**What would change the conclusions.**

- A sponsor disclosure of cost and IT power with a stated scope would replace the model ratio of 37.9 million USD per MW.
- Measured water data showing evaporative cooling at Abilene or Fairwater would remove the closed-loop water finding.
- A completed campus with a published baseline and overrun would test whether the AI campus behaves like the modular classes (wind, solar) or the one-off classes (nuclear, hydro).
- A turbine and transformer supply that catches up with demand would move the schedule constraint back from power to buildings.
