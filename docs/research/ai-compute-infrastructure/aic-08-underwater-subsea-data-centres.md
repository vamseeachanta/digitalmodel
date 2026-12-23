# AIC-08 Underwater and subsea data centres

Issue: #5855. Work package AIC-08. Level: L6 (alternative site). Checked: 22 Dec 2026. Sources: `aic-08-underwater-subsea-data-centres.sources.yaml`. Project register and cost claims: `aic-08-underwater-subsea-data-centres.records.yaml`.

## Executive summary

Underwater data centres have moved from a research test to a small commercial niche, and only in China. Microsoft's Project Natick proved the idea between 2015 and 2020: its Orkney vessel ran 864 servers at 240 kW for two years in dry nitrogen at one atmosphere, and its servers failed at about one-eighth the land rate [U1][U2]. Microsoft then stopped the project in 2024 and said it is building no more [U6][U8]. Highlander's HiCloud subsidiaries now run the only commercial units: seabed modules at 35 m off Lingshui, Hainan, since 2022-2023 [U11][U12][U15], and a 24 MW wind-powered project off Shanghai Lingang, whose 2.3 MW first phase entered service in 2026 [U11][U18][U19][U20]. The Lingang unit is a hybrid: a steel cylinder partly under water, carried on a piled jacket with a dry topside, not a sealed seabed pod [U19]. Subsea Cloud and NetworkOcean are US start-ups with large claims and little public evidence of deployment; NetworkOcean met permit objections in San Francisco Bay in 2024 and moved to a floating solar barge [U27][U28][U29]. "Riser Cloud" exists: RISERCLOUD INC. signed a non-binding letter of intent with Orcadian Energy on 14 Dec 2026 for a North Sea concept study, plans a first ocean deployment in February 2027, and has deployed nothing commercially [U30].

The engineering is sound at small scale. Heat rejection is pumped on the seawater side in every design with published detail: Natick pumped a freshwater loop to hull heat exchangers [U7], and Lingang uses a passive refrigerant thermosiphon inside but four seawater lift pumps of about 540 m3/h with a 5 °C rise [U19]. Only Subsea Cloud claims fully passive cooling, in a fluid-filled, pressure-balanced pod [U24][U25]. The thermal plume is expected to be small near a sub-megawatt pod (at most a few thousandths of a degree a few metres downstream of Natick, the team's estimate [U7]; less than 1 °C within 2 m at Hainan, a company claim [U12]), but a 5 °C outfall rise at Lingang is enough for independent scientists to call the biological risk real though local [U14]. The hard problems are servicing, retrieval, permits and security, not cooling.

The economics are mostly claims. The Lingang project works out at about USD 9.3-10.0 million per MW of planned capacity (computed from CNY 1.6 billion for 24 MW [U11][U19]), close to the USD 17.6 million per MW land benchmark reported for 2026 [U36], and the energy saving claimed there is 22.8 % [U17][U20]. Start-up claims of USD 1 million per MW [U25] cannot be checked. Underwater sites suit modest, stable, lights-out workloads near coastal cities and cables; they do not suit gigawatt AI training, where hardware is refreshed every year or two [U14].

## Findings

### F1 Microsoft Project Natick, phases 1 and 2 (L6)

- Phase 1, the "Leona Philpot", ran 105 days from August 2015 at 11 m depth off San Luis Obispo, California, in water at 14 to 18 °C [U7]. Wikipedia gives the depth as 30 ft [U6]. It held one rack of servers and dummy loads in an oxygen-free, dehumidified atmosphere [U7]. It went back to Redmond in December 2015 for analysis [U4].
- Phase 1 cooling was pumped: rack heat exchangers moved heat to a liquid "likely ordinary water", which was pumped to heat exchangers outside the hull [U7]. The cooling energy overhead was "just 3 percent" [U7].
- Phase 1 found that crabs and fish gathered within 24 hours, and the external heat exchangers stayed clean through the deployment [U7].
- Phase 2, "Northern Isles", was designed, built and deployed by Naval Group and Naval Energies [U3][U5]. It was deployed in June 2018 at the European Marine Energy Centre off Orkney and retrieved in July 2020 [U3].
- The vessel is 12.2 m long and 2.8 m in diameter, on a ballasted triangular base 14.3 m by 12.7 m [U2][U5]. It sat at 117 ft (35.7 m) [U5].
- It held 12 racks, 864 servers with FPGA acceleration and 27.6 PB of disk, drawing 240 kW [U2]. That is 20 kW per rack (computed: 240 kW / 12 racks).
- The atmosphere was "one atmosphere of dry nitrogen" [U2][U5]. The planned maintenance-free life was "up to five years" [U2], and factory to operation took "less than 90 days" [U2].
- The vessel took power by cable from the Orkney grid, described by Microsoft as 100 % renewable [U2][U5]. A January 2023 BBC correction, seen only in search results, says about 30 % of Orkney's electricity in the prior year came from the mainland [U39].
- Microsoft reported a failure rate one-eighth that of a land control group [U1][U5]. ITPro gives 6 failures among 855 submerged servers against 8 among 135 on land [U8]. That is 0.70 % against 5.9 %, a ratio of about 1 to 8.4 (computed from [U8]).
  - Evidence or claim: the ratio is measured, but on one vessel and a small control group. The cause (nitrogen and no human handling) is the team's hypothesis, not a finding [U5].
- Deployment and retrieval used a gantry barge with winches between pontoons. Each end took a full day in "atypically calm seas" [U5].
- Microsoft confirmed in June 2024 that Natick was inactive with no servers under water [U6]. Noelle Walsh of Microsoft said "it worked" and that the learning on operations below sea level, vibration and server impacts would be applied elsewhere [U8]. No public reason beyond that was given.

### F2 Highlander / HiCloud, Hainan (L6)

- The operator is a HiCloud company of the Highlander group [U15][U19]. The Hainan site is in Qingshui Bay, Lingshui [U14].
- Start date is reported inconsistently: "put into operation in December 2022" [U11], launch reported in December 2023 [U10], and "nearly three years" of operation by March 2026 [U12].
- Each module weighs about 1,300 t and sits at 35 m [U10][U15]. One source says "over 30 meters" [U11].
- Each module holds 24 racks for 400 to 500 servers [U15]. The design life is reported as 25 years [U10].
- Three capsules were in place in 2023. The plan is 100 capsules at a total cost of CNY 5.6 billion (USD 830 million) [U14]. That is CNY 56 million per capsule (computed). A further module was added in early 2025, reported only in search results [U16].
- The company claims "zero server failures" and no on-site maintenance since launch [U11], and "zero failures, zero incidents" after 40 months [U14]. These are claims; no failure data are published.
- Cooling is described only as "the natural flow of seawater" and "heat exchange with seawater" [U12]. Scientific American describes the general design as seawater pumped through a radiator on the back of each rack [U13]. Whether Hainan is pumped or passive is not published.
- The atmosphere is described as "dust-free, oxygen-free" with constant humidity and stable pressure [U12]. The gas and pressure are not stated.
- The system has seabed modules, power distribution stations, optoelectronic composite cables and an onshore control station with fewer than 10 staff [U12].
- Claimed savings for phase 1 at full load against a land data centre of the same size: 26,000 t of water and 3.4 million kWh a year [U12]. The company also claims over 30 % higher energy efficiency [U12].
- Thermal plume claim: water within 2 m of the modules rises less than 1 °C [U12][U14]. HiCloud did not answer data requests [U14].
- Computing capacity is claimed as over 675 PFLOPS [U11].

### F3 HiCloud, Shanghai Lingang wind-powered unit (L6)

- A tripartite agreement in June 2025 set up a CNY 1.6 billion, two-phase project of 24 MW: a 2.3 MW demonstration, then 24 MW [U11][U17].
- Dates differ by source: phase 1 expected in September 2025 [U11]; construction complete in October 2025 [U18]; in service February 2026 [U19]; "officially entered operation" in May 2026 [U20].
- The site lies between phases one and two of the Lingang offshore wind farm, about 10 km [U20] or 13 km [U19] off Nanhui Point.
- The structure is a hybrid [U19]:
  - a dry topside module 21 m by 21 m, 464 t, two storeys, 24.2 m above mean sea level;
  - a submerged steel cylinder 14 m in diameter and 17 m high, with a 20 mm Q355D shell;
  - four rack decks of 48 racks, 192 racks in all, at about 12 kW per rack;
  - a 17 m by 17 m jacket on four piles, 2 m in diameter and 60 m long.
- 192 racks at 12 kW give 2.30 MW (computed), which matches the 2.3 MW first phase [U11]. Scientific American gives 198 racks [U13].
- Cooling [U19]:
  - rack heat evaporates refrigerant in copper pipes; the vapour rises to a seawater heat exchanger, condenses and returns "without pumping";
  - the seawater side has four lift pumps, about 540 m3/h at full load, with a temperature rise of up to 5 °C;
  - intake and discharge are below low water; the water is dosed with electrolytic sodium hypochlorite, with outfall residual chlorine below 0.1 mg/L.
- The sea-use assessment gives the same flow as 150 L/s at 5 °C above intake [U14]. 540 m3/h is 150 L/s, so the two sources agree (computed).
- Power: two 35 kV composite subsea cables of about 731 m and 861 m, each feeder 3,150 kVA, reusing wind-farm cables; the grid covers shortfall, and three 1.6 MW diesel sets stand by on shore [U19]. Green power share is reported as above 95 % [U19][U14] or 97 % [U13].
- Efficiency claims: PUE "around 1.15" [U17][U18], design PUE no higher than 1.15 [U19]; electricity use down 22.8 %, freshwater use eliminated, land use down more than 90 % [U17][U20]; cooling share down from 40-50 % of power to under 10 % [U11].
- Operation is normally unattended, with two to three service visits a quarter and a 5 t crane on the topside [U19].

### F4 Subsea Cloud (L6)

- Subsea Cloud calls itself an "underwater landlord" offering colocation [U40].
- Its pod is fluid-filled and pressure-balanced. The company says "we fill the whole pod with fluid" instead of using thick walls, and that there are "absolutely no active parts" in the cooling [U24]. The website says servers sit in a "non-conductive fluid" with "passive, free cooling" [U25].
- Pod claims: a 20 ft by 8.5 ft unit with 16 racks and 826 servers, 0.5 to 1.8 MW per unit, and 125 to 150 kW per rack (the site gives both) [U25].
- Announced projects in 2022 [U21][U22]:
  - "Jules Verne" off Port Angeles, Washington, at about 9 m, 800 servers;
  - "Njord01" in the Gulf of Mexico, at about 250 m;
  - "Manannan" in the North Sea, at about 200 m.
- Status: InformationWeek said in 2023 that "several" were in operation but the company would not say where [U24]. Wired reported in 2024 that it runs about 13,500 servers at undisclosed sites in Southeast Asia and planned its first GPUs for 2025 [U27]. Its clients page names no clients [U26]. No public source confirms any named pod in operation.
- Its claims are labelled as claims: 90 % lower build cost [U21][U22]; USD 1 million per MW against USD 7 million on land [U25], or USD 0.6 million against USD 6 million in 2022 [U23]; up to 98 % lower latency; 40 % lower power and emissions [U22]; 25 to 30 year life [U24][U25]; cable laying at €1,700 a mile against €165,000 on land [U21].
- Permits: the company says it "secured a permit for each site" [U27] and that permits take "anywhere from two weeks to five years" [U24].

### F5 NetworkOcean (L6)

- NetworkOcean was founded in 2023 in San Francisco and joined Y Combinator in summer 2024 [U29].
- In August 2024 it announced a 0.5 MW capsule to be sunk "just below the surface" of San Francisco Bay within a month [U27].
- The Bay Conservation and Development Commission (BCDC) and the San Francisco Regional Water Quality Control Board told the company that testing without permits could break the law. BCDC fines can reach hundreds of thousands of dollars [U27]. Army Corps sign-off would also be needed [U27].
- Company claim: modelling shows a 2 °F rise over an 8 ft² area, and 0.004 °F over the water body [U27]. A former water board official gave the Bay benchmark as no more than 4 °F rise [U27].
- Scientists warned that even slight heating could feed harmful algae and attract invasive species [U27][U28].
- The design relied on the shell to supplement internal cooling, after a plan to pump seawater was dropped [U27].
- The company claimed 2,048 H100 GPUs were available [U27]. At 0.5 MW that would be 244 W per GPU (computed), too little for a full GPU server, so the figure is probably fleet capacity, not one capsule. Check against AIC-01.
- By 2025-2026 it had moved to floating solar data centres. Its YC page says it "powered an H100 in the bay" [U29]. A 20 kW floating solar array powering one H100 is reported only in search results [U37].
- No permit for an underwater test and no underwater deployment was found.

### F6 "Riser Cloud" (L6)

- **Finding: a company of this name exists.** RISERCLOUD INC. ("risercloud") is a named party to a non-binding, non-exclusive letter of intent with Orcadian Energy plc, announced by RNS on 14 Dec 2026 [U30]. Its CEO is Manuel Zarfl [U30].
- The concept is modular data centres that hang in the water column next to offshore power plants. They are cooled by the sea and fuelled by offshore gas. Compute is fitted into standard riser joints on shore, then tested, sealed and lowered "in the same way offshore oil wells are constructed" [U30].
- The letter covers a concept study in 2027 for the Earlham and Orwell gas fields in the UK Southern North Sea, and a potential 200 MW offshore power station [U30]. Any gas dedication needs NSTA field development plan approval, final investment decision and a gas sales agreement [U30].
- Evidence against claim: the RNS states that risercloud's technology "has yet to be commercially deployed", and that an initial ocean deployment is planned for February 2027 [U30]. Orcadian calls the concept early stage [U30].
- Not confirmed:
  - Y Combinator backing is stated in the RNS [U30], but no YC company page was found on 22 Dec 2026 [U33];
  - posts on X say it is Houston-based, in YC's W27 batch, aims at over 100 GW, and estimates USD 29.6 million per MW against USD 50 million on land; these were seen only in search results [U31];
  - its website could not be read [U32].
- Nothing was found under the spelling "Riser Cloud" other than this company; "Rising Cloud" (Phoenix) and the EU "RISER" project are unrelated [U41].

### F7 Pressure housing and atmosphere (L6)

- Two approaches are in use:
  - 1 atm dry housings with inert or oxygen-free gas: Natick (dry nitrogen) [U2] and Hainan (oxygen-free) [U12];
  - pressure-balanced, fluid-filled pods: Subsea Cloud [U24][U25].
- Hydrostatic load at Natick's 35.7 m is about 0.36 MPa gauge (computed: 1025 kg/m3 x 9.81 m/s2 x 35.7 m). On a 2.8 m diameter, the hoop membrane force is about 503 N per mm of length (computed: pD/2). A 10 mm wall would see about 50 MPa (computed; 10 mm is an illustrative assumption, as the wall thickness is not published).
- For the Lingang cylinder, take the base at 17 m: 0.17 MPa gives a hoop membrane stress of about 60 MPa in the 20 mm shell (computed: 0.171 MPa x 14,000 mm / (2 x 20 mm)) [U19]. That is well below the nominal 355 MPa of grade Q355D.
- The classical elastic buckling pressure of a long, unstiffened cylinder, 2E/(1-ν²)(t/D)³, is only about 1.3 kPa for this shell (computed with E = 206 GPa and ν = 0.3, both assumed). So buckling, not stress, governs. The four rack decks and any ring frames must carry it, and the shell design depends on frame spacing.
- Nitrogen keeps corrosion and humidity low [U5]. Fluid filling removes the pressure difference but adds the costs of fluid compatibility, fluid weight and harder servicing. These trade-offs are not costed in any source.

### F8 Passive against pumped heat rejection (L6)

- Every design with public detail uses pumps somewhere, except Subsea Cloud's claim [U7][U19][U24].
- Lingang shows the practical split: a passive two-phase thermosiphon inside, and pumped seawater outside [U19].
- The seawater pumps at Lingang reject about 3.07 MW at full flow (computed: 1025 kg/m3 x 0.150 m3/s x 3.99 kJ/kg K x 5 K; seawater specific heat assumed). That is about 1.33 times the 2.3 MW IT load, which leaves margin or allows for phase-2 growth.
- Passive rejection through the hull alone at Natick would need about 2.0 kW/m2 (computed: 240 kW over about 120 m2 of hull, cylinder plus ends). With an assumed natural-convection film coefficient of 200 to 500 W/m2 K, the hull would run 4 to 10 K above the sea. That is workable for 20 kW racks only with good internal transport. The coefficients are assumptions; this is a CFD item (HT-14).
- Biofouling of heat exchangers was negligible in a 105-day test [U7]. Two years of data at Orkney were not published. Lingang doses hypochlorite [U19]; Hainan uses anti-fouling paint, which scientists warn could flake off [U14].

### F9 Retrieval, cables, permits, plumes and security (L6)

- Retrieval: Natick needed a gantry barge and calm seas, a day each way [U5]. Subsea Cloud claims retrieval within 2 h of reaching site [U25]; NetworkOcean claimed service in under an hour [U27]. Hu Zhenyu, an independent institute director, says repairs after a typhoon or cable damage could take days or weeks, against hours on land [U14].
- Lingang avoids most retrieval by keeping a dry topside with a crane and quarterly visits [U19].
- Cables: hybrid power and fibre cables are standard (Hainan [U12]; Lingang 35 kV [U19]). Hainan's landing stations for international submarine cables are a siting advantage [U12].
- Permits:
  - Natick used a consented test site (EMEC) [U3];
  - Lingang has a sea-use assessment [U14][U19];
  - NetworkOcean was stopped for lack of permits [U27].
  - Environmental assessments in China focus on construction, not operation [U14].
- Plumes: at most a few thousandths of a degree a few metres downstream of Natick, an estimate by the team, not a published measurement [U7]; less than 1 °C within 2 m at Hainan, a claim [U12]; 5 °C at the Lingang outfall [U14][U19]. Prof. John Abraham says a 4-5 °C rise "can certainly matter biologically" but the risk is "geographically quite limited" [U14].
- Security: the AquaSonic study (University of Florida and University of Electro-Communications, IEEE S&P 2024) used a pool speaker at about 5 kHz to cut RAID 5 throughput by 17 % to 100 %, and by 61 % from 6.35 m in open water [U34][U35]. Sound-proofing raised server temperatures too much; a machine-learning detector reached 98.2 % true positives with no false positives [U34][U35].

## Engineering view

- At up to a few megawatts per site, an underwater data centre is ordinary subsea and marine engineering: a stiffened shell, a heat exchanger, a cable and a retrieval plan.
- The governing items are buckling of thin shells, heat-exchanger fouling over years, cable and connector reliability, and the outfall plume.
- The two working commercial designs differ:
  - Hainan is the sealed seabed module, the Natick pattern;
  - Lingang is a jacket-mounted hybrid that keeps power and access in the dry. It is closer to a small offshore platform than to a pod.
- AI rack densities above 100 kW (see AIC-04) suit liquid-to-liquid heat exchange with seawater. But they also need frequent hardware refresh, which sealed pods cannot give. Fluid-filled immersion pods (Subsea Cloud) suit density better but are unproven in public.
- CFD cross-reference: HT-14 (subsea vessel) should cover the hull film coefficient and the near-field plume. A Lingang-style outfall (150 L/s at +5 °C) is a separate plume case for AIC-14.

## Economic view

| Item | Value | Basis | Source |
|---|---|---|---|
| Lingang capex per MW | USD 9.3-10.0 M/MW | computed: CNY 1.6 bn / 24 MW planned; USD 222.7-240 M | [U11][U19] |
| Hainan capex per module | CNY 56 M | computed: CNY 5.6 bn / 100 modules (plan) | [U14] |
| Land build cost, US and Canada, 2026 | USD 17.6 M/MW (8.9-23.3) | reported, excludes chips | [U36] |
| Subsea Cloud claim | USD 1 M/MW against 7 M on land | company claim | [U25] |
| NetworkOcean claim | USD 10-20 M/MW | company claim | [U28] |
| Riser Cloud claim | USD 29.6 M/MW against 50 M on land | company claim, search result only | [U31] |
| Lingang energy saving | 22.8 % | government statement | [U17][U20] |
| Hainan phase-1 saving | 3.4 GWh and 26,000 t water a year | company claim | [U12] |

- The Lingang figure is the only one tied to a built project. It is about half the land benchmark, but the scope (IT included or not, phase 2 included or not) is not published.
- The operating case rests on cooling energy and free water. A PUE of about 1.15 [U17] is good but is matched by modern liquid-cooled land halls (AIC-04).
- Natick's own lead framed the economics as "if I lose so many servers per unit of time, I'm at least at parity with land" [U5]. Low failure rates matter only if hardware stays in service long enough. AI fleets refresh every year or two [U14], which works against sealed pods.
- The China case is helped by policy: land scarcity on the coast, state-owned partners, and direct coupling to offshore wind [U14][U17].

## Open questions

1. Is Hainan's heat rejection pumped or passive, and what is the module IT power? Without the power, the CNY 56 million per module cannot be turned into cost per MW.
2. What is the scope of the Lingang CNY 1.6 billion: both phases, IT hardware, cables and the jacket?
3. Which Lingang operating date is right: February or May 2026?
4. Is Lingang's 10 m depth the top of the cylinder or the water depth? The water depth is not published.
5. Has any Subsea Cloud pod in US or European waters been permitted or deployed?
6. Did risercloud make its February 2027 ocean deployment, and does a YC listing appear? Recheck after 28 Feb 2027.
7. Were Natick's two-year heat-exchanger fouling and plume data ever published?
8. Is there an independent, published thermal and ecological monitoring record for Hainan or Lingang?

## Continual improvement

- **Check next.**
  - Read the DCD, TechSpot and Live Science items that blocked automated fetches. Confirm the Microsoft June 2024 statement and the Highlander module counts.
  - Recheck risercloud after February 2027 for evidence of a deployment.
  - Look for Chinese-language sea-use assessments for Hainan and Lingang, which may give flows, temperatures and depths.
  - Look for a published Natick technical paper with the phase 2 cooling path and fouling data.
- **What would change the conclusions.**
  - Published failure and refresh data from Hainan over three or more years would test whether sealed pods pay back.
  - A permitted, operating fluid-filled pod at 100 kW or more per rack would show that underwater sites can carry AI density.
  - An independent plume and ecology study showing harm at the 5 °C outfall scale would tighten permits and raise costs.
  - A land cost benchmark for liquid-cooled AI halls well below USD 10 million per MW would remove Lingang's cost advantage.
