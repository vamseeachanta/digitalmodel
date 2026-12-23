# AIC-08 Underwater and subsea data centres

Issue: #5855. Work package AIC-08. Level: L6 (alternative site). Checked: 22 Dec 2026. Sources: `aic-08-underwater-subsea-data-centres.sources.yaml`. Project register and cost claims: `aic-08-underwater-subsea-data-centres.records.yaml`.

## Executive summary

Underwater data centres have moved from a research test to a small commercial niche, and only in China. Microsoft's Project Natick proved the idea between 2015 and 2020: its Orkney vessel ran 864 servers at 240 kW for two years in dry nitrogen at one atmosphere, and its servers failed at about one-eighth the land rate [U1][U2]. Microsoft confirmed in June 2024 that Natick was inactive with no servers under water [U6], and ITPro reported in July 2024 that no more were being built [U8]. Highlander's HiCloud subsidiaries now run the only commercial units: seabed modules at 35 m off Lingshui, Hainan, since 2022-2023 (sources disagree on the start) [U11][U12][U15][U16], and a wind-powered project off Shanghai Lingang planned to reach 24 MW in total, whose 2.3 MW first phase entered service in 2026 [U11][U18][U19][U20][U43]. The Lingang unit is a hybrid in about 6 m of water: a 17 m steel cylinder whose base stands about 2.3 m above the seabed, so most of it is above mean sea level, carried on a piled jacket with a dry topside, not a sealed seabed pod [U42]. Subsea Cloud and NetworkOcean are US start-ups with large claims and little public evidence of deployment; NetworkOcean received permit warnings from San Francisco Bay regulators in 2024, and after permitting stalled it moved to a floating solar barge [U27][U28][U29][U37]. "Riser Cloud" exists: RISERCLOUD INC. signed a non-binding letter of intent with Orcadian Energy on 14 Dec 2026 for a North Sea concept study, plans a first ocean deployment in February 2027, and has deployed nothing commercially [U30].

The engineering is sound at small scale. Heat rejection is pumped in every design with published detail. Natick phase 1 pumped an internal freshwater loop to heat exchangers outside the hull [U7]; Natick phase 2 piped seawater through radiators on the back of each rack and back to the sea [U44]. Hainan combines gravity heat pipes with variable-speed seawater pumps [U45]. Lingang uses a passive refrigerant thermosiphon inside and four seawater lift pumps of about 540 m3/h with a 5 °C rise [U19][U42]. Only Subsea Cloud claims fully passive cooling, in a fluid-filled, pressure-balanced pod [U24][U25]. The thermal plume is expected to be small near a sub-megawatt pod (at most a few thousandths of a degree a few metres downstream of Natick, the team's estimate [U7]; less than 1 °C within 2 m at Hainan, a company claim [U12]), but a 5 °C outfall rise at Lingang is enough for independent scientists to call the biological risk real though local [U14]. The hard problems are servicing, retrieval, permits and security, not cooling.

The economics are mostly claims. The Lingang project works out at about USD 9.3-10.0 million per MW (computed: planned investment of CNY 1.6 billion over 24 MW planned capacity [U11][U19]). That is 53-57 % of the USD 17.6 million per MW land benchmark for 2026 [U47], about half; the scopes are not matched, because the Lingang figure is a plan and its contents are not published. The energy saving claimed there is 22.8 % [U17][U20]. Start-up claims of USD 1 million per MW [U25] cannot be checked. Underwater sites suit modest, stable, lights-out workloads near coastal cities and cables; they do not suit gigawatt AI training, where AI chips may need replacing every year or two (an independent institute director's view [U14]); HiCloud plans a five-year server cycle at Hainan [U45].

## Findings

### F1 Microsoft Project Natick, phases 1 and 2 (L6)

- Phase 1, the "Leona Philpot", ran 105 days from August 2015 at 11 m depth off San Luis Obispo, California, in water at 14 to 18 °C [U7]. Wikipedia gives the depth as 30 ft (9.1 m), which differs from U7's 11 m [U6]. It held one rack of servers and dummy loads in an oxygen-free, dehumidified atmosphere [U7]. It went back to Redmond in December 2015 for analysis [U4].
- Phase 1 cooling was pumped: rack heat exchangers moved heat to a liquid "likely ordinary water", which was pumped to heat exchangers outside the hull [U7]. Seawater did not enter the hull; U7 describes only this freshwater circuit. The cooling energy overhead was "just 3 percent" [U7].
- Phase 1 found that crabs and fish gathered within 24 hours, and the external heat exchangers stayed clean through the deployment [U7].
- Phase 2, "Northern Isles", was designed, built and deployed by Naval Group and Naval Energies [U3][U5]. It was deployed in June 2018 at the European Marine Energy Centre off Orkney and retrieved in July 2020 [U3].
- The vessel is 12.2 m long and 2.8 m in diameter, on a ballasted triangular base 14.3 m by 12.7 m [U2][U5]. It sat at 117 ft (35.7 m) [U5].
- It held 12 racks, 864 servers with FPGA acceleration and 27.6 PB of disk; its "electrical power consumption" is given as 240 kW [U2]. That is 20 kW per rack gross (computed: 240 kW / 12 racks). No separate IT load is published.
- Phase 2 cooling was different from phase 1: "The system pipes seawater directly through the radiators on the back of each of the 12 server racks and back out into the ocean" [U44].
- The atmosphere was "one atmosphere of dry nitrogen" [U2][U5]. The planned maintenance-free life was "up to five years" [U2], and factory to operation took "less than 90 days" [U2].
- The vessel took power by cable from the Orkney grid, described by Microsoft as 100 % renewable [U2][U5]. A January 2023 BBC correction, seen only in search results, says about 30 % of Orkney's electricity in the prior year came from the mainland [U39].
- Microsoft reported a failure rate one-eighth that of a land control group [U1][U5]. ITPro gives 6 failures among 855 submerged servers against 8 among 135 on land [U8]. That is 0.70 % against 5.9 %, a ratio of about 1 to 8.4 (computed from [U8]). U8's 855 leaves 9 of the 864 servers unexplained.
  - Evidence or claim: the ratio is measured, but on one vessel and a small control group. The cause (nitrogen and no human handling) is the team's hypothesis, not a finding [U5].
- Deployment and retrieval used a gantry barge with winches between pontoons. Each end took a full day in "atypically calm seas" [U5].
- Microsoft confirmed in June 2024 that Natick was inactive with no servers under water (Wikipedia, citing Data Center Dynamics of 17 Jun 2024 [U6]). ITPro reported on 19 Jul 2024 that, according to Microsoft, no more underwater data centres are being built [U8]. Noelle Walsh of Microsoft said "it worked" and that the learning on operations below sea level, vibration and server impacts would be applied elsewhere [U8]. No public reason beyond that was given.

### F2 Highlander / HiCloud, Hainan (L6)

- The operator is a HiCloud company of the Highlander group [U15][U19]. The Hainan site is in Qingshui Bay, Lingshui [U14].
- Start date is reported inconsistently, and the reports describe different events:
  - "put into operation in December 2022", a claim by HiCloud's general manager [U11];
  - first launched "at the end of March 2023" [U16];
  - installation of key components completed and assembly under way, reported on 5 Dec 2023; this dates assembly, not commissioning [U10];
  - "nearly three years" of operation by March 2026 [U12].
- Each module weighs about 1,300 t and sits at 35 m [U10][U15]. One source says "over 30 meters" [U11].
- Each module holds 24 racks for 400 to 500 servers [U15]. The design life is reported as 25 years [U10].
- Three capsules were in place in 2023. The plan is 100 capsules at a total cost of CNY 5.6 billion (USD 830 million) [U14]. That is CNY 56 million per capsule (computed). A further module was reported added on 21 Feb 2025 [U16].
- The company claims "zero server failures" and no on-site maintenance since launch [U11], and "zero failures, zero incidents" after 40 months [U14]. These are claims; no failure data are published.
- Cooling: People's Daily Overseas Edition (22 Dec 2026) says the cooling system integrates gravity heat pipes (重力热管), variable-speed seawater pumps (海水泵变频) and group control of air conditioning, with year-round natural seawater cooling [U45]. Heat rejection is therefore pumped on the seawater side. Earlier reports said only "the natural flow of seawater" and "heat exchange with seawater" [U12]; Scientific American describes seawater pumped through a radiator on the back of each rack [U13].
- The atmosphere is described as "dust-free, oxygen-free" with constant humidity and "stable pressure" [U12]. The gas and the internal pressure value are not published.
- The same December 2026 report gives servers replaced on a five-year cycle, a 25-year vessel life and a power usage effectiveness of about 1.12 [U45]. These are operator figures, not independent measurements.
- The system has seabed modules, power distribution stations, optoelectronic composite cables and an onshore control station with fewer than 10 staff [U12].
- Claimed savings for phase 1 at full load against a land data centre of the same size: 26,000 t of water and 3.4 million kWh a year [U12]. The company also claims over 30 % higher energy efficiency [U12].
- Thermal plume claim: water within 2 m of the modules rises less than 1 °C [U12][U14]. HiCloud did not answer data requests [U14].
- Computing capacity is claimed as over 675 PFLOPS [U11].

### F3 HiCloud, Shanghai Lingang wind-powered unit (L6)

- A tripartite agreement in June 2025 set up a CNY 1.6 billion, two-phase project: a 2.3 MW demonstration, then a second phase that will "scale capacity to 24 MW" [U11][U17]. 24 MW is the cumulative total, so phase 2 adds 21.7 MW (computed: 24 - 2.3).
- Dates differ by source: phase 1 expected in September 2025 [U11]; construction complete in October 2025 [U18]; in service February 2026 [U19]; "officially entered operation" in May 2026 [U20]. A Lingang administration report of 5 Aug 2026 also gives May 2026 [U43].
- The site lies between phases one and two of the Lingang offshore wind farm, about 10 km [U20] or 13 km [U19] off Nanhui Point; the sea-use assessment gives 13.05 km at the nearest point [U42].
- Water depth: the sea-use assessment gives a mean depth of about 6 m (to mean sea level) [U42]. The Lingang administration's August 2026 report gives 10 m [U43]. The local design water level at the cylinder is not published.
- The structure is a hybrid [U19][U42]:
  - a dry topside module 21 m by 21 m, 464 t, two storeys; the platform rises 24.2 m above mean sea level [U42];
  - a vertical steel cylinder (立式出水数据舱, a module that stands out of the water) 14 m in diameter and 17 m high, with a 20 mm Q355D shell, four external reinforcing members from topside to foundation, and internal stiffeners [U42];
  - the cylinder base is about 2.3 m above the seabed [U42], so with 6 m mean depth about 3.7 m of its 17 m is below mean sea level (computed: 6 - 2.3), and its top is about 13.3 m above it (computed: 2.3 + 17 - 6);
  - four rack decks of 48 racks, 192 racks in all, at about 12 kW per rack; the bottom deck is 20 mm Q355D, designed for hydrostatic and dynamic pressure, and the other decks are 8 mm [U42];
  - a jacket on four piles, 2 m in diameter [U42]; 17 m by 17 m and 60 m long per [U19].
- 192 racks at 12 kW give 2.30 MW (computed), which matches the 2.3 MW first phase [U11]. Scientific American gives 198 racks [U13].
- Cooling [U19]:
  - rack heat evaporates refrigerant in copper pipes; the vapour rises to a seawater heat exchanger, condenses and returns "without pumping";
  - the seawater side has four lift pumps, about 540 m3/h at full load, with a temperature rise of up to 5 °C;
  - intake and discharge are below low water; the water is dosed with electrolytic sodium hypochlorite, with outfall residual chlorine below 0.1 mg/L.
- The sea-use assessment gives about 540 m3/h at full load and a maximum rise of 5 °C after heat exchange, under extreme summer and winter sea conditions [U42], and 0.15 m3/s at the outfall [U42]; [U14] gives the same 150 L/s. 540 m3/h is 150 L/s, so the sources agree (computed).
- The sea-use assessment's project form gives an investment of CNY 130 million (13000 万元) [U42], against the CNY 1.6 billion for both phases [U11]. What the CNY 130 million covers is not stated.
- Power: two 35 kV composite subsea cables of about 731 m and 861 m, each feeder 3,150 kVA, reusing wind-farm cables; the grid covers shortfall, and three 1.6 MW diesel sets stand by on shore [U19]. Green power share is reported as above 95 % [U19][U14] or 97 % [U13].
- Efficiency claims: PUE "around 1.15" [U17][U18], design PUE no higher than 1.15 [U19]; electricity use down 22.8 %, freshwater use eliminated, land use down more than 90 % [U17][U20]; cooling share down from 40-50 % of power to under 10 % [U11].
- Operation is normally unattended, with two to three service visits a quarter and a 5 t crane on the topside [U19].

### F4 Subsea Cloud (L6)

- Subsea Cloud calls itself an "underwater landlord" offering colocation [U40].
- Its pod is fluid-filled and pressure-balanced. The company says "we fill the whole pod with fluid" instead of using thick walls, and that there are "absolutely no active parts" in the cooling [U24]. The website says servers sit in a "non-conductive fluid" with "passive, free cooling" [U25].
- Pod claims: a 20 ft by 8.5 ft unit with 16 racks and 826 servers, 0.5 to 1.8 MW per unit, and 125 to 150 kW per rack (the site gives both) [U25]. 16 racks at 125-150 kW would be 2.0-2.4 MW (computed), above the 1.8 MW pod figure, so the rack figure is a peak rack capability, not a simultaneous load.
- Announced projects in 2022 [U21][U22]:
  - "Jules Verne" off Port Angeles, Washington, at about 9 m, 800 servers;
  - "Njord01" in the Gulf of Mexico, at about 250 m;
  - "Manannan" in the North Sea, at about 200 m.
- Status: InformationWeek said in 2023 that "several" were in operation but the company would not say where [U24]. Wired reported in 2024 that it runs about 13,500 servers at undisclosed sites in Southeast Asia and planned its first GPUs for 2025 [U27]. Its clients page names no clients [U26]. No public source confirms any named pod in operation.
- Its claims are labelled as claims: 90 % lower build cost [U21][U22]; USD 1 million per MW against USD 7 million on land [U25], or USD 0.6 million against USD 6 million in 2022 [U23]; up to 98 % lower latency; 40 % lower power and emissions [U22]; 25 to 30 year life [U24][U25]; cable laying at €1,700 a mile against €165,000 on land [U21].
- Permits: the company says it "secured a permit for each site" [U27] and that permits take "anywhere from two weeks to five years" [U24].

### F5 NetworkOcean (L6)

- NetworkOcean was founded in 2023 in San Francisco and joined Y Combinator in summer 2024 [U29].
- On 15 Aug 2024 it announced what it described as a 0.5 MW capsule to be sunk "just below the surface" of San Francisco Bay within a month [U27][U46]. 0.5 MW is the announced capsule capacity; no IT load was published.
- The Bay Conservation and Development Commission (BCDC) and the San Francisco Regional Water Quality Control Board told the company that testing without permits "could run afoul of laws" [U27]. WIRED says BCDC fines "can run up to hundreds of thousands of dollars" [U27]; that aggregate is not checked against BCDC's penalty schedule. Army Corps sign-off would also be needed [U27]. No stop order was reported: the article ends with the founder insisting the test "will move forward" [U27].
- Company claim: modelling shows a 2 °F rise over an 8 ft² area, and 0.004 °F over the water body [U27]. A former water board official gave the Bay benchmark as no more than 4 °F rise [U27].
- Scientists warned that even slight heating could feed harmful algae and attract invasive species [U27][U28].
- The design relied on the shell to supplement internal cooling, after a plan to pump seawater was dropped [U27].
- The company claimed 2,048 H100 GPUs were available [U27]. At 0.5 MW that would be 244 W per GPU (computed: 500,000 W / 2,048), too little for a full GPU server, so the figure probably refers to fleet capacity, not one capsule; this is a conjecture. Check against AIC-01.
- By 2025-2026 it had moved to floating solar data centres. Its YC page says it "powered an H100 in the bay" [U29]. AI Weekly (3 Oct 2026, summarising DCD) reports one H100 run from a 20 kW floating solar array, and says the founders pivoted "after Bay Area permitting stalled" [U37]. The 20 kW is the solar array rating, not an IT load.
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
  - sealed dry housings: Natick phase 2 ("one atmosphere of dry nitrogen") [U2] and Hainan (oxygen-free, "stable pressure"; the gas and pressure value are not published) [U12];
  - pressure-balanced, fluid-filled pods: Subsea Cloud [U24][U25].
- Hydrostatic load at Natick's 35.7 m is about 0.36 MPa gauge (computed: 1025 kg/m3 x 9.81 m/s2 x 35.7 m). On a 2.8 m diameter, the hoop membrane force is about 503 N per mm of length (computed: pD/2). A 10 mm wall would see about 50 MPa (computed; 10 mm is an illustrative assumption, as the wall thickness is not published).
- For the Lingang cylinder the design head is not published. The cylinder base stands about 2.3 m above the seabed in about 6 m mean depth [U42], so the immersion at mean sea level is about 3.7 m (computed), not the 17 m cylinder height. Sensitivity, with atmospheric pressure inside and 1025 kg/m3 seawater, hoop membrane stress pD/(2t) in the 20 mm shell of 14 m diameter (all computed):
  - 3.7 m (assessment mean depth proxy): 37.20 kPa, 13.02 MPa;
  - 7.7 m (the 10 m depth of [U43] less 2.3 m): 77.43 kPa, 27.10 MPa;
  - 17 m (whole cylinder height; the largest scenario tested, not a site condition; a design upper bound would need local water levels and wave loads): 170.94 kPa, 59.83 MPa.
  Tide, waves and the exact local depth would change the head; none is published.
- The classical elastic buckling pressure of a long, unstiffened cylinder, 2E/(1-ν²)(t/D)³, is about 1.320 kPa for this shell (computed with E = 206 GPa and ν = 0.3, both assumed). This is a sensitivity example only. The Lingang cylinder is short (L/D = 17/14 = 1.21), has four external reinforcing members and internal stiffeners, and its bottom deck is designed for hydrostatic pressure [U42], so the long bare-cylinder formula does not establish its governing limit state. The limit state is not established; the stiffener layout and the design code are not published.
- Nitrogen keeps corrosion and humidity low [U5]. Fluid filling removes the pressure difference but adds the costs of fluid compatibility, fluid weight and harder servicing. These trade-offs are not costed in any source.

### F8 Passive against pumped heat rejection (L6)

- Every design with public detail uses pumps somewhere, except Subsea Cloud's claim [U7][U19][U24][U44][U45]. Natick phase 1 pumped freshwater to hull exchangers [U7]; phase 2 pumped seawater through rack radiators [U44].
- Lingang shows the practical split: a passive two-phase thermosiphon inside, and pumped seawater outside [U19].
- The seawater pumps at Lingang reject about 3.07 MW at full flow (computed: 1025 kg/m3 x 0.150 m3/s x 3.99 kJ/kg K x 5 K; seawater specific heat assumed). That is about 1.33 times the 2.3 MW IT load. It is a design point at the maximum 5 °C rise under extreme sea conditions [U42], not a measured capacity, so spare cooling for phase 2 is not established. If PUE 1.15 holds at that load, facility input is about 2.65 MW (computed: 2.3 x 1.15).
- Passive rejection through the hull alone at Natick would need about 2.0 kW/m2 (computed: 240 kW over about 120 m2 of hull, cylinder plus ends). With an assumed natural-convection film coefficient of 200 to 500 W/m2 K, the hull would run 4 to 10 K above the sea. That is workable for 20 kW racks only with good internal transport. The coefficients are assumptions; this is a CFD item (HT-14).
- Biofouling of heat exchangers was negligible in a 105-day test [U7]. Two years of data at Orkney were not published. Lingang doses hypochlorite [U19]; Hainan uses anti-fouling paint, which scientists warn could flake off [U14].

### F9 Retrieval, cables, permits, plumes and security (L6)

- Retrieval: Natick needed a gantry barge and calm seas, a day each way [U5]. Subsea Cloud claims retrieval within 2 h of reaching site [U25]; NetworkOcean claimed service in under an hour [U27]. Hu Zhenyu, an independent institute director, says repairs after a typhoon or cable damage could take days or weeks, against hours on land [U14].
- Lingang avoids most retrieval by keeping a dry topside with a crane and quarterly visits [U19].
- Cables: hybrid power and fibre cables are standard (Hainan [U12]; Lingang 35 kV [U19]). Hainan's landing stations for international submarine cables are a siting advantage [U12].
- Permits:
  - Natick used a consented test site (EMEC) [U3];
  - Lingang has a sea-use assessment [U14][U19];
  - NetworkOcean was warned by BCDC and the regional water board in 2024 that testing without permits could break the law; no stop order was reported, and the founder said the test would go ahead [U27]. It later pivoted after permitting stalled [U37].
  - Environmental assessments in China focus on construction, not operation [U14].
- Plumes: at most a few thousandths of a degree a few metres downstream of Natick, an estimate by the team, not a published measurement [U7]; less than 1 °C within 2 m at Hainan, a claim [U12]; 5 °C at the Lingang outfall [U14][U19]. Prof. John Abraham says a 4-5 °C rise "can certainly matter biologically" but the risk is "geographically quite limited" [U14].
- Security: the AquaSonic study (University of Florida and University of Electro-Communications, IEEE S&P 2024) used a pool speaker at about 5 kHz to cut RAID 5 throughput by 17 % to 100 %, and by 61 % from 6.35 m in open water [U34][U35]. Sound-proofing raised server temperatures too much; a machine-learning detector reached 98.2 % true positives with no false positives [U34][U35].

## Engineering view

- At up to a few megawatts per site, an underwater data centre is ordinary subsea and marine engineering: a stiffened shell, a heat exchanger, a cable and a retrieval plan.
- The design items are shell stability under external pressure (not established for any project from public data), heat-exchanger fouling over years, cable and connector reliability, and the outfall plume.
- The two working commercial designs differ:
  - Hainan is the sealed seabed module, the Natick pattern;
  - Lingang is a jacket-mounted hybrid that keeps power and access in the dry. It is closer to a small offshore platform than to a pod.
- AI rack densities above 100 kW (see AIC-04) suit liquid-to-liquid heat exchange with seawater. But they may also need frequent hardware refresh (every year or two, in one expert's view [U14]), which sealed pods cannot give; HiCloud plans five years at Hainan [U45]. Fluid-filled immersion pods (Subsea Cloud) suit density better but are unproven in public.
- CFD cross-reference: HT-14 (subsea vessel) should cover the hull film coefficient and the near-field plume. A Lingang-style outfall (150 L/s at +5 °C) is a separate plume case for AIC-14.

## Economic view

| Item | Value | Basis | Source |
|---|---|---|---|
| Lingang planned investment per planned MW | USD 9.3-10.0 M/MW (CNY 66.7 M/MW) | computed: CNY 1.6 bn / 24 MW cumulative plan; USD 222.7-240 M; scope not published | [U11][U19] |
| Lingang phase 1 declared investment | CNY 130 M; CNY 56.5 M/MW | reported in the sea-use assessment form; per MW computed on 2.3 MW; scope not stated | [U42] |
| Hainan capex per module | CNY 56 M | computed: CNY 5.6 bn / 100 modules (plan) | [U14] |
| Land build cost, US and Canada, 2026 | USD 17.6 M/MW | reported, all-in greenfield, excludes chips and GPUs; range 8.9-23.3 from a search result only | [U47][U36] |
| Subsea Cloud claim | USD 1 M/MW against 7 M on land | company claim | [U25] |
| Conventional baseline cited by NetworkOcean | USD 10-20 M/MW (USD 10-20 bn per GW before servers) | company's figure for land data centres; its own underwater price is not published | [U46][U28] |
| Riser Cloud claim | USD 29.6 M/MW against 50 M on land | company claim, search result only | [U31] |
| Lingang energy saving | 22.8 % | government statement | [U17][U20] |
| Hainan phase-1 saving | 3.4 GWh and 26,000 t water a year | company claim | [U12] |

- The Lingang figure is the only one tied to a built project. USD 9.279-10.000 M/MW is 52.7-56.8 % of 17.6 (computed). It is planned investment per planned MW, and its scope (IT included or not, cables, jacket) is not published, while the land benchmark excludes chips and GPUs, so the two are not like for like.
- The operating case rests on cooling energy and free water. A PUE of about 1.15 [U17] is good but is matched by modern liquid-cooled land halls (AIC-04).
- Natick's own lead framed the economics as "if I lose so many servers per unit of time, I'm at least at parity with land" [U5]. Low failure rates matter only if hardware stays in service long enough. AI chips may need replacing every year or two, in one expert's view [U14], which works against sealed pods; HiCloud's Hainan plan assumes five years [U45].
- The China case is helped by policy: land scarcity on the coast, state-owned partners, and direct coupling to offshore wind [U14][U17].

## Open questions

1. What is the Hainan module IT power? Without it, the CNY 56 million per module cannot be turned into cost per MW. (Heat rejection is now reported as gravity heat pipes with variable-speed seawater pumps [U45].)
2. What is the scope of the Lingang CNY 1.6 billion: both phases, IT hardware, cables and the jacket? And what does the CNY 130 million in the sea-use assessment cover [U42]?
3. Which Lingang operating date is right: February or May 2026? Two official reports give May [U20][U43].
4. What is the design water level and head on the Lingang cylinder (mean depth about 6 m [U42]; 10 m in a later report [U43]), and what code and stiffener layout govern its stability?
5. Has any Subsea Cloud pod in US or European waters been permitted or deployed?
6. Did risercloud make its February 2027 ocean deployment, and does a YC listing appear? Recheck after 28 Feb 2027.
7. Were Natick's two-year heat-exchanger fouling and plume data ever published?
8. Is there an independent, published thermal and ecological monitoring record for Hainan or Lingang?

## Continual improvement

- **Check next.**
  - Read the DCD, TechSpot and Live Science items that blocked automated fetches. Confirm the Microsoft June 2024 statement and the Highlander module counts.
  - Recheck risercloud after February 2027 for evidence of a deployment.
  - Look for a Chinese-language sea-use assessment for Hainan; the Lingang one has been read [U42].
  - Look for a published Natick technical paper with phase 2 fouling data.
- **What would change the conclusions.**
  - Published failure and refresh data from Hainan over three or more years would test whether sealed pods pay back.
  - A permitted, operating fluid-filled pod at 100 kW or more per rack would show that underwater sites can carry AI density.
  - An independent plume and ecology study showing harm at the 5 °C outfall scale would tighten permits and raise costs.
  - A land cost benchmark for liquid-cooled AI halls well below USD 10 million per MW would remove Lingang's cost advantage.
