# AIC-10 Space data centres: spacecraft thermal and power analysis

Issue: #5855, work package AIC-10. Checked 22 Dec 2026. Levels L6 and L7.
Sources: `aic-10-space-data-centres.sources.yaml`. Tables of projects and computed values: `aic-10-space-data-centres.records.yaml`.

## Executive summary

Orbital compute exists today only as demonstrators of about a kilowatt or less. Starcloud-1 flew one NVIDIA H100 on a 60 kg satellite in November 2025 [S9, S10]. Google's first Suncatcher prototype flew four TPUs in October 2026 on about 1 kW of electrical power. Press reports say each TPU run lasts 15 to 20 minutes, limited by heat or by power [S5, S6]. China's Three-Body constellation has had 12 computing satellites in orbit since May 2025 [S27, S28]. No orbital system near 1 MW of IT load has been built or funded to flight.

A worked example for 1 MW of IT load in a dawn-dusk sun-synchronous orbit at 650 km gives, by calculation in this note:
- radiator planform area of about 870 to 1,730 m2 for a two-sided panel at 350 to 300 K, with Earth loads and a fin efficiency of 0.85;
- solar array area of about 4,600 m2 with III-V cells, or about 6,270 m2 with silicon cells, sized so that the array runs the bus and recharges the battery in sunlight through a 20-minute eclipse;
- a mass of about 24 to 51 t, that is 24.1 to 50.8 kg per kW of IT load, before radiation shielding.

A published model gives 34 to 59 kg/kW for the same 1 MW case [S37]. It assumes a one-sided radiator, and so needs about 2,500 m2 of radiator at 350 K.

Launch cost governs the economics. At 24.1 to 50.8 kg/kW and a five-year life, launch alone costs about $965 to $2,030 per kW-year at $200/kg. At the 2018 Falcon 9 list price of $2,720/kg it costs about $13,100 to $27,600 per kW-year (computed). A terrestrial site costs about $590 to $1,550 per kW-year of capital (computed from [S41, S56]) plus about $630 to $2,630 per kW-year of energy (computed), $1,220 to $4,180 in total. Launch alone equals that ground total at $120 to $870/kg for this design, depending on mass and ground cost (computed). This is an upper limit on launch price, not a break-even: the spacecraft hardware, assembly, shielding and replacement are not priced here. Google's $200/kg for the mid-2030s is a projection, and its parity case compares launched power with terrestrial electricity only [S3]; it is a scenario for this design, not a demonstrated threshold. Even with launch near $100/kg, one consultancy still finds orbit 1.1 to 1.2 times dearer than ground [S40]. Orbit also carries hardware, radiation, repair and debris risks that terrestrial sites do not.

**Source status.** 54 of the 61 sources listed were read directly on 22 Dec 2026. The HPE rack sheet [S50] timed out; its rack mass is corroborated by a search of the same document and by the second reader. Six could not be read because their sites refused automated access. Four of those were replaced by readable sources and are no longer cited.

## Findings: projects

| Project | Owner | What exists (Dec 2026) | Status of evidence | Level |
|---|---|---|---|---|
| Suncatcher | Google, with Planet | Prototype launched 1 Oct 2026 on a Falcon 9 rideshare; four TPUs; two more satellites planned for 2027 for optical links [S5, S6] | Press and Google posts | L6 |
| Starcloud-1, -2 | Starcloud | Starcloud-1, 60 kg, one H100, launched 2 Nov 2025 [S9, S10]; two Starcloud-2 satellites of 8 kW each planned for rideshare in 2027 [S54] | Company claims and press | L6 |
| Orbital Data Center nodes | Axiom Space | Two nodes hosted on Kepler optical relay satellites launched 11 Jan 2026 [S15, S16, S60, S61] | Kepler release and an independent trade report | L6 |
| Freedom | Lonestar | Data storage payload on the IM-2 Athena lander; launched 26 Feb 2025; the lander came down on its side in a crater and its batteries ran down [S18, S58, S20] | Press, NASA and company | L6 |
| Galactic Brain | Cowboy Space (formerly Aetherflux) | Power-beaming demonstrator Reason-1 launched 1 Oct 2026 on Transporter-18; compute satellite targeted for Q1 2027 [S21, S22, S59] | Company announcement for the launch; beaming result not published; compute is a target | L6 |
| ASCEND | Thales Alenia Space France (coordinator); funded by the European Commission under Horizon Europe | Feasibility study, results June 2024; 10 MW first product and 1 GW by 2050 as targets [S25, S26] | Study press release and EU report | L6, L7 |
| Three-Body Computing Constellation | ADA Space, Zhejiang Lab | 12 satellites launched 14 May 2025 on a Long March 2D; 2,800 planned [S27, S28, S62] | State media and press | L6 |

Caption: Orbital and lunar compute projects, status as found on 22 Dec 2026. Details and per-row sources are in the records file.

### Google Suncatcher (L6)

- Google announced Suncatcher on 4 Nov 2025 [S1]. The design flies TPU satellites in a dawn-dusk sun-synchronous orbit [S2].
- Google claims that a solar panel in the right orbit can be up to 8 times more productive than on Earth [S2]. This is a vendor claim.
- An illustrative cluster is 81 satellites within a 1 km radius, at a mean altitude of 650 km [S2]. Neighbouring satellites stay about 100 to 200 m apart, and the models suggest modest station-keeping only [S2].
- A bench test reached 800 Gbps each way, 1.6 Tbps total, with one transceiver pair [S2]. The design needs tens of Tbps between satellites [S2].
- Trillium (TPU v6e) radiation tests in a 67 MeV proton beam showed no hard failure from total dose up to 15 krad(Si) on one chip [S2]. HBM showed irregularities after 2 krad(Si). The expected shielded five-year dose is 750 rad(Si) [S2].
- The preprint gives about 44 rad per uncorrectable HBM ECC event, averaged over 203 events, and about one system crash per 5 krad per chip [S3].
- The first prototype carries four TPUs and generates up to 1 kW [S6]. One report says the chips run 15 minutes at a time because of heat management [S5]. Another says only one TPU can be on, for about 20 minutes at a time, because of power demand [S6]. Either way the prototype is limited by its power and thermal budget.
- Google's project lead says the radiators are among the heaviest parts of the prototype [S5].

### Starcloud (L6)

- Starcloud-1 launched on 2 Nov 2025 with one H100 [S10]. It weighs about 60 kg [S9, S10]. It ran inference on Google's Gemma model [S10]. The company states it also trained a model in orbit [S12, S54]; this is a company claim.
- The company claims about 100 times more GPU compute than any earlier space-based system [S9, S10]. This is a company claim.
- In March 2026 Starcloud-2 was to fly later that year with several GPUs, including a Blackwell [S12]. By August 2026 the plan was two 8 kW satellites on rideshare flights in 2027 [S54]. The company claims Starcloud-2 will carry the largest deployable radiator flown on a private satellite [S12]; no flight data are public.
- Starcloud-3 is planned as a 200 kW, three-tonne spacecraft for Starship [S12].
- The 2024 white paper compares a 40 MW cluster over ten years: $167 million on Earth against $8.2 million in orbit [S13]. The table treats the building shell and IT hardware as equal cost and leaves them out [S13, S14]. The claim is therefore not a total-cost comparison.
- The same white paper gives two radiator figures [S13]. A black plate at 20 °C radiates about 838 W/m2 from both faces, gross, to deep space (p. 3). Its net sizing (p. 9) uses emissivity 0.92 and solar absorptance 0.09 with one face in sunlight: 2 × 0.92 × σ × 293.15⁴ − 0.09 × 1,366 − 14.46 = 770.48 − 122.94 − 14.46 = 633.08 W/m2. A black surface (absorptance 1) in sunlight would absorb 1,366 W/m2, more than the 837 W/m2 it emits, so the 633 W/m2 result holds only with those coating properties. At 633 W/m2, 1.05 MW needs about 1,660 m2 (computed).

### Axiom Space orbital data centre nodes (L6)

- Axiom planned two nodes, ODC 1 and 2, hosted on Kepler Communications optical relay satellites [S16]. Their optical links run at 2.5 Gbps [S16].
- The nodes reached orbit on 11 Jan 2026 [S15]. Kepler confirms the launch of its first tranche of ten optical relay satellites that day and its collaboration with Axiom on orbital data centre nodes [S60]. Payload reports both Axiom nodes on those satellites [S61].
- A prototype, AxDCU-1, went to the ISS in the autumn of 2025 [S15]. The Texas Space Commission awarded up to $5.5 million [S17].

### Lonestar (L6)

- Freedom was a data storage payload built to fly on an Intuitive Machines lunar lander [S18].
- The IM-2 Athena lander launched on 26 Feb 2025 [S58].
- The lander came down more than 400 m from its target, in a crater, and toppled. Its batteries could not recharge, and the mission ended [S20]. Athena sent back about 250 MB in total before it died [S20].
- Lonestar's account of what Freedom did in transit and on the surface was not read (source blocked); it is unverified.
- The mission shows payload delivery, not a lunar data centre service.

### Cowboy Space, formerly Aetherflux (L6)

- Aetherflux announced Galactic Brain, solar-powered compute satellites in LEO, with the first node targeted for Q1 2027 [S21, S22].
- Its first satellite is a subscale power-beaming demonstration, planned for 2026 [S21, S23]. It raised a $50 million Series A in 2025 [S23].
- The company, now Cowboy Space, announced that Reason-1 launched on 1 Oct 2026 on SpaceX's Transporter-18 rideshare; the mission is designed to test power beaming from orbit to Earth [S59]. Payload independently reports the power-beaming demonstration on that rideshare [S61].
- Whether the beaming succeeded is not established; no result is published in [S59] or [S61]. No compute satellite has launched; the compute node is a target [S21, S22].

### ASCEND (L6, L7)

- ASCEND was a feasibility study funded by the European Commission under Horizon Europe and coordinated by Thales Alenia Space France [S25, S26]. It ran from January 2023 to April 2024; results were announced on 27 Jun 2024 [S25, S26]. It drew on ESA's separate PROTEIN study [S25].
- To reduce emissions, it requires a launcher about ten times less emissive over its life cycle [S25].
- It defines a first product of 10 MW and targets 1 GW deployed by 2050 [S25, S26]. It claims a return of several billion euros by 2050 [S25]. These are study targets.
- It needs a new European super-heavy launcher and in-orbit robotic assembly [S26].

### Chinese computing constellation (L6)

- ADA Space and Zhejiang Lab launched the first 12 satellites of the Three-Body Computing Constellation on 14 May 2025 [S27, S28]. The plan is 2,800 satellites [S27, S28].
- State media report up to 744 TOPS for a single satellite, about 5 POPS for the first batch of 12, and a target of 1,000 POPS [S62]. 12 × 744 TOPS would be 8.9 POPS, so 744 TOPS is the best satellite, not the average. Laser links run up to 100 Gbps [S29].
- A February 2026 report states that nine months of in-orbit testing are complete, with all 12 satellites in orbit [S63]. It describes a three-satellite cooperative processing experiment in early February 2026 and links built between six satellites [S63]. A secondary report instead describes three primary experimental units as the constellation and attributes development to CASIC [S30]; it conflicts with S63 and is not used for these counts.
- The constellation processes data in orbit, at the edge. It is not a training cluster.

## Worked example: 1 MW of IT load in orbit (L6)

All values in this section are computed in this note unless a source is cited. Inputs marked "assumed" have no source in this note.

### Basis

- IT load 1.00 MW. Power conversion efficiency 0.95 and housekeeping load 3 % (both assumed). Bus power = 1.00 / 0.95 × 1.03 = 1.084 MW, in sunlight and in eclipse.
- Heat to reject = 1.05 MW (assumed: IT load plus conversion loss; housekeeping heat neglected).
- Orbit: dawn-dusk sun-synchronous, 650 km, following the Suncatcher concept [S2]. Period P = 2π √(7,021³ / 398,600.436) / 60 = 97.58 min (computed; mean Earth radius 6,371 km and GM 398,600.436 km3/s2, JPL).
- Solar irradiance S = 1,361 W/m2 (assumed; Google's preprint uses 1,361 W/m2 [S3], and space cell tests use 1,353 W/m2 [S57]).
- Earth albedo 0.30 and Earth infrared 239 W/m2 (assumed; a published orbit thermal model uses albedo 0.3 and 225 W/m2 [S48], so 239 W/m2 is the hotter case).
- Radiator coating: emissivity 0.90, solar absorptance 0.20 (assumed, white paint or optical solar reflector class).

### Radiator area by Stefan-Boltzmann

Net heat flux per m2 of a two-sided panel: q = 2 ε σ T⁴ − q_abs. Here σ = 5.670 × 10⁻⁸ W/(m2 K⁴).

Three attitude cases:
- **Ideal.** Deep space sink, no environmental load.
- **SSO edge-on.** Panel plane holds the Sun vector and the nadir vector. No direct sunlight falls on either face. Each face sees Earth with view factor 0.241, computed by numerical integration for a plate whose normal is horizontal at 650 km. Albedo is taken as 25 % of the sub-solar value near the terminator (assumed). Absorbed flux = 2 × 0.241 × (0.90 × 239 + 0.20 × 0.30 × 1,361 × 0.25) = 113.6 W/m2. The equivalent sink temperature is 183 K.
- **Sunlit fault.** One face faces the Sun at normal incidence; the other faces nadir with view factor 0.824 and full albedo. This bounds an attitude fault or a non-SSO orbit.

| Radiator temperature (K) | Ideal q (W/m2) | Ideal area (m2) | SSO edge-on q (W/m2) | SSO area (m2) | SSO area, fin efficiency 0.85 (m2) | Sunlit-fault q (W/m2) | Sunlit-fault area (m2) |
|---|---|---|---|---|---|---|---|
| 300 | 827 | 1,270 | 713 | 1,472 | 1,732 | 310 | 3,387 |
| 325 | 1,139 | 922 | 1,025 | 1,024 | 1,205 | 622 | 1,688 |
| 350 | 1,532 | 686 | 1,418 | 740 | 871 | 1,015 | 1,035 |

Caption: Radiator planform area to reject 1.05 MW, two-sided panel. Computed in this note; inputs listed under Basis. Fin efficiency 0.85 is assumed.

- Radiator temperature drives area by the fourth power. A rise from 300 to 350 K cuts area by half.
- Radiator temperature is limited by the chips. The coolant must stay below the chip junction limit, less the cold-plate and loop temperature drops. Turyshev bounds the radiator at 300 to 400 K for this reason [S37]. A radiator near 350 K leaves little margin below typical accelerator junction limits; the margin is not established here because junction limits for flight parts are not public. Chip-to-coolant resistance is the subject of AIC-03 and HT-05.
- Attitude matters as much as temperature. At 300 K a sun-facing face more than doubles the area.
- Published sizings sit above this range because they assume one radiating face or more margin:
  - Turyshev's base case gives 2,500 m2 for 1 MW at 350 K [S37]. Its inputs are ε 0.90, view factor 0.85, 150 W/m2 of absorbed environment load and a 1.25 overhead factor. A one-sided panel with those inputs needs 2,495 m2 (computed), which reproduces the paper.
  - The Starcloud white paper's 633 W/m2 at 20 °C gives about 1,660 m2 (computed above) [S13].
  - BCG states about 400 m2 for a 100 kW satellite [S40], which scales to about 4,000 m2 per MW (computed).
- The ISS external active thermal control system rejects up to 70 kW with two ammonia loops and six radiators of eight panels each [S31, S32]. A 1 MW orbital data centre needs about 15 times that capacity (computed: 1,050 / 70).
- Each ISS radiator unit is 23.3 m by 3.4 m and has a mass of 1,123 kg [S31]. That is about 14 kg/m2 of planform (computed), heavier than the 10 kg/m2 upper bound used below.

### Solar array area

- The array must run the bus and recharge the battery in the sunlit part of each orbit. With lossless storage, Turyshev's energy balance [S37, Eq. 15 with storage efficiency 1] gives array power in sunlight = bus power × P / (P − t_eclipse) = 1.084 × 97.58 / 77.58 = 1.084 × 1.2578 = 1.364 MW (computed). This is a lower bound: with Turyshev's base storage round-trip efficiency of 0.90 [S37] the factor is 1.2864, 2.3 % more.
- Without the recharge term the array would deliver 1.084 MW in sunlight, the bus would draw all of it, and each 20-minute eclipse would take 1.084 × 20 / 60 = 0.361 MWh from the battery with nothing left to replace it.
- System efficiency = cell efficiency × packing 0.85 × temperature 0.90 × end-of-life 0.95 (all three factors assumed).
- III-V triple-junction cells: the best production UTJ cells reached 30.2 % at AM0 (1,353 W/m2), and the highest-power devices exceed 28.3 % [S57]. With 30 % cells the system efficiency is 0.218025 and the area is 1.364 MW / (1,361 × 0.218025) = 4,596 m2.
- Silicon cells at 22 % (assumed; Google's preprint also uses 22 % [S3]): system efficiency 0.159885, area 6,267 m2.
- A NASA design for an advanced flexible array gives about 130 W/kg at beginning of life; rigid-panel arrays are two to three times heavier per watt [S55]. Turyshev's survey range is 30 to 165 W/kg [S37]. With 100 (assumed) to 130 W/kg [S55], the array mass is 11.04 to 14.36 t (computed: 1.364 MW / 0.95 / specific power).
- For scale: one ISS roll-out array (iROSA) gives more than 28 kW at beginning of life [S33]. 1 MW needs about 51 such arrays (computed: 1.364 / 0.95 × 1,000 / 28 = 51.3).

### Eclipse and storage

- A dawn-dusk orbit has a seasonal eclipse, November to February. BRITE reports about 20 minutes per 100-minute orbit at 775 to 790 km [S51]. At 650 km a cylindrical-shadow calculation (06:00/18:00 node, inclination 97.96°, minimum Sun angle to the orbit plane 58.6° at the December solstice, against a shadow limit of asin(6,371 / 7,021) = 65.15°) gives a maximum of 19.6 minutes (computed). This note uses 20 minutes.
- Battery at 20 minutes, 80 % usable fraction (assumed): 1.084 MW × 0.333 h / 0.8 = 0.45 MWh; 1.8 to 3.0 t at 250 to 150 Wh/kg. This is the battery energy range surveyed by Turyshev, 150 to 265 Wh/kg [S37].
- An ISS-like inclined orbit with about 36 minutes of eclipse per orbit (assumed) needs 0.81 MWh and, at P = 95 min (assumed), an array factor of 95 / 59 = 1.61 instead of 1.26 (computed). The dawn-dusk orbit therefore needs the least array and storage for a solar data centre in LEO; whether other orbits are impractical is not established here.

### Mass budget

| Item | Low (t) | High (t) | Basis |
|---|---|---|---|
| IT hardware | 5.0 | 11.2 | High: a GB200 NVL72 rack is 3,245 lb = 1,471.9 kg fully loaded for 132 kW [S50], so 11.2 kg/kW (corroborated). Low: assumed space repackaging without rack frame, busway or liquid manifolds |
| Radiator panels at 325 K, 1,205 m2 | 2.4 | 12.0 | 2 kg/m2 carbon-carbon goal to 10 kg/m2 metal [S46] |
| Pumped loop, pumps, fluid | 0.7 | 3.6 | Assumed 30 % of radiator mass |
| Solar array, sized for recharge | 11.0 | 14.4 | 130 [S55] to 100 (assumed) W/kg |
| Battery, dawn-dusk orbit | 1.8 | 3.0 | Computed above |
| Structure, propulsion, avionics, communications | 3.1 | 6.6 | Assumed 15 % of the subtotal (21.0 and 44.2 t) |
| **Total** | **24.1** | **50.8** | Radiation shielding excluded |

Caption: Mass budget for 1 MW of IT load, computed in this note. That is 24.1 to 50.8 kg/kW. Totals use unrounded rows: low 1.15 × (5.0 + 2.41 + 0.72 + 11.04 + 1.81) = 24.13 t; high 1.15 × (11.15 + 12.05 + 3.62 + 14.36 + 3.01) = 50.81 t.

- Turyshev gives 29.4 kg/kW for array, storage and radiator in his base case, and 34 to 59 kg/kW with fixed spacecraft mass [S37]. His fixed mass includes 3 to 12 t per MW for compute packaging, cold plates and local power distribution, but no line for the servers themselves [S37].
- The solar array and IT hardware dominate. Radiator mass matters most for heavy metal panels. ISS-class panels at 14 kg/m2 would weigh about 17 t for 1,205 m2 (computed), more than the high case.
- One Starship-class launch of 100 to 150 t (assumed payload) could carry one to six such megawatt units (computed: 100 / 50.8 = 1.97 to 150 / 24.1 = 6.2). Deploying thousands of m2 of array and radiator per megawatt is the harder problem.

### Radiation

- LEO below about 500 km has trapped-particle doses of about 100 to 1,000 rad(Si) per year [S43]. A sun-synchronous orbit gives below 1 krad(Si) per year behind 4 mm of aluminium [S44].
- Google estimates about 150 rad(Si) per year behind about 10 mm aluminium equivalent, or 750 rad(Si) over five years [S2, S3].
- At 44 rad per uncorrectable HBM event [S3] and 150 rad per year, each chip sees about 3.4 such events per year (computed: 150 / 44). A 1 MW cluster of about 1,000 accelerators (assumed, 1 kW each) sees about 3,400 per year, or about 9 per day (computed).
- At one crash per 5 krad per chip [S3], the same cluster sees about 30 system crashes per year (computed: 1,000 × 150 / 5,000).
- Google judges the silent data corruption rate likely acceptable for inference; the effect on training needs further study [S3]. No public in-orbit data exist at cluster scale.
- Displacement damage to solar cells is covered by the end-of-life factor; single-event effects in power electronics are not assessed here.

### Optical links

- NASA TBIRD reached 200 Gbps space-to-ground, doubling its earlier 100 Gbps, and can send multiple terabytes in a six-minute pass [S45].
- Suncatcher's bench link reached 1.6 Tbps with one transceiver pair [S2]. The Chinese constellation reports up to 100 Gbps between satellites [S29]. Axiom's first nodes use 2.5 Gbps optical links [S16].
- The cluster needs tens of Tbps between satellites [S2], which drives the close formation.
- Ground links suit inference and model upload. Training data transfer at petabyte scale needs many passes or relay networks; the volume per pass is the constraint, not latency.

## Engineering view (L6)

- Heat rejection is the defining constraint. It sets radiator temperature, coolant loop design and attitude. The first Suncatcher prototype already runs its chips in short bursts [S5, S6].
- Area, not mass, is the dominant difficulty. About 1,200 m2 of radiator and 4,600 m2 of array per MW must deploy, hold flatness, and keep their attitude.
- A single-phase pumped loop system at 1.05 MW is about 30 times one ISS loop of 35 kW and 15 times the 70 kW two-loop system [S31] (computed: 1,050 / 35 and 1,050 / 70). Two-phase pumped loops or loop heat pipes would reduce pump power and temperature drop; flight heritage at this scale does not exist.
- Ammonia freezes at about −77 °C [S31]. Radiator panels on the cold side need freeze tolerance or bypass control.
- Large radiators are exposed to micrometeoroids, debris and material faults, so they need redundant flow paths. On the ISS one radiator panel's face sheet peeled from its core in 2008. The radiator was isolated and its ammonia vented; it returned to service in January 2025 [S32].
- Repair is by replacement. A failed rack in orbit means a failed satellite or a servicing mission.
- Thermal analysis needs orbit-averaged and transient models. The CFD cases HT-01 to HT-14 hold no space radiator case. HT-03 (micro-channel) and HT-05 (GPU cold plate) cover the chip-to-coolant path. Radiator view factors and fin conduction belong to the AIC-14 catalogue.

Proposed analysis case for AIC-14: a two-sided radiator fin with a pumped tube, solved for conduction and surface-to-surface radiation to an Earth and Sun environment. Proposed solution: OpenFOAM `viewFactorsGen` plus a solid conduction solver, checked against the closed-form fin efficiency and the view factors computed in this note (0.824 nadir-facing, 0.241 edge-on at 650 km).

## Economic view (L7)

### Launch cost trend

| Vehicle or projection | Cost to LEO ($/kg) | Basis |
|---|---|---|
| Average, 1970 to 2000 | 18,500 | 2018 dollars [S35] |
| Space Shuttle | 54,500 | $1.5 billion for 27,500 kg [S35] |
| Falcon 9 | 2,720 | Advertised $62 million for 22,800 kg, 2018 [S35] |
| Falcon 9, reusable | 3,600 | Google's current-price basis [S3] |
| Falcon Heavy | 1,400 | Advertised $90 million for 63,800 kg, 2018 [S35] |
| Current, BCG view | about 1,500 | BCG [S40] |
| Starship | no public price | No Starship price card published as of June 2026 [S52] |
| Projection, mid-2030s | 200 or less | Google projection, at a 20 % learning rate [S3] |
| Starship internal cost target | about 100 | Musk's stated aim of under $10 million per 100 t launch; a cost, not a price [S52] |

Caption: Launch cost per kg to LEO. The long series is in [S36].

### Cost per kW-year

- Launch cost per kW-year = launch $/kg × kg/kW / life. With 24.1 to 50.8 kg/kW and five years (computed):
  - $2,720/kg: $13,100 to $27,600 per kW-year;
  - $1,400/kg: $6,760 to $14,230 per kW-year;
  - $200/kg: $965 to $2,030 per kW-year;
  - $100/kg: $483 to $1,016 per kW-year.
- Google's preprint uses a Starlink V2 mini proxy (575 kg, about 28 kW, five years). It finds about $810 per kW-year at $200/kg, and $14,700 per kW-year at $3,600/kg [S3]. Its terrestrial comparator is $570 to $3,000 per kW-year of power spend, at $0.06 to $0.25 per kWh and PUE 1.09 to 1.4 [S3].
- Terrestrial capital: Cushman & Wakefield's 2026 guide gives an average of $17.6 million per MW for modern facilities, excluding chips and GPUs [S41], and a range of $8.9 to $23.3 million per MW, as reported [S56]. Over 15 years, straight line, that is $590 to $1,550 per kW-year, with the average at $1,170 (computed).
- Terrestrial energy at PUE 1.2 (assumed) and $0.06 to $0.25 per kWh (the range in [S3]): $630 to $2,630 per kW-year (computed: 1.2 × 8,760 h × price).
- Space removes the energy bill and grid wait. Terrestrial capital plus energy is $1,220 to $4,180 per kW-year (computed: 593 + 631 and 1,553 + 2,628). Launch alone equals that total at a launch price of ground cost × 5 / kg per kW (computed):
  - lowest ground cost ($1,224): $120/kg for the heavy case (50.8 kg/kW) and $254/kg for the light case (24.1 kg/kW);
  - highest ground cost ($4,181): $411/kg heavy and $866/kg light.
- These are ceilings on launch price alone, not break-even prices. Spacecraft hardware, deployment, shielding and replacement are not priced here and come on top. At $200/kg launch alone ($965 to $2,030 per kW-year) overlaps the ground range ($1,220 to $4,180) only in part; $200/kg is a scenario, not a demonstrated threshold for this design.
- Thresholds differ:
  - space solar matches off-grid terrestrial power at about $250/kg [S39];
  - Google finds launched-power cost roughly equal to terrestrial electricity spend at about $200/kg [S3]; the comparison excludes the satellite and the terrestrial building;
  - Turyshev allows only $250 to $1,000/kg for launch and spacecraft build together, at 40 kg/kW [S37];
  - BCG expects launch near $100/kg and still finds orbit 1.1 to 1.2 times dearer, with failure rates of 5 to 10 % [S40].
- Thermal hardware is estimated at 2 to 5 % of total cost at high radiator performance [S39].
- A Saarland University analysis finds that orbital solar data centres could emit an order of magnitude more over their life cycle than a terrestrial site [S53]. ASCEND also makes its emissions case conditional on a much cleaner launcher [S25].

## Risks, stated plainly (L6, L7)

1. **Launch cost.** For this design, launch alone reaches the ground cost at $120 to $870/kg (computed), before any spacecraft cost; $200/kg is a projection [S3], not a price. Today's price is about seven to more than ten times higher [S3, S35, S40].
2. **Heat.** Large deployed radiators at 300 to 350 K have no flight heritage above 70 kW [S31]. The first prototype runs its chips in short bursts [S5, S6].
3. **Radiation.** HBM errors and system crashes occur at measured rates [S3]. Cluster-scale effects on training are not established.
4. **Hardware life.** Accelerators turn over in about five years on Earth. In orbit the whole satellite is the unit of replacement, so obsolescence and failure write off launch cost. BCG treats satellite failure rate as a main cost driver [S40].
5. **Debris and space traffic.** Thousands of m2 per MW raise collision cross-section. A 2,800-satellite constellation [S28] adds to congestion. Deorbit and debris rules apply; they are not assessed here.
6. **Claims outrun evidence.** The Starcloud 20-fold cost claim omits IT and shell costs [S13, S14]. Cowboy Space has launched a power-beaming demonstrator, not a compute satellite, and has published no beaming result [S59]. Axiom's nodes fly on Kepler relay satellites [S60, S61]; their compute performance in orbit is not published.
7. **Bandwidth.** Ground links of hundreds of Gbps [S45] limit data-heavy workloads.
8. **Emissions.** The environmental case depends on cleaner launch [S25, S53].

## Open questions

- What radiator temperature do flight accelerators allow, given junction limits and the cold-plate resistance from AIC-03?
- What are the Starcloud-2 radiator area and mass, and how does the radiator perform in orbit?
- Did the Cowboy Space (Aetherflux) Reason-1 demonstrator beam power successfully?
- What are the in-orbit error rates from the Suncatcher prototype compared with the ground test [S3]?
- What does a 1 MW payload of flight-packaged accelerators weigh, without a terrestrial rack frame?
- What are deorbit and space-traffic obligations for a 1 MW, several-thousand-m2 spacecraft?

## Continual improvement

What to check next:
- Read the sources still blocked: the HPE GB200 NVL72 QuickSpecs page itself [S50], which carries the high IT mass; the Lonestar account of Freedom [S19]; and the AZUR cell paper [S49].
- Find a published result of the Reason-1 beaming test [S59].
- Include storage round-trip efficiency and battery cycle-life limits in the array and battery sizing [S37].
- Replace assumed values (coating properties, packing and temperature factors, structure fraction, IT mass in orbit) with cited values.
- Run the radiator fin analysis case proposed above under AIC-14.

What would change the conclusions:
- Launch prices below $200/kg actually charged to third parties.
- Flight data from a radiator above 100 kW.
- In-orbit cluster error rates much worse or better than the ground test.
- Terrestrial grid connection waits or power prices rising far above the ranges used here.
