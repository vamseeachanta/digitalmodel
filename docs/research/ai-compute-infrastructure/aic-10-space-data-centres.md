# AIC-10 Space data centres: spacecraft thermal and power analysis

Issue: #5855, work package AIC-10. Checked 22 Dec 2026. Levels L6 and L7.
Sources: `aic-10-space-data-centres.sources.yaml`. Tables of projects and computed values: `aic-10-space-data-centres.records.yaml`.

## Executive summary

Orbital compute exists today only as demonstrators of a few kilowatts or less. Starcloud-1 flew one NVIDIA H100 on a 60 kg satellite in November 2025 [S10, S11]. Google's first Suncatcher prototype flew four TPUs in October 2026; press reports state that the TPUs run one at a time and in 15-minute bursts because of heat limits [S5, S6]. China's Three-Body constellation has 12 computing satellites in orbit since May 2025 [S27, S28]. No orbital system near 1 MW of IT load has been built or funded to flight.

A worked example for 1 MW of IT load in a dawn-dusk sun-synchronous orbit at 650 km gives, by calculation in this note:
- radiator planform area of about 870 to 1,730 m2 for a two-sided panel at 350 to 300 K, with Earth loads and a fin efficiency of 0.85;
- solar array area of about 3,650 m2 with III-V cells, or about 5,000 m2 with silicon cells;
- a mass of about 22 to 47 t, that is 22 to 47 kg per kW of IT load, before radiation shielding.

The mass range is consistent with an independent published estimate of 34 to 59 kg/kW [S37].

Launch cost governs the economics. At 22 to 47 kg/kW and a five-year life, launch alone costs about $890 to $1,900 per kW-year at $200/kg and about $12,100 to $25,800 per kW-year at a Falcon 9 price of $2,720/kg (computed). A terrestrial site costs about $590 to $1,550 per kW-year of capital (computed from [S41]) plus about $630 to $2,630 per kW-year of energy (computed). Orbit therefore needs launch near or below $200/kg, which Google projects for the mid-2030s [S3], and it still carries hardware, radiation, repair and debris risks that terrestrial sites do not.

**Source status.** Every source in this note was located by web search and its content seen in search-result summaries only. The session's network policy blocked direct page reads. All sources carry `status: located_not_read`. Every number below needs a second reader against the primary page before merge.

## Findings: projects

| Project | Owner | What exists (Dec 2026) | Status of evidence | Level |
|---|---|---|---|---|
| Suncatcher | Google, with Planet | Prototype launched 1 Oct 2026 on Transporter-18; four TPUs; two more satellites planned for 2027 for optical links [S5, S6] | Press and Google posts | L6 |
| Starcloud-1, -2 | Starcloud | Starcloud-1, 60 kg, one H100, launched 2 Nov 2025 [S10, S11]; Starcloud-2, 8 kW class, slipped to 2027 [S12] | Company claims and press | L6 |
| Orbital Data Center nodes | Axiom Space | Two nodes on Kepler optical relay satellites, launch stated as 11 Jan 2026 [S15]; ISS node planned for 2027 [S16] | Company page only for the launch | L6 |
| Freedom | Lonestar | Book-sized storage payload on the IM-2 Athena lander; launched 26 Feb 2025; lander landed on its side and its batteries died [S18, S19, S20] | Press and company | L6 |
| Galactic Brain | Aetherflux | Data centre satellite targeted for Q1 2027; first satellite is a power-beaming demonstration [S21, S22, S23] | Company targets; launch of the demonstrator not confirmed [S24] | L6 |
| ASCEND | Thales Alenia Space for the European Commission | Feasibility study, results June 2024; 1 GW before 2050 as a target [S25, S26] | Study press release | L6, L7 |
| Three-Body Computing Constellation | ADA Space, Zhejiang Lab | 12 satellites launched 14 May 2025 on a Long March 2D; 2,800 planned [S27, S28] | State media and press | L6 |

Caption: Orbital and lunar compute projects, status as found by search on 22 Dec 2026. Details and per-row sources are in the records file.

### Google Suncatcher (L6)

- Google announced Suncatcher on 4 Nov 2025 [S1]. The design flies TPU satellites in a dawn-dusk sun-synchronous orbit [S1].
- Google claims that a solar panel in such an orbit is up to 8 times more productive than on Earth [S1]. This is a vendor claim.
- The concept cluster is 81 satellites within a 1 km radius, at 650 km altitude [S7, S8]. Formations with 100 to 200 m spacing are reported as stable with little station-keeping [S8].
- A bench test reached 800 Gbps each way, 1.6 Tbps total, between two nodes [S8]. The design needs tens of Tbps between satellites [S1].
- Trillium (TPU v6e) radiation tests showed no hard total-dose failure up to 15 krad(Si) on one chip [S2]. HBM showed irregularities after 2 krad(Si). The expected shielded five-year dose is 750 rad(Si) [S2].
- The preprint gives about 44 rad per uncorrectable HBM ECC event, and about one system crash per 5 krad per chip [S3].
- The first prototype carries four TPUs; reports say they run one at a time [S6], each run lasting about 15 minutes because of heat [S5]. This is direct evidence that heat rejection limits the prototype.

### Starcloud (L6)

- Starcloud-1 launched on 2 Nov 2025 with one H100 [S9, S10]. It weighs about 60 kg [S11]. It ran inference on a Gemma model and trained nanoGPT on Shakespeare [S11].
- The company claims about 100 times more compute than earlier computers flown on the ISS [S10]. This is a company claim.
- Starcloud-2 is reported as an 8 kW class satellite with a Blackwell GPU, now planned for rideshare in 2027 [S12]. The company claims the largest deployable radiator flown on a private satellite [S12]; no flight data are public.
- The white paper compares a 40 MW cluster over ten years: $167 million on Earth against $8.2 million in orbit, as reported [S13, S14]. A trade press review notes that the comparison omits IT equipment and shell costs [S14]. The claim is not established as a like-for-like cost.

### Axiom Space orbital data centre nodes (L6)

- Axiom planned two nodes, ODC 1 and 2, on Kepler Communications optical relay satellites of 260 kg each [S16].
- Axiom's page states that the nodes reached orbit on 11 Jan 2026 [S15]. No independent confirmation was found.
- A prototype, AxDCU-1, went to the ISS in August 2025 [S16]. The Texas Space Commission awarded up to $5.5 million [S17].

### Lonestar (L6)

- Freedom was a book-sized storage payload on the Intuitive Machines IM-2 lander [S18]. It launched on 26 Feb 2025 [S18].
- The lander came to rest on its side in a crater about 250 m from its target. Its batteries died [S19, S20].
- Lonestar states that the payload operated in transit and briefly on the surface [S19]. About 250 MB of data were recovered from the lander [S20].
- The mission shows payload function, not a lunar data centre service.

### Aetherflux (L6)

- Aetherflux announced Galactic Brain, solar-powered compute satellites in LEO, with the first in Q1 2027 [S21, S22].
- Its first satellite is a power-beaming demonstration of about 1 kW, planned for 2026 [S23].
- One tracker reports that the company is renamed Cowboy Space and that its demonstrator launched on 1 Oct 2026 [S24]. No primary source confirms this. It is not established.

### ESA ASCEND (L6, L7)

- ASCEND was a Horizon Europe feasibility study led by Thales Alenia Space; results were announced on 27 Jun 2024 [S25, S26].
- To reduce emissions, it requires a launcher about ten times less emissive over its life cycle [S25].
- It targets 1 GW deployed before 2050, and claims a return of several billion euros by 2050 [S25]. These are study targets.
- The study names hardware qualification and European launch and manufacturing capacity as open issues [S25].

### Chinese computing constellation (L6)

- ADA Space and Zhejiang Lab launched the first 12 satellites of the Three-Body Computing Constellation on 14 May 2025 [S27, S28]. The plan is 2,800 satellites [S28].
- State media report 744 TOPS per satellite and laser links up to 100 Gbps [S29]. The first batch totals about 5 POPS; the target is 1,000 POPS [S27].
- A report states that nine months of in-orbit testing ended in February 2026 [S30].
- The constellation processes data from orbit at the edge. It is not a training cluster.

## Worked example: 1 MW of IT load in orbit (L6)

All values in this section are computed in this note unless a source is cited. Inputs marked "assumed" have no source in this note.

### Basis

- IT load 1.00 MW. Power conversion efficiency 0.95 and housekeeping load 3 % (both assumed). Bus power = 1.00 / 0.95 × 1.03 = 1.084 MW.
- Heat to reject = 1.05 MW (assumed: IT load plus conversion loss; housekeeping heat neglected).
- Orbit: dawn-dusk sun-synchronous, 650 km, following the Suncatcher concept [S1, S8].
- Solar irradiance S = 1,361 W/m2 (assumed; space cell tests use 1,353 to 1,367 W/m2 [S49]).
- Earth albedo 0.30 and Earth infrared 239 W/m2 (assumed; published LEO thermal models use albedo 0.3 and 225 to 239 W/m2 [S48]).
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
- Radiator temperature is limited by the chips. The coolant must stay below the chip junction limit, less the cold-plate and loop temperature drops. A radiator near 350 K leaves little margin below typical accelerator junction limits; the margin is not established here because junction limits for flight parts are not public. Chip-to-coolant resistance is the subject of AIC-03 and HT-05.
- Attitude matters as much as temperature. At 300 K a sun-facing face more than doubles the area.
- A published estimate of about 2,500 m2 for 1 MW [S38] sits above this range. Its basis was not read; it is consistent with lower radiator temperature or one-sided panels.
- The ISS external active thermal control system, the largest flown pumped radiator loop, rejects up to 70 kW with two ammonia loops and six radiators of eight panels [S31, S32]. A 1 MW orbital data centre needs about 15 times that capacity (computed: 1,050 / 70).

### Solar array area

- System efficiency = cell efficiency × packing 0.85 × temperature 0.90 × end-of-life 0.95 (all three factors assumed).
- III-V triple-junction cells: 29.5 % at beginning of life and 28.1 % at end of life for one qualified cell [S49]. With 30 % cells the system efficiency is 0.218 and the area is 1.084 MW / (1,361 × 0.218) = 3,654 m2.
- Silicon cells at 22 % (assumed): system efficiency 0.160, area 4,983 m2.
- At 100 to 120 W/kg [S34], the array mass is 9.5 to 11.4 t (computed: 1.084 MW / 0.95 / specific power).
- For scale: one ISS roll-out array wing gives about 28 kW at beginning of life [S33, S34]. 1 MW needs about 39 such wings (computed: 1,084 / 28).

### Eclipse and storage

- A dawn-dusk orbit has a seasonal eclipse of up to about 20 minutes per orbit [S51].
- Battery at 20 minutes, 80 % usable fraction (assumed): 1.084 MW × 0.333 h / 0.8 = 0.45 MWh; 1.8 to 3.0 t at 250 to 150 Wh/kg (assumed pack energy density).
- An ISS-like inclined orbit with about 36 minutes of eclipse per orbit (assumed) needs 0.81 MWh and an array 1.61 times larger. The dawn-dusk orbit is the only practical choice for a solar data centre in LEO.

### Mass budget

| Item | Low (t) | High (t) | Basis |
|---|---|---|---|
| IT hardware | 5.0 | 11.2 | High: a GB200 NVL72 rack is 1,472 kg for 132 kW [S50], so 11.2 kg/kW. Low: assumed space repackaging without rack frame, busway or liquid manifolds |
| Radiator panels at 325 K, 1,205 m2 | 2.4 | 12.0 | 2 kg/m2 advanced to 10 kg/m2 metal [S46] |
| Pumped loop, pumps, fluid | 0.7 | 3.6 | Assumed 30 % of radiator mass |
| Solar array | 9.5 | 11.4 | 100 to 120 W/kg [S34] |
| Battery, dawn-dusk orbit | 1.8 | 3.0 | Computed above |
| Structure, propulsion, avionics, communications | 2.9 | 6.2 | Assumed 15 % of the subtotal |
| **Total** | **22.3** | **47.4** | Radiation shielding excluded |

Caption: Mass budget for 1 MW of IT load, computed in this note. Total rounded in the summary to 22 to 47 t, that is 22 to 47 kg/kW.

- Turyshev gives 29.4 kg/kW for power, storage and radiator, and 34 to 59 kg/kW with fixed spacecraft mass [S37]. Whether that figure includes IT hardware was not read.
- The solar array and IT hardware dominate. Radiator mass matters only for heavy metal panels.
- One Starship-class launch of 100 to 150 t (assumed payload) could carry two to six such megawatt units; deployment of thousands of m2 of array and radiator per megawatt is the harder problem.

### Radiation

- LEO below about 500 km has trapped-particle doses of about 100 to 1,000 rad(Si) per year [S43]. A sun-synchronous orbit gives below 1 krad(Si) per year behind 4 mm of aluminium [S44].
- Google's expected shielded five-year dose is 750 rad(Si) [S2], that is 150 rad per year.
- At 44 rad per uncorrectable HBM event [S3] and 150 rad per year, each chip sees about 3.4 such events per year (computed: 150 / 44). A 1 MW cluster of about 1,000 accelerators (assumed, 1 kW each) sees about 3,400 per year, or about 9 per day (computed).
- At one crash per 5 krad per chip [S3], the same cluster sees about 30 system crashes per year (computed: 1,000 × 150 / 5,000).
- These rates are manageable for inference with checkpointing. They are not established for large synchronous training runs; no public in-orbit data exist at cluster scale.
- Displacement damage to solar cells is covered by the end-of-life factor; single-event effects in power electronics are not assessed here.

### Optical links

- NASA TBIRD reached 200 Gbps space-to-ground, from two 100 Gbps channels, with up to 4.8 TB per pass [S45].
- Suncatcher's bench link reached 1.6 Tbps between two nodes [S8]. The Chinese constellation reports up to 100 Gbps between satellites [S29].
- The cluster needs tens of Tbps between satellites [S1], which drives the close formation.
- Ground links suit inference and model upload. Training data transfer at petabyte scale needs many passes or relay networks; the volume per pass is the constraint, not latency.

## Engineering view (L6)

- Heat rejection is the defining constraint. It sets radiator temperature, coolant loop design and attitude. The first Suncatcher prototype is already heat-limited [S5].
- Area, not mass, is the dominant difficulty. About 1,200 m2 of radiator and 3,650 m2 of array per MW must deploy, hold flatness, and keep their attitude.
- A single-phase pumped loop at 1 MW is about 15 times the ISS loop [S31]. Two-phase pumped loops or loop heat pipes would reduce pump power and temperature drop; flight heritage at this scale does not exist.
- Ammonia freezes at about −78 °C [S31]. Radiator panels on the cold side need freeze tolerance or bypass control.
- Micrometeoroid and debris strikes on large radiators force redundant flow paths. The ISS vented one radiator in 2008 after face-sheet damage and returned it to service in January 2025 [S31, S32].
- Repair is by replacement. A failed rack in orbit means a failed satellite or a servicing mission.
- Thermal analysis needs orbit-averaged and transient models. The CFD cases HT-01 to HT-14 hold no space radiator case. HT-03 (micro-channel) and HT-05 (GPU cold plate) cover the chip-to-coolant path. Radiator view factors and fin conduction belong to the AIC-14 catalogue.

Proposed analysis case for AIC-14: a two-sided radiator fin with a pumped tube, solved for conduction and surface-to-surface radiation to an Earth and Sun environment. Proposed solution: OpenFOAM `viewFactorsGen` plus a solid conduction solver, checked against the closed-form fin efficiency and the view factors computed in this note (0.824 nadir-facing, 0.241 edge-on at 650 km).

## Economic view (L7)

### Launch cost trend

| Vehicle or projection | Cost to LEO ($/kg) | Basis |
|---|---|---|
| Average, 1970 to 2000 | 18,500 | 2018 dollars [S35] |
| Space Shuttle | 54,500 | $1.5 billion for 27,500 kg [S35] |
| Falcon 9 | 2,720 | Advertised $62 million for 22,800 kg [S35] |
| Falcon 9, reusable | 3,600 | As reported [S4] |
| Falcon Heavy | 1,400 | Estimate [S35] |
| Starship, filed price | about 600 | $90 million for 150 t, as reported [S52] |
| Projection, mid-2030s | 200 or less | Google projection [S3] |
| Starship target | below 100 | Company target, conditional on full reuse and high flight rate [S52] |

Caption: Launch cost per kg to LEO. The long series is in [S36].

### Cost per kW-year

- Launch cost per kW-year = launch $/kg × kg/kW / life. With 22.3 to 47.4 kg/kW and five years (computed):
  - $2,720/kg: $12,100 to $25,800 per kW-year;
  - $1,400/kg: $6,200 to $13,300 per kW-year;
  - $200/kg: $890 to $1,900 per kW-year;
  - $100/kg: $450 to $950 per kW-year.
- Google's preprint uses a Starlink V2 mini proxy and finds about $810 per kW-year at $200/kg, and about $14,700 per kW-year at $3,600/kg, as reported [S4]. Its terrestrial comparator is $570 to $3,000 per kW-year of power spend [S4].
- Terrestrial capital: $8.9 to $23.3 million per MW all-in, excluding chips, in the 2026 Cushman & Wakefield guide [S41]. Over 15 years, straight line, that is $590 to $1,550 per kW-year (computed).
- Terrestrial energy at PUE 1.2 (assumed) and $0.06 to $0.25 per kWh: $630 to $2,630 per kW-year (computed: 1.2 × 8,760 h × price).
- Space removes the energy bill and grid wait, but its launch cost alone at $200/kg matches the terrestrial building and energy cost per kW-year. Spacecraft hardware, deployment and shielding come on top.
- Break-even estimates differ: about $250/kg [S39], about $200/kg [S3], and about $100/kg [S40].
- Thermal hardware is estimated at 2 to 5 % of total cost at high performance [S39].
- An analysis reports that orbital solar data centres could emit about ten times the life-cycle emissions of a terrestrial site [S53]. ASCEND also makes its emissions case conditional on a much cleaner launcher [S25].

## Risks, stated plainly (L6, L7)

1. **Launch cost.** The case needs $200/kg or less. That is a projection [S3], not a price. Today's price is more than ten times higher [S4, S35].
2. **Heat.** Large deployed radiators at 300 to 350 K have no flight heritage above 70 kW [S31]. The first prototype is heat-limited [S5].
3. **Radiation.** HBM errors and system crashes occur at measured rates [S3]. Cluster-scale effects on training are not established.
4. **Hardware life.** Accelerators turn over in about five years on Earth. In orbit the whole satellite is the unit of replacement, so obsolescence and failure write off launch cost.
5. **Debris and space traffic.** Thousands of m2 per MW raise collision cross-section. A 2,800-satellite constellation [S28] adds to congestion. Deorbit and debris rules apply; they are not assessed here.
6. **Claims outrun evidence.** The Starcloud 20-fold cost claim omits IT and shell costs [S14]. The Aetherflux launch is not confirmed [S24]. The Axiom launch date is company-reported only [S15].
7. **Bandwidth.** Ground links of hundreds of Gbps [S45] limit data-heavy workloads.
8. **Emissions.** The environmental case depends on cleaner launch [S25, S53].

## Open questions

- What radiator temperature do flight accelerators allow, given junction limits and the cold-plate resistance from AIC-03?
- What is the Starcloud-2 radiator area and mass, and how does it perform in orbit?
- Did the Aetherflux (Cowboy Space) demonstrator launch, and what did it show?
- What are the in-orbit error rates from the Suncatcher prototype compared with the ground test [S3]?
- Does Turyshev's 34 to 59 kg/kW include IT hardware [S37]?
- What are deorbit and space-traffic obligations for a 1 MW, several-thousand-m2 spacecraft?

## Continual improvement

What to check next:
- Read every source in the sources file directly and change its status to `read` where the page confirms the number. This pass was blocked by the network policy.
- Read the Suncatcher preprint [S3] tables for mass, power and $/kW-year, and replace the secondary figures from [S4].
- Get the Starcloud white paper table [S13] and the Turyshev paper [S37] radiator sizing basis, and reconcile with the 870 to 1,730 m2 computed here.
- Replace assumed values (coating properties, packing and temperature factors, battery density, structure fraction, IT mass in orbit) with cited values.
- Run the radiator fin analysis case proposed above under AIC-14.

What would change the conclusions:
- Launch prices below $200/kg actually charged to third parties.
- Flight data from a radiator above 100 kW.
- In-orbit cluster error rates much worse or better than the ground test.
- Terrestrial grid connection waits or power prices rising far above the ranges used here.
