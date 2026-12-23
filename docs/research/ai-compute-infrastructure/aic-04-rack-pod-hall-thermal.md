# AIC-04 Rack, pod and hall thermal architecture

Issue: #5855, work package AIC-04. Levels L2 to L4. Checked 22 Dec 2026 (source-verification pass; second-reader fixes of the same day).

## Executive summary

AI rack power has gone beyond what room air can serve. Uptime's survey puts the average of modal (most common) rack densities at 7.8 kW in 2026, excluding facilities with rack densities above 30 kW [S76]. A GB200 or GB300 NVL72 rack draws about 120 to 140 kW [S2][S3][S5][S7]. One OEM rates its Vera Rubin NVL72 rack at about 227 kW of heat [S17]. NVIDIA showed a 600 kW Kyber rack for late 2027 [S74]. The +/-400 VDC and 800 VDC power architectures are designed for racks of up to 1 MW [S1][S14].

The air and liquid split now governs hall design. Current hybrid racks send 85 to 90 % of their heat to liquid [S4][S5][S6]. The Vera Rubin rack sends about 96 % [S17]. NVIDIA claims 100 % liquid and no fans for Rubin [S15]. The thermal chain runs from the cold plate through the technology cooling system (TCS) loop and the coolant distribution unit (CDU) to the facility water system (FWS) and heat rejection. Where the liquid goes to facility water, room air directly carries 4 to 15 % of rack heat, so the direct air load is rack power x (1 - liquid fraction). Where a liquid-to-air unit serves the rack, the room receives the full rack heat [S7]. Published CDUs range from a 70 kW liquid-to-air unit [S73] to in-row liquid-to-liquid units of 1.3 to 5 MW [S3][S16][S30].

Warm facility water is the main economic lever. ASHRAE liquid classes run from W17 to W45 and W+ (above 45 °C) [S22][S25]. NVIDIA claims its 45 °C design allows dry coolers without chillers in favourable climates, except perhaps 1 % of the year [S15]. In a model of 12 sites in the United States, dry cooling could not meet a 41.7 °C fluid temperature at three hot desert sites [S40]. In one published 1,500 kW case, the air-cooled chiller plant used 2.9 times the annual energy of the water-cooled plant (computed) [S83]. Cooling-tower makeup is about 1.7 to 2.2 L per kWh, and evaporation alone about 1.2 to 1.4 L per kWh, depending on whether the source's ton is a 12,000 Btu/h refrigeration ton or a 15,000 Btu/h tower ton (computed; ton basis assumed) [S38][S92]. This trade between power and water sets PUE and WUE.

Thermal ride-through is the new failure mode. With liquid on the chip, critical temperatures follow a loss of coolant flow within seconds [S60]. When heat rejection is lost but the pumps keep running, the water mass of the TCS and FWS loops bridges the gap. About 14.4 m3 of water per MW covers an assumed 5-minute restart at a 5 K allowed rise (computed). One current chiller is online in as little as 43 s and near full load in under 4 min [S85]; another reaches 80 % load 160 s after power returns [S84]. Pumps and CDU controls therefore need UPS power, and storage has to be sized against the actual plant recovery time [S61][S84].

Evidence: 75 of the 92 sources were opened and the cited values found on them; [S21] is a public abstract only, and [S40] was cross-checked with the matching SSRN abstract. The other 17 could not be opened. Numbers that rest only on them are marked "unverified".

Pointer: tables of values are in `aic-04-rack-pod-hall-thermal.records.yaml`.

## 1 Rack density progression (L2)

- Uptime's 2025 survey gives an average of modal rack densities of almost 9 kW, or 7.5 kW without facilities of 30 kW or more. In 2024 the second figure was 6.8 kW [S18][S19]. In 2026 the average of modal densities exceeded 11 kW for the first time, and 7.8 kW without the high-density facilities [S76][S20]. More than 80 % of operators say their facility has no rack above 30 kW [S18].
- Meta's Catalina rack (GB200) uses an ORv3 high-power rack rated up to 140 kW [S10]. Its first deployment was 93.5 kW per rack, with air-assisted liquid cooling (AALC) racks for air-cooled sites [S11].
- NVIDIA gives about 120 kW for the DGX GB200 rack, fed by eight 33 kW power shelves [S2]. An OEM lists 125 to 135 kW operating power and 132 kW of power shelves [S3].
- One OEM gives 135 kW TDP for a GB300 NVL72 rack, and up to 155 kW peak [S5]. Microsoft gives up to about 136 kW of IT load [S7].
- Vera Rubin NVL72: one OEM gives about 227 kW of rack heat dissipation, with four 110 kW power shelves [S17]. A second OEM lists the same four 110 kW shelves [S16]. These are vendor design values, not measured draw.
- Kyber: at GTC 2025 NVIDIA described a Rubin Ultra rack with 576 GPU dies drawing 600 kW, due in late 2027 [S74]. The Kyber rack shown at GTC 2026 had half the compute sleds, and NVIDIA did not restate its power [S75]. The 600 kW single-rack figure may therefore no longer hold.
- Google states ML will need more than 500 kW per IT rack before 2030. It is moving from 48 VDC to +/-400 VDC so racks can scale from 100 kW to 1 MW [S1]. NVIDIA states 800 VDC supports 1 MW racks from 2027 [S14]. Both are roadmap claims.

Engineering view: the step from 7.8 kW to 140 kW is a factor of 18 (computed). Rooms, raised floors and air handlers sized for the average rack cannot serve AI racks without liquid. At 1 MW, power shelves move out of the rack into sidecars [S1][S14], so a "rack" footprint now includes one or two sidecars. Floor loading, sidecar space and pipe routing become pod-level constraints.

## 2 Air and liquid split in hybrid cooling (L2, L3)

- CoreWeave states its GB200 clusters are 85 % liquid-cooled and 15 % air-cooled [S4]. This is a facility mix, not a rack specification.
- For GB300 NVL72, Lenovo's product guide gives about 90 % of rack heat to liquid and 10 % to air [S5]. Lenovo's 3D tour of the same rack gives 118 kW liquid and 18 kW air, and states 85 % of the total rack is liquid-cooled [S6].
- For Vera Rubin NVL72, Lenovo gives a nominal heat capture of about 96 % to liquid and 4 % to air, with some fans [S17]. NVIDIA claims Rubin is its first generation with 100 % liquid cooling and no fans [S15]. The difference is unresolved; it may reflect OEM additions to the reference design.

Computed duty for the residual air. The direct air load is rack power x (1 - liquid fraction), so it grows with rack power at a fixed capture: at 90 % capture a 135 kW rack puts 13.5 kW and a 300 kW rack 30 kW into the air (computed). 18 kW of air load at a 15 K rise needs 1.19 kg/s, or 0.99 m3/s (about 2,100 cfm) per rack. Inputs: c_p 1.006 kJ/kg K, density 1.2 kg/m3, load from [S6]. A 100-rack GB300 hall at this split still has 1.8 MW of air load (computed). At the Rubin split, 4 % of 227 kW is about 9 kW of air per rack (computed from [S17]). This direct air load still needs a heat sink: a rear-door coil, in-row cooler or room air handler on chilled or facility water. Containment separates the supply and exhaust streams; it cannot reject heat. Where a liquid-to-air unit serves the rack, the room air handlers carry the full rack heat plus unit losses: Microsoft's HXU units put about 136 kW per GB300 rack into room air at air-cooled sites [S7].

Computed duty for the liquid: water at a 10 K rise needs 1.44 L/min per kW (c_p 4.18 kJ/kg K). A 118 kW liquid load needs about 170 L/min. A 600 kW rack needs about 860 L/min. OCP guidance gives 2.0, 1.5 and 1.25 L/min per kW for PG25 at a 7.5, 10 and 12 K rise [S28]. A 25 % propylene glycol mix, used in the Rubin loop [S15], therefore needs about 4.5 % more volume flow than water at 10 K (computed, 1.5 / 1.435). The specific heat alone (about 3.9 kJ/kg K, assumed) would give 7.2 % at equal density; the higher density of PG25 accounts for the difference.

## 3 CDUs, rear doors and containment (L2, L3)

CDU placement:

| Type | Heat sink | Public example | Value | Basis |
|---|---|---|---|---|
| Sidecar or in-row, liquid-to-air | Room air | Vertiv CoolChip CDU 70 | 70 kW at 15 K approach, 40 °C supply, 70 L/min | vendor spec [S73] |
| Sidecar, liquid-to-air | Room air | Supermicro L2A sidecar CDU | 200 kW or 500 kW | vendor spec [S16] |
| Sidecar HXU, liquid-to-air | Room air | Microsoft next-generation HXU | more than 240 kW per rack; 2x the first generation | operator statement [S8] |
| In-rack, liquid-to-liquid | Facility water | Supermicro 4U CDU | 250 kW | vendor spec [S3] |
| In-row, liquid-to-liquid | Facility water | Vertiv CoolChip CDU 2300 | 2,300 kW at 4 K approach; 47.8 kW input | vendor spec [S30] |
| In-row, liquid-to-liquid | Facility water | CoolIT CHx2000; Supermicro in-row CDU | 2 MW at 5 K approach; up to 5 MW | vendor claims [S67][S16] |
| In-row, Google design | Facility water | Project Deschutes, 4th generation deployed, 5th in concept | 2 MW (unverified) | vendor claim [S1][S32] |

Table 1. CDU types and public capacities.

- Google uses in-row CDUs with redundant pumps and heat exchangers, and reports CDU fleet availability of about 99.999 % since 2020 [S1]. Microsoft states more than 99.9 % uptime for its next HXU, with redundant pumps, fans and power feeds [S8].
- The Vertiv 2,300 kW CDU draws 2.1 % of its rated heat (computed, 47.8 / 2,300 kW). It controls secondary temperature within +/-1 K and supports W45 facility water [S30]. The CDU 70 draws 1.92 kW per pump at maximum flow [S73].
- Liquid-to-air units let liquid racks run in air-cooled halls. Microsoft first used one with its Maia 100 platform [S9]. They put the full rack heat back into the room air, where the hall's air handlers have to reject it [S7]. An NVIDIA staff member called Microsoft's approach "wasteful" in an internal email, while noting its flexibility and fault tolerance [S71]. It trades efficiency for speed of deployment.

Rear-door heat exchangers and containment:

- One vendor rates its active rear door at up to 75 kW per rack [S33]. A typical range of 20 to 80 kW is unverified [S34]. Capacity depends on water temperature and flow, air flow and load. No independent test at 75 kW was found.
- A vendor model gives 43 % lower annual cooling-system energy for hot-aisle over cold-aisle containment, or 15 % lower annualized PUE, mainly from more economiser hours [S82]. This is a single vendor's model.
- An academic study cites earlier work that found 22 % energy saving with cold-aisle containment. It also reports 20 % more saving when cooling is controlled from rack sensors rather than server inlet data [S37]. ENERGY STAR gives 10 to 35 % cooling savings from separating supply and exhaust air [S36].
- Containment allows a higher supply-air temperature without hot spots [S82][S37].

Engineering view: in a hybrid hall on facility water, the rear door or room cooling carries the direct air load, rack power x (1 - liquid fraction), plus the heat of other equipment in the room. Its sizing follows both the rack power and the liquid split: at 90 % capture, 135 kW and 300 kW racks give 13.5 and 30 kW (computed). Containment separates streams but cannot reject heat. A liquid-to-air unit returns the full rack heat to the room. CFD of a liquid hall needs the cold-plate heat share as a boundary input (see section 8).

## 4 Heat rejection (L4)

- A study of a steady 1,500 kW cooling load in Denver gives 1,610,748 kWh a year for a water-cooled chiller plant (chillers, pumps, tower and plate exchanger) and 4,663,740 kWh for an air-cooled plant (chillers and pumps) [S83]. As annual averages that is 0.43 and 1.25 kW/ton, or COP 8.2 and 2.8 (computed; 3.517 kW per ton, 8,760 h). The air-cooled plant uses 2.9 times the energy (computed). The authors work for a cooling-tower maker [S83]. Ranges for Phoenix and Los Angeles from a second report of the study are unverified [S39].
- A chiller maker gives rough cooling-tower losses of 0.0224 gpm/ton evaporation, 0.0004 drift and 0.0108 blowdown, 0.0336 gpm/ton makeup in total, without stating the ton basis [S38]. ASHRAE distinguishes the 12,000 Btu/h refrigeration ton (3.517 kW of cooling) from the nominal 15,000 Btu/h tower ton (4.396 kW of heat rejected) [S92]. Makeup is 7.63 L/h per ton, which is 2.17 L per kWh of cooling on the refrigeration-ton basis or 1.74 L per kWh of heat rejected on the tower-ton basis. Evaporation alone is 1.45 and 1.16 L/kWh on the same two bases (computed). Which basis applies is assumed; makeup includes blowdown, which can be reduced by water treatment, while evaporation follows the heat rejected. The United States Department of Energy treats cooling towers as the water-intensive part of data-centre cooling [S41]. Air-cooled chillers use no water but run at a larger lift, because they reject heat against dry bulb [S38].
- Adiabatic assist against dry operation cut heat-rejection electricity by a median 30.5 % (maximum 41 %) for a 10 MW facility over 12 sites in the United States, with continuous spray and fan modulation [S40]. It used 8 to 56 gal (30 to 210 L) of on-site water per kWh saved [S40]. The study finds this shifts water from the grid to the site rather than reducing it. At Phoenix, Las Vegas and Tucson, dry cooling could not reach a 41.7 °C fluid leaving temperature at 0.4 % design conditions [S40].
- NVIDIA claims its 45 °C design allows chiller-less operation with dry coolers in favourable climates, with chillers perhaps 1 % of the year in some climates. It gives the cooling-tower baseline as about 2.6 million gal per MW per year [S15]. That is 1.12 L per kWh of IT energy (computed, assuming a continuous 1 MW IT load).
- Microsoft states its newer AI sites use closed-loop direct-to-chip cooling with chillers. It states each such site avoids more than 125 million L of water a year, with a "nominal" rise in annual energy use [S42]. It states about 90 % of its 2025 owned fleet uses low- or zero-water cooling, and that hot sites such as Phoenix may use water up to 40 % of the year [S43].

| Option | Site water | Energy | Facility supply it suits |
|---|---|---|---|
| Air-cooled chiller plant | None in operation | Highest; annual COP 2.8 in Denver (computed) [S83] | W17 to W32 |
| Water-cooled chiller with towers | Makeup 1.7 to 2.2 L/kWh, ton basis assumed (computed) [S38] | Annual COP 8.2 in Denver (computed) [S83] | W17 to W32 |
| Cooling tower, free cooling | Makeup 1.7 to 2.2 L/kWh, ton basis assumed (computed) [S38] | Fans and pumps only | W27 to W+ |
| Dry cooler | None | Fans; capacity falls in hot weather | W32 to W+ (assumed) |
| Adiabatic (assisted dry) | 30 to 210 L per kWh saved, with continuous spray in the modelled run [S40] | Median 30.5 % below dry, continuous spray and fan modulation [S40] | W32 to W+ (assumed) |

Table 2. Heat rejection options. The adiabatic entries come from one modelled operating mode (continuous spray with fan modulation); no saving is established for spraying only at peak. Chiller and cooling-tower suitability by class follows the ASHRAE table as reproduced in [S25]. That table does not list dry coolers; the dry-cooler and adiabatic entries are assumed.

## 5 ASHRAE classes, PUE and WUE (L4)

Standards values only. No licensed text is reproduced.

- **Air classes (ASHRAE TC 9.9 Thermal Guidelines).** Recommended inlet 18 to 27 °C for A1 to A4. Allowable: A1 15 to 32 °C, A2 10 to 35 °C, A3 5 to 40 °C, A4 5 to 45 °C [S91][S26][S27]. Confirmed by ASHRAE's 5th edition reference card.
- **H1 class** (high-density air-cooled equipment, 5th edition, 2021): recommended 18 to 22 °C and allowable 15 to 25 °C before altitude derating [S91][S27][S86]. Confirmed by ASHRAE's 5th edition reference card.
- **Liquid classes.** The 5th edition renamed W1 to W5 as W17, W27, W32, W45 and W+, and added W40 [S22][S25]. The number is the upper facility supply temperature in °C. The lower limit of the original classes is 2 °C, and W+ is above 45 °C [S22][S23][S25]. Confirmed by three sources and the ASHRAE reference card [S91]. W32 and W40 systems can use supplemental chillers; the class table does not assign dry-cooler suitability. Compliance with a class means full, unthrottled IT operation at all temperatures in the class [S22].
- **TCS temperatures.** OCP guidance groups secondary supply into 15 to 25 °C, 30 to 37 °C and 40 to 45 °C tiers [S28]. A vendor proposal of a 30 °C minimum TCS supply is unverified [S29]. NVIDIA's Rubin loop takes up to 45 °C in and about 55 °C out [S15][S68].
- **PUE.** PUE is total facility energy over IT energy [S18][S44]. Uptime's survey average was 1.54 in 2025 (weighted, n = 681), the sixth year of little change [S18], and 1.52 in 2026 (n = 644) [S76]. Respondents' largest data centres averaged 1.45 in 2026 [S76]. Google's fleet was 1.09 in 2025 [S77]. Microsoft's global fleet was 1.17 in FY25 [S44]. The ISO/IEC 30134-2 number for the PUE standard is assumed; its catalogue page could not be opened.
- **WUE.** ISO/IEC 30134-9:2022 specifies WUE as a KPI [S49]. Microsoft divides annual water for cooling and humidification by annual IT energy, in L/kWh [S42][S44]. Microsoft reports 0.30 L/kWh for FY24 and 0.27 L/kWh for FY25 [S43][S44]. LBNL's model gives an average site WUE for data centres in the United States of just over 0.36 L per kWh of IT energy through 2023 (pp. 39, 48), and 4.52 L of indirect water per kWh of total data-centre electricity in 2023 (p. 57) [S50]. The two rates have different denominators, so their quotient is not a water ratio. A slide summary of the same report gives 0.38 L/kWh direct [S51].
- Google replenished 64 % of its freshwater consumption in 2024 [S47] and about 78 % in 2025 [S48].

Engineering view: PUE does not capture fan power moved into the IT side. Fanless liquid racks reduce IT power, so a facility can show a higher PUE while using less total energy. Site WUE does not count water at the power plant. A zero-water site with air-cooled chillers shifts water to the grid. In the LBNL model for 2023, the indirect water of about 800 billion L is roughly 12 times the 66 billion L of direct water (computed from the national volumes, pp. 55 and 57) [S50]. These are model estimates.

## 6 Heat reuse (L4, L5)

- Meta's Odense site feeds the Fjernvarme Fyn district heating network; Meta's post of 13 Oct 2020 says heat delivery began that year [S87]. The figures grew in stages, and the page dates differ from the project dates. An Alfa Laval story dated 8 Jan 2026 gives 100,000 MWh a year, about 7,000 homes; IESenergy ApS delivered the heat pumps and Alfa Laval supplied their evaporators, condensers, subcoolers and oil coolers [S79]. Meta's expansion announcement of 13 Oct 2020 projects 165,000 MWh a year, enough for 11,000 homes, once the expansion is complete [S87]. Ramboll's project page (undated) says the energy centre was completed in 2019 and expansion planning began in 2020; it gives 215,000 MWh a year, more than 12,000 homes in 2023, ammonia heat pumps raising the heat to 70 to 75 °C and a total heat output of about 45 MW [S52]. The sources give no measured time series.
- Google's Hamina site is to supply heat that Haminan Energia expects to cover 80 % of the local network's annual heat demand. This was announced in May 2024 as a plan [S78].
- Microsoft Espoo district heating, Nebius Mäntsälä (about 20,000 MWh a year) and Stockholm Data Parks are reported by the World Economic Forum; the page could not be opened here, so these figures are unverified [S53].
- EU Energy Efficiency Directive (EU) 2023/1791. Article 12(1): operators with an installed IT power demand of at least 500 kW publish the Annex VII information each year [S80][S56][S57]. The KPIs include PUE, WUE, energy reuse factor (ERF) and renewable energy factor [S57], detailed in Delegated Regulation (EU) 2024/1364 [S56]. Article 26(6): data centres with a total rated energy input above 1 MW use their waste heat unless it is not technically or economically feasible [S80][S57]. Confirmed by three sources, including the directive text.
- German Energy Efficiency Act (EnEfG), applicability. The two versions use different scope tests, and each applies only with its own § 11. Published § 3 no. 24: a data centre has a non-redundant rated electrical connection of 300 kW or more; a network node that only connects other data centres and mainly does no data processing is excluded [S90]. Passed § 2 no. 19 (PDF p. 5): a data centre as defined in Regulation (EC) No 1099/2008, Annex A point 2.6.3.1.16, with at least 500 kW of installed IT power [S88]. A site with a 600 kW non-redundant connection and 400 kW of installed IT is in scope of the published text but not of the passed text. The 10 MW split in the passed text selects a PUE limit only once the site is in scope.
- EnEfG § 11 as published (in force on 22 Dec 2026; the amendment's commencement is unconfirmed) [S81]. Existing data centres (operating before 1 Jul 2026) reach PUE 1.5 or lower from 1 Jul 2027 and 1.3 from 1 Jul 2030 (§ 11(1)). Data centres starting operation from 1 Jul 2026 reach PUE 1.2 or lower and a reused-energy share (ERF, DIN EN 50600-4-6) of at least 10 %; a start from 1 Jul 2027 needs a planned share of at least 15 % and a start from 1 Jul 2028 a planned share of at least 20 %, each as an annual average within two years of start (§ 11(2)). § 11(3) lifts the ERF requirement only if the operator proves one of three conditions: (1) the share later falls short through subsequent events without the operator's fault; (2) a nearby municipality or heat-network operator has signed an agreement declaring a concrete intention to build or permit heat networks so that the share can be met within ten years, and the agreement includes an investment plan and rules on connection-line costs and the waste-heat price; (3) a nearby heat-network operator does not accept within six months an offer of reused energy at cost, although the operator already has the necessary infrastructure, in particular a heat transfer station. A ten-year contract alone, or an ignored offer without that infrastructure, does not qualify. The full statutory tests govern (record G3).
- EnEfG amendment as passed by the Bundestag on 10 Dec 2026 (Bundesrat print 733/26, pp. 10-11 of the PDF) [S88]. Existing data centres: PUE 1.6 or lower from 1 Jul 2027 and 1.4 from 1 Jul 2030. New data centres from 1 Jul 2026: PUE 1.3 or lower below 10 MW of installed IT power and 1.2 from 10 MW, the same 10 % share and planned 15 % and 20 % shares, met within four years of start. These limits apply only to sites within the passed scope test (500 kW of installed IT). The share may fall short where a heat-network connection exists (§ 11(2), PDF p. 11). § 11(3) keeps nos. 1 to 3 in a shorter form (no. 2 without the investment plan and cost rules, no. 3 without the heat transfer station) and adds no. 4: no technically and economically reasonable connection to an existing or planned heat network, shown by a cost-benefit analysis under § 16(3) and (4). In cases of nos. 2 to 4 the data centre must be built with enough space for the heat-supply infrastructure. The full statutory tests govern (record G5). On 18 Dec 2026 the Bundesrat decided not to request the mediation committee [S89]. Article 6 puts the act in force on the day after promulgation; promulgation by 22 Dec 2026 was not found, so commencement is unconfirmed and the passed text is treated as not yet in force. Earlier stages: the cabinet draft of 24 Jun 2026 [S54] and a ministerial draft that tied the exemption to a heat network within 5 km [S58].

Engineering view: the published and passed EnEfG versions differ in PUE limits and in the period to reach them; a design checked today should state which version it uses. Warm-water liquid cooling raises the grade of reusable heat. A 45 °C supply and 55 °C return [S15] is close to low-temperature district heating, so heat-pump lift falls. Odense still lifts its heat to 70 to 75 °C [S52]. Air-cooled heat at 30 to 40 °C needs a larger lift.

## 7 Thermal ride-through (L2 to L4)

Two failure cases differ by orders of magnitude:

1. **Loss of TCS flow** (pump trip, CDU fault). The thermal mass between die and coolant is small. Schneider states that high-density AI systems reach critical temperatures in seconds [S60]. No traceable simulation or measurement of the time from pump loss to throttling was found. A vendor states that pump motors draw about 1.2 to 1.5 times running current at start, enough to trip a UPS sized for IT load only, and that an interruption of about half a minute, before backup power takes over, can already damage chips; this describes a damage window, not a generator start time or a permissible UPS cut-off time. The page could not be opened here, so these statements are unverified [S59].
2. **Loss of heat rejection with pumps running** (chiller trip, FWS fault). Loop water mass buffers the heat. Computed: 1 m3 of water at 1 MW and a 5 K allowed rise gives 20.9 s (fully mixed). A 2009 report gives chiller restart to chilled-water setpoint cut from 13 min to under 3 min [S63]. Current vendor figures are online in as little as 43 s and near full load in under 4 min for a water-cooled centrifugal chiller [S85], and 160 s to 80 % of full load for an air-cooled data-centre chiller [S84]. These are vendor figures.

Computed storage to bridge a restart at 1 MW and a 5 K allowed rise: 14.4 m3 for 5 min and 43.1 m3 for 15 min. The 5 and 15 min durations are assumed scenarios; none of [S63][S84][S85] gives them. The cited figures (43 s online, 160 s to 80 % load, under 3 or 4 min to setpoint or near full load) fall within the 5 min case. Stratification cannot change the stored energy at a fixed mass and temperature swing; it only keeps the supply temperature steady for longer before the mixed outlet warms.

- Schneider recommends thermal storage tanks on both the TCS and FWS [S60]. It separates electrical from thermal ride-through. It states that a tank cannot protect the chips if TCS circulation stops, and that storage should follow the actual plant recovery sequence [S61].
- A chiller maker's reference design places storage on the FWS supply for chiller-plant outages and on the TCS supply for resilience. It notes that UPS is then needed for the TCS loop only [S84].

Engineering view: the pumps, CDU controls and valves are part of the critical load. Ride-through in a liquid hall is set by the smaller of the pump-loss time (seconds) and the storage time (minutes). Warmer supply water leaves less margin to the throttle limit, so a W45 design has less ride-through per m3 than a W32 design at the same allowed chip temperature.

## 8 CFD cross-reference

Case ids are from `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`.

- HT-07 (Annex 20 room): selects the turbulence model for room air. Standard k-epsilon passed.
- HT-08 (four-rack room, before and after containment, 2 kW): the containment comparison in section 3. Low power; it does not prove a high-density hall.
- HT-09 (ten-rack research module): rack and cooler flows for black-box racks.
- HT-10 (100-rack hall, mixed air and liquid): needs the cold-plate heat share. Sections 2 and 3 give 85 to 96 % liquid for current racks [S4][S5][S6][S17]. The pass criterion already asks for a one-cooler-off layout, which links to section 7.
- HT-05 and HT-06 (cold plates): supply the rack-level liquid heat share and pressure drop that set CDU duty.
- HT-11 (immersion): not covered here; see AIC-03.
- Proposed for AIC-14: a transient CDU and TCS loop case for pump and chiller trip, with tank stratification. No open measured data were found.

## 9 Economic view (L2 to L4)

Unit costs are not reproduced here (repository rule on prices in public files); the cited sources give them. Relative comparisons only:

- A 2020 vendor study of a 2 MW data centre (200, 100 and 50 racks at 10, 20 and 40 kW) put the liquid-cooled capital cost at 10, 20 and 40 kW per rack 0.57 %, 9.83 % and 14.25 % below a single air-cooled baseline at 10 kW per rack (computed from the published unit costs) [S65]. The saving came mainly from core and shell, racks, rack PDUs and containment. These are vendor-modelled values on a 2020 cost basis.
- STL Partners' figures put a liquid retrofit about 82 % below greenfield liquid-cooled capacity per MW (computed) [S66]. Scope is not stated and the two figures cover unequal scopes, so the comparison is indicative and not comparable with [S65].
- NVIDIA states that cooling energy and water make up about 18 to 26 % of a data centre's annual spend per MW (computed from its stated figures), and claims an annual operating-cost saving for a 50 MW site with liquid cooling [S15][S67]. These are vendor claims on operating cost.
- Computed from the Denver case: an air-cooled plant uses 0.355 kW of power per kW of heat and a water-cooled plant 0.123 kW per kW [S83]. Water-cooled plants trade this saving for tower makeup of about 1.7 to 2.2 L per kWh, depending on the ton basis (computed from [S38][S92]).
- Uptime's 2025 cooling survey finds DLC adoption gradual, with high rack density the top driver [S21]. The full report is paywalled.
- Market signal: Trane shares fell by as much as 11 % in a day and Modine by as much as 21 % after NVIDIA's CEO said at CES in January 2026 that no water chillers are needed [S70]. This signals expectation, not plant performance.

## 10 Open questions

- Measured rack draw and liquid share for Vera Rubin NVL72 and for Kyber are not established. Public figures are vendor design values or supply capacities. NVIDIA's 100 % liquid claim and the OEM's 96 % are not reconciled.
- The Deschutes CDU rating is not established; the 2 MW figure rests on conference slides that could not be opened [S32].
- No independent test of a 75 kW rear door was found.
- No open, measured data on CDU loop transients for a pump or chiller trip were found. The seconds-scale estimates are vendor statements.
- Dry-cooler suitability for W40, W45 and W+ is assumed; the ASHRAE class table does not assign it.
- PUE and WUE for liquid-cooled AI halls specifically (as opposed to fleet averages) are not published by any operator found here.

## Continual improvement

What to check next:

- Find readable copies of the 17 sources marked `located_not_read`. Priority: [S32] Deschutes rating, [S59] pump inrush and damage window, a traceable copy of the practitioner trip simulation [S72], [S39] chiller plant ranges for Phoenix and Los Angeles, [S53] Espoo and Mäntsälä figures.
- Find a primary statement of the ton basis behind the tower water figures [S38].
- Track promulgation of the passed EnEfG amendment [S88] and update section 6 to the version in force.
- Compare the heat-share and rack-power values here with AIC-01 (chip power), AIC-03 (cold plates) and AIC-05 (power chain) in the digest pass.
- Find a measured CDU trip transient (lab or operator incident report) to support the AIC-14 loop case.

What would change the conclusions:

- A published, fanless Rubin or Kyber rack with 100 % of its heat to facility water would remove the direct air load for that rack type only. Network and power equipment, other rack types and any liquid-to-air units still load the room air.
- A measured chiller-less operating year at a 45 °C site in a hot climate would change the heat-rejection ranking in Table 2.
- Measured ride-through data from pump loss to throttling would set the UPS duty for pumps and CDU controls; none was found.
