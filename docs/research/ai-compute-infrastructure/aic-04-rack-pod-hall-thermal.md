# AIC-04 Rack, pod and hall thermal architecture

Issue: #5855, work package AIC-04. Levels L2 to L4. Checked 22 Dec 2026 (source-verification pass).

## Executive summary

AI rack power has gone beyond what room air can serve. Uptime's survey puts the average of modal (most common) rack densities at 7.8 kW in 2026, excluding facilities built for 30 kW or more [S76]. A GB200 or GB300 NVL72 rack draws about 120 to 140 kW [S2][S3][S5][S7]. One OEM rates its Vera Rubin NVL72 rack at about 227 kW of heat [S17]. NVIDIA showed a 600 kW Kyber rack for late 2027 [S74]. The +/-400 VDC and 800 VDC power architectures are designed for racks of up to 1 MW [S1][S14].

The air and liquid split now governs hall design. Current hybrid racks send 85 to 90 % of their heat to liquid [S4][S5][S6]. The Vera Rubin rack sends about 96 % [S17]. NVIDIA claims 100 % liquid and no fans for Rubin [S15]. The thermal chain runs from the cold plate through the technology cooling system (TCS) loop and the coolant distribution unit (CDU) to the facility water system (FWS) and heat rejection. Room air carries only the residual 4 to 15 %. Published CDUs range from a 70 kW liquid-to-air unit [S73] to in-row liquid-to-liquid units of 1.3 to 5 MW [S3][S16][S30].

Warm facility water is the main economic lever. ASHRAE liquid classes run from W17 to W45 and W+ (above 45 °C) [S22][S25]. NVIDIA claims its 45 °C design allows dry coolers without chillers in favourable climates, except perhaps 1 % of the year [S15]. In a model of 12 sites in the United States, dry cooling could not meet a 41.7 °C fluid temperature at three hot desert sites [S40]. In one published 1,500 kW case, the air-cooled chiller plant used 2.9 times the annual energy of the water-cooled plant (computed) [S83]. Cooling towers consume about 2.2 L of water per kWh of heat rejected (computed) [S38]. This trade between power and water sets PUE and WUE.

Thermal ride-through is the new failure mode. With liquid on the chip, critical temperatures follow a loss of coolant flow within seconds [S60]. When heat rejection is lost but the pumps keep running, the water mass of the TCS and FWS loops bridges the gap. About 14 m3 of water per MW covers a 5-minute chiller restart at a 5 K allowed rise (computed). Current chillers state 43 to 160 s to restart or reach 80 % load [S84][S85]. Pumps and CDU controls therefore need UPS power, and storage has to be sized against the actual plant recovery time [S61][S84].

Evidence: 69 of the 86 sources were read in full. The other 17 could not be opened. Numbers that rest only on them are marked "unverified".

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

Computed duty for the residual air: 18 kW of air load at a 15 K rise needs 1.19 kg/s, or 0.99 m3/s (about 2,100 cfm) per rack. Inputs: c_p 1.006 kJ/kg K, density 1.2 kg/m3, load from [S6]. A 100-rack GB300 hall at this split still has 1.8 MW of air load (computed). At the Rubin split, 4 % of 227 kW is about 9 kW of air per rack (computed from [S17]). Containment or rear-door coolers are still needed in a liquid hall.

Computed duty for the liquid: water at a 10 K rise needs 1.44 L/min per kW (c_p 4.18 kJ/kg K). A 118 kW liquid load needs about 170 L/min. A 600 kW rack needs about 860 L/min. A 25 % propylene glycol mix, used in the Rubin loop [S15], needs about 5 % more volume flow (computed; c_p about 3.9 kJ/kg K assumed). OCP guidance gives a coolant rise of 7.5 to 12 K, equal to 1.25 to 2.0 L/min per kW for PG25, with 1.5 L/min per kW at 10 K as a typical target [S28]. The computed glycol figure (about 1.5 L/min per kW) agrees.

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
- Liquid-to-air units let liquid racks run in air-cooled halls. Microsoft first used one with its Maia 100 platform [S9]. They put the full rack heat back into the room air. An NVIDIA staff member called Microsoft's approach "wasteful" in an internal email, while noting its flexibility and fault tolerance [S71]. It trades efficiency for speed of deployment.

Rear-door heat exchangers and containment:

- One vendor rates its active rear door at up to 75 kW per rack [S33]. A typical range of 20 to 80 kW is unverified [S34]. Capacity depends on water temperature and flow, air flow and load. No independent test at 75 kW was found.
- A vendor model gives 43 % lower annual cooling-system energy for hot-aisle over cold-aisle containment, or 15 % lower annualized PUE, mainly from more economiser hours [S82]. This is a single vendor's model.
- An academic study cites earlier work that found 22 % energy saving with cold-aisle containment. It also reports 20 % more saving when cooling is controlled from rack sensors rather than server inlet data [S37]. ENERGY STAR gives 10 to 35 % cooling savings from separating supply and exhaust air [S36].
- Containment allows a higher supply-air temperature without hot spots [S82][S37].

Engineering view: in a hybrid hall, the rear door or containment carries the residual 4 to 15 %. Its sizing now follows the liquid split, not the rack power. CFD of a liquid hall needs the cold-plate heat share as a boundary input (see section 8).

## 4 Heat rejection (L4)

- A study of a steady 1,500 kW cooling load in Denver gives 1,610,748 kWh a year for a water-cooled chiller plant (chillers, pumps, tower and plate exchanger) and 4,663,740 kWh for an air-cooled plant (chillers and pumps) [S83]. As annual averages that is 0.43 and 1.25 kW/ton, or COP 8.2 and 2.8 (computed; 3.517 kW per ton, 8,760 h). The air-cooled plant uses 2.9 times the energy (computed). The authors work for a cooling-tower maker [S83]. Ranges for Phoenix and Los Angeles from a second report of the study are unverified [S39].
- Cooling-tower evaporation is about 0.0224 gpm/ton, and evaporation, drift and blowdown about 0.0336 gpm/ton [S38]. That is 1.45 and 2.17 L per kWh of heat rejected (computed). The United States Department of Energy treats cooling towers as the water-intensive part of data-centre cooling [S41]. Air-cooled chillers use no water but run at a larger lift, because they reject heat against dry bulb [S38].
- Adiabatic assist against dry operation cut heat-rejection electricity by a median 30.5 % (maximum 41 %) for a 10 MW facility over 12 sites in the United States. It used 8 to 56 gal (30 to 210 L) of on-site water per kWh saved [S40]. The study finds this shifts water from the grid to the site rather than reducing it. At Phoenix, Las Vegas and Tucson, dry cooling could not reach a 41.7 °C fluid leaving temperature at 0.4 % design conditions [S40].
- NVIDIA claims its 45 °C design allows chiller-less operation with dry coolers in favourable climates, with chillers perhaps 1 % of the year in some climates. It gives the cooling-tower baseline as about 2.6 million gal per MW per year [S15]. That is 1.12 L per kWh of IT energy (computed).
- Microsoft states its newer AI sites use closed-loop direct-to-chip cooling with chillers. It states each such site avoids more than 125 million L of water a year, with a "nominal" rise in annual energy use [S42]. It states about 90 % of its 2025 owned fleet uses low- or zero-water cooling, and that hot sites such as Phoenix may use water up to 40 % of the year [S43].

| Option | Site water | Energy | Facility supply it suits |
|---|---|---|---|
| Air-cooled chiller plant | None in operation | Highest; annual COP 2.8 in Denver (computed) [S83] | W17 to W32 |
| Water-cooled chiller with towers | ~2.2 L/kWh heat (computed) | Annual COP 8.2 in Denver (computed) [S83] | W17 to W32 |
| Cooling tower, free cooling | ~2.2 L/kWh heat (computed) | Fans and pumps only | W27 to W+ |
| Dry cooler | None | Fans; capacity falls in hot weather | W32 to W+ (assumed) |
| Adiabatic (assisted dry) | Only at peak | Median 30.5 % below dry [S40] | W32 to W+ (assumed) |

Table 2. Heat rejection options. Chiller and cooling-tower suitability by class follows the ASHRAE table as reproduced in [S25]. That table does not list dry coolers; the dry-cooler and adiabatic entries are assumed.

## 5 ASHRAE classes, PUE and WUE (L4)

Standards values only. No licensed text is reproduced.

- **Air classes (ASHRAE TC 9.9 Thermal Guidelines).** Recommended inlet 18 to 27 °C for A1 to A4. Allowable: A1 15 to 32 °C, A2 10 to 35 °C, A3 5 to 40 °C, A4 5 to 45 °C [S26][S27]. Confirmed by two sources: the ASHRAE errata sheet for the 4th edition and a trade article on the 2021 edition.
- **H1 class** (high-density air-cooled equipment, 5th edition, 2021): recommended 18 to 22 °C and allowable upper limit 25 °C [S27][S86]. Confirmed by two sources. The allowable lower limit is given as 15 °C [S27]; another report gives 5 °C. The lower limit is assumed until the 5th edition table is checked.
- **Liquid classes.** The 5th edition renamed W1 to W5 as W17, W27, W32, W45 and W+, and added W40 [S22][S25]. The number is the upper facility supply temperature in °C. The lower limit of the original classes is 2 °C, and W+ is above 45 °C [S22][S23][S25]. Confirmed by three sources. Compliance with a class means full, unthrottled IT operation at all temperatures in the class [S22].
- **TCS temperatures.** OCP guidance groups secondary supply into 15 to 25 °C, 30 to 37 °C and 40 to 45 °C tiers [S28]. A vendor proposal of a 30 °C minimum TCS supply is unverified [S29]. NVIDIA's Rubin loop takes up to 45 °C in and about 55 °C out [S15][S68].
- **PUE.** PUE is total facility energy over IT energy [S18][S44]. Uptime's survey average was 1.54 in 2025 (weighted, n = 681), the sixth year of little change [S18], and 1.52 in 2026 (n = 644) [S76]. Respondents' largest data centres averaged 1.45 in 2026 [S76]. Google's fleet was 1.09 in 2025 [S77]. Microsoft's global fleet was 1.17 in FY25 [S44]. The ISO/IEC 30134-2 number for the PUE standard is assumed; its catalogue page could not be opened.
- **WUE.** ISO/IEC 30134-9:2022 specifies WUE as a KPI [S49]. Microsoft divides annual water for cooling and humidification by annual IT energy, in L/kWh [S42][S44]. Microsoft reports 0.30 L/kWh for FY24 and 0.27 L/kWh for FY25 [S43][S44]. LBNL gives an average direct WUE for data centres in the United States of just over 0.36 L/kWh through 2023, and 4.52 L/kWh of indirect water per kWh of data-centre electricity [S50]. A slide summary of the same report gives 0.38 L/kWh direct [S51].
- Google replenished 64 % of its freshwater consumption in 2024 [S47] and about 78 % in 2025 [S48].

Engineering view: PUE does not capture fan power moved into the IT side. Fanless liquid racks reduce IT power, so a facility can show a higher PUE while using less total energy. Site WUE does not count water at the power plant. A zero-water site with air-cooled chillers shifts water to the grid. In the LBNL figures, indirect water is about 12.6 times direct water (computed, 4.52 / 0.36).

## 6 Heat reuse (L4, L5)

- Meta's Odense site feeds the Fjernvarme Fyn district heating network. Ammonia heat pumps raise the heat to 70 to 75 °C, with a total heat output of about 45 MW. Ramboll gives 215,000 MWh a year and more than 12,000 homes [S52]. The original design figure was 100,000 MWh a year, about 7,000 homes [S79]. A later Meta figure of about 165,000 MWh and 11,000 households is unverified [S53].
- Google's Hamina site is to supply heat that Haminan Energia expects to cover 80 % of the local network's annual heat demand. This was announced in May 2024 as a plan [S78].
- Microsoft Espoo district heating, Nebius Mäntsälä (about 20,000 MWh a year) and Stockholm Data Parks are unverified [S53].
- EU Energy Efficiency Directive (EU) 2023/1791. Article 12(1): operators with an installed IT power demand of at least 500 kW publish the Annex VII information each year [S80][S56][S57]. The KPIs include PUE, WUE, energy reuse factor (ERF) and renewable energy factor [S57], detailed in Delegated Regulation (EU) 2024/1364 [S56]. Article 26(6): data centres with a total rated energy input above 1 MW use their waste heat unless it is not technically or economically feasible [S80][S57]. Confirmed by three sources, including the directive text.
- German Energy Efficiency Act (EnEfG) § 11(2): data centres that start operation from 1 Jul 2026 reach PUE 1.2 or lower and an ERF of at least 10 % (per DIN EN 50600-4-6). The ERF is 15 % for a start from 1 Jul 2027 and 20 % from 1 Jul 2028, reached within two years of start [S81][S54]. § 11(1): existing data centres reach PUE 1.5 from 1 Jul 2027 and 1.3 from 1 Jul 2030 [S81]. Confirmed by two sources, including the act's text.
- A cabinet draft amendment of 24 Jun 2026 keeps the ERF thresholds. It proposes PUE 1.6 and 1.4 for existing sites, an exemption where a heat-network connection is not viable, and a cost-benefit analysis above 1 MW [S54]. An earlier ministerial draft tied the exemption to a heat network within 5 km [S58]. Status: draft, not enacted.

Engineering view: warm-water liquid cooling raises the grade of reusable heat. A 45 °C supply and 55 °C return [S15] is close to low-temperature district heating, so heat-pump lift falls. Odense still lifts its heat to 70 to 75 °C [S52]. Air-cooled heat at 30 to 40 °C needs a larger lift.

## 7 Thermal ride-through (L2 to L4)

Two failure cases differ by orders of magnitude:

1. **Loss of TCS flow** (pump trip, CDU fault). The thermal mass between die and coolant is small. Schneider states that high-density AI systems reach critical temperatures in seconds [S60]. A practitioner simulation of a GB300 hall, giving throttling after about 6 s and a 95 °C limit after about 14 s, is unverified [S72]. Vertiv statements on a 30 s generator start, 1.2 to 1.5 times pump inrush current and a lack of dedicated cooling backup are unverified [S59].
2. **Loss of heat rejection with pumps running** (chiller trip, FWS fault). Loop water mass buffers the heat. Computed: 1 m3 of water at 1 MW and a 5 K allowed rise gives 20.9 s (fully mixed). A 2009 report gives chiller restart to chilled-water setpoint cut from 13 min to under 3 min [S63]. Current vendor figures are online in as little as 43 s and near full load in under 4 min for a water-cooled centrifugal chiller [S85], and 160 s to 80 % of full load for an air-cooled data-centre chiller [S84]. These are vendor figures.

Computed storage to bridge a restart at 1 MW and a 5 K allowed rise: 14.4 m3 for 5 min and 43.1 m3 for 15 min. A stratified tank delivers more usable volume than this fully mixed estimate.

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

- A 2020 vendor study gave $7.02/W for an air-cooled 2 MW data centre and $6.98/W for a liquid-cooled one. At 20 kW and 40 kW per rack the liquid case fell to $6.33/W and $6.02/W [S65]. The saving came mainly from core and shell, racks, rack PDUs and containment. These are vendor-modelled values at 2020 prices.
- STL Partners gives about $2 million per MW for liquid retrofits and upwards of $11 million per MW for greenfield liquid-cooled capacity [S66]. Scope is not stated, so the figures are not comparable with [S65].
- NVIDIA states that data centres spend an estimated $1.9 to 2.8 million per MW per year, of which nearly $500,000 is cooling energy and water [S67]. It claims a 50 MW site can save more than $4 million a year with liquid cooling [S15][S67]. These are vendor claims and opex figures.
- Computed from the Denver case: an air-cooled plant uses 0.355 kW of power per kW of heat and a water-cooled plant 0.123 kW per kW [S83]. Water-cooled plants trade this saving for about 2.2 L of water per kWh of heat (computed from [S38]).
- Uptime's 2025 cooling survey finds DLC adoption gradual, with high rack density the top driver [S21]. The full report is paywalled.
- Market signal: Trane shares fell by as much as 11 % in a day and Modine by as much as 21 % after NVIDIA's CEO said at CES in January 2026 that no water chillers are needed [S70]. This signals expectation, not plant performance.

## 10 Open questions

- Measured rack draw and liquid share for Vera Rubin NVL72 and for Kyber are not established. Public figures are vendor design values or supply capacities. NVIDIA's 100 % liquid claim and the OEM's 96 % are not reconciled.
- The Deschutes CDU rating is not established; the 2 MW figure rests on conference slides that could not be opened [S32].
- No independent test of a 75 kW rear door was found.
- No open, measured data on CDU loop transients for a pump or chiller trip were found. The seconds-scale estimates are vendor statements and one unverified simulation.
- The H1 allowable lower limit and dry-cooler suitability for W40, W45 and W+ are assumed.
- PUE and WUE for liquid-cooled AI halls specifically (as opposed to fleet averages) are not published by any operator found here.

## Continual improvement

What to check next:

- Find readable copies of the 17 sources marked `located_not_read`. Priority: [S32] Deschutes rating, [S59] pump inrush and generator timing, [S72] trip simulation, [S39] chiller plant ranges for Phoenix and Los Angeles, [S53] Odense, Espoo and Mäntsälä figures.
- Open the ASHRAE 5th edition tables (purchase or library) to confirm the H1 lower limit and the W-class equipment table, including dry coolers.
- Track the EnEfG amendment to enactment.
- Compare the heat-share and rack-power values here with AIC-01 (chip power), AIC-03 (cold plates) and AIC-05 (power chain) in the digest pass.
- Find a measured CDU trip transient (lab or operator incident report) to support the AIC-14 loop case.

What would change the conclusions:

- A published Rubin or Kyber rack power above 300 kW with 100 % liquid would remove the residual-air design case for new halls.
- A measured chiller-less operating year at a 45 °C site in a hot climate would change the heat-rejection ranking in Table 2.
- Ride-through data showing more than about 30 s from pump loss to throttling would reduce the need for UPS on pumps.
