# AIC-04 Rack, pod and hall thermal architecture

Issue: #5855, work package AIC-04. Levels L2 to L4. Checked 22 Dec 2026.

## Executive summary

AI rack power has left the range that room air can serve. The industry average rack is still about 7.5 to 7.8 kW [S19][S20]. A GB200 or GB300 NVL72 rack draws about 120 to 140 kW [S2][S5][S7]. The vendor roadmap shows 600 kW racks for 2027 [S12], and 1 MW racks are the design target of the new +/-400 VDC and 800 VDC power architectures [S1][S14]. At these densities, 85 to 90 % of rack heat goes to liquid in current hybrid racks [S4][S5][S6]. NVIDIA claims 100 % liquid for its Rubin reference design [S15].

The governing thermal chain is now: cold plate, technology cooling system (TCS) loop, coolant distribution unit (CDU), facility water system (FWS), and heat rejection. Room air handles only a residual load of about 10 to 15 % of rack power. CDUs now come as liquid-to-air units of about 70 kW [S31], in-row units of 2.3 MW [S30], and facility units of about 2 MW (a conference title, not a specification) [S32].

Warm facility water is the main economic lever. ASHRAE classes run from W17 to W45 and W+ (above 45 °C) [S22][S25]. NVIDIA claims its 45 °C supply design allows chiller-less operation with dry coolers in favourable climates [S15]. Hot climates still need chillers on peak days [S69]. Computed from vendor figures, air-cooled chiller plants use about three times the power per unit heat of water-cooled plants [S39]. Cooling towers evaporate about 2.2 L per kWh of heat rejected [S38]. These two facts set the trade between power and water that governs PUE and WUE.

Thermal ride-through is the new failure mode. With liquid on the chip, the time from loss of coolant flow to throttling is seconds, not minutes [S59][S60]. A loss of heat rejection with pumps still running is bridged by TCS and FWS water mass. About 14 m3 of water per MW covers a 5-minute chiller restart at a 5 K allowed rise (computed). Pumps and CDU controls therefore need UPS power, and buffer tanks need sizing against the actual plant recovery time [S61].

Evidence limit: in this pass only one source page could be opened [S1]. All other values come from search extracts of the cited pages and are marked `located_not_read`. They are to be read in full before merge.

Pointer: tables of values are in `aic-04-rack-pod-hall-thermal.records.yaml`.

## 1 Rack density progression (L2)

- The Uptime 2025 survey gives an average of 7.5 kW per rack, excluding high-density outliers, up from 6.8 kW in 2024 [S19]. The 2026 survey gives 7.8 kW, with the modal rack above 11 kW [S20]. More than 80 % of respondents report their densest rack below 30 kW [S19].
- Meta's Catalina rack (GB200) supports up to 140 kW with air-assisted liquid cooling [S10]. A deployed figure of 93.5 kW is also cited [S11].
- NVIDIA gives about 120 kW for the GB200 NVL72 rack [S2]. An OEM lists 125 to 135 kW operating and 132 kW of power shelves [S3].
- GB300 NVL72 racks draw about 132 to 140 kW, with a 155 kW peak given by one OEM [S5]. Microsoft gives up to about 136 kW of IT load [S7].
- Vera Rubin NVL72 rack draw is not established from a primary source. A third-party estimate is 187 to 227 kW. An OEM fits four 110 kW power shelves, which is supply capacity, not draw [S17]. A second OEM datasheet exists for the same rack [S16] and was not opened.
- The 2025 Kyber concept (Rubin Ultra NVL576) was given as about 600 kW for the second half of 2027 [S12]. That is five times a 120 kW GB200 rack (computed). In 2026 reporting, Kyber is first shipped as an NVL144 system, and NVL576 spans eight racks [S13]. The 600 kW single-rack figure may therefore no longer hold.
- Google states ML will need more than 500 kW per IT rack before 2030. It moves from 48 VDC to +/-400 VDC so racks can scale from 100 kW to 1 MW [S1]. NVIDIA states 800 VDC supports 1 MW racks from 2027 [S14]. Both are roadmap claims.

Engineering view: the step from 7.8 kW to 140 kW is a factor of 18 (computed). Rooms, raised floors and air handlers sized for the average rack cannot serve AI racks without liquid. Power shelves move out of the rack into sidecars at 1 MW [S1], so a "rack" footprint now includes one or two sidecars. Floor loading, sidecar space and pipe routing become pod-level constraints.

## 2 Air and liquid split in hybrid cooling (L2, L3)

- CoreWeave states its GB200 clusters are 85 % liquid-cooled and 15 % air-cooled [S4]. This is a facility mix, not a rack specification.
- For GB300 NVL72, one OEM guide gives about 90 % liquid [S5]. Another OEM page gives 118 kW liquid and 18 kW air, or 86.8 % liquid (computed) [S6].
- NVIDIA claims Rubin is its first generation with 100 % liquid cooling and no fans [S15]. An OEM guide for a Rubin system still describes hybrid cooling with some fans [S17]. The difference is unresolved.

Computed duty for the residual air: 18 kW of air load at a 15 K rise needs 1.19 kg/s, or 0.99 m3/s (about 2,100 cfm) per rack. Inputs: c_p 1.006 kJ/kg K, density 1.2 kg/m3 [S6]. A 100-rack hall at this split still has 1.8 MW of air load (computed). Containment and rear-door coolers are therefore still needed in a liquid hall.

Computed duty for the liquid: water at a 10 K rise needs 1.44 L/min per kW (c_p 4.18 kJ/kg K). A 118 kW liquid load needs about 170 L/min. A 600 kW rack needs about 860 L/min. A 25 % propylene glycol mix, used in the Rubin loop [S15], needs about 5 % more volume flow (computed; c_p about 3.9 kJ/kg K assumed). OCP guidance suggests a coolant rise of 7.5 to 12 K [S28].

## 3 CDUs, rear doors and containment (L2, L3)

CDU placement:

| Type | Heat sink | Public example | Value | Basis |
|---|---|---|---|---|
| In-rack or sidecar, liquid-to-air | Room air | Vertiv CoolChip CDU 70 | 70 kW | vendor spec [S31] |
| Sidecar HXU | Room air | Microsoft HXU (next generation is 2x the first) | ~136 kW rack served | operator statement [S7][S8][S9] |
| In-row, liquid-to-liquid | Facility water | Vertiv CoolChip CDU 2300 | 2,300 kW at 4 K approach; 47.8 kW input | vendor spec [S30] |
| Facility or gallery | Facility water | Google Project Deschutes, 5th generation | 2 MW (conference title) | vendor claim [S32] |

Table 1. CDU types and public capacities.

- Vertiv describes in-rack CDUs as localised and limited in capacity, in-row CDUs as fewer units with redundancy and balance concerns, and facility CDUs as centralised in galleries [S31].
- The in-row CDU input power is 2.1 % of its rated heat (computed, 47.8 / 2300 kW) [S30]. It controls secondary temperature within +/-1 K and supports W45 facility water [S30].
- Google reports CDU fleet availability of about 99.999 % since 2020, with redundant pumps and heat exchangers [S1]. Microsoft states more than 99.9 % uptime for its next HXU, with redundant pumps, fans and feeds [S8].
- Liquid-to-air units let liquid racks run in air-cooled halls. They put the full rack heat back into the room. An NVIDIA staff member called this approach "wasteful" in an internal email reported in the press [S71]. It trades efficiency for speed of deployment.

Rear-door heat exchangers and containment:

- Active rear doors are rated up to 75 kW per rack by one vendor [S33]. Typical rear doors serve 20 to 80 kW [S34]. Capacity depends on water temperature and flow, air flow and load. No independent test at 75 kW was found.
- A vendor model gives 40 % cooling energy saving for hot-aisle over cold-aisle containment, mainly from more economiser hours [S35]. This is a single vendor claim.
- An academic study cites 22 % saving for cold-aisle containment over open aisles [S37]. The EPA gives 10 to 35 % cooling savings for hot and cold aisle layouts [S36].
- Containment allows a higher supply-air temperature without hot spots [S35][S37].

Engineering view: in a hybrid hall, the rear door or containment carries the residual 10 to 15 %. Its sizing now follows the liquid split, not the rack power. CFD of a liquid hall needs the cold-plate heat share as a boundary input (see section 8).

## 4 Heat rejection (L4)

- A vendor comparison for a 1,500 kW site gives 1.25 to 1.34 kW/ton for air-cooled chiller plants and 0.426 to 0.462 kW/ton for water-cooled plants [S39]. In COP terms that is 2.6 to 2.8 against 7.6 to 8.3 (computed, 3.517 kW per ton). These are chiller-only figures.
- Cooling tower evaporation, drift and blowdown is about 0.0336 gpm per ton [S38]. That is 2.17 L per kWh of heat rejected (computed).
- Dry coolers use no water but more fan power [S38][S41]. Adiabatic assist cut cooling electricity by a median 30 % in a 10 MW model over 12 sites in the United States. It used 8 to 56 gal of on-site water per kWh saved [S40]. That study argues adiabatic cooling moves water use from the grid to the site [S40].
- NVIDIA claims its 45 °C design allows chiller-less operation with dry coolers in favourable climates. It states the evaporative baseline is about 2.6 million gal per MW per year [S15]. That is 1.12 L per kWh of IT energy (computed). Hot sites may still run chillers on peak days [S69].
- Microsoft states its newer AI sites use closed-loop direct-to-chip cooling with air-cooled chillers. It claims each such site avoids more than 125 million L of water a year, with a "nominal" rise in energy use [S42]. It states about 90 % of its 2025 owned fleet uses low- or zero-water cooling [S43].

| Option | Site water | Energy | Facility supply it suits |
|---|---|---|---|
| Air-cooled chiller | None in operation | Highest; COP 2.6 to 2.8 (computed) | W17 to W32 |
| Water-cooled chiller with towers | ~2.2 L/kWh heat (computed) | COP 7.6 to 8.3 (computed) | W17 to W32 |
| Cooling tower, free cooling | ~2.2 L/kWh heat (computed) | Fans and pumps only | W27 to W45 |
| Dry cooler | None | Fans; capacity falls in hot weather | W32 to W+ |
| Adiabatic (assisted dry) | Only at peak | Median 30 % below dry [S40] | W32 to W+ |

Table 2. Heat rejection options. Suitability by class follows the ASHRAE table as reproduced in [S25]; the dry-cooler entries for W45 and W+ differ between secondary reproductions and are assumed.

## 5 ASHRAE classes, PUE and WUE (L4)

Standards values only. No licensed text is reproduced.

- **Air classes (ASHRAE TC 9.9 Thermal Guidelines).** Recommended inlet 18 to 27 °C for A1 to A4. Allowable: A1 15 to 32 °C, A2 10 to 35 °C, A3 5 to 40 °C, A4 5 to 45 °C [S26][S27]. Confirmed by two sources (an ASHRAE errata sheet and a trade article).
- **H1 class** (high-density air-cooled equipment, 5th edition, 2021): recommended 18 to 22 °C [S27]. The allowable range is given as 5 to 25 °C by one source and 15 to 25 °C by another. Status: assumed until the 5th edition table is checked.
- **Liquid classes.** The 5th edition renamed W1 to W5 as W17, W27, W32, W45 and W+, and added W40 [S22][S25]. The number is the upper facility supply temperature in °C. The lower limit is 2 °C. W+ is above 45 °C [S22][S23][S25]. W17 and W27 are confirmed separately [S24]. Confirmed by three sources. Compliance with a class means unthrottled IT operation across the whole class range [S22].
- **TCS temperatures.** OCP guidance groups secondary supply into 15 to 25 °C, 30 to 37 °C and 40 to 45 °C tiers [S28]. A vendor proposes a 30 °C minimum TCS supply [S29]. NVIDIA's Rubin loop takes up to 45 °C in and about 55 °C out [S15][S68].
- **PUE.** Uptime survey average 1.54 in 2025, flat for six years [S18], and 1.52 in 2026 [S20]. Google fleet 1.09 in 2025 (secondary report of the company figure) [S46]. The PUE definition is ISO/IEC 30134-2 (not opened; assumed).
- **WUE.** ISO/IEC 30134-9:2022 defines WUE as site water consumption over IT energy, in L/kWh [S49]. Microsoft reported 0.30 L/kWh for 2025 (secondary) [S45]; it counts cooling and humidification water [S44]. LBNL estimates for data centres in the United States are about 0.38 L/kWh direct and 4.52 L/kWh indirect (secondary slides summarising the report) [S50][S51].
- Google replenished 64 % of its freshwater consumption in 2024 [S47] and about 78 % in 2025 [S48].

Engineering view: PUE does not capture fan power moved into the IT side. Fanless liquid racks reduce IT power, so a facility can show a higher PUE while using less total energy. WUE on site does not count water at the power plant; a zero-water site with air-cooled chillers shifts water to the grid (indirect WUE about 12 times direct in the LBNL figures, computed 4.52 / 0.38).

## 6 Heat reuse (L4, L5)

- Meta's Odense site feeds the Fjernvarme Fyn district heating network through heat pumps with about 45 MW output [S52]. Ramboll gives a planned 215,000 MWh a year. Meta gives about 165,000 MWh, about 11,000 households [S52][S53]. The two figures are a plan and a reported result.
- Microsoft's Espoo region is to feed district heating for Espoo and two neighbouring towns [S53]. No public MW figure was found.
- Other cases: Nebius Mäntsälä about 20,000 MWh a year; Google states Hamina provides 80 % of the local network's annual heat demand [S53]. Stockholm Data Parks is a city programme [S53].
- EU Energy Efficiency Directive (EU) 2023/1791: operators with 500 kW or more of installed IT power report KPIs, including a waste-heat reuse factor [S56]. Sites above 1 MW are to use waste heat where technically and economically feasible [S57]. Article numbers (12 and 26) are assumed; the directive text was not opened.
- German Energy Efficiency Act (EnEfG): reuse shares of 10 % from 1 Jul 2026, 15 % from 1 Jul 2027 and 20 % from 1 Jul 2028 for new sites [S54]. Another source gives 15 % from 1 Jul 2026 [S55]. A 2026 draft amendment adds a cost-benefit route above 1 MW and a 5 km heat-network exemption [S54][S58]. Status: assumed until the enacted text is checked.

Engineering view: warm-water liquid cooling raises the grade of reusable heat. A 45 °C supply and 55 °C return [S15] is close to low-temperature district heating, so heat pump lift falls. Air-cooled heat at 30 to 40 °C needs a larger lift.

## 7 Thermal ride-through (L2 to L4)

Two failure cases differ by orders of magnitude:

1. **Loss of TCS flow** (pump trip, CDU fault). The thermal mass between die and coolant is small. Vendors state that critical temperatures are reached in seconds [S59][S60]. A practitioner simulation of a GB300 hall gave throttling after about 6 s and a 95 °C limit after about 14 s with all secondary flow lost [S72]. This is a modelled result from a social-media post and is unverified. A generator start of about 30 s is too slow [S59]. Pump inrush of 1.2 to 1.5 times running current should be included in UPS sizing [S59].
2. **Loss of heat rejection with pumps running** (chiller trip, FWS fault). Loop water mass buffers the heat. Computed: 1 m3 of water at 1 MW and a 5 K allowed rise gives 20.9 s (fully mixed). Chillers took 10 to 15 min to restart after a power loss; newer units 4 to 5 min [S62]. Rapid-restart products state under 3 min to setpoint [S63] and above 80 % capacity at 160 s [S64]. These are vendor figures.

Computed storage to bridge a restart at 1 MW and a 5 K allowed rise: 14.4 m3 for 5 min and 43.1 m3 for 15 min. A stratified tank delivers more usable volume than this fully mixed estimate.

- Schneider recommends thermal storage on both the TCS and FWS [S60]. It separates electrical ride-through from thermal ride-through and states storage should be sized against the actual plant recovery, including controls and sequencing, not generator start alone [S61].
- Vertiv states most liquid deployments lack dedicated backup power for the cooling system [S59].

Engineering view: the pumps, CDU controls and valves are part of the critical load. Ride-through in a liquid hall is set by the smaller of the pump-loss time (seconds) and the storage time (minutes). Warmer supply water leaves less margin to the throttle limit, so a W45 design has less ride-through per m3 than a W32 design at the same allowed chip temperature.

## 8 CFD cross-reference

Case ids are from `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`.

- HT-07 (Annex 20 room): selects the turbulence model for room air. Standard k-epsilon passed.
- HT-08 (four-rack room, before and after containment, 2 kW): the containment comparison in section 3. Low power; it does not prove a high-density hall.
- HT-09 (ten-rack research module): rack and cooler flows for black-box racks.
- HT-10 (100-rack hall, mixed air and liquid): needs the cold-plate heat share. Sections 2 and 3 give 85 to 90 % liquid for current racks [S4][S5][S6]. The pass criterion already asks for a one-cooler-off layout, which links to section 7.
- HT-05 and HT-06 (cold plates): supply the rack-level liquid heat share and pressure drop that set CDU duty.
- HT-11 (immersion): not covered here; see AIC-03.
- Proposed for AIC-14: a transient CDU and TCS loop case for pump and chiller trip, with tank stratification. No open measured data were found.

## 9 Economic view (L2 to L4)

- A 2020 vendor study gave $7.02/W for an air-cooled 2 MW facility and $6.98/W for a liquid-cooled one. At 20 kW and 40 kW per rack the liquid case fell to $6.33/W and $6.02/W [S65]. The saving came mainly from smaller shell and IT, not the cooling plant. These are vendor-modelled values at 2020 prices.
- STL Partners gives about $2 million per MW for liquid retrofits and above $11 million per MW for greenfield liquid capacity [S66]. Scope is not stated, so the figures are not comparable with [S65].
- NVIDIA claims cooling energy and water cost $1.9 to 2.8 million per MW per year [S67]. This is a vendor claim and an opex figure.
- Computed, chiller-only: an air-cooled plant uses 0.36 to 0.38 kW of power per kW of heat; a water-cooled plant 0.12 to 0.13 kW per kW. Inputs: kW/ton from [S39] divided by 3.517. Water-cooled plants trade this saving for about 2.2 L of water per kWh of heat (computed from [S38]).
- Uptime lists lack of standards as the top barrier to direct liquid cooling; only a minority of operators have it [S21].
- Market signal: a chiller maker's shares fell after the January 2026 remark that no chillers are needed at 45 °C [S70]. This signals expectation, not plant performance.

## 10 Open questions

- Measured rack draw and liquid share for Vera Rubin NVL72 and for Kyber are not established; public figures are estimates or supply capacities.
- The 5th generation Deschutes CDU rating is not established beyond a conference title [S32].
- No independent test of a 75 kW rear door was found.
- No open, measured data on CDU loop transients for a pump or chiller trip were found. The seconds-scale estimates are vendor statements and one simulation.
- H1 allowable range, dry-cooler suitability for W45 and W+, EED article numbers and EnEfG thresholds are assumed.
- PUE and WUE for liquid-cooled AI halls specifically (as opposed to fleet averages) are not published by any operator found here.

## Continual improvement

What to check next:

- Read every `located_not_read` source in full and replace search-extract values with page values. Priority: [S5], [S6], [S15], [S22], [S25], [S30], [S39], [S59], [S61].
- Open the ASHRAE 5th edition tables (purchase or library) to confirm H1 and the W-class equipment table.
- Open Directive (EU) 2023/1791 on EUR-Lex and the enacted EnEfG text.
- Compare the heat-share and rack-power values here with AIC-01 (chip power), AIC-03 (cold plates) and AIC-05 (power chain) in the digest pass.
- Find a measured CDU trip transient (lab or operator incident report) to support the AIC-14 loop case.

What would change the conclusions:

- A published Rubin or Kyber rack power above 300 kW with 100 % liquid would remove the residual-air design case for new halls.
- A measured chiller-less operating year at a 45 °C site in a hot climate would change the heat-rejection ranking in Table 2.
- Ride-through data showing more than about 30 s from pump loss to throttling would reduce the need for UPS on pumps.
