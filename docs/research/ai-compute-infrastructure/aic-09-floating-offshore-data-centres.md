# AIC-09 Floating and offshore data centres

Issue: #5855 (AI compute research programme, work package AIC-09). Related: #5850 (ABS requirements). Level: L6. Project survey dated 22 and 23 Dec 2026. Arithmetic and ABS map checked 26 Dec 2026. Public sources only; ids refer to `aic-09-floating-offshore-data-centres.sources.yaml`, and the project table is in `aic-09-floating-offshore-data-centres.records.yaml`.

## Executive summary

Floating data centres are real but still small. Of the commercial examples found, only two have been built and operated, and both are river or harbour sites in sheltered water. One is the Nautilus barge at Stockton, California: 7 MW by design and about 5.6 MW in service, sold in December 2026 at 44 percent below its 2024 asking price [F1, F2, F4]. The other is Denv-R on the Loire at Nantes, at 0.1 to 0.2 MW [F15, F16]. Keppel's near-shore unit in Singapore is under construction for 2028 and pre-leased to a hyperscaler [F5]. Its environmental impact assessment (EIA) gives up to 19.2 MW of IT load [F8]; the trade press reports 25 MW [F5]. Japan has a renewable-powered demonstration at Yokohama that started on 25 March 2026 [F12], and MOL and Hitachi plan to convert used ships from 2027 [F14]. Korean shipyards hold ABS approvals in principle for 50 to 200 MW designs [F24, F25]. Samsung Heavy expects a first order for two 50 MW units moored on a Texas waterway [F32].

Coupling with offshore wind is at the prototype stage. Aikido plans to deploy its prototype in Norway in early 2027. The press reports 100 kW of IT [F34, F35]. The manufacturer rates the original wind platform at 100 kW [F67]. The company targets a 10 to 12 MW commercial platform for the UK in 2028 [F33, F34]. No data centre operating on a repurposed oil and gas platform was found. The nearest real cases are a modular edge unit for Aker BP [F38] and an onshore module at an oil and gas plant in Western Australia [F39].

ABS announced its October 2026 requirements on 16 December [F17, F18, F19, F20, F68]. The scope review found no IT motion limit or cooling capacity criterion in that edition [F68].

The engineering is marine practice that is already known. The case for these units rests on speed to power and on seawater cooling, not on lower capex. Builders claim build times about one year shorter than on land, at about the same cost [F14, F32]. All these numbers are company claims, not measurements.

Pointer: the project table is in the records file, and the open questions are listed near the end of this note.

## Findings

**Evidence limits.** The second read checked the arithmetic against the recorded inputs and the ABS scope against the [requirements map](abs-data-center-requirements-map.md) [F68]. External pages were unavailable for this check. Project ratings, permit terms and financial inputs were not independently reconfirmed. Treat individual code and standard provisions as assumed where independent corroboration is missing, including the motion and fire criteria [F42, F43, F60, F66].

### Projects (L6)

**Nautilus Stockton (operating, sold).**
- Four data modules (3 x 2 MW and 1 x 1 MW, 7 MW in total) sit on a barge built at Mare Island. It was towed 50 miles to Stockton in about six hours, and power and fibre were connected about 48 hours after arrival [F1].
- River water is filtered and passed through a heat exchanger. A fresh-water loop on the other side feeds rear-door coolers [F1].
- The water board's amended notice of 8 January 2024 supersedes the 2019 notice [F64, F59]. Its project description gives a project estimate: about 6.5 million U.S. gallons a day, with the effluent not expected to rise more than 4 F (2.2 K) above the intake (p. 2) [F64].
  - The compliance limit is a different number. The discharge may not exceed the natural receiving water by more than 20 F (11.1 K), judged on the daily average at EFF-001 and the receiving water's daily average on the same day at INF-001 (p. 3, section V.A.5.d) [F64].
  - If both reference temperatures coincide and the rise is constant, a 5 F rise would exceed the estimate but pass the temperature limit. Neither number establishes actual operation.
- Claims: a PUE of 1.15 or lower and racks of up to 100 kW. These are company expectations, and no measured value was found [F1].
- F1 lists eight approval items: one CEQA analysis and seven named agencies, from the Army Corps to the regional water board [F1]. The Port of Stockton was the CEQA lead and approving agency; its notice of determination (mitigated negative declaration) was posted on 21 September 2018 [F57].
- Elah Holdings bought the asset, now "Poseidon One", paying 40 percent of the price in cash and 60 percent as seller financing. It carries 5.6 MW of compute on a 230 ft barge [F2, F58]. The 2024 sale listing gave about 6.5 MW of critical IT load, with 5.58 MW leased [F4]. Transaction amounts are not repeated here (repository rule on prices); the sources state them.
- Elah says a new contract could take the site to about 12 MW by the first half of 2027, if power and approvals come [F2].

**Keppel, Singapore (under construction).**
- IT load: the EIA gives "up to 19.2 MW of IT load" for a four-storey floating module [F8]. W.Media reports the project as 25 MW [F5]. The two ratings are kept distinct; no later design that revises the IT load was found.
- Site: 7,580 m2 of sea space and 9,870 m2 of land at Loyang [F5, F8].
- Hull: a barge-shaped steel hull about 101 m x 57 m x 7 m, with a maximum draft of 4.0 m (preliminary) [F8].
- Mooring: a retention pile system with rollers. It allows vertical movement with the tide and restrains lateral displacement [F8].
- Cooling: closed-loop seawater cooling. The design outfall flow is 4,800 m3/h, with a temperature rise not exceeding 5 C above ambient [F8].
- The 2020 MOUs studied LNG and possibly hydrogen for on-site power and cooling, and LNG cold energy [F7].
- The sources disagree on approval. W.Media says the project had regulatory approval in 2023 [F5]. Keppel said in November 2025 that the EIA was complete and the construction permit was still pending [F6]. The EIA report is Revision 6, dated 1 June 2025, by Aurecon [F8]. URA lists it with a publication date of 3 June 2025 [F61]. The filing date is not confirmed.
- Construction began in Q1 2026, with completion due in 2028. Keppel Data Centre Fund II funds it [F5].

**Japan.**
- Yokohama demonstration: a container data centre, solar panels and a PowerX battery sit on a 25 m x 80 m mini-float off Osanbashi Pier. It runs off-grid on renewables only [F9, F11].
  - Operation began on 25 March 2026, and tests run through fiscal 2026. They cover salt and vibration resistance, operational stability and energy management [F12].
  - Ratings: 44 kW of solar and a 358 kWh battery [F53]; the battery output is 80 kW [F54]. No IT nameplate has been published.
  - NYK claims operating costs 30 to 40 percent below conventional data centres, stated in a discussion of electricity. No breakdown or basis is given [F10].
- NYK then announced a concept for floating units moored at port quays, with no capacity, site or date given [F13].
- MOL and Hitachi signed an MOU on 30 March 2026 to convert used ships, for operation from 2027 [F14].
  - Their example is a car carrier with about 54,000 m2 of floor area.
  - Claims: conversion takes about one year, up to three years faster than building on land, and reusing onboard power, intake and air-conditioning systems lowers capex [F14].

**River concepts.**
- Denv-R, Nantes: a 0.1 to 0.2 MW unit on two floaters on the Loire, inaugurated on 8 October 2024 [F15, F16].
  - Its heat exchanger cools processors directly from the river flow, without pumps.
  - Company estimate: the river warms by about 0.003 C around the structure [F16].
- Samsung Heavy and Mousterian, Texas: units of 50 MW of critical IT, moored beside a gas-fired plant on a sheltered Texas waterway [F29, F30, F32].
  - Samsung designs for rivers or breakwater-protected water to reduce hurricane risk [F32].
  - Claimed cooling is "bulk non-evaporative", with no potable water and no process discharge [F30].
  - Basic design was nearly complete in November 2026. No tenant has signed [F32].
- Texas grid queue and pause:
  - ERCOT tracked about 474,000 MW (474 GW) of large loads in its interconnection queue in June 2026. About 90 percent of those projects were data centres and crypto-mining facilities combined; no data-centre-only share is given [F51]. F31 reports the 90 percent as data centres alone, which ERCOT's figure does not support.
  - ERCOT paused approvals to energize data centres that are Large Loads after the Governor's letter of 3 August 2026 [F51, F52]. The notice dates the letter, not the start of the pause, so the exact start is not confirmed.
  - A Large Load is one or more facilities at a single site with an aggregate peak demand of 75 MW or more behind one or more common points of interconnection or service delivery points (Nodal Protocols section 2, p. 2-48) [F65]. Either is enough: a site with 75 MW behind a common service delivery point qualifies even when no common point of interconnection is identified.
  - On 18 December 2026 ERCOT resumed processing energization requests only for Large Loads that meet three conditions [F52]: they completed Planning Guide section 9.6; they passed Batch Zero eligibility verification; and Batch Zero classed them as Base Load not Subject to Additional Study. A verified load that still needs additional study does not qualify.
  - Scope for a floating unit: the 50 MW figure is critical IT capacity [F29], but the threshold counts the aggregate peak demand of the whole site [F65]. One 50 MW IT unit with 25 MW of coincident cooling and other load reaches 75 MW exactly. Two units at full IT load behind a shared point of interconnection or service delivery point reach 100 MW before auxiliaries. That a single unit falls outside the definition is therefore unproven.

**Korean designs with class approval in principle.**
- Samsung Heavy holds AiPs for 50 MW and 200 MW designs [F24]. Its 50 MW standard model is a barge 190 m x 60 m x 20 m [F28].
  - Power comes from 80 MW of LNG-fuelled onboard generation in an N+1 arrangement, with two 10,000 m3 LNG tanks in the hull [F28].
- Hanwha Ocean holds a 60 MW AiP from 28 September 2026 [F25]. ABS lists floating data centres among its offshore services [F21]. WorkBoat says October [F20].
- HD KSOE holds an AiP for a 100 MW barge-mounted gas-engine power plant that would supply data centres. It is not a data centre itself [F26].
- Commercialisation is targeted for Q2 2028 [F27]. Samsung Heavy has met OpenAI, Anthropic, Nvidia and Google [F32].

**Coupling with offshore wind.**
- Aikido AO60DC: a floating wind platform with a central tower and three ballast legs reaching about 20 m deep [F34].
  - Three halls at 3 to 4 MW each give a computed range of 9 to 12 MW. The reported platform range is 10 to 12 MW of IT under a 15 to 18 MW turbine [F34].
  - Batteries smooth the supply, and the grid is the backup [F34].
- The prototype was built in Louisiana. It has one rack above a fresh-water tank, which rejects heat to the sea [F33].
  - It will be installed near Stavanger in early 2027 for about two years [F33].
  - It is reported as a 100 kW unit (press claim; Aikido's own 100 kW figure is for its 1:4 scale floating wind platform) [F34, F35, F67], with a grant from Enova [F33].
- Company expectation: a PUE of 1.08 [F34].
- Computed: IT capacity is 0.67 of turbine nameplate at both ends of the ranges (10/15 and 12/18) [F34]. With the claimed PUE of 1.08 as a constant proxy, facility demand is 0.72 of nameplate (10.8/15 and 12.96/18). Neither ratio sets an instantaneous dispatch threshold: battery state, grid import and load profile govern that, and none has been published. No capacity factor or battery size has been published.

**Repurposed platforms: no operating project found.**
- Offshore Data Center LLC plans to evaluate idle Gulf platforms and newbuilds powered by stranded gas. It names no site and gives no capacity beyond a 1 GW concept ceiling [F36, F37].
- Orcadian Energy, Gigagrid (Earlham and Orwell gas fields, UK North Sea). Two separate events:
  - On 5 October 2026 Orcadian and an unnamed U.S. offshore data centre developer agreed, by mutual consent, to end a non-exclusive joint development agreement announced on 2 September 2026. No exclusivity was exercised and no amounts were payable. Orcadian said it continues to engage other potential partners [F55, F40].
  - On 14 December 2026 Orcadian signed a non-binding, non-exclusive letter of intent with risercloud for a 2027 concept study of a 200 MW offshore power station supplying a risercloud data centre [F56]. The 200 MW is the power station's rating; the letter states no IT capacity. Baxtel's "up to 200 MW" data centre describes the earlier July proposal [F40] and does not establish the new IT load.
  - Neither event is a signed tenancy or a committed build.
- Aker BP and Armada agreed in March 2026 to put a modular edge data centre on an installation on the Norwegian shelf. It runs AI models locally for offshore data processing and model execution, such as predicting equipment failures [F38, F62]. That is the operator's own workload, not third-party AI hosting.
- Pilot Energy has 0.4 MW live of a 1 MW module, powered by existing gas generators at the onshore Cliff Head plant. The report is sponsored content [F39].

### ABS requirements (#5850)

- ABS announced the requirements on 16 December 2026 [F17, F18, F19, F20].
  - The document builds on the ABS Offshore Rules and Barge Rules for structure, stability, marine systems and safety.
  - It adds provisions for fire protection and emergency shutdown in server spaces [F17, F18, F19, F20].
  - ABS also opened a Floating Data Infrastructure Center in Santa Clara [F19].
- The first download failed on 22 December [F22]. The review for #5850 [F23] accessed the October 2026 edition on 23 December and mapped its provisions to modules [F68].
- For the thermal and motion assessment, see 1/4 and 2/3, rows N01 to N03 and N06 of the map [F68]. The IT supplier and the site design still need to establish equipment limits.

### Engineering view

**Motion limits for IT equipment.**
- No public motion criterion written for IT equipment on floating units was found.
- Ship rules give the nearest benchmark. U.S. rules require electrical equipment for manoeuvring, navigation and safety to operate at any combination of 15 deg static list, 22.5 deg dynamic roll and 7.5 deg static trim. Emergency installations must operate at 22.5 deg list and 10 deg trim (46 CFR 111.01-19(a)-(b)) [F42]. These angles apply to the listed ship functions; no qualification of servers follows from them.
- IACS UR E10 type-approval vibration, item 7 of Rev.8 (2021, Corr.1 2022) [F43]:
  - 2 (+3/-0) to 13.2 Hz at +/-1 mm amplitude;
  - 13.2 to 100 Hz at +/-0.7 g.
  - Later revisions (Rev.9 and Rev.10) were not checked here.
- One server example, the Dell PowerEdge R640, specifies operating vibration of 0.26 Grms over 5 to 350 Hz (x, y and z) and operating shock of six pulses in total of 6 G for up to 11 ms, across +/-x, +/-y and +/-z (Tables 27 and 28) [F44]. Other models were not checked.
- Wave-frequency motion of a moored barge (periods of seconds, well below 2 Hz) lies below both test bands, so these tests neither cover nor clear it. No margin against wave motion is established. The motion risks named here are low-frequency ones:
  - roll and list, which affect liquid-cooling manifolds, CDU pump suction and tank free surface;
  - fatigue of rack tie-downs and quick-disconnects.
  This is an engineering judgement, not a sourced value. Yokohama tests "vibration resistance" through fiscal 2026 [F12], and those results would be the first public data.

**Moorings.**
- The only detailed public mooring arrangement found is Keppel's (Aikido's prototype is only described as held by seabed mooring lines): a retention pile system with rollers that allows vertical tidal movement and restrains lateral displacement [F8]. No mooring design loads were found for any project.
- The commercial examples in service occupy sheltered berths [F1, F15]. The Texas units are proposed [F32]. The wind prototype is an open-water case [F33, F34].
- Screen current, wind, passing ships, storm surge and wave loads at each berth. The governing load is not established without site conditions and a mooring response analysis.
- Relevant digitalmodel screens: mooring catenary, current drag, berthing energy, towline load, weather window, semisubmersible heave and stability. These are the module names in the aceengineer tool list.

**Power cables.**
- Stockton has a shore connection [F1]. The proposed Texas units would connect to the grid beside a generating plant [F30, F32]. The Yokohama demonstration runs off-grid [F9, F11].
- Offshore concepts either generate on board (LNG [F28], gas [F37]) or combine wind, batteries and a grid cable [F33, F34].
- An ABS author says AI training loads can swing by 30 to 60 percent within milliseconds. This is a claim with no source given [F41]. The required step response is not established without a site load trace. Compare that trace with the islanded generators’ response before sizing a buffer.
- Computed LNG endurance for the Samsung model:
  - Inputs: 20,000 m3 of LNG [F28]. Assumed: density 0.45 t/m3, LHV 50 GJ/t, engine efficiency 0.45, average load 60 MW.
  - Result: about 56,000 MWh of electricity, or about 39 days between bunkerings.

**Seawater cooling.**
- Computed, hypothetical full-load case (C01): with assumed rho = 1,025 kg/m3 and cp = 3,990 J/kg K, removing the 7 MW design load [F1] at a 2.2 K rise needs 2,801 m3/h, or 12,332 U.S. gpm. The 2.2 K is the project estimate of 4 F [F64].
  - That is 2.8 percent above the eight pumps' approximate total capacity of 12,000 gpm; at 12,000 gpm the same model removes 6.81 MW [F58].
  - The typical raw-water flow is about 4,500 gpm (1,022 m3/h) [F58]. The project estimate in the amended permit notice is about 6.5 million U.S. gallons a day, which is 4,514 gpm or 1,025 m3/h, at a rise of not more than 4 F [F64]. At that flow the heat removed is about 2.56 MW at a 2.2 K rise, or 2.59 MW at approximately 2.222 K (4 x 5/9 K exactly).
  - These figures establish neither the operating outfall nor a pump shortfall in service; the operating load is not published.
- For 50 MW of heat [F28], C02 gives 8,800 m3/h at a 5 K rise, and 20,000 m3/h at 2.2 K.
- Keppel's design outfall, 4,800 m3/h at up to 5 K [F8], carries about 27.3 MW of heat at the same rho cp. That is consistent with 19.2 MW of IT plus cooling and other loads, but the EIA does not give the heat balance.
- The Prelude FLNG draws about 50,000 m3/h through eight 1 m pipes from 150 m [F45]. One source gives 56,000 m3/h and uses hypochlorite against fouling [F47, not read].
- Dividing the unrounded C02 flows by the F45 intake gives 17.6 to 40.0 percent of the 50,000 m3/h reference [F45]. Intake depth, screening, biofouling control and outfall temperature permits carry straight over from that practice.
- Nautilus obtained discharge approvals in California [F1, F64]; the amended notice limits the discharge to 20 F (11.1 K) above the receiving water, compared as same-day daily averages at EFF-001 and INF-001 [F64]. Mousterian claims no process discharge [F30], which implies a closed loop with hull or keel heat transfer, or another non-evaporative rejection. Its design is not public.

**Fire.**
- ABS adds fire protection and emergency shutdown for server spaces [F17, F18, F19, F20]. The map lists the fire criteria by unit type in rows R01 to R06 and R20 [F68].
- Lithium-ion backup falls into three cases, which take different protection [F60, F66]. FM's research finds water mist a viable option for AI data centres, and FM Approvals has certified mist systems for processing rooms with or without lithium-ion backup units [F48].
  - Processing rooms with battery units in the racks (distributed backup): FM Data Sheet 5-32 (January 2026, interim revision July 2026) excludes clean-agent and hybrid (water and inert gas) systems there, section 2.4.3.6.4.1 (p. 22). Gaseous agents hold for about ten minutes, give no cooling and do not stop propagation to adjacent modules, section 3.3.3.3.2 (p. 42) [F60]. For the same rooms the sheet specifies quick-response sprinklers (section 2.4.3.6.2.1), or FM Approved automatic water mist approved for HC-2 occupancies (section 2.4.3.6.3.1), and a vertical barrier after every third rack: solid sheet metal of at least 20 gauge (0.9 mm) covering the rack side (sections 2.4.3.6.1.1.1 to 2.4.3.6.1.1.3 and the figure) [F60]. The sheet names no particular metal, so a steel barrier is a design choice and does not by itself show compliance. HKA's April 2024 article reported a DS 5-32 exclusion of both clean agent and water mist [F63]; it predates this revision, so that reading is historical and does not apply to the cited edition. The choice between sprinklers and approved mist is left to design.
  - Ordinary electronics rooms without batteries: clean agent remains a land-practice option [F63].
  - Dedicated battery or UPS rooms: DS 5-32 section 2.4.3.8.1 sends UPS rooms to Data Sheet 5-28 [F60]. DS 5-28 (April 2021, interim revision October 2026) asks for lithium-ion gas detection and ventilation and for fire protection to Data Sheet 5-33 (sections 2.3.2.5 and 2.4.1). It also asks for automatic controls that disconnect the charger or turn off the rectifiers on signs of thermal runaway (section 2.3.7.3) [F66]. FM describes off-gas detectors as possible early warning within an integrated mitigation strategy [F48]. Linking off-gas detection to the battery management system is an engineering judgement, not a sourced requirement.
- Confirm fire brigade response times for each berth and assess gas discharge hazards in crewed spaces. This is an engineering judgement; no cited source states it for floating units.
- The Samsung model stores 20,000 m3 of LNG under the server decks [F28]. That makes hazardous-area zoning and gas detection, from FSRU and FLNG practice, a core design driver. This is an engineering judgement.

**FPSO and FLNG analogies.**
- Prelude: 488 m x 74 m, over 600,000 t when full, a 93 m turret, and a 50-year design life [F45, F46].
- A floating data centre pairs a hull with a decades-long life with IT that is replaced every few years [F41]. That is the FPSO pattern: a long-life hull with replaceable topsides modules.
- Lessons that carry over:
  - modular, liftable data halls;
  - condition-based class;
  - spares on board;
  - availability treated as the product [F41].
- FPSO downtime can cost millions of dollars a day [F41]. The same pressure applies to a hyperscale tenant.
- The HD KSOE power barge [F26] is the "powership" variant, and the Samsung LNG-fuelled model is an FSRU joined to a data hall [F28].

### Economic view

- **Sale against asking.** Computed for Nautilus (C06): the 2026 sale price was 44.4 percent below the 2024 asking price, on the same installed basis of about 6.5 MW [F2, F4]. Counted per MW serving customers (5.6 MW) instead, the sale price per MW is 1.161 times the installed-basis figure. The sale price is about 3.85 times run-rate EBITDA [F2].
- **Earnings.** Computed (C07): run-rate adjusted EBITDA, before overhead and fees, is about 36.1 percent of run-rate revenue, from company estimates at 5.6 MW [F2]. This is the only public earnings data point for a floating data centre.
- **Capex.**
  - Samsung Heavy claims costs "roughly in line" with a U.S. land build, because Korean labour and build time offset the cost of the hull [F32].
  - MOL claims ship conversion lowers capex [F14].
  - No project has published a capex per MW.
- **Schedule, the main economic case.**
  - Delivery from a Korean yard in about 12 months, about a year faster than on land (claim) [F32].
  - Ship conversion in about one year, up to three years faster (claim) [F14].
  - The value of a year's head start depends on the tenant's price for power. Grid queues make it worth paying. The Texas pause applied to data centres that are Large Loads, as defined under "Texas grid queue and pause" above, after the letter of 3 August 2026. It was partly lifted on 18 December 2026, only for the loads described there [F51, F52, F65].
- **Opex.**
  - Seawater cooling is the main lever. NYK claims 30 to 40 percent lower operating costs, in a discussion of electricity, with no breakdown [F10].
  - An academic estimate in the Bloomberg piece puts the cut in cooling electricity at more than half, or about 10 percent of facility power [F32]. Those two figures are consistent only if cooling takes about 20 percent or less of facility power before the cut.
  - Neither is measured.
- **Risk to value.**
  - The Nautilus discount, 44 percent below the asking price [F2, F4], compares one transaction with an earlier listing. Market liquidity is not established by this comparison.
  - Orcadian and its partner ended a non-exclusive development agreement by mutual consent; the Earlham scope and timeline did not align with the partner's near-term deployment priorities [F55]. No tenancy had been signed, and a new non-binding letter of intent followed in December [F56].

## Open questions

1. What edition and clauses support the Lloyd's Register approval [F28]?
2. What motion or acceleration limits do the Yokohama tests report for IT and liquid cooling, and when are they published [F12]?
3. Are there measured PUE and WUE values for Stockton, after five years in operation [F1, F2]?
4. Which mooring system is used at Stockton, and what design loads govern Keppel's retention piles [F8]? Which effluent temperature limit does Singapore set for Keppel's outfall [F8]?
5. What cooling design does Mousterian use for its "no discharge" claim [F30]?
6. What capex per MW does any project or yard publish?
7. How large are the Aikido prototype's battery and grid connection, and what availability does it achieve [F33, F34]?
8. Do IACS UR M46 and the current UR E10 revisions (Rev.9 and Rev.10) agree with [F42] and with Rev.8 item 7 [F43]?

## CFD cross-references

- HT-14 (subsea vessel) covers passive heat rejection through a hull wall. It is the nearest existing case to Aikido's ballast-leg data halls [F34] and to hull-cooled barges.
- HT-07 to HT-10 (rooms and halls) apply to the data halls inside a hull.
- AIC-14 already lists "HVAC in a floating module" and "seawater outfall plumes". This note adds three inputs for them:
  - Nautilus: a hypothetical full-load case of 2,801 m3/h at a 2.2 K rise (computed, C01 in the records file). The project estimate in the amended permit notice is about 1,025 m3/h at up to 4 F (2.2 K) over the intake [F64]. Neither is a measured operating condition, and the permit's compliance limit is 20 F (11.1 K) over the receiving water [F64];
  - Keppel: a design outfall of 4,800 m3/h at up to 5 K [F8];
  - the 50 MW intake flow: 8,800 to 20,000 m3/h (C02).

## Continual improvement

- **Check next.**
  - changes to the ABS scope when the rules are revised [F68];
  - the Keppel EIA, for mooring design loads and the outfall temperature limit;
  - the Yokohama test results;
  - Samsung Heavy's Texas order and tenant;
  - the Aikido prototype after installation.
- **What would change the conclusions.**
  - A measured PUE below about 1.15 at Stockton would support the cooling case, and a value above it would weaken it.
  - A published capex per MW well above land costs would remove the "same cost, faster" claim.
  - An ABS motion criterion tighter than ship electrical practice would affect the feasibility of exposed sites.
  - A tenant signing for Samsung's Texas units would mark the first floating data centre above 25 MW, and the first large one in the U.S.
  - A real project on a repurposed platform would reopen that line, which this pass found empty.
