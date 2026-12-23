# AIC-09 Floating and offshore data centres

Issue: #5855 (AI compute research programme, work package AIC-09). Related: #5850 (ABS requirements). Level: L6. Checked 22 Dec 2026. Public sources only; ids refer to `aic-09-floating-offshore-data-centres.sources.yaml`, and the project table is in `aic-09-floating-offshore-data-centres.records.yaml`.

## Executive summary

Floating data centres are real but still small. Only two have been built and operated at commercial scale, and both are river or harbour sites in sheltered water. One is the Nautilus barge at Stockton, California: 7 MW by design and about 5.6 MW in service, sold in December 2026 for USD 25 M [F1, F2]. The other is Denv-R on the Loire at Nantes, at 0.1 to 0.2 MW [F15, F16]. Keppel's 25 MW near-shore unit in Singapore is under construction for 2028 and pre-leased to a hyperscaler [F5]. Japan has a renewable-powered demonstration at Yokohama that started on 25 March 2026 [F12], and MOL and Hitachi plan to convert used ships from 2027 [F14]. Korean shipyards hold ABS approvals in principle for 50 to 200 MW designs [F24, F25]. Samsung Heavy expects a first order for two 50 MW units moored on a Texas waterway [F32].

Coupling with offshore wind is at the prototype stage. Aikido's 100 kW unit goes to Norway in early 2027, and the company targets a 10 to 12 MW commercial platform for the UK in 2028 [F33, F34]. No data centre operating on a repurposed oil and gas platform was found. The nearest real cases are a modular edge unit for Aker BP [F38] and an onshore module at an oil and gas plant in Western Australia [F39].

ABS published its "Requirements for Data Centers for Marine and Offshore Applications" on 16 December 2026 [F17, F18, F19, F20]. The download link failed on 22 December [F22], so no clause numbers or values are given here.

The engineering is marine practice that is already known. The case for these units rests on speed to power and on seawater cooling, not on lower capex. Builders claim build times about one year shorter than on land, at about the same cost [F14, F32]. All these numbers are company claims, not measurements.

Pointer: the project table is in the records file, and the open questions are listed near the end of this note.

## Findings

### Projects (L6)

**Nautilus Stockton (operating, sold).**
- Four data modules (3 x 2 MW and 1 x 1 MW, 7 MW in total) sit on a barge built at Mare Island. It was towed 50 miles to Stockton in about six hours, and power and fibre were connected about 48 hours after arrival [F1].
- River water is filtered and passed through a heat exchanger. A fresh-water loop on the other side feeds rear-door coolers [F1]. The water returns about 2.2 C (4 F) warmer [F3].
- Claims: a PUE of 1.15 or lower and racks of up to 100 kW. These are company expectations, and no measured value was found [F1].
- Eight agencies gave approvals, from CEQA to the Army Corps and the regional water board [F1].
- Elah Holdings bought the asset, now "Poseidon One", for USD 25 M: USD 10 M in cash and USD 15 M of seller financing. It carries 5.6 MW of compute on a 230 ft barge [F2]. The 2024 asking price was USD 45 M for 6.5 MW [F4, not read].
- Elah says a new contract could take the site to about 12 MW by the first half of 2027, if power and approvals come [F2].

**Keppel, Singapore (under construction).**
- The unit is 25 MW and four storeys high. It uses 7,580 m2 of sea space and 9,870 m2 of land at Loyang, with closed-loop seawater cooling [F5].
- The 2020 MOUs studied LNG and possibly hydrogen for on-site power and cooling, and LNG cold energy [F7].
- The sources disagree on approval. W.Media says the project had regulatory approval in 2023 [F5]. Keppel said in November 2025 that the EIA was complete and the construction permit was still pending [F6]. The EIA was filed on 3 June 2025 [F8, not read].
- Construction began in Q1 2026, with completion due in 2028. Keppel Data Centre Fund II funds it [F5].

**Japan.**
- Yokohama demonstration: a container data centre, solar panels and a PowerX battery sit on a 25 m x 80 m mini-float off Osanbashi Pier. It runs off-grid on renewables only [F9, F11].
  - Operation began on 25 March 2026, and tests run through fiscal 2026. They cover salt and vibration resistance, operational stability and energy management [F12].
  - No IT kW, solar kW or battery kWh has been published [F9, F11, F12].
  - NYK claims electricity operating costs 30 to 40 percent below conventional data centres. This is a claim, with no basis stated [F10].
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
- Texas paused new data-centre grid connections in August 2026. ERCOT was weighing more than 474 GW of requests, 90 percent of them from data centres [F31]. That pause is the market a floating unit beside its own power plant aims at.

**Korean designs with class approval in principle.**
- Samsung Heavy holds AiPs for 50 MW and 200 MW designs [F24]. Its 50 MW standard model is a barge 190 m x 60 m x 20 m [F28].
  - Power comes from 80 MW of LNG-fuelled onboard generation in an N+1 arrangement, with two 10,000 m3 LNG tanks in the hull [F28].
- Hanwha Ocean holds a 60 MW AiP from 28 September 2026 [F25]. WorkBoat says October [F20].
- HD KSOE holds an AiP for a 100 MW barge-mounted gas-engine power plant that would supply data centres. It is not a data centre itself [F26].
- Commercialisation is targeted for Q2 2028 [F27]. Samsung Heavy has met OpenAI, Anthropic, Nvidia and Google [F32].

**Coupling with offshore wind.**
- Aikido AO60DC: a floating wind platform with a central tower and three ballast legs reaching about 20 m deep [F34].
  - Each leg holds a 3 to 4 MW data hall, for 10 to 12 MW of IT under a 15 to 18 MW turbine [F34].
  - Batteries smooth the supply, and the grid is the backup [F34].
- The prototype was built in Louisiana. It has one rack above a fresh-water tank, which rejects heat to the sea [F33].
  - It will be installed near Stavanger in early 2027 for about two years [F33].
  - It is a 100 kW unit [F34, F35], with a grant of about USD 1 M from Enova [F33].
- Company expectation: a PUE of 1.08 [F34].
- Computed: IT capacity is 0.67 of turbine nameplate at both ends of the ranges [F34]. A steady IT load therefore needs storage, grid or generation whenever wind output falls below two-thirds of rating. No capacity factor or battery size has been published.

**Repurposed platforms: no operating project found.**
- Offshore Data Center LLC plans to evaluate idle Gulf platforms and newbuilds powered by stranded gas. It names no site and gives no capacity beyond a 1 GW concept ceiling [F36, F37].
- Orcadian Energy's North Sea deal for up to 200 MW was cancelled in October 2026 [F40].
- Aker BP and Armada agreed in March 2026 to put a modular edge data centre on an installation on the Norwegian shelf. It is for drilling data, not AI hosting [F38].
- Pilot Energy has 0.4 MW live of a 1 MW module, powered by existing gas generators at the onshore Cliff Head plant. The report is sponsored content [F39].

### ABS requirements (#5850)

- The title is confirmed by four sources: "Requirements for Data Centers for Marine and Offshore Applications", published on 16 December 2026 [F17, F18, F19, F20].
  - The document builds on the ABS Offshore Rules and Barge Rules for structure, stability, marine systems and safety.
  - It adds provisions for fire protection and emergency shutdown in server spaces [F17, F18, F19, F20].
  - ABS also opened a Floating Data Infrastructure Center in Santa Clara [F19].
- No source gives the edition, clause numbers or values. The download link returned HTTP 404 on 22 December 2026 [F22].
- #5850 asks for a table of the numeric requirements mapped to digitalmodel modules [F23]. That table cannot be built until the document is obtained. Every requirement value is therefore marked "not obtained".

### Engineering view

**Motion limits for IT equipment.**
- No public motion criterion written for IT equipment on floating units was found.
- Ship rules give the nearest benchmark. US rules require electrical equipment for safety to operate at any combination of 15 deg static list, 22.5 deg dynamic roll and 7.5 deg static trim. Emergency installations must operate at 22.5 deg list and 10 deg trim (46 CFR 111.01-19) [F42].
- IACS UR E10 type-approval vibration (assumed; seen in search excerpts only, not confirmed in two sources) [F43]:
  - 2 to 13.2 Hz at +/-1 mm amplitude;
  - 13.2 to 100 Hz at +/-0.7 g.
- Typical server specifications give operating vibration of 0.26 Grms over 5 to 350 Hz, and operating shock of 6 G for 11 ms (assumed; search excerpts only) [F44].
- Wave-frequency motions of a moored barge in sheltered water are well below these test levels. The motion risks are low-frequency ones:
  - roll and list, which affect liquid-cooling manifolds, CDU pump suction and tank free surface;
  - fatigue of rack tie-downs and quick-disconnects.
  This is an engineering judgement, not a sourced value. Yokohama tests "vibration resistance" through fiscal 2026 [F12], and those results would be the first public data.

**Moorings.**
- No public mooring design was found for any project.
- Every unit built or ordered is in sheltered water: a river berth [F1], a quay [F9, F13], a near-shore sea space [F5], or a river or breakwater site chosen to reduce hurricane risk [F32].
- The governing loads are therefore current, wind on a high-sided hull (Keppel is four storeys [F5]), passing-ship effects and storm surge, not ocean waves.
- Aikido is the only open-water case. It uses floating-wind station keeping [F34].
- Relevant digitalmodel screens: mooring catenary, current drag, berthing energy, towline load, weather window, semisubmersible heave and stability. These are the module names in the aceengineer tool list.

**Power cables.**
- At port and river sites the units are grid-connected through shore cables [F1, F32] or sit beside a generating plant [F30].
- Offshore concepts either generate on board (LNG [F28], gas [F37]) or combine wind, batteries and a grid cable [F33, F34].
- An ABS author says AI training loads can swing by 30 to 60 percent within milliseconds. This is a claim with no source given [F41]. An islanded gas-engine plant must accept those steps, which argues for a battery or other fast buffer between the generator sets and the IT bus.
- Computed LNG endurance for the Samsung model:
  - Inputs: 20,000 m3 of LNG [F28]. Assumed: density 0.45 t/m3, LHV 50 GJ/t, engine efficiency 0.45, average load 60 MW.
  - Result: about 56,000 MWh of electricity, or about 39 days between bunkerings.

**Seawater cooling.**
- Computed (inputs: 7 MW [F1], a 2.2 K rise [F3], and assumed rho cp = 4.09 MJ/m3 K): Nautilus needs about 2,800 m3/h, or 12,300 gpm. That matches the reported capacity of 12,000 gpm from eight pumps [F49, not read].
- Computed for 50 MW: 8,800 m3/h at a 5 K rise, and 20,000 m3/h at 2.2 K.
- The Prelude FLNG draws about 50,000 m3/h through eight 1 m pipes from 150 m [F45]. One source gives 56,000 m3/h and uses hypochlorite against fouling [F47, not read].
- So a 50 MW floating data centre needs a fifth to two-fifths of an FLNG intake. Intake depth, screening, biofouling control and outfall temperature permits carry straight over from that practice.
- Nautilus obtained discharge approvals in California [F1]. Mousterian claims no process discharge [F30], which implies a closed loop with hull or keel heat transfer, or another non-evaporative rejection. Its design is not public.

**Fire.**
- ABS adds fire protection and emergency shutdown for server spaces [F17, F18, F19, F20]. The values were not obtained [F22].
- Land practice for lithium-ion backup favours several layers [F48, not read]:
  - off-gas detection linked to the battery management system;
  - separate battery rooms;
  - approved water mist or clean agent.
- Afloat there is no fire brigade at hand. Gas agents also raise personnel safety in enclosed, crewed spaces [F48, not read].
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

- **Unit price.** Computed for Nautilus: the asking price was USD 6.9 M per MW (USD 45 M / 6.5 MW) [F4, not read], and the sale price was USD 4.5 M per MW (USD 25 M / 5.6 MW) [F2]. The sale price is about 3.8 times run-rate EBITDA [F2].
- **Earnings.** Computed: revenue of about USD 3.2 M and EBITDA of about USD 1.16 M per MW-year. These come from company estimates of USD 18 M and USD 6.5 M at 5.6 MW [F2]. This is the only public earnings data point for a floating data centre.
- **Capex.**
  - Samsung Heavy claims costs "roughly in line" with a US land build, because Korean labour and build time offset the cost of the hull [F32].
  - MOL claims ship conversion lowers capex [F14].
  - No project has published a capex per MW.
- **Schedule, the main economic case.**
  - Delivery from a Korean yard in about 12 months, about a year faster than on land (claim) [F32].
  - Ship conversion in about one year, up to three years faster (claim) [F14].
  - The value of a year's head start depends on the tenant's price for power. Grid queues such as the Texas pause [F31] are what make it worth paying.
- **Opex.**
  - Seawater cooling is the main lever. NYK claims 30 to 40 percent lower electricity costs [F10].
  - An academic estimate in the Bloomberg piece puts the cut in cooling electricity at more than half, or about 10 percent of facility power [F32].
  - Neither is measured.
- **Risk to value.**
  - The Nautilus discount, from USD 45 M asked to USD 25 M paid [F2, F4], shows how thin the resale market for a first-of-a-kind floating asset is.
  - Orcadian's cancellation shows tenants walking away when the timeline does not match their near-term plans [F40].

## Open questions

1. Obtain the ABS document from eagle.org and record its edition, then list its numeric provisions by clause [F22, F23]. Do the same for the Lloyd's Register approval basis [F28].
2. What motion or acceleration limits do the Yokohama tests report for IT and liquid cooling, and when are they published [F12]?
3. Are there measured PUE and WUE values for Stockton, after five years in operation [F1, F2]?
4. Which mooring systems are used at Stockton and Keppel, and which permit limits apply to discharge temperature (Keppel EIA, [F8])?
5. What cooling design does Mousterian use for its "no discharge" claim [F30]?
6. What capex per MW does any project or yard publish?
7. How large are the Aikido prototype's battery and grid connection, and what availability does it achieve [F33, F34]?
8. Do the IACS UR E10 and UR M46 values agree with [F42] and [F43]? Confirm them with two or three sources.

## CFD cross-references

- HT-14 (subsea vessel) covers passive heat rejection through a hull wall. It is the nearest existing case to Aikido's ballast-leg data halls [F34] and to hull-cooled barges.
- HT-07 to HT-10 (rooms and halls) apply to the data halls inside a hull.
- AIC-14 already lists "HVAC in a floating module" and "seawater outfall plumes". This note adds two inputs for them:
  - the Nautilus outfall: about 2,800 m3/h at a 2.2 K rise (computed, C01 in the records file);
  - the 50 MW intake flow: 8,800 to 20,000 m3/h (C02).

## Continual improvement

- **Check next.**
  - the ABS requirements text and edition;
  - the Keppel EIA, for intake and outfall design and the mooring;
  - the Yokohama test results;
  - Samsung Heavy's Texas order and tenant;
  - the Aikido prototype after installation;
  - whether DatacenterDynamics reports (blocked during this pass) confirm the Stockton capacity and the asking price.
- **What would change the conclusions.**
  - A measured PUE below about 1.15 at Stockton would support the cooling case, and a value above it would weaken it.
  - A published capex per MW well above land costs would remove the "same cost, faster" claim.
  - An ABS motion criterion tighter than ship electrical practice would affect the feasibility of exposed sites.
  - A tenant signing for Samsung's Texas units would mark the first floating data centre above 25 MW, and the first large one in the US.
  - A real project on a repurposed platform would reopen that line, which this pass found empty.
