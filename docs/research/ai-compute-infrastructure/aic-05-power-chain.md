# AIC-05 Power chain from utility to rack

Issue: #5855 (work package AIC-05). Checked 23 Dec 2026. Levels L2 to L5.
Sources: `aic-05-power-chain.sources.yaml`. Tables: `aic-05-power-chain.records.yaml`.

## Executive summary

The AI power chain is changing at both ends at once. At the rack end, 48 to 54 V busbars run out of room above about 200 kW per rack. The industry is moving to a separate power rack that feeds the IT rack at +/-400 VDC or 800 VDC. The open Mt. Diablo specification v1.0.0 (October 2026) sizes one power rack at 800 kW to 1.1 MW. It requires more than 98 % efficiency from AC input to DC output at 50 % load at 480 VAC (more than 97 % at 415 or 400 VAC) [S10]. NVIDIA says 800 VDC racks will be in full-scale production with Kyber systems in 2027. Its gains of up to 5 % in efficiency and up to 30 % in total cost of ownership are vendor claims [S1].

At the grid end, the risk is load behaviour, not only load size. Data-centre protection tripped about 1,500 MW off a 230 kV system in Virginia in July 2024 [S4]. In July 2026 about 3,800 MW (PJM's summary) transferred to backup in two steps after a fault that cleared normally [S5][S25]. Synchronous AI training adds power swings in the 0.1 to 20 Hz band [S7]. These swings are being damped by GPU power floors, rack capacitors (65 J per GPU on GB300 [S13]) and site batteries.

Regulators now set the terms of connection: Texas SB 6 with a default 75 MW threshold [S22], the AEP Ohio Schedule DCT above 25 MW with a tiered minimum demand [S27], and NERC's first computational-load standards, filed in November 2026, with more expected in 2027 [S30][S31]. Schedule is now set by equipment supply. Large power transformers averaged 128 weeks of lead time and switchgear 44 weeks in Q2 2025 [S15][S16]. This drives the turn to on-site gas, fuel cells and very large batteries [S19][S20].

For digitalmodel, the work that carries over is transient electrical-thermal screening of the power rack, busway and battery room. It cross-references to CFD cases HT-07 to HT-10 and to the switchboard work in AIC-06.

## Scope and method

The note follows the power path from the utility point of interconnection, through medium-voltage (MV) switchgear, transformers and low-voltage (LV) switchboards, to UPS, battery and busway, and on to the rack shelf. All sources are public. Vendor figures are labelled as claims. Computed numbers show their inputs. Standards are cited by number and value only.

## Findings

### F1 Utility interconnection and connection terms (L5)

- In Texas, enrolled SB 6 adds Utilities Code 37.0561. Large-load status depends only on the demand threshold in 37.0561(c): 75 MW at one site unless the PUC finds a lower one is needed [S22].
- 37.0561(e) defines on-site backup generation as generation that cannot export to the ERCOT grid and can serve, in aggregate, at least 50 % of on-site demand [S22]. It is a disclosure item, not a route to large-load status. Example: a new 40 MW site with 20 MW of non-export backup meets the 50 % definition (20 / 40 = 50 %) but stays below the default 75 MW threshold, so it is not a large load.
- In an energy emergency, after ERCOT has deployed all available market services except frequency-responsive ones, it may direct the utility to have a large load with on-site backup either deploy that backup or curtail load. The section does not override emissions limits [S22].
- 37.0561(f) sets an initial screening study fee of at least $100,000 [S22].
- 39.170(a) requires a firm-load-shed curtailment protocol for transmission-voltage customers that connect after 31 Dec 2025, excluding critical load industrial customers and critical natural gas facilities [S22].
- The 31 Dec 2026 deadline in Act section 6(c) is for the PUC to amend its wholesale transmission cost allocation rules. It is not a curtailment deadline [S22].
- In Ohio, Schedule DCT applies to new data-centre load above 25,000 kW, with affiliated new loads aggregated (PUCO adopted the settlement on 9 Jul 2025 [S23]; tariff sheets 223-1 to 223-8 effective 28 Aug 2026 [S27]). After the load ramp, monthly billing demand is at least the greater of (a) 85 % of the highest billing demand in the past 11 months and (b) a tiered minimum demand: 15,000 kW plus 85 % of contract capacity above 25,000 kW for 25,001 to 75,000 kW; 57,500 kW plus 100 % above 75,000 kW, capped at 85 % of contract capacity, above that [S27]. During the ramp the floor is 85 % of the ramp contract capacity [S27].
- Computed example: one 50 MW contract after the ramp, highest prior 11-month billing demand 45 MW, low current use. Floor = max(0.85 x 45, 15 + 0.85 x (50 - 25)) = max(38.25, 36.25) = 38.25 MW, not a flat 0.85 x 50 = 42.5 MW.
- The ramp may not exceed four years. The initial contract term is not less than the ramp period plus 8 years; with the maximum 4-year ramp that is 12 years [S27].
- AEP Ohio reported inquiries from more than 50 customers at more than 90 sites, totalling more than 30,000 MW. These are inquiries, not a confirmed queue [S23].
- On 16 Jul 2026, FERC ordered NERC to file the first reliability standards for computational loads by 31 Dec 2026, and a workplan for further standards by 1 Mar 2027 [S30]. NERC filed CLO-001-1, CLO-002-1 and CLO-003-1 for expedited approval on 16 Nov 2026 (reported by a law-firm summary; the NERC filing itself was not read) [S31]. NERC anticipates further large-load standards in 2027 [S30]; ride-through requirements in 2027 remain a forecast [S5].
- NERC issued a Level 2 alert on large loads on 9 Sep 2025, with responses due by 28 Jan 2026 [S6]. Where an entity's own definition has no size limit, the alert uses loads of 20 MW or more [S6].

### F2 MV switchgear, transformers and LV switchboards (L4 to L5)

- NVIDIA's reference design takes 13.8 kV AC at the site [S1]. Another NVIDIA post gives 35 kV AC as an example of the MV level, stepped down to 415 VAC [S3]. Utility voltages differ by site.
- The usual AC path is: MV switchgear, MV/LV transformer, LV switchboard, UPS, PDU or busway, rack PSU at 54 VDC, then DC/DC on the tray [S3].
- The Mt. Diablo power rack accepts 480, 415 or 400 VAC, each within +/-10 %. At or above 20 % load it requires a power factor above 0.99, and at or above 30 % load a current THD below 5 % (Table 3) [S10].
- In the United States, 10 CFR 431.192 defines a distribution transformer as 60 Hz, input 34.5 kV or less, output 600 V or less, and 10 to 5,000 kVA (liquid-immersed) or 15 to 5,000 kVA (dry-type). Thirteen types are excluded, including a UPS transformer used within a UPS, at any rating; distribution transformers at the UPS input, output or bypass stay in scope [S29].
- Minimum efficiencies are in 10 CFR 431.196. For three-phase liquid-immersed units the current table stops at 2,500 kVA. From 23 Apr 2029 the non-submersible table (Table 6) adds 3,750 and 5,000 kVA [S29][S18][S17].
- Three-phase liquid-immersed minima at 50 % load for 1,500 / 2,000 / 2,500 kVA: 99.48 / 99.51 / 99.53 % now; 99.51 / 99.53 / 99.55 % for non-submersible units from April 2029; submersible values unchanged [S29]. Medium-voltage dry-type values depend on insulation level, and low-voltage dry-type values are at 35 % load [S29].
- DOE said the final standard can be met with about 75 % of the steel in distribution transformers remaining grain-oriented electrical steel. That is a share of steel, not of transformer sales or units [S17]. DOE estimates 4.6 quads of energy saved over 30 years, 10 % of the energy use of products now on the market [S17].
- Switchgear and switchboard thermal design and codes are covered in AIC-06 and are not repeated here.

### F3 UPS, battery storage and busway (L3 to L4)

- Data centres use centralised static UPS units, typically of 2 to 5 MW each. Others use rack-mounted UPS units of 3 to 4 kW, or diesel rotary UPS (DRUPS) with a flywheel and clutch [S4].
- With static UPS, the load moves to the battery during a sag and returns to the grid within milliseconds. A DRUPS starts its engine and usually returns to the grid only after a manual transfer [S4].
- Schneider claims up to 99 % efficiency for its eConversion mode, a typical gain of 2 % over double conversion and up to 3.8 % [S21]. It also claims IEC 62040-3 Class 1 performance [S21]. Both are vendor claims. The class has not been confirmed by an independent source, so it is marked "assumed".
- In its configuration without energy storage, the Mt. Diablo power rack must hold up for up to 20 ms at 100 % load. Battery backup units (BBU) and capacitor bank units (CBU) are optional; with BBUs it holds up for 45 to 90 s at 100 % load [S10].
- Computed: 45 to 90 s at 1 MW is 45 to 90 MJ, or 12.5 to 25 kWh delivered per power rack (1 MW x 45 to 90 s / 3.6 MJ per kWh). Whether that covers a generator start depends on the site's start and transfer time, which is not confirmed here. It is not enough for energy shifting.
- NVIDIA describes two tiers of storage for 800 VDC sites: capacitors and supercapacitors near the rack for milliseconds to seconds, and a facility battery (BESS) at the grid interconnection for seconds to minutes [S3].
- In the 800 VDC row design, an overhead 800 VDC busway serves up to 2 MW per row. NVIDIA expects it in 2027 [S2].

### F4 Rack power shelves at 48 to 54 V (L2)

- Microsoft wrote in 2024 that conventional compute and storage racks are usually below 20 kW [S11].
- The Open Rack V3 HPR shelf holds six 50 V PSUs, each fed by single-phase AC and operating continuously from 180 to 305 VAC [S12]. The rating depends on input voltage: 5.5 kW per PSU at 198 VAC or more (the front page lists 220 VAC to 277 VAC at 5.5 kW and 200 VAC at 4.5 kW, so treat 5.5 kW as established only at 220 to 277 VAC), and at most 4.5 kW at 195 VAC or less (p. 2) [S12].
- Shelf power, computed from those ratings: at 220 to 277 VAC, 5 x 5.5 = 27.5 kW with N+1 redundancy, or 6 x 5.5 = 33 kW where several shelves run in parallel [S12]. At 195 VAC or less (for example 180 VAC, inside the operating range), 5 x 4.5 = 22.5 kW N+1 or 6 x 4.5 = 27 kW. A 25 kW N+1 load sized on the 27.5 kW figure would be at least 2.5 kW short there.
- The PSU output droops from 50 V at no load to 49 V at full load. It holds up for at least 20 ms at 220 to 277 VAC input and 100 % load; the datasheet gives no hold-up figure outside that input range (p. 2) [S12]. Peak efficiency is 97.5 %, and efficiency is 96.5 % from 30 to 100 % load at 277 VAC [S12]. These are datasheet values.
- NVIDIA says 54 VDC distribution reaches physical limits above about 200 kW per rack. A 1 MW rack at 54 V would need up to 64 U of power shelves and up to 200 kg of copper busbar [S1]. This is a vendor claim.
- Computed, as current = power / voltage:
  - a 100 kW rack at 50 V draws 2,000 A;
  - a 1 MW rack at 54 V draws about 18,500 A;
  - a 1 MW rack at 800 V draws 1,250 A.
  The roughly 15-fold drop in current is the physical case for the change.
- Microsoft says disaggregating power allows up to 35 % more accelerators per rack [S11]. This is a vendor claim.

### F5 800 VDC and +/-400 VDC architectures, and solid-state transformers (L2 to L4)

- Mt. Diablo v1.0.0 (effective 8 Oct 2026; authors Microsoft, Meta and Google) defines a power rack ("sidecar") that feeds a nearby IT rack at +/-400 VDC or differential 800 VDC [S10].
- The specification sets these values [S10]:
  - rack average power of 800 kW to 1.1 MW at 480 VAC input, and up to 718 kW at 400 VAC;
  - output setpoint within +/-0.5 % and ripple within +/-1 % peak to peak;
  - a DC PDU module of up to 400 kW, with output cables of 50 or 100 kW each;
  - efficiency from AC input to DC output: above 95 % at 20 % load, above 98 % at 50 % load and above 97 % at 100 % load (480 VAC).
- Rack power capabilities (Table 5, merged vendor cells read down the column) [S10]:
  - 175 % of TDP for a load step of less than 2 ms (Microsoft and Meta);
  - 180 % of TDP for less than 0.5 ms, 150 % of TDP for less than 50 ms, and 100 % on a 1 s moving average (Microsoft, Meta and Google).
  A Google design must therefore also pass the 180 % and 150 % pulse tests, not only the 1 s average.
- NVIDIA's 800 VDC design converts MV AC to 800 VDC at the site edge and feeds each rack by two conductors [S1]. A 64:1 LLC converter steps 800 VDC down to NVIDIA's nominal 12 VDC beside the GPU (800 / 64 = 12.5 V ideal) [S3].
- NVIDIA's claims for 800 VDC [S1][S3]:
  - up to 5 % better efficiency from end to end;
  - up to 70 % lower maintenance cost;
  - up to 30 % lower total cost of ownership [S1];
  - 85 % more power than 415 VAC through the same conductor [S1], but 157 % more power in a later post [S3].
  The two conductor figures conflict, and neither shows its basis. Both are carried as claims.
- Staging [S2]:
  - an MGX-compatible 800 VDC power rack for existing AC halls in the second half of 2026;
  - a row power centre of up to 2 MW per row in 2027;
  - an OCP joint white paper and an LVDC solid-state transformer (SST) specification v0.3. The white paper is dated 30 Mar 2026 [S32]; SST specification 0.3.0 is effective 22 Jun 2026 [S28]. S2's July date is its publication claim.
- On SSTs, NVIDIA said in 2025 that it was still studying the capital cost, operating cost and safety of transformer-based and SST routes [S1].
- Amperesand (case study by its chip supplier, Wolfspeed) claims 5 to 10 MW of modular MV SST conversion for 800 VDC, using 3.3 kV SiC modules that can be swapped in under 20 minutes [S14]. No efficiency figure is published.
- OCP SST specification 0.3.0 (MV to 800 VDC) targets at least 98 % efficiency from 50 to 100 % utilisation, counting power-train loss only [S28]. That boundary excludes the cooling, distribution and control losses that Mt. Diablo Table 9 includes, so the two figures cannot be compared directly.
- Eaton has announced a 15 kV MV SST (NeoCore). This is known from search listings only [S24].

### F6 AI load swings, grid events and their mitigation (L2 to L5)

- A rack can swing from about 30 % (idle) to 100 % power and back within milliseconds [S3]. Across a hall, swings reach hundreds of MW within seconds [S3]. Both are vendor statements.
- Microsoft, OpenAI and NVIDIA give 0.1 to 20 Hz as an example of the band that matters to grids. Training traces concentrate their energy at 0.2 to 3 Hz [S7].
- They list grid resonances in three ranges [S7]:
  - below 1 Hz (inter-area);
  - 1 to 2.5 Hz (plants close to each other);
  - 7 Hz to above 100 Hz (shaft torsional).
- Mitigation, in three layers [S7][S8]:
  - Software filler work (Firefly), with less than 5 % overhead on the main job [S7].
  - GB200 GPU firmware smoothing, with ramp limits and a minimum power floor of at most 90 % of TDP [S7]. At a 90 % floor, the simulated energy overhead is 10.5 % [S7]. GPU smoothing alone cannot meet a 10 % dynamic-range limit on a 100 MW job [S7].
  - Energy storage at the rack, judged the best place for steady fluctuations, with BESS at larger scale [S7].
- GB300 NVL72 power shelves store about 65 J per GPU in electrolytic capacitors, which take about half of the PSU volume. NVIDIA reports up to 30 % lower peak grid demand on a Megatron training run [S13]. This is a vendor measurement on one rack.
- Computed from [S13]: 72 x 65 J = 4,680 J per rack. If all of it were usable, it would carry a 100 kW step for 4,680 / 100,000 = 0.0468 s, about 47 ms (an ideal estimate). A 100 kW step lasting one second needs 100 kJ, so at least 95.3 kJ more must come from elsewhere. S13 names no storage for that; NVIDIA's 800 VDC post lists supercapacitors for milliseconds to seconds and a facility BESS for seconds to minutes [S3]. Batteries are therefore one option, not the only one.
- Recorded events are listed in records.yaml, table `grid_events`. Key ones:
  - **10 Jul 2024, Virginia** [S4]. A failed lightning arrester on a 230 kV line caused six faults in 82 s, each lasting 42 to 66 ms, with voltage at 0.25 to 0.40 pu. About 1,500 MW of data-centre load moved to backup. Frequency peaked at 60.047 Hz and voltage at 1.07 pu. About 1,260 MW left the grid at the third reclose and stayed off for hours. The cause was customer logic that moves to backup after three disturbances within about one minute and needs a manual transfer back. A later review puts the loss across roughly 25 to 30 substations and 60 load points [S9].
  - **17 Feb 2025, Dominion zone**. About 1,500 MW in PJM's August 2026 summary [S5]; about 1.8 GW (1,800 MW) in PJM's 16 Nov 2026 filing, the later estimate [S26].
  - **22 Jul 2026, Virginia** [S5][S25]. After a normally cleared 230 kV fault, PJM summarises the transfer to backup as about 3,800 MW [S5][S25]. The sources give three different quantities, which should not be mixed:
    - reported steps: 2,970 MW at 07:56:33 and 1,099 MW at 07:57:40, summing to 4,069 MW [S25];
    - Dominion's net estimate: 17,448 - 13,579 = 3,869 MW [S25] (also cited in [S9]);
    - PJM RTO load change: 99,984 MW (07:55:40) to 96,205 MW (07:56:45) = 3,779 MW, a window that ends before the second loss [S25].
    PJM's November filing rounds the event to about 3.9 GW [S26].
  - **Sustained oscillation, Northern Virginia** [S9]. A 14.7 Hz oscillation on Dominion's 115 kV system was traced to one campus.
  - **ERCOT** [S9]. ERCOT counted 26 ride-through events from crypto loads between January 2023 and September 2025, each losing more than 100 MW.
- Mitigation on the grid side is mainly in requirements:
  - NERC recommends that transmission owners set ride-through, oscillation-damping and high-resolution monitoring requirements for large loads [S6];
  - transfer-back and reclose logic must be coordinated between the utility and the data centre [S4].

### F7 On-site generation (L5)

- AEP agreed to buy up to 1 GW of Bloom solid-oxide fuel cells, with 100 MW ordered firm (November 2024). Bloom says units can be online in six to nine months [S19]. Jefferies doubted that much beyond the first 100 MW would follow [S19].
- At the xAI Memphis campus [S20]:
  - Satellite images showed 720 Megapack containers, about 2.8 GWh and 720 to 1,400 MW, depending on the model.
  - The company told the TVA board the battery holds 3.3 GWh, which is a claim.
  - The utility's chief executive cited about 2,000 MW of batteries behind the meter.
  - 69 mobile gas generators were active in July 2026, operating without air permits according to the cited reporting.
- Under Texas SB 6, a large load (default 75 MW or more) must disclose on-site backup that can serve at least 50 % of its demand. In an energy emergency ERCOT may direct the utility to have it deploy that backup or curtail load. Backup alone does not make a site a large load [S22].

### F8 Equipment lead times (L5, L7)

- Wood Mackenzie's Q2 2025 survey gives these average lead times [S15][S16]:
  - power transformers: 128 weeks, down 10 weeks on the quarter;
  - generator step-up transformers: 143 weeks [S15] or 144 weeks [S16];
  - switchgear: 44 weeks.
- Industry put distribution-transformer lead times at 18 months or more in 2024 [S17].
- Prices since 2019, from POWER citing Wood Mackenzie [S16]:
  - power transformers +77 %;
  - generator step-up transformers +45 %;
  - some distribution-transformer classes up to +95 %;
  - circuit breakers +47 % (since 2021);
  - MV switchgear +50 %.
- Wood Mackenzie estimated the 2025 United States supply deficit at 30 % for power transformers and 10 % for distribution transformers [S16].
- Computed: 128 weeks is about 2.5 years (128 / 52). A transformer ordered at site selection arrives about when a fast-tracked shell and fit-out finishes. So transformer procurement is the critical path, not construction.

### F9 Efficiency at each stage (L2 to L4)

Stage values are in records.yaml, table `stage_efficiency`. The worked example below is recomputed in table `computed_checks` (`worked_chain_double_conversion`, `worked_chain_econversion`, `pair_efficiency_lower_bound_50pct_load`); assumed values are labelled:

| Path | Stages and values | Product to the rack DC bus |
|---|---|---|
| AC with double-conversion UPS | transformer 0.985 (assumed) x UPS 0.96 (assumed, typical double conversion) x ORv3 PSU 0.965 [S12] | 0.9125 |
| AC with high-efficiency UPS mode | transformer 0.985 (assumed) x UPS 0.99 [S21, vendor] x PSU 0.965 [S12] | 0.9410 (2.85 points above the row before) |
| Mt. Diablo +/-400 VDC power rack | transformer 0.985 (assumed) x power rack above 0.98 at 50 % load [S10] | above 0.965 (lower bound) |

- The Mt. Diablo row uses the Table 9 minimum at 50 % load, measured from AC PDU input to DC PDU output including cooling and control losses [S10]. Table 9 requires more than 98 %, so 0.965 is a lower bound for a compliant rack, not its expected value. At 100 % load the minimum of more than 0.97 gives 0.985 x 0.97 = 0.955, also a lower bound. The other rows are not on the same load point, so the comparison is indicative only.
- The tray DC/DC stage comes after all three paths and is left out.
- NVIDIA describes legacy chains as "less than 90 %" efficient from end to end [S3], which fits the first row once tray conversion is added.
- The gain in the table, at least about 2.4 to 5 points on these assumed values, is the same order as NVIDIA's claim of up to 5 % [S1].
- The assumed transformer and double-conversion values are not sourced from documents read in this pass. They must be replaced with measured or certified values.

## Engineering view

- The 54 V shelf is done above about 200 kW per rack [S1]. The working range for the next five years is +/-400 VDC or 800 VDC between a power rack and the IT rack [S10]. DC protection, grounding (the midpoint or the 800 V return [S10]), arc energy and touch safety then become the main design questions.
- Fast load steps, from 150 % of TDP for under 50 ms to 180 % for under 0.5 ms, required by all three authors [S10], move dynamic design from the grid edge into the rack. PSU bulk capacitance, BBU response and busbar inductance now set stability, as well as the thermal rating.
- Thermal: Mt. Diablo specifies the power rack and all its building blocks as fully air-cooled, with front-to-back airflow (sections 12 to 12.2) [S10]. The IT rack it feeds is liquid-cooled; the power rack is not. Computed, with 98 % at full load as an assumption (Table 9 sets more than 97 % at 100 % load and more than 98 % at 50 %): at 1 MW input the loss is 1,000 x 0.02 = 20 kW; at 1 MW DC output it is 1,000 x (1/0.98 - 1) = 20.4 kW. Both are air-cooled loads for the hall. It links to CFD cases HT-07 to HT-10 (halls) and to the switchboard work in AIC-06 and AIC-14.
- Battery rooms (BESS and BBU) bring thermal runaway, gas venting and HVAC into the electrical rooms. AIC-14 lists battery rooms as a CFD problem.
- Grid ride-through is now a design requirement for the data centre itself. Counting logic in the UPS and transfer schemes must match the utility's reclose sequence [S4][S5].

## Economic view

- Grid connection now comes with take-or-pay terms: in Ohio a minimum demand of the greater of 85 % of the 11-month peak and a tiered floor (38.25 MW in the 50 MW example in F1) for an initial term of the ramp plus at least 8 years, 12 years with a 4-year ramp [S27]; in Texas a study fee of at least $100,000 and a curtailment protocol for transmission-voltage loads connected after 2025 [S22].
- Equipment inflation of 45 to 95 % since 2019 [S16], with lead times of 1 to 3 years [S15], makes early and long-lead procurement a priced risk. Developers order transformers and switchgear before they have site permits.
- On-site gas and batteries buy schedule, not cost. Fuel cells take six to nine months to install [S19], against more than 2 years for a transformer [S15]. A multi-GWh battery also serves as a load-smoothing asset [S20].
- Points of efficiency are worth money at gigawatt scale. Computed at a constant 1 GW of delivered IT power for 8,760 h, input = output / efficiency, so raising chain efficiency from 96 % to 99 % saves 8,760 x (1/0.96 - 1/0.99) = 276.5 GWh a year. (Holding 1 GW of input fixed instead gives 8,760 x 0.03 = 262.8 GWh of extra output.) The price of power to apply is site-specific and is not given here.

## Open questions

1. Answered in F2 for three-phase liquid-immersed units [S29]. Still open: measured full-load efficiency of the MV/LV transformer, to replace the assumed 0.985 in F9.
2. What are measured double-conversion UPS efficiencies for 1 to 5 MW units, from an independent test such as EPRI or a certification body?
3. Is there a published, measured efficiency for an MV-to-800 VDC solid-state transformer at rated load, on the same boundary as Mt. Diablo Table 9, and for which protection and isolation standard? OCP SST 0.3.0 gives only a power-train target [S28].
4. Which edition of NFPA 70 and which IEC 60364 parts cover +/-400 VDC distribution inside the hall? Values and clause numbers only. This is "assumed" until checked.
5. Do the filed NERC standards CLO-001-1 to CLO-003-1 set numeric limits for ramp rates or the oscillation band? The filing itself was not read [S31].

## Continual improvement

- **Check next:**
  - measured transformer and SST efficiencies at rated load;
  - an independent UPS efficiency test;
  - the NERC CLO-001-1 to CLO-003-1 filing (16 Nov 2026) and FERC's ruling on it;
  - PJM's final review of the July 2026 event (the August slides are preliminary).
- **What would change the conclusions:**
  - If NERC ride-through standards require loads to stay connected through a normally cleared fault, UPS transfer logic and site batteries change sharply.
  - SST comparison, computed at equal load and on the same measurement boundary: the assumed 0.985 transformer x the Table 9 minimum of 0.98 at 50 % load = 96.53 %. Table 9 requires more than 98 %, so 96.53 % is a lower bound for a compliant pair, not a break-even point. The 0.47 point between a 97.0 % SST and 96.53 % is the gap to that benchmark only. With this transformer, a 97.0 % SST beats the pair only while the rack is below 0.97 / 0.985 = 98.48 %; with a compliant 98.6 % rack the pair gives 0.985 x 0.986 = 97.121 %, and the SST loses by 0.121 point. At full load the Table 9 minimum of 0.97 gives 0.985 x 0.97 = 95.545 %, again a lower bound. Actual parity is unknown at both loads, because no measured SST or power-rack efficiency on the Table 9 boundary has been read.
  - If transformer lead times fall below about 18 months, the case for on-site generation as a bridge weakens.
- **Digest pass:** confirm that AIC-04 (thermal) and AIC-11 (campuses) use the same xAI battery figures, the same rack power figures and the same lead times as this note.
