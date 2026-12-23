# AIC-05 Power chain from utility to rack

Issue: #5855 (work package AIC-05). Checked 22 Dec 2026. Levels L2 to L5.
Sources: `aic-05-power-chain.sources.yaml`. Tables: `aic-05-power-chain.records.yaml`.

## Executive summary

The AI power chain is changing at both ends at once. At the rack end, 48 to 54 V busbars run out of room above about 200 kW per rack. The industry is moving to a separate power rack that feeds the IT rack at +/-400 VDC or 800 VDC. The open Mt. Diablo specification v1.0.0 (October 2026) sizes one power rack at 800 kW to 1.1 MW. It requires more than 97 % efficiency from AC input to DC output at 50 % load [S10]. NVIDIA says 800 VDC racks will be in full-scale production with Kyber systems in 2027. Its gains of up to 5 % in efficiency and up to 30 % in total cost of ownership are vendor claims [S1].

At the grid end, the risk is load behaviour, not only load size. Data-centre protection tripped about 1,500 MW off a 230 kV system in Virginia in July 2024 [S4]. In July 2026 about 3,800 MW tripped in two steps after a fault that cleared normally [S5]. Synchronous AI training adds power swings in the 0.1 to 20 Hz band [S7]. These swings are being damped by GPU power floors, rack capacitors (65 J per GPU on GB300 [S13]) and site batteries.

Regulators now set the terms of connection: Texas SB 6 at 75 MW [S22], the AEP Ohio tariff at 25 MW with an 85 % minimum bill [S23], and NERC ride-through standards expected in 2027 [S5]. Schedule is now set by equipment supply. Large power transformers averaged 128 weeks of lead time and switchgear 44 weeks in Q2 2025 [S15][S16]. This drives the turn to on-site gas, fuel cells and very large batteries [S19][S20].

For digitalmodel, the work that carries over is transient electrical-thermal screening of the power rack, busway and battery room. It cross-references to CFD cases HT-07 to HT-10 and to the switchboard work in AIC-06.

## Scope and method

The note follows the power path from the utility point of interconnection, through medium-voltage (MV) switchgear, transformers and low-voltage (LV) switchboards, to UPS, battery and busway, and on to the rack shelf. All sources are public. Vendor figures are labelled as claims. Computed numbers show their inputs. Standards are cited by number and value only.

## Findings

### F1 Utility interconnection and connection terms (L5)

- In Texas, SB 6 makes the PUC set interconnection standards for large loads. The demand threshold is 75 MW unless the PUC finds a lower one is needed [S22].
- SB 6 defines on-site backup generation as generation that does not export and can serve at least 50 % of on-site demand [S22].
- SB 6 sets a screening study fee of at least $100,000 [S22]. Its curtailment rules apply to loads that connect after 31 Dec 2025, and the PUC must amend its rules by 31 Dec 2026 [S22].
- In Ohio, the AEP Ohio data-centre tariff (PUCO order, 9 Jul 2025) applies to new loads above 25 MW. It bills at least 85 % of subscribed capacity for up to 12 years, after a 4-year ramp-up [S23].
- AEP Ohio reported inquiries from more than 50 customers at more than 90 sites, totalling more than 30,000 MW. These are inquiries, not a confirmed queue [S23].
- On 16 Jul 2026, FERC ordered NERC to write the first phase of reliability standards for computational loads, due by 31 Dec 2026. Voltage and frequency ride-through requirements are expected in 2027 [S5].
- NERC issued a Level 2 alert on large loads on 9 Sep 2025, with responses due by 28 Jan 2026 [S6]. Where an entity's own definition has no size limit, the alert uses loads of 20 MW or more [S6].

### F2 MV switchgear, transformers and LV switchboards (L4 to L5)

- NVIDIA's reference design takes 13.8 kV AC at the site [S1]. Another NVIDIA post gives 35 kV AC as an example of the MV level, stepped down to 415 VAC [S3]. Utility voltages differ by site.
- The usual AC path is: MV switchgear, MV/LV transformer, LV switchboard, UPS, PDU or busway, rack PSU at 54 VDC, then DC/DC on the tray [S3].
- The Mt. Diablo power rack accepts 480, 415 or 400 VAC, each within +/-10 %. Above 20 % load it requires a power factor above 0.99, and above 30 % load a current THD below 5 % [S10].
- In the United States, distribution transformers rated up to 2,500 kVA, with input of 34.5 kV or less and output of 600 V or less, fall under 10 CFR 431.196. The amended levels apply from 23 Apr 2029 [S18][S17]. Two sources confirm the dates and scope. The efficiency values in the table were not read; see the open questions.
- The amended rule lets about 75 % of the market keep grain-oriented electrical steel instead of amorphous cores. DOE estimates 4.6 quads of energy saved over 30 years, 10 % of the energy use of products now on the market [S17].
- Switchgear and switchboard thermal design and codes are covered in AIC-06 and are not repeated here.

### F3 UPS, battery storage and busway (L3 to L4)

- Data centres use centralised static UPS units, typically of 2 to 5 MW each. Others use rack-mounted UPS units of 3 to 4 kW, or diesel rotary UPS (DRUPS) with a flywheel and clutch [S4].
- With static UPS, the load moves to the battery during a sag and returns to the grid within milliseconds. A DRUPS starts its engine and usually returns to the grid only after a manual transfer [S4].
- Schneider claims up to 99 % efficiency for its eConversion mode, a typical gain of 2 % over double conversion and up to 3.8 % [S21]. It also claims IEC 62040-3 Class 1 performance [S21]. Both are vendor claims. The class has not been confirmed by an independent source, so it is marked "assumed".
- The Mt. Diablo power rack has no energy storage of its own and must hold up for up to 20 ms at 100 % load. With the optional battery backup unit (BBU), it holds up for 45 to 90 s at 100 % load [S10].
- Computed: 90 s at 1 MW is 90 MJ, or 25 kWh per power rack (1 MW x 90 s / 3.6 MJ per kWh). That is enough to ride through to a generator start. It is not enough for energy shifting.
- NVIDIA describes two tiers of storage for 800 VDC sites: capacitors and supercapacitors near the rack for milliseconds to seconds, and a facility battery (BESS) at the grid interconnection for seconds to minutes [S3].
- In the 800 VDC row design, an overhead 800 VDC busway serves up to 2 MW per row. NVIDIA expects it in 2027 [S2].

### F4 Rack power shelves at 48 to 54 V (L2)

- Microsoft wrote in 2024 that conventional compute and storage racks are usually below 20 kW [S11].
- The Open Rack V3 HPR shelf uses 5.5 kW, 50 V PSUs, each fed by single-phase 180 to 305 VAC. A shelf gives 27.5 kW with N+1 redundancy, or up to 33 kW [S12].
- The PSU output droops from 50 V at no load to 49 V at full load. It holds up for at least 20 ms. Peak efficiency is 97.5 %, and efficiency is 96.5 % from 30 to 100 % load at 277 VAC [S12]. These are datasheet values.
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
- Step loads in the specification differ by vendor [S10]:
  - 175 % of TDP for less than 2 ms, and 150 % for less than 50 ms (Microsoft);
  - 180 % of TDP for less than 0.5 ms (Meta);
  - 100 % on a 1 s moving average (Google).
- NVIDIA's 800 VDC design converts MV AC to 800 VDC at the site edge and feeds each rack by two conductors [S1]. A 64:1 LLC converter steps 800 VDC down to 12 VDC beside the GPU [S3].
- NVIDIA's claims for 800 VDC [S1][S3]:
  - up to 5 % better efficiency from end to end;
  - up to 70 % lower maintenance cost;
  - up to 30 % lower total cost of ownership [S1];
  - 85 % more power than 415 VAC through the same conductor [S1], but 157 % more power in a later post [S3].
  The two conductor figures conflict, and neither shows its basis. Both are carried as claims.
- Staging [S2]:
  - an MGX-compatible 800 VDC power rack for existing AC halls in the second half of 2026;
  - a row power centre of up to 2 MW per row in 2027;
  - an OCP joint white paper (March 2026) and an LVDC solid-state transformer (SST) specification v0.3 (July 2026).
- On SSTs, NVIDIA said in 2025 that it was still studying the capital cost, operating cost and safety of transformer-based and SST routes [S1].
- Amperesand (case study by its chip supplier, Wolfspeed) claims 5 to 10 MW of modular MV SST conversion for 800 VDC, using 3.3 kV SiC modules that can be swapped in under 20 minutes [S14]. No efficiency figure is published.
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
- Computed: 72 GPUs x 65 J = 4.7 kJ per rack. That buffers a 100 kW step for about 47 ms. So rack capacitors smooth sub-second edges only, and seconds-scale swings need batteries (from [S13]).
- Recorded events are listed in records.yaml, table `grid_events`. Key ones:
  - **10 Jul 2024, Virginia** [S4]. A failed lightning arrester on a 230 kV line caused six faults in 82 s, each lasting 42 to 66 ms, with voltage at 0.25 to 0.40 pu. About 1,500 MW of data-centre load moved to backup. Frequency peaked at 60.047 Hz and voltage at 1.07 pu. About 1,260 MW left the grid at the third reclose and stayed off for hours. The cause was customer logic that moves to backup after three disturbances within about one minute and needs a manual transfer back.
  - **22 Jul 2026, Virginia** [S5]. After a normally cleared 230 kV fault, 2,970 MW dropped, then a further 1,099 MW moved to on-site generation, about 3,800 MW in total. PJM load fell from 99,984 MW to 96,205 MW. A later review puts the net reduction at about 3,869 MW [S9].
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
- Under Texas SB 6, backup generation that can serve 50 % of demand earns the large-load treatment, and ERCOT may direct such loads to run it during emergencies [S22].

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

See records.yaml, table `stage_efficiency`. Worked example, computed, with the assumed values labelled:

| Path | Stages and values | Product to the rack DC bus |
|---|---|---|
| AC with double-conversion UPS | transformer 0.985 (assumed) x UPS 0.96 (assumed, typical double conversion) x ORv3 PSU 0.965 [S12] | 0.913 |
| AC with high-efficiency UPS mode | transformer 0.985 (assumed) x UPS 0.99 [S21, vendor] x PSU 0.965 [S12] | 0.941 |
| Mt. Diablo +/-400 VDC power rack | transformer 0.985 (assumed) x power rack 0.98 at 50 % load [S10] | 0.965 |

- The tray DC/DC stage comes after all three paths and is left out.
- NVIDIA describes legacy chains as "less than 90 %" efficient from end to end [S3], which fits the first row once tray conversion is added.
- The gain in the table, about 2.4 to 5 points, is the same order as NVIDIA's claim of up to 5 % [S1].
- The assumed transformer and double-conversion values are not sourced from documents read in this pass. They must be replaced with measured or certified values.

## Engineering view

- The 54 V shelf is done above about 200 kW per rack [S1]. The working range for the next five years is +/-400 VDC or 800 VDC between a power rack and the IT rack [S10]. DC protection, grounding (the midpoint or the 800 V return [S10]), arc energy and touch safety then become the main design questions.
- Fast load steps, from 150 % of TDP for 50 ms to 180 % for 0.5 ms [S10], move dynamic design from the grid edge into the rack. PSU bulk capacitance, BBU response and busbar inductance now set stability, as well as the thermal rating.
- Thermal: a 1 MW power rack at 98 % efficiency rejects about 20 kW (computed, 1 MW x 0.02). That is a liquid-cooled load, not an air-cooled load. It links to CFD cases HT-07 to HT-10 (halls) and to the switchboard work in AIC-06 and AIC-14.
- Battery rooms (BESS and BBU) bring thermal runaway, gas venting and HVAC into the electrical rooms. AIC-14 lists battery rooms as a CFD problem.
- Grid ride-through is now a design requirement for the data centre itself. Counting logic in the UPS and transfer schemes must match the utility's reclose sequence [S4][S5].

## Economic view

- Grid connection now comes with take-or-pay terms: 85 % of contracted capacity for up to 12 years in Ohio [S23], and a study fee of at least $100,000 plus duties to curtail in Texas [S22].
- Equipment inflation of 45 to 95 % since 2019 [S16], with lead times of 1 to 3 years [S15], makes early and long-lead procurement a priced risk. Developers order transformers and switchgear before they have site permits.
- On-site gas and batteries buy schedule, not cost. Fuel cells take six to nine months to install [S19], against more than 2 years for a transformer [S15]. A multi-GWh battery also serves as a load-smoothing asset [S20].
- Points of efficiency are worth money at gigawatt scale. Computed: 3 points on 1 GW of IT load at a constant 1 GW for 8,760 h is about 263 GWh a year (1 GW x 0.03 x 8,760 h). The price of power to apply is site-specific and is not given here.

## Open questions

1. What are the transformer efficiency values at 50 % load in the 10 CFR 431.196 tables for 1,500 to 2,500 kVA, now and from April 2029? The eCFR page could not be read in this pass.
2. What are measured double-conversion UPS efficiencies for 1 to 5 MW units, from an independent test such as EPRI or a certification body?
3. Is there a published efficiency for an MV-to-800 VDC solid-state transformer at rated load, and for which protection and isolation standard?
4. Which edition of NFPA 70 and which IEC 60364 parts cover +/-400 VDC distribution inside the hall? Values and clause numbers only. This is "assumed" until checked.
5. Will the NERC first-phase standard, due 31 Dec 2026, set numeric limits for ramp rates or the oscillation band?

## Continual improvement

- **Check next:**
  - the eCFR transformer tables;
  - the OCP SST specification v0.3;
  - an independent UPS efficiency test;
  - the NERC computational-load standard once it is filed;
  - the PJM review of the July 2026 event.
- **What would change the conclusions:**
  - If NERC ride-through standards require loads to stay connected through a normally cleared fault, UPS transfer logic and site batteries change sharply.
  - If SST efficiency at rated load falls below about 97.5 %, the gain over a transformer plus power rack shrinks. That 97.5 % is a computed break-even, using the assumed 0.985 transformer and 0.98 power rack.
  - If transformer lead times fall below about 18 months, the case for on-site generation as a bridge weakens.
- **Digest pass:** confirm that AIC-04 (thermal) and AIC-11 (campuses) use the same xAI battery figures, the same rack power figures and the same lead times as this note.
