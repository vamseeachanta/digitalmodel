# AIC-02 Advanced packaging and AI-driven packaging trends

Issue: #5855, work package AIC-02. Scale level: L0 (chip and package). Checked 22 Dec 2026.

## Executive summary

AI accelerator packages are growing in area, stack height and power faster than the cooling path above them improves. TSMC's CoWoS-L has been in volume production at 3.5 reticles since 2024 [P4]. TSMC says it is now in mass production at 5.5 reticles (claim) [P1, P68]. Its 2026 roadmap gives 9.5 reticles in 2027 and 14 reticles in 2028, and above 14 reticles with up to 24 HBM5E stacks by 2029 [P1]. HBM4 has a 2048-bit interface for up to 2 TB/s per stack, in stacks of up to 16 dies [P17]. JEDEC relaxed the HBM4 package height from 720 to 775 micrometres [P18, P19]. That lets memory makers keep microbumps. SK hynix has moved hybrid bonding for HBM out to HBM5 [P21].

The thermal consequences are the same across the technologies. Hot spots get smaller and hotter (backside power delivery, 3D logic stacks). The vertical path gets longer and more resistive (HBM stacks, SoIC). Warpage grows with package and panel size (CoWoS-L, panels, glass). The interface materials then carry the remaining margin (TIM1, TIM2, lidless designs). Optics moved into the package add a temperature-sensitive part beside a high-power switch ASIC. A published co-packaged optics design study used junction limits of 95 degC for HBM4, 125 degC for the SoC and 100 degC for the optical engine [P44].

Capacity and price signals show a supply-limited market. Reported TSMC CoWoS capacity estimates rise from 75 000 to 80 000 wafers per month at end-2025 to 120 000 to 140 000 in 2026 [P7, P8]. Advanced packaging was slightly over 10 % of TSMC's 2025 revenue, and TSMC expects low teens in 2026 [P58]. HBM4 prices are reported 20 % to 30 % above the prior generation [P59]. A blended HBM price rise of 121 % is forecast for 2027 [P66].

This note was checked against the source pages on 22 Dec 2026 and revised after the second reader on 23 Dec 2026. 64 of 68 sources were read. Four could not be opened, and the numbers that rest only on them are marked "unverified".

## Basis and limits

- Sources: public web pages, ids `P1`..`P68`, listed in `aic-02-advanced-packaging.sources.yaml`.
- Source status: 64 sources have `status: read`. Four (P3, P50, P51, P52) stay `located_not_read`. A value that rests only on an unread source, or that was not found on the page cited, is marked "unverified".
- Vendor statements are labelled "claim". Analyst and press capacity figures are labelled "estimate". Roadmap dates are labelled "roadmap".
- Computed values say "computed" and show their inputs.
- The per-technology matrix is in `aic-02-advanced-packaging.records.yaml`.
- No standard text is reproduced. JEDEC and UCIe values are as reported by the publishers and the consortium.

## Findings

### 1. CoWoS-S, CoWoS-R, CoWoS-L and SoIC (TSMC) — L0

- CoWoS-S uses a full silicon interposer of up to 3.3 reticles, about 2 700 mm2. TSMC recommends CoWoS-L or CoWoS-R above 3.3 reticles [P4].
- CoWoS-R uses an organic redistribution-layer interposer. It has been in volume production since 2023 [P4].
- CoWoS-L embeds local silicon bridges in an organic interposer. A 3.5-reticle CoWoS-L has been in volume production since 2024 [P4].
- TSMC states that it has begun mass production of 5.5-reticle CoWoS with up to 12 HBM3E or HBM4 stacks, at yields above 98 % (claim) [P1].
- Roadmap (2026 symposium): a 9.5-reticle interposer with 12 HBM5 stacks in 2027, on a 120 mm by 150 mm substrate. A 14-reticle interposer with 20 compute chiplets and 20 HBM5 stacks in 2028. Above 14 reticles with up to 24 HBM5E stacks by 2029 [P1].
- The 2025 roadmap gave the 9.5-reticle interposer as 7 885 mm2 on a 120 mm by 150 mm substrate, with 12 HBM4 stacks [P65]. It replaced an 8-reticle plan on a 120 mm by 120 mm substrate shown in 2024 [P65]. The 6 864 mm2 area for the 8-reticle plan is unverified [P3].
- Reticle area: the standard reticle is 26 mm by 33 mm, or 858 mm2 [P1]. TSMC uses 830 mm2 [P65]. Computed check: 7 885 / 9.5 = 830 mm2, from [P65].
- SoIC hybrid bonding pitch: 9 micrometres in 2023, 6 micrometres in 2025, and 4.5 micrometres by 2029 (2026 symposium) [P6, P20]. A 2024 roadmap gave 3 micrometres by 2027 [P5]. The 2026 roadmap is treated as current.
- SoIC with microbumps (SoIC-P): 25 micrometre pitch planned for 2025 (face-to-back) and 16 micrometres face-to-face for 2027 [P5].
- AMD MI300 combines SoIC (compute dies on I/O dies) with CoWoS [P54, P20].

Thermal consequences:

- Warpage and corner stress govern large interposers. A published 85 mm by 85 mm CoWoS module with two 1.5-reticle interposers used a copper stiffener ring. A thinner interposer lowered corner stress and underfill crack risk (unverified) [P51].
- TSMC reported warpage work on 110 mm by 110 mm CoWoS-R interposers with 4 SoCs and 12 HBM stacks. The measured wafer topography varied by no more than 7 micrometres (unverified) [P52].
- The larger lid or cold plate contact area needs flatness over a longer span. TIM2 bond line control is harder on a warped package. This is an engineering inference; no public measurement of TIM2 thickness against interposer size was found.
- In 3D stacks, underfill and mould between dies conduct heat poorly. Heat from inner dies has to pass through outer dies before it reaches the heat spreader [P64].
- An Arm study of a 7 nm 3D-stacked microprocessor found maximum die temperature up to 12 degC higher than the 2D design under worst-case power. Logic-over-memory partitioning halved this, to 6 degC above the 2D baseline [P53].

### 2. EMIB and Foveros (Intel) — L0

- Foveros Direct, first generation: copper hybrid bonding at 9 micrometre pitch; the second generation targets 3 micrometres [P10, P20]. It reached high volume in the Clearwater Forest server CPU on 18A in the first half of 2026 [P20].
- Intel's November 2025 brief gives sub-10 micrometre pitch and up to 10 times finer interconnect density than microbumps (claim). Foveros 2.5D uses 36 micrometre microbumps [P11].
- EMIB bump pitch: 55 micrometres in the first generation, 45 micrometres in the second. EMIB-T was shown at 45 micrometres, with 35 micrometres next and 25 micrometres in development [P12, P10].
- EMIB-T supports packages up to 120 mm by 180 mm, with more than 38 bridges and more than 12 reticle-sized dies (claim) [P12].
- Intel reports a first EMIB-T customer tape-out ahead of a 2027 mass-production ramp (roadmap). It reports initial volume production of 9-reticle packages on 120 mm by 120 mm substrates. A 240 mm by 240 mm quarter-panel package, above 40 reticles, is in development (claim) [P13].

Thermal consequences: EMIB keeps the dies side by side on an organic substrate, so the vertical stack has no extra die layer. Foveros and Foveros Direct stack logic, so the bottom die's heat crosses the top die and the bond layer. No public Intel thermal resistance value for a Foveros Direct interface was found.

### 3. Chiplets and UCIe — L0

- UCIe 2.0 (August 2024) added UCIe-3D for hybrid bonding. It works for bump pitches from 10 to 25 micrometres down to 1 micrometre or less [P25].
- UCIe 3.0 (5 August 2025) adds 48 and 64 GT/s for the 2D (UCIe-S) and 2.5D (UCIe-A) links, double the 32 GT/s of UCIe 2.0. The sideband reaches up to 100 mm [P24, P25]. Bit error rate targets are not stated in the release; the earlier values of 1e-15 and 1e-12 are unverified.
- UCIe 4.0 adds a standard link to on-package memory logic dies. The consortium claims up to 93.75 % data efficiency and about 2.5 TB/s per mm of die edge (claim) [P25].

Thermal consequences: a disaggregated package places several hot dies with gaps between them. The gaps are filled with mould or underfill, so heat spreading between chiplets depends on the lid or the cold plate. Die-to-die PHYs sit at die edges and can form local hot spots. SK hynix's iHBM targets exactly this PHY region (section 4).

### 4. HBM3E and HBM4 — L0

- JEDEC JESD270-4 (HBM4, April 2025): 2048-bit interface, up to 8 Gb/s per pin, up to 2 TB/s per stack, 32 channels, 4-high to 16-high stacks of 24 Gb or 32 Gb dies, up to 64 GB per 16-high stack [P17, P18]. Computed: 16 x 24 Gb / 8 = 48 GB and 16 x 32 Gb / 8 = 64 GB.
- Computed: 2048 bit x 8 Gb/s / 8 bit per byte = 2 048 GB/s, consistent with the 2 TB/s figure [P17].
- Package height: JEDEC set 775 micrometres for 12-high and 16-high HBM4, up from 720 micrometres [P18, P19]. The earlier limit did not leave room for 16 dies with microbumps. Dies are now 30 to 50 micrometres thick [P19]. Computed bound: 775 / 16 = 48.4 micrometres per die before the base die, bond gaps and mould are subtracted, so the 50 micrometre upper value cannot apply to all 16 dies of a 16-high stack.
- SK hynix HBM4 (Hot Chips 2026): more than 20 000 TSVs and 16 148 base microbumps on a 12.8 mm by 11 mm part with a 775 micrometre height. It targets more than 2 TB/s and 48 GB. 12-high is in production and 16-high in qualification [P15, P21].
- For the 16-high HBM3E, SK hynix cut die thickness, gap height and bump pitch roughly in half to stay in the same height [P15].
- Stacking method: Samsung uses thermocompression with non-conductive film (TC-NCF) [P14]. SK hynix uses mass reflow with moulded underfill (MR-MUF) [P15, P20]. SK hynix reports TC-NCF as lower in thermal resistivity but sensitive to die warpage, and MR-MUF as better on thin-die warpage but higher in thermal resistivity [P15].
- Samsung's 12-high HBM3E uses a 7 micrometre gap between dies and larger bumps where heat must be removed (claim) [P14]. The earlier "11 % thermal resistance improvement" is not in Samsung's release and is unverified.
- SK hynix iHBM places silicon cooling elements in the die-to-die PHY area. It claims a thermal resistance reduction above 30 %, for use from HBM5 (claim) [P16, P15].
- Base die: TSMC planned 12FFC+ and N5 base dies for HBM4 [P62]. A custom HBM4E base die on N3P is reported at 0.75 V against 0.8 V, with about twice the power efficiency of DRAM-process base dies (claim) [P61].
- Temperature limits: an Intel/Altera Agilex 7 HBM2E controller guide sets refresh rate from the DRAM's temperature code; the absolute temperatures are vendor-specific [P55]. This one configurable HBM2E controller has optional temperature-based throttling with two bands, 85 to 94 degC and 95 to 105 degC. The user sets a throttle ratio from 0 % (none) to 100 % (full) for each band, with the upper band at least equal to the lower. It applies none below 85 degC and 100 % above 105 degC [P67, section 4.2.1]. With the lower band set to 0 %, nothing throttles at 90 degC. These bands are one IP's example settings, not an HBM3E or HBM4 limit. The earlier values for refresh at 85 and 95 degC are not on that page and are unverified.
- HBM4 limit: a GUC and Ayar Labs design study used HBM4 below 95 degC as its specification [P44]. This is a design target in a vendor study, not a JEDEC value.

Thermal consequences:

- Each added die adds a bond layer and a die to the vertical path. Counting base die to top die: 12-high crosses 1 + 11 = 12 bonds and 16-high crosses 1 + 15 = 16 [P15]. The base die, now a logic die on a foundry process, sits at the bottom of the stack, farthest from the cold plate.
- The 775 micrometre limit fixes the stack height. Sixteen dies plus base die and mould within that height force thinner dies. SK hynix states that thinner dies have more oxide, a poor heat conductor [P21]. Thinner dies also warp more [P15, P19].
- Which die governs the cooling requirement is not established. The only public HBM4 figure found is a design target of below 95 degC in a vendor study [P44], against about 95 degC reported for the logic die of a current GPU [P48]. No HBM3E or HBM4 throttle threshold was found; the configurable HBM2E controller bands above [P67] cannot show which component throttles first.

### 5. Hybrid bonding — L0

- TSMC SoIC hybrid bonding is at 6 micrometres in 2026 [P20, P6]. Bonding needs surfaces flat to about 0.2 nm and an anneal at 200 to 300 degC [P20, P15].
- HBM: SK hynix keeps MR-MUF for 16-high HBM4 [P20]. It moved hybrid bonding to HBM5 (Hot Chips, August 2026) and has reportedly ordered a pilot hybrid-bonding line [P21]. A 2025 report said makers had confirmed hybrid bonding for 20-high HBM5 [P23].
- Equipment signal: BESI hybrid-bonding orders in the first nine months of 2026 were more than twice the full-year 2025 total. BESI counts 23 hybrid-bonding customers and more than 215 systems of demand [P22]. The growth is in logic and co-packaged optics; memory adoption was delayed [P21, P22].

Thermal consequences: hybrid bonding removes the solder bump and underfill layer between dies. SK hynix says it allows thicker dies at a fixed height and lower thermal resistance [P15, P21]. It is the main route to lower stacked-die resistance for 20-high stacks. Bond voids and their effect on local resistance are not established from the public data found here.

### 6. Glass substrates and panel-level packaging — L0

- Intel announced glass substrates in 2023 for the second half of the decade. It claims 50 % less pattern distortion and a 10 times interconnect density increase (claim) [P26]. Intel's own deployment is now pointed at around 2030, and it has moved to licensing [P27].
- In January 2026 Intel showed a glass-core EMIB test package: 2 reticles in a 78 mm by 77 mm package, a 10-2-10 layer build-up and two EMIB bridges [P28]. The earlier via values (75 micrometres, 20:1 aspect ratio, 1 mm core) are unverified; they are also inconsistent with one via, since 1 mm / 75 micrometres = 13.3:1.
- Absolics (Covington, Georgia) is in package-level reliability evaluation and targets mass production by end-2026. Its Phase 1 capacity is 12 000 m2 of substrate per year. Its first plan was mass production in the first half of 2024 [P27]. Samsung Electro-Mechanics targets the second half of 2027. TrendForce places TSMC glass-core production after 2030 [P27]. All dates are roadmap dates and have slipped before.
- TSMC CoPoS (chip on panel on substrate): first panels about 310 mm by 310 mm, later 515 mm by 510 mm and 750 mm by 620 mm. RDL layers are built on glass or sapphire panels [P29, P30]. The pilot line was in place by June 2026 [P32]. Pilot production is aimed at 2027 and mass production at the end of 2028 to the first half of 2029, at Chiayi AP7 [P29, P30, P27]. Suppliers name warpage as one of the largest hurdles [P31].
- ASE aims to finish a fully automated 310 mm panel line by 2026 (headline only; the article is behind a login) [P33].

Thermal consequences: glass cores can be tuned to a CTE of about 3 to 10 ppm/K against 2.6 ppm/K for silicon. This cuts warpage by about half compared with organic cores [P27]. Glass has low thermal conductivity, so it does not help heat spreading below the die. This is general material knowledge; no glass-core package thermal resistance was found. Panel processing raises warpage risk with panel size [P31].

### 7. Backside power delivery and integrated voltage regulators — L0

- Intel 18A with PowerVia is in high-volume production (Clearwater Forest) [P20]. TSMC's A16 node has backside power pads [P36].
- An imec preprint compared frontside and backside power networks in a 3D stack with power maps down to 5 micrometre resolution. Under uniform power, backside delivery looks better. Under realistic non-uniform power, it gives higher peak temperatures, because lateral spreading is limited [P34]. Earlier work cited there found backside hot spots up to 14 degC higher than frontside in a 2D HPC chip [P34].
- An Intel fellow notes that a PowerVia die has very little silicon left to act as a heat spreader [P35]. An Ansys engineer claims backside heat can be twice the older technology, from about 50 degC to 100 degC (claim) [P35].
- TSMC integrated voltage regulator: a 16 nm PMIC with a 2.5 nH or 5 nH thin inductor and TSVs in CoWoS-L. TSMC claims five times the vertical power density of a discrete design (claim). Embedded deep-trench capacitors give 1 100 to 2 500 nF [P36, P65].
- A TSMC IEDM 2025 short course (SC1-5), as reported: with board regulators, 20 % is lost to the GPU module and 20 % in the module, so 60 % of the power arrives. With an IVR, losses are 2 %, 10 % to 15 %, 3 % and 5 %, so 75 % to 80 % arrives (claim) [P38].
- Computed check, on the source's basis (each loss is a share of the original input): 100 - 20 - 20 = 60 %; 100 - (2 + 10 to 15 + 3 + 5) = 80 % to 75 %, middle 77.5 % [P38]. A separate sequential-efficiency model, not the source's basis, would give 0.8 x 0.8 = 64 % for the board case and 0.98 x (0.90 to 0.85) x 0.97 x 0.95 = 81.3 % to 76.8 % for the IVR case.
- Empower claims its Crescendo regulators can combine up to 50 regulators and deliver more than 3 000 A from beneath the processor. The packages are 1 to 2 mm tall. It claims vertical delivery saves up to 20 % power (claim) [P37]. The earlier "16 regulators, 1 000 A at 0.75 V" and its computed 750 W are not in the source and are withdrawn.

Thermal consequences: backside power places a metal network and a carrier wafer where the bulk silicon heat spreader used to be. The transistor layer then spreads heat laterally less well, and hot spots sharpen [P34, P35]. IVRs move conversion loss (10 % to 15 % of input [P38]) from the board into the package. Each regulator becomes a local heat source under the cold plate. The net effect on the cold plate's peak heat flux is not established from public data.

### 8. Co-packaged optics — L0

- NVIDIA Spectrum-X Photonics: 1.6 Tb/s per port; claims 3.5 times power efficiency, 4 times fewer lasers and 10 times resilience [P39]. NVIDIA attributes this to cutting electrical loss from up to 22 dB to about 4 dB. It gives about 30 W per pluggable interface against as low as 9 W with CPO (claim). Availability was planned for the second half of 2026 [P40].
- NVIDIA's current product page claims 5 times power efficiency, 15 times reliability and 25 W per port with pluggables against 5 W with CPO (claim) [P41]. The two efficiency figures use different bases.
- A 51.2 Tb/s CPO study: switch chip 750 W at up to 1.79 W/mm2; optical modules about 0.2 W/mm2. Limits were 105 degC for the switch and 100 degC for the optics. At 4 L/min a cold plate gave 97.3 degC (switch) and 31.3 degC (optical modules) in simulation; the test (Fig. 14) measured 98.3 degC and 35.1 degC [P42]. Computed absolute errors: 1.0 K for the switch and 3.8 K for the optics (1.0 % and 10.8 % of the measured Celsius readings). The paper's "within 4 %" refers to the 25.6 Tb/s switch at 1 L/min (Fig. 13a, 2.3 degC deviation), not to the 51.2 Tb/s case [P42]. Micro-ring resonators are very sensitive to temperature [P42].
- An imec and KU Leuven study found that flip-chip bonding the electronic IC on the photonic chip cut ring heater efficiency by 43.3 %. Heat spreading in the electronic IC caused it [P43]. The thermal crosstalk rise of up to 44.4 % is unverified.
- GUC and Ayar Labs co-simulated a 105 mm by 140 mm package with 2 XPUs, 8 HBM4 stacks and 8 optical engines, above 3 kW (1 500 W in the processors). Targets: cold plate resistance 0.008 K/W for the ASIC and 0.15 K/W for the optical engines, with 11.2 kPa and 18.8 kPa pressure drop. Limits: HBM4 below 95 degC, SoC below 125 degC and optical engine below 100 degC. The TIM had 5.2 W/(m K). The vendors claim the design meets the limits (claim) [P44].

Thermal consequences: CPO adds a temperature-sensitive optical engine beside a switch ASIC that is cooled for its own junction limit. The cooling design must hold the optics within a wavelength-stability band, not just below a maximum [P42, P43]. How lasers are held stable (uncooled designs, thermoelectric coolers or external laser sources) was not confirmed in the sources read.

### 9. Wafer-scale parts — L0

- Cerebras WSE-3: 46 225 mm2 of TSMC 5 nm silicon [P45, P46]. 15 kW at wafer level and 23 kW at system level [P46]. The CS-3 system has power supplies, fans and redundant pumps; the wafer is liquid-cooled [P47].
- Cerebras WSE-3T (August 2026) is the same silicon driven harder. The Register estimates 33 kW per wafer and 46 kW per system (estimate) [P46].
- Computed: WSE-3 average heat flux 15 000 W / 462.25 cm2 = 32.4 W/cm2. WSE-3T: 33 000 W / 462.25 cm2 = 71.4 W/cm2 (from an estimate). Inputs from [P46].
- TSMC System-on-Wafer (SoW-X) is a CoWoS-based wafer-level integration. The April 2025 roadmap set volume production for 2027 [P2, P65]. The April 2026 release gives a 40-reticle SoW-X in 2029 (roadmap) [P68]. Its power and cooling figures were not found.

Thermal consequences: wafer-scale parts have a modest average heat flux but a very large absolute heat load and a very large flat contact area. Flatness, the CTE match to the cold plate and the clamping load govern the interface resistance. Absolute power, not heat flux, sets the coolant flow.

### 10. TIM1, TIM2 and lidless designs — L0

- Indium solder TIM: conductivity 86 W/(m K); melting point about 157 degC; thickness as low as 0.100 mm, with bond lines above 0.200 mm common. These are thicker than greases or polymers [P49].
- Area-normalised thermal impedance of a TIM, in m2 K/W: the two contact resistances plus bond line thickness (m) divided by conductivity (W/(m K)), Z = Rc1 + Rc2 + BLT/k (as reported by the second reader from page 2; the PDF returned 404 to this pass, so unverified here) [P50].
- Computed illustration (bulk term only, no contact resistances): at 1 000 W over 800 mm2 the heat flux is 1.25 MW/m2. A 5 W/(m K) polymer TIM at 50 micrometres gives 1.25e6 x 50e-6 / 5 = 12.5 K. Indium at its 0.100 mm minimum gives 1.25e6 x 100e-6 / 86 = 1.45 K. The polymer conductivity and its 50 micrometre bond line are assumed values; the indium values are from [P49].
- Frore's white paper, as reported, uses a 95 degC junction limit for NVIDIA Rubin and up to 2 400 W per GPU. It models delidding as up to 20 degC lower junction temperature. It claims an unlidded package with a phase-change TIM beats a lidded package with liquid metal by up to 14 degC (claim, analytical model) [P48].
- The same report says Rubin is reported to use a liquid-indium TIM with gold-plated surfaces in a lidded package, and elsewhere mentions a graphene TIM under the lid (secondary, inconsistent) [P48]. It also states Rubin accepts coolant at up to 45 degC [P48].
- Whether any production AI data-centre accelerator ships lidless is not established; no primary vendor document was found.

Thermal consequences: removing the lid removes TIM2 and the lid's own resistance. It also removes the lid's mechanical role against warpage. Die and bridge cracking and mounting-load risk move to the cold plate design [P48].

## Engineering view

| Technology | Main thermal effect | Direction | Evidence |
|---|---|---|---|
| CoWoS-L, larger interposers | Warpage, corner stress, TIM2 coverage | Worse with size | [P1, P51, P52] |
| SoIC, Foveros Direct (3D logic) | Buried-die heat, longer vertical path | Worse | [P53, P64] |
| HBM 12-high to 16-high | Stacked-die resistance (12 to 16 bonds); HBM4 design target below 95 degC | Worse | [P15, P21, P44] |
| Hybrid bonding | Removes underfill layer; thicker dies | Better | [P15, P21] |
| Glass core, panel | CTE near silicon; warpage at panel scale | Mixed | [P27, P31] |
| Backside power | Smaller, hotter hot spots | Worse | [P34, P35] |
| IVR in package | Conversion loss moved under cold plate | Mixed | [P36, P38] |
| Co-packaged optics | Wavelength stability band beside ASIC | New constraint | [P42, P43, P44] |
| Wafer scale | Large flat interface; large absolute load | Mixed | [P46] |
| Metal TIM1, lidless | Lower interface resistance; mechanical risk | Better, with risk | [P48, P49] |

Table 1. Direction of the thermal effect of each packaging trend, as reported in public sources; "Mixed" means sources show both an improvement and a new risk.

For CFD in `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`:

- HT-05 (GPU cold plate, 700 W, interface layer and die) is the natural host for a TIM1 or TIM2 sensitivity and a lid or no-lid comparison. The interface layer can carry the bond line and contact resistance from section 10.
- HT-06 (production-pitch cold plate, not run) needs a non-uniform package heat map. A uniform die heat flux misses the hot spots that backside power and 3D stacks create [P34].
- HT-03 (micro-channel) sets the channel physics but not the package; it is unaffected by this note.
- HT-11 (immersion, not run) is affected by lidless and large packages, because the package top becomes the fluid-wetted surface.
- Candidate inputs for AIC-13: a 3D-stack conduction model with bond-layer resistances (HBM 12-high and 16-high, SoIC); a warped-lid TIM2 thickness map; a CPO package with separate ASIC and optical-engine cold plates. The GUC and Ayar Labs targets (0.008 K/W, 0.15 K/W, 95/125/100 degC limits) [P44] and the 51.2 Tb/s CPO test data at 4 L/min (switch 98.3 degC measured against 97.3 degC simulated, a 1.0 K error; optics 35.1 degC against 31.3 degC, a 3.8 K error) [P42] are candidate comparison values.

## Economic view

- Advanced packaging was slightly over 10 % of TSMC's 2025 revenue of 122.42 billion US dollars, against about 8 % in 2024. TSMC expects low teens in 2026 (CFO statement on the January 2026 call, as relayed) [P58].
- Computed: about 12.2 billion US dollars of 2025 advanced-packaging revenue. Inputs: 0.10 x 122.42 billion US dollars [P58].
- Advanced-packaging capex is expected to grow at a 24 % compound rate from 2025 to 2027 (investor estimate) [P57].
- CoWoS capacity (estimates): 35 000 wafers per month in 2024, 70 000 by end-2025 and 90 000 by end-2026 (December 2024 forecast) [P9]. 75 000 to 80 000 at end-2025 with a 120 000 to 130 000 target for end-2026, both CoWoS-L and CoWoS-S fully booked (December 2025) [P7]. 120 000 to 140 000 in 2026, with OSAT partners adding 50 000 to 60 000 for an industry total near 200 000; the supply gap narrows from about 20 % to about 10 % by end-2026 (June 2026) [P8].
- NVIDIA reportedly booked 800 000 to 850 000 CoWoS wafers for 2026, more than half of TSMC capacity (press report) [P63].
- Computed: 800 000 to 850 000 wafers is 48 % to 59 % of an annual 1.44 to 1.68 million wafers. Inputs: 120 000 to 140 000 wafers per month x 12 [P8, P63].
- P27 gives an estimate of CoWoS interposer wafer cost. Unit prices are kept out of this public note under the repository rule.
- HBM price: Samsung HBM4 reported 20 % to 30 % above HBM3E (press report, industry sources) [P59]. HBM4 per-gigabit price forecast for 2027 at 1.46 to 2.68 times the 2026 level, a rise of 46 % to 168 %; HBM4E above 2.44 times the 2026 HBM4 level (analyst forecast, ratios computed from the cited per-gigabit figures) [P60]. Blended HBM average selling price forecast to rise 121 % in 2027 (analyst forecast) [P66, P56].
- Hybrid-bonding tool orders more than doubled in the first nine months of 2026 against all of 2025 [P22].
- HBM share of an accelerator's bill of materials is not established; no public teardown cost breakdown was found.

The economic signal is that packaging and memory, not wafers alone, limit accelerator supply through 2026. Price rises in HBM and capacity growth in CoWoS both point to continued scarcity. Each thermal step that allows more HBM stacks or a larger interposer also adds packaging cost; the size of that cost per package is not established from public data.

## Open questions

1. What thermal resistance per bond layer applies to MR-MUF, TC-NCF and hybrid-bonded HBM stacks? Only relative vendor statements were found [P14, P15, P16].
2. What HBM4 junction limit do memory vendors publish? Only a design target in a vendor study (95 degC) and the configurable bands of one HBM2E controller were found [P44, P67].
3. Does any production AI accelerator ship lidless, and with which TIM? Only secondary reports were found [P48].
4. What is the numerical hot-spot penalty of backside power for a realistic accelerator power map? Only a 2D value (14 degC) was found [P34].
5. What thermal conductivity do the AI glass cores have? Only a CTE range was found [P27].
6. Which CoWoS capacity figure is an actual rather than a target? All figures found are estimates [P7, P8, P9].

## Continual improvement

What to check next:

- Read the four unread sources (P3, P50, P51, P52) through a library or the ECTC proceedings. Until then, the warpage values in section 1 stay unverified. The second reader reports that the IEEE abstract (P51) and the ECTC 2025 tipsheet, page 7 (P52), confirm the package dimensions, the two interposers, paper 4.1 and the 4 SoC, 12 HBM layout; both returned errors to this pass.
- Find a primary HBM4 datasheet from a memory vendor for power per stack and the junction limit.
- Done: TSMC's 2026 symposium release confirms 5.5-reticle production and the 14-reticle 2028 plan; it counts about 10 large compute dies and 20 HBM stacks, where P1 counts 20 compute chiplets [P68]. The two counts are kept separate.
- Cross-check the CoWoS area, HBM and Cerebras figures against AIC-01 in the programme digest pass.

What would change the conclusions:

- A public HBM3E or HBM4 throttle threshold, or a measurement of which die governs in a production accelerator, would settle open question 2 and whether memory sets the cooling requirement.
- Hybrid bonding in volume HBM before HBM5 would bring the stacked-die resistance improvement forward.
- Production glass-core packages with published reliability data would move glass from roadmap to design option.
- A primary disclosure of a lidless production accelerator would make TIM1 the only package interface and shift the reliability risk to the cold plate mounting.
