# AIC-02 Advanced packaging and AI-driven packaging trends

Issue: #5855, work package AIC-02. Scale level: L0 (chip and package). Checked 22 Dec 2026.

## Executive summary

AI accelerator packages are growing in area, in stack height and in power faster than the cooling path above them improves. TSMC's public roadmap moves CoWoS interposers from 3.5 reticles in volume production (2024) to 9.5 reticles in 2027 and above 14 reticles by 2029 [P4, P2, P1]. HBM4 doubles the interface to 2048 bits for up to 2 TB/s per stack, in stacks of up to 16 dies, under a package height limit relaxed from 720 to 775 micrometres [P17, P18, P19]. That relaxation lets memory makers keep microbump stacking; one maker has moved hybrid bonding for HBM to the HBM5 generation [P21].

The thermal consequences are the same across the technologies. Hot spots get smaller and hotter (backside power delivery, 3D logic stacks). The vertical path gets longer and more resistive (HBM stacks, SoIC). Warpage grows with package and panel size (CoWoS-L, panels, glass). The interface materials then carry the remaining margin (TIM1, TIM2, lidless designs). Optics moved into the package adds a temperature-sensitive component beside a high-power switch ASIC.

Capacity and price signals show a supply-limited market. Reported TSMC CoWoS capacity estimates rise from 75 000 to 80 000 wafers per month at end-2025 to 120 000 to 140 000 in 2026 [P7, P8]. Advanced packaging was about 10 % of TSMC's 2025 revenue [P58]. HBM4 contract prices are reported 20 % to 30 % above the prior generation [P59].

Every number in this note comes from search-result excerpts of public pages. Page fetches were blocked by the session network policy, so every source is `located_not_read`. A second reader is required before these values are reused.

## Basis and limits

- Sources: public web pages found by web search on 22 Dec 2026. Source ids `P1`..`P65` are in `aic-02-advanced-packaging.sources.yaml`.
- Every source has `status: located_not_read`. The values were taken from search-engine excerpts and summaries of the pages, not from a full reading. Direct page fetches to the publishers failed at name resolution under the session network policy.
- Vendor statements are labelled "claim". Analyst and press capacity figures are labelled "estimate". Roadmap dates are labelled "roadmap".
- Computed values say "computed" and show their inputs.
- The per-technology matrix is in `aic-02-advanced-packaging.records.yaml`.
- No standard text is reproduced. JEDEC and UCIe values are as reported by the publishers and the consortium.

## Findings

### 1. CoWoS-S, CoWoS-R, CoWoS-L and SoIC (TSMC) — L0

- CoWoS-S uses a full silicon interposer. CoWoS-R uses an organic redistribution interposer; TSMC reports volume production since 2023. CoWoS-L embeds local silicon bridges in an organic interposer; a 3.5-reticle CoWoS-L has been in volume production since 2024 [P4].
- TSMC recommends CoWoS-L or CoWoS-R for interposers above 3.3 reticles [P4].
- Roadmap: a 9.5-reticle interposer with 12 HBM stacks in 2027, on a 120 mm by 150 mm substrate [P1, P2]. A 2024 plan gave 8 reticles and 6 864 mm2 on a 120 mm by 120 mm substrate [P3]. The later roadmap gives 14 reticles in 2028 and more than 14 by 2029 [P1].
- Computed: one reticle field is about 830 mm2. Inputs: 7 885 mm2 for 9.5 reticles [P1], so 7 885 / 9.5 = 830 mm2.
- SoIC hybrid bonding pitch: a 2024 report gave 9 micrometres falling to 3 micrometres by 2027 [P5]. A 2025 report gives 6 micrometres now and 4.5 micrometres around 2029 [P6]. The two roadmaps conflict; the later one is treated as current.
- SoIC with microbumps (SoIC-P): 25 micrometre pitch planned for 2025 and 16 micrometre face-to-face for 2027 [P5].
- AMD MI300 combines SoIC (compute on I/O die) with CoWoS [P54].

Thermal consequences:

- Warpage and corner stress govern large interposers. A published 85 mm by 85 mm CoWoS module with two 1.5-reticle interposers used a copper stiffener ring; a thinner interposer lowered corner stress and underfill crack risk [P51]. Dummy silicon gave higher corner stress than HBM because its CTE mismatch to the substrate is larger [P51].
- TSMC reported a 110 mm by 110 mm CoWoS-R build with 4 SoCs and 12 HBM stacks. Its measured wafer topography varied by no more than 7 micrometres [P52].
- The larger lid or cold plate contact area needs flatness over a longer span. TIM2 bond line control is harder on a warped package. This is an engineering inference from [P51, P52]; no public measurement of TIM2 thickness against interposer size was found.
- In 3D stacks, underfill and mould between dies conduct heat poorly. Heat can be trapped in the inner region of the bottom die [P64]. A 7 nm logic-on-memory 3D study found maximum die temperature up to 12 degC higher than the 2D design under worst-case power [P53].

### 2. EMIB and Foveros (Intel) — L0

- Foveros Direct, first generation: copper hybrid bonding at 9 micrometre pitch; the second generation targets 3 micrometres [P10]. Intel's November 2025 brief describes sub-10 micrometre pitch and up to 10 times the interconnect density of microbumps (claim) [P11].
- EMIB-T (bridge with through-silicon vias) was shown at 45 micrometre bump pitch, with 35 micrometres next and 25 micrometres in development [P12]. The production date is reported as 2027 in one source and as nearer in another [P12]; the date is not established.
- Intel reports packages of 9 reticles on 120 mm by 120 mm substrates, with 240 mm by 240 mm quarter-panel designs in development (claim, headline only) [P13].

Thermal consequences: EMIB keeps the dies side by side on an organic substrate, so the vertical stack has no extra die layer. Foveros and Foveros Direct stack logic, so the bottom die's heat crosses the top die and the bond layer. No public Intel thermal resistance value for a Foveros Direct interface was found.

### 3. Chiplets and UCIe — L0

- UCIe 2.0 (August 2024) added UCIe-3D. It is optimised for bump pitch of 10 micrometres or less, works from 10 to 25 micrometres, and targets pitches down to 1 micrometre [P25].
- UCIe 3.0 (5 August 2025) adds 48 and 64 GT/s for the 2D (UCIe-S) and 2.5D (UCIe-A) links. Reported bit error rates are 1e-15 at 48 GT/s and 1e-12 at 64 GT/s [P24].

Thermal consequences: a disaggregated package places several hot dies with gaps between them. The gaps are filled with mould or underfill, so heat spreading between chiplets depends on the lid or the cold plate. Die-to-die PHYs sit at die edges and can form local hot spots. SK hynix's i-HBM concept targets exactly this PHY region (section 4).

### 4. HBM3E and HBM4 — L0

- JEDEC JESD270-4 (HBM4, April 2025): 2048-bit interface, up to 8 Gb/s per pin, up to 2 TB/s per stack, 4-high to 16-high stacks of 24 Gb or 32 Gb dies, 64 GB per 16-high stack [P17].
- Computed: 2048 bit x 8 Gb/s / 8 bit per byte = 2 048 GB/s, consistent with the 2 TB/s figure [P17].
- Package height: JEDEC set 775 micrometres for 12-high and 16-high HBM4, up from 720 micrometres [P18, P19]. The earlier limit did not leave room for 16 dies with microbumps [P19].
- Stacking method: Samsung uses thermocompression with non-conductive film (TC-NCF). SK hynix uses mass reflow with moulded underfill (MR-MUF) [P14, P15]. A Hot Chips 2026 summary of an SK hynix talk reports TC-NCF as lower in thermal resistivity but sensitive to die warpage, and MR-MUF as better on thin-die warpage but higher in thermal resistivity [P15].
- Samsung claims an 11 % thermal resistance improvement for its 12-high HBM3E over the predecessor, from internal simulation, using varied bump sizes so that large bumps carry heat (claim) [P14].
- SK hynix i-HBM places a high-conductivity, electrically insulating element in the die-to-die PHY area. Its target is a thermal resistance reduction above 30 % for HBM5-class parts (claim, target) [P16].
- Base die: TSMC planned N12FFC+ and N5 base dies for HBM4 [P62]. A custom HBM4E base die on N3P is reported at 0.75 V against 0.8 V, with about twice the power efficiency of DRAM-process base dies (claim) [P61].
- Temperature limits: an Intel HBM2E controller guide reports refresh at twice the 7.8 microsecond standard rate at 85 degC and four times at 95 degC. Its controller throttling ramps from none below 85 degC to full above 105 degC [P55]. These are HBM2E controller values; HBM4 limits are not established from a primary JEDEC source here.

Thermal consequences:

- Each added die adds a bond layer and a die to the vertical path. The base die, now a logic die on a foundry process, sits at the bottom of the stack, farthest from the cold plate.
- The 775 micrometre limit fixes the stack height. Sixteen dies plus base die and mould within that height force thinner dies. Thinner dies spread heat laterally less well and warp more [P15, P19].
- Memory refresh and throttling rise with temperature [P55]. The memory therefore often sets the cooling requirement before the logic die does. This is an inference; no public accelerator vendor data were found that state which die governs.

### 5. Hybrid bonding — L0

- TSMC SoIC hybrid bonding is at about 6 micrometres in 2026 [P20, P6].
- HBM: SK hynix keeps MR-MUF for 16-high HBM4 [P20], and moved hybrid bonding to HBM5 (August 2026 report) [P21]. It ordered a pilot hybrid-bonding line [P21]. A 2025 report said makers had committed to hybrid bonding for 20-high HBM5 [P23].
- Equipment signal: BESI hybrid-bonding orders for the first nine months of 2026 were more than twice the full-year 2025 total. Memory makers had nonetheless delayed adoption in HBM [P22].

Thermal consequences: hybrid bonding removes the solder bump and underfill layer between dies. The die-to-die interface becomes copper and oxide, with a much shorter path. It is the main route to lower stacked-die resistance for 20-high stacks. Bond voids and their effect on local resistance are not established from public data found here.

### 6. Glass substrates and panel-level packaging — L0

- Intel announced glass substrates in 2023 for the second half of the decade [P26]. Later reports place Intel's own deployment near 2030 and describe licensing [P27]. A January 2026 Intel test vehicle reportedly used 75 micrometre through-glass vias at a 20:1 aspect ratio and a 1 mm core, with embedded EMIB bridges [P27, P28].
- Absolics (Covington, Georgia) is in package-level reliability qualification. Its first plan was mass production in the first half of 2024 [P27]. Samsung Electro-Mechanics targets the second half of 2027; TrendForce places TSMC glass-core production after 2030 [P27]. All dates are roadmap dates and have slipped before.
- TSMC CoPoS (chip on panel on substrate): first panels about 310 mm by 310 mm; later sizes of 515 mm by 510 mm and 750 mm by 620 mm [P29]. A pilot line was reported in place in June 2026 [P32]. Mass production is projected for end-2028 to early 2029 at Chiayi AP7 [P30]. Suppliers name warpage as one of the largest hurdles [P31].
- ASE aims to finish a 310 mm by 310 mm automated line by end-2026 [P33].

Thermal consequences: glass is described as flatter and more dimensionally stable than organic cores (claim) [P26]. Glass has low thermal conductivity, so it does not help heat spreading below the die. This is general material knowledge; no glass-core package thermal resistance was found. Panel processing raises warpage risk with panel size [P31]. No public CTE values for the AI glass cores were found.

### 7. Backside power delivery and integrated voltage regulators — L0

- Intel 18A with PowerVia is in production; TSMC A16 adds Super Power Rail [P35].
- An imec preprint compared frontside and backside power networks with non-uniform power maps at 5 micrometre resolution. Backside metal partly mitigates the effect, but peak temperatures remain higher than with frontside delivery [P34]. imec describes hot spots as becoming smaller and hotter [P35]. The paper's numerical penalty was not in the excerpt and is not established here.
- Integrated voltage regulators: TSMC showed an in-package IVR with five times the vertical power density of a discrete design, with a 16 nm PMIC, thin inductor and TSVs (claim) [P36]. A TSMC IEDM 2025 short course is reported to show the power reaching the GPU rising from about 60 % to 75 % to 80 % of input with IVRs (claim, secondary report) [P38].
- Empower showed 16 regulators delivering about 1 000 A at 0.75 V (demonstration). It claims vertical delivery can save up to 20 % power (claim) [P37].
- Computed: 1 000 A x 0.75 V = 750 W of core power, from [P37] inputs.

Thermal consequences: backside power places a metal network and a carrier wafer where the bulk silicon heat spreader used to be. The transistor layer then spreads heat laterally less well, and hot spots sharpen [P34, P35]. IVRs move conversion loss from the board into the package. Each regulator becomes a local heat source under the cold plate. The net effect on the cold plate's peak heat flux is not established from public data.

### 8. Co-packaged optics — L0

- NVIDIA Spectrum-X Photonics: 1.6 Tb/s per port; claims 3.5 times energy savings, 4 times fewer lasers and 10 times resilience [P39]. NVIDIA attributes this to cutting electrical loss from up to 22 dB to about 4 dB, and cites as low as 9 W per interface (claim) [P40]. Its product page claims 5 times efficiency, 25 W per port with pluggables against 5 W with CPO, and availability in the second half of 2026 (claim) [P41]. The two efficiency figures use different bases; the basis is not stated in the excerpts.
- Micro-ring resonances drift with temperature. ASIC heat, laser heat and optics heat all shift them [P42]. An imec study found that the electronic IC acts as an unwanted heat spreader, which cut heater tuning efficiency by 43.3 % and raised thermal crosstalk by up to 44.4 % against a photonics-only chip [P43].
- Ayar Labs and GUC report by co-simulation that CPO can run within the thermal envelope of large multi-chip packages with suitable cooling (vendor claim) [P44].

Thermal consequences: CPO adds a temperature-sensitive optical engine beside a switch ASIC that is cooled for its own junction limit. The cooling design must hold the optics within a wavelength-stability band, not just below a maximum. Lasers are kept stable by uncooled high-temperature designs, thermoelectric coolers or external laser sources [P42].

### 9. Wafer-scale parts — L0

- Cerebras WSE-3: 46 225 mm2 of TSMC 5 nm silicon [P45]. About 15 kW at wafer level and about 23 kW at system level [P46]. The CS-3 system has power supplies, fans and redundant pumps [P47].
- Computed: average heat flux about 32 W/cm2. Inputs: 15 000 W / 462.25 cm2 = 32.4 W/cm2, from [P45, P46].
- TSMC System-on-Wafer places an array of dies on a 300 mm wafer [P65]. Its power and cooling figures were not found.

Thermal consequences: wafer-scale parts have a low average heat flux but a very large absolute heat load and a very large flat contact area. Flatness, the CTE match to the cold plate and the clamping load govern the interface resistance. Absolute power, not heat flux, sets the coolant flow.

### 10. TIM1, TIM2 and lidless designs — L0

- Indium solder TIM: bulk conductivity 86 W/(m K); bond lines as thin as 0.1 mm, thicker than greases or polymers [P49].
- Datasheet conductivity alone often gives inaccurate resistance estimates. The interface resistance has to be added to bond line thickness divided by conductivity [P50].
- Computed illustration (bulk term only, no contact resistances): at 1 000 W over 800 mm2 the heat flux is 1.25 MW/m2. Across a 50 micrometre bond line, a 5 W/(m K) polymer TIM gives 1.25e6 x 50e-6 / 5 = 12.5 K. Indium at 86 W/(m K) gives 1.25e6 x 50e-6 / 86 = 0.73 K. The polymer conductivity of 5 W/(m K) and the 50 micrometre bond line are assumed illustrative values; the 86 W/(m K) value is from [P49].
- Lidless: a cooling vendor claims an unlidded package with a phase-change TIM has lower resistance than a lidded package with liquid metal. The same report says NVIDIA Rubin is reported to use a liquid-indium TIM with gold-plated surfaces in a lidded package (claim, secondary) [P48]. Whether any production AI data-centre accelerator ships lidless is not established; no primary vendor document was found.

Thermal consequences: removing the lid removes TIM2 and the lid's own resistance. It also removes the lid's mechanical role against warpage and moves die-cracking and mounting-load risk to the cold plate design.

## Engineering view

| Technology | Main thermal effect | Direction | Evidence |
|---|---|---|---|
| CoWoS-L, larger interposers | Warpage, corner stress, TIM2 coverage | Worse with size | [P51, P52] |
| SoIC, Foveros Direct (3D logic) | Buried-die heat, longer vertical path | Worse | [P53] |
| HBM 12-high to 16-high | Stacked-die resistance; memory refresh limits | Worse | [P15, P55] |
| Hybrid bonding | Removes underfill layer between dies | Better | [P20, P21] |
| Glass core, panel | Flatness claim; warpage at panel scale | Mixed | [P26, P31] |
| Backside power | Smaller, hotter hot spots | Worse | [P34, P35] |
| IVR in package | Conversion loss moved under cold plate | Mixed | [P36, P38] |
| Co-packaged optics | Wavelength stability band beside ASIC | New constraint | [P42, P43] |
| Wafer scale | Large flat interface; large absolute load | Mixed | [P45, P46] |
| Metal TIM1, lidless | Lower interface resistance; mechanical risk | Better, with risk | [P48, P49] |

Table 1. Direction of the thermal effect of each packaging trend, as reported in public sources; "Mixed" means sources show both an improvement and a new risk.

For CFD in `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`:

- HT-05 (GPU cold plate, 700 W, interface layer and die) is the natural host for a TIM1 or TIM2 sensitivity and a lid or no-lid comparison. The interface layer can carry the bond line and contact resistance from section 10.
- HT-06 (production-pitch cold plate, not run) needs a non-uniform package heat map. A uniform die heat flux misses the hot spots that backside power and 3D stacks create [P34].
- HT-03 (micro-channel) sets the channel physics but not the package; it is unaffected by this note.
- HT-11 (immersion, not run) is affected by lidless and large packages, because the package top becomes the fluid-wetted surface.
- Candidate inputs for AIC-13: a 3D-stack conduction model with bond-layer resistances (HBM 12-high and 16-high, SoIC); a warped-lid TIM2 thickness map; a CPO optical-engine temperature band beside an ASIC.

## Economic view

- Advanced packaging was about 10 % of TSMC's 2025 revenue of US$122.42 billion, against about 8 % in 2024 (company statement, reported) [P58].
- Computed: about US$12 billion of 2025 advanced-packaging revenue. Inputs: 0.10 x US$122.42 billion [P58].
- Advanced-packaging capex is expected to grow at a 24 % compound rate from 2025 to 2027 (investor estimate) [P57].
- CoWoS capacity (estimates): 70 000 wafers per month by end-2025 and 90 000 by end-2026 (December 2024 forecast) [P9]. 75 000 to 80 000 at end-2025 with a 120 000 to 130 000 target for end-2026, both CoWoS-L and CoWoS-S fully booked (December 2025) [P7]. 120 000 to 140 000 in 2026, with OSAT partners adding 50 000 to 60 000 and the supply gap narrowing from about 20 % to about 10 % by end-2026 (June 2026) [P8].
- NVIDIA reportedly booked 800 000 to 850 000 CoWoS wafers for 2026, more than half of TSMC capacity (press report) [P63].
- Computed: 800 000 to 850 000 wafers is 48 % to 59 % of an annual 1.44 to 1.68 million wafers. Inputs: 120 000 to 140 000 wafers per month x 12 [P8, P63].
- HBM price: Samsung HBM4 reported near US$700 per unit, 20 % to 30 % above the prior generation (press report) [P59]. HBM4 forecast at US$3 to US$5.5 per gigabit in 2027 against more than US$2.05 in 2026 (analyst forecast) [P60]. Blended HBM average selling price forecast to rise 121 % in 2027 (analyst forecast) [P56].
- Hybrid-bonding tool orders more than doubled in the first nine months of 2026 against all of 2025 [P22].
- HBM share of an accelerator's bill of materials is not established; no public teardown cost breakdown was found.

The economic signal is that packaging and memory, not wafers alone, limit accelerator supply through 2026. Price rises in HBM and capacity growth in CoWoS both point to continued scarcity. Each thermal step that allows more HBM stacks or a larger interposer also adds packaging cost; the size of that cost per package is not established from public data.

## Open questions

1. What thermal resistance per bond layer applies to MR-MUF, TC-NCF and hybrid-bonded HBM stacks? Only relative vendor claims were found [P14, P15, P16].
2. What is the HBM4 junction temperature limit, and is it the governing limit for current accelerators? Only HBM2E controller values were found [P55].
3. Does any production AI accelerator ship lidless, and with which TIM? Only secondary reports were found [P48].
4. What is the numerical hot-spot penalty of backside power for a realistic accelerator power map [P34]?
5. What CTE and thermal conductivity do the AI glass cores have? No values were found [P26, P27].
6. Which CoWoS capacity figure is an actual rather than a target? All figures found are estimates [P7, P8, P9].

## Continual improvement

What to check next:

- Read every source page in full once the publishers' hosts are reachable, and change `status` to `read` page by page. Priority: P1, P4, P17, P34, P39, P49, P51, P52, P55.
- Replace the SoIC pitch conflict (P5 against P6) with TSMC's current technology-symposium statement.
- Find a primary HBM4 datasheet for power per stack and the temperature limit.
- Cross-check the CoWoS area and HBM figures against AIC-01 in the programme digest pass.

What would change the conclusions:

- A public measurement showing that HBM stacks are not the governing temperature in accelerators would weaken the claim that memory sets the cooling requirement.
- Hybrid bonding in volume HBM before HBM5 would bring the stacked-die resistance improvement forward.
- Production glass-core packages with published reliability data would move glass from roadmap to design option.
- A primary disclosure of a lidless production accelerator would make TIM1 the only package interface and shift the reliability risk to the cold plate mounting.
