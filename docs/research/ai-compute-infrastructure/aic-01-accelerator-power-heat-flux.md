# AIC-01 Accelerator power and heat-flux progression, 2012-2028

Issue: #5855, work package AIC-01. Levels: L0 chip and package, L1 server and tray.
Records: `aic-01-accelerator-power-heat-flux.records.yaml`. Sources: `aic-01-accelerator-power-heat-flux.sources.yaml`.

## Executive summary

Per-package power of the leading NVIDIA data-centre accelerator rose from 235 W in 2012 (Tesla K20X) [A76] and 300 W in 2016-2017 (P100, V100) [A75][A1] to 1,400 W in 2025. The 2025 value is a vendor rating for the AMD MI355X [A35] and a press and operator figure for the NVIDIA B300 [A14][A16]. NVIDIA first announced the 2026 Rubin at 1,800 W; a press report says the rating is now 2,300 W [A19]. The rise from 235 W to 2,300 W is a computed compound growth of 18 % a year over 14 years. Average heat flux on the compute silicon rose much more slowly. Computed values stayed between 37 and 49 W/cm2 from K20X to A100 (2012-2020), reached 86.0 W/cm2 with H100 (2022), and reach about 105 to 144 W/cm2 for Rubin on an assumed die area. Most of the power growth came from more silicon per package (two reticle-class dies, then more HBM stacks), not from higher flux on each die. Air cooling carried parts up to about 1,000 W (air-cooled HGX B200; MI350X) [A11][A36]. Parts at 1,200 W and above ship liquid-first, and every 2025-2027 rack-scale product found is liquid-cooled. The projection to 2028 rests on roadmaps and press reports, not on shipped products. The four-die Rubin Ultra is reported dropped for a two-die design [A24][A25], and its per-package power is not established. Of 77 sources, 71 were read on the page; the 6 that could not be fetched are replaced where possible, and the values resting only on them are marked unverified.

## Scope and method

- The work package names V100 to Rubin Ultra, MI100 to MI450, TPU v2 to v7, Trainium 1 to 3, Gaudi and WSE-3, over 2012-2028. This note adds K20X (2012), K80 (2014), TPU v1 (2015) and P100 (2016) to cover the start of the period.
- Power is the vendor TDP or board power where published. Where only a press figure exists, the note says so. A typical (mean) power is labelled typical.
- Area is the compute-die (logic) area. HBM stacks and interposer are excluded. Package area is used once (MI300X) and is labelled.
- Heat flux is computed as power / compute-die area. It is an average. Hot-spot flux is higher and is not established here; it belongs to AIC-02 and AIC-03.
- Reticle-class die area: the standard exposure field is 26 mm x 33 mm = 858 mm2 (computed) [A67]. NVIDIA describes the B200 dies as reticle-limited and gives no area [A11][A71]. A value of "over 800 mm2 each" rests on an unread source [A15] and is unverified. Two-die parts therefore use an area band of 1,600 to 1,716 mm2 (computed: 2 x 800 and 2 x 858).
- Every value cites a source id. Computed values say "computed" and show their inputs.
- Source status: every source was fetched on 22 Dec 2026. A source is `read` only when the cited value was found on the page.

## Findings

### NVIDIA

- [L0] K20X (2012): 235 W board power, 6 GB GDDR5, passive server module [A76]; GK110 die 551 mm2 on 28 nm [A74]. Computed flux: 235 / 5.51 = 42.6 W/cm2.
- [L0] K80 (2014): two GK210 GPUs, 300 W maximum board power, 24 GB GDDR5, passive heat sink only [A77]. The GK210 die area is not in the sources read, so no flux is computed.
- [L0] P100 (2016): 300 W, 16 GB CoWoS HBM2 [A75]; GP100 die 610 mm2 on 16 nm FinFET, four HBM2 stacks [A74]. Computed flux: 300 / 6.10 = 49.2 W/cm2.
- [L0] V100 SXM2 (2017): 300 W SXM2, 250 W PCIe, 16 GB or 32 GB HBM2 [A1]; die 815 mm2 on TSMC 12 nm FFN, 21.1 billion transistors [A2]. Computed flux: 300 / 8.15 = 36.8 W/cm2. V100 has a lower average flux than P100 because the die grew by a third at the same power.
- [L0] A100 SXM4 (2020): 400 W TDP, 40 GB HBM2 or 80 GB HBM2e [A5]; die 826 mm2 on TSMC N7, five of six HBM2 sites active [A3]. Computed flux: 400 / 8.26 = 48.4 W/cm2.
- [L0] H100 SXM5 (announced 22 Mar 2022 for availability later in 2022 [A70]): 700 W; die 814 mm2 on TSMC 4N; 80 GB HBM3 on five stacks [A72]. Computed flux: 700 / 8.14 = 86.0 W/cm2.
- [L0] H200 (announced 13 Nov 2023, shipping from Q2 2024 [A69]): 141 GB HBM3e, "up to 700 W (configurable)" [A7]; the same GH100 die with 144 GB physical HBM3e [A8]. Computed flux: 86.0 W/cm2, unchanged from H100. The memory grew; the die power did not.
- [L0] B200 (announced 18 Mar 2024): two reticle-limited dies, 208 billion transistors, TSMC 4NP [A71]; 192 GB HBM3e on eight 24 GB stacks [A9]. HGX B200 exposes 180 GB [A21][A22]. Die area is not disclosed.
- [L1] B200 power depends on the cooling. NVIDIA states Blackwell runs from 700 W to 1,200 W by SKU and cooling. Air-cooled HGX and DGX B200 run at about 1 kW per GPU; 1,200 W needs liquid cooling [A11]. OEMs sell air-cooled 8U and 10U HGX B200 systems [A12]. A DGX B200 draws about 14.3 kW, and four of them need about 60 kW per rack [A11][A13]. The GB200 NVL72 rack needs about 120 kW and is liquid-cooled [A18].
- [L0] B200 computed flux: 1,000 W gives 58.3 to 62.5 W/cm2; 1,200 W gives 69.9 to 75.0 W/cm2 (area band 1,600 to 1,716 mm2).
- [L0] B300 / GB300 (2025): 288 GB HBM3e on eight 36 GB stacks [A9], 12-high [A14]; two reticle-sized dies, 208 billion transistors, TSMC 4NP [A10]. Power: a press report gives a 1,400 W TDP [A14]; an operator gives "~1.2 kW to ~1.4 kW" per GPU from GB200 to GB300 [A16]. NVIDIA's public pages found here give no per-GPU figure. Computed flux at 1,400 W: 81.6 to 87.5 W/cm2.
- [L1] GB300 NVL72 is fully liquid-cooled [A17]. One operator gives up to about 136 kW of IT load per rack [A16]. Computed: 136 kW / 72 GPUs = 1.89 kW per GPU slot, all-in (CPU, switch and losses included).
- [L0] Rubin (2026): TSMC 3 nm, dual die, 336 billion transistors [A20][A21]; 288 GB HBM4 in 12-high stacks [A21]. Power is a press claim: NVIDIA first announced 1,800 W, and an analyst note says the rating is now locked in at 2,300 W [A19]. No NVIDIA datasheet was found. Die area is assumed to be the same two-reticle band as Blackwell. Computed flux: 104.9 to 143.8 W/cm2 (assumed area).
- [L1] Vera Rubin NVL72 rack: 187 kW (Max-Q) to 227 kW (Max-P), all liquid-cooled at a 45 C inlet, from one secondary report [A22]. Computed: 2.60 to 3.15 kW per GPU slot, all-in.
- [L0] Rubin Ultra (announced for late 2027 [A63]): four GPU dies, 16 HBM4e stacks and 1 TB per package as announced [A63]. A 2026 report says the four-die design was dropped for two dies over manufacturability, with eight HBM4E stacks [A24]. A foundry report says a four-die package would be about 7.5 to 8 times the reticle limit, and that planning stays on two dies on TSMC N3P with CoWoS-L [A25]. NVIDIA has not confirmed either report. Per-package power is not established.
- [L1] Rubin Ultra Kyber rack: about 600 kW for 576 GPU dies [A63], that is 144 four-die packages (computed: 576 / 4). Computed: 600 / 144 = 4.17 kW per package slot, all-in. This is an upper bound on package power, not a TDP.

### AMD

- [L0] MI100 (launched 16 Nov 2020): 300 W peak TDP, 32 GB HBM2 [A26]; one die of 750 mm2 on TSMC N7 [A27]. Computed flux: 300 / 7.50 = 40.0 W/cm2.
- [L0] MI250X (MI250 series released 8 Nov 2021 [A27]): 500 W typical, 560 W peak, 128 GB HBM2e, passive OAM [A28]; two dies, 1,540 mm2 in total, on TSMC N6, an encyclopaedia value [A27]. Computed flux at 560 W: 560 / 15.40 = 36.4 W/cm2.
- [L0] MI300X (commercial version announced Q4 2023 [A29]): 750 W TDP and eight 24 GB HBM stacks [A29]; 192 GiB [A30]. Eight compute dies stacked on four I/O dies; the compute is on TSMC N5 [A29][A32]. Per-die areas sit behind a registration wall. The package is 76.8 mm x 72.0 mm x 4.9 mm [A31]. Computed package-level flux: 750 / 55.30 = 13.6 W/cm2. This value is not comparable with the die-level values.
- [L0] MI325X (launched 10 Oct 2024): 1,000 W peak board power, 256 GB HBM3E, passive OAM [A33][A34].
- [L0] MI350X and MI355X (launched 12 Jun 2025): 1,000 W and 1,400 W board power, 288 GB HBM3E, TSMC 3 nm and 6 nm [A35][A36][A37]. Eight compute dies (N3P) stacked four each on two I/O dies (N6) [A38][A64].
- [L1] Cooling: the MI350X page lists passive OAM [A36]; the MI355X page lists passive and active cooling [A35]. At 1.4 kW the MI355X needs liquid cooling to reach full performance [A64]. Liquid MI355X racks hold up to 128 GPUs; air-cooled MI350X racks hold up to 64 [A38][A65].
- [L0] MI450 / MI455X (launched 23 Jul 2026 per secondary sources): 432 GB HBM4 on 12 stacks [A39][A65]; compute dies on TSMC N2P [A39]; 72 GPUs per Helios rack, liquid-cooled only [A40]. Board power is not published [A39][A40]. A press report puts the MI455X at about 1,700 W, a projection [A19]. A partner reports 225 to 245 kW per Helios rack [A40]; computed: 3.1 to 3.4 kW per GPU slot, all-in.
- [L0] Die areas for MI325X onward are not established, so no die-level flux is computed.

### Google TPU

- [L0] TPU v1 (2015 [A42]): 75 W TDP, die under 330 mm2, 28 nm [A41]. Computed flux: at least 75 / 3.30 = 22.7 W/cm2 (lower bound, because the area is an upper bound).
- [L0] TPU v2 (2017 [A42]): 280 W TDP, die under 625 mm2, 16 nm [A41]. Air-cooled [A46]. Computed flux: at least 280 / 6.25 = 44.8 W/cm2.
- [L0] TPU v3 (production 2018 [A43]): 450 W TDP, die under 700 mm2, 16 nm [A41]. Google announced liquid cooling for TPU v3 in 2018; the liquid-cooled TPU v3 TDP is 1.6 times that of the air-cooled v2 [A46]. Computed flux: at least 64.3 W/cm2.
- [L0] TPU v4i (inference, 2020 [A42]): 175 W TDP, die under 400 mm2, 7 nm [A41]. Computed flux: at least 43.8 W/cm2.
- [L0] TPU v4 (training, production 2020 [A43][A44]): die under 600 mm2, 7 nm [A43]. Typical chip power is about 200 W; the TDP is set higher to avoid throttling [A45]. Measured ASIC plus HBM power is 170 W mean and 192 W maximum, and the paper lists the TDP as N.A. [A43]. Liquid-cooled [A45][A46]. Computed typical flux: at least 200 / 6.00 = 33.3 W/cm2.
- [L0] TPU v5p, v6e and v7 (Ironwood): 95 GiB (of 96 physical), 32 GiB and 192 GiB HBM per chip [A47]. Per-chip TDP is not published by Google in the sources read.
- [L1] Ironwood (Apr 2025): pods of 9,216 liquid-cooled chips span "nearly 10 MW" [A48]. Computed: 10 MW / 9,216 = 1.09 kW per chip, all-in. Google states twice the perf/W of Trillium; this is a vendor claim [A48].

### AWS Trainium

- [L0] Trainium (1): 32 GB HBM [A51]. Node and power are not established.
- [L0] Trainium2: about 500 W, an analyst estimate [A49]; two compute chiplets and four HBM3e stacks, 96 GB, run at HBM3 speed [A49]; 64 chips per UltraServer [A50]. The node is not established in the sources read.
- [L1] AWS stated that Trainium2 does not need liquid cooling, that the next generation would, and that chips above 1,000 W need liquid [A53]. This is reported speech, not a specification.
- [L0] Trainium3: two compute chiplets on a 3 nm-class process (press), 144 GB HBM3E on four stacks [A52]. Power is not established; the press table lists its TDP as unknown [A52].
- [L0] No Trainium die area is public, so no flux is computed.

### Intel Gaudi

- [L0] Gaudi (first generation): 16 nm, 32 GB, 400 W OAM TDP in Intel's conference slides [A55]. A 350 W press figure rests on an unread source [A54] and is unverified. The launch year is not established in the sources read.
- [L0] Gaudi 2: 7 nm, 96 GB HBM, 600 W OAM [A55][A56].
- [L0] Gaudi 3 (introduced 9 Apr 2024 [A73]): TSMC 5 nm, 128 GB HBM2e on eight stacks [A56]. OAM: 900 W air, 1,200 W liquid in Intel's conference slides [A55]; the white paper gives up to 900 W with passive or liquid cooling [A56]. PCIe card: 600 W [A57].
- [L0] No Gaudi die area was found, so no flux is computed.

### Cerebras WSE-3

- [L0] WSE-3 (13 Mar 2024): TSMC 5 nm, 4 trillion transistors, 900,000 cores, 44 GB on-chip SRAM and no HBM [A58]; 46,225 mm2 [A66].
- [L0] Power is a press figure: 15 kW TDP at the wafer and 23 kW per CS-3 system [A59]. Cerebras states the CS-3 stays within its predecessor's power envelope [A58]. Computed wafer flux: 15,000 / 462.25 = 32.4 W/cm2.
- [L0] WSE-3T (CS-4, 2026): the same 46,225 mm2 wafer [A66]; the press estimates 33 kW at the wafer and 46 kW per system, with Cerebras stating twice the power through the chip [A59]. Computed flux on the estimate: 33,000 / 462.25 = 71.4 W/cm2.
- [L1] The CS-3 has built-in liquid cooling [A60]. Whether the coolant is water is not established.

## Computed heat-flux summary

| Part | Year | Power, W | Compute area, mm2 | Average flux, W/cm2 (computed) | Cooling shipped | Sources |
|---|---|---|---|---|---|---|
| K20X | 2012 | 235 | 551 | 42.6 | air | A74, A76 |
| TPU v1 | 2015 | 75 | < 330 | > 22.7 | not established | A41, A42 |
| P100 SXM2 | 2016 | 300 | 610 | 49.2 | air (assumed) | A74, A75 |
| V100 SXM2 | 2017 | 300 | 815 | 36.8 | air | A1, A2 |
| A100 SXM4 | 2020 | 400 | 826 | 48.4 | air | A3, A5 |
| H100 SXM5 | 2022 | 700 | 814 | 86.0 | air or liquid | A70, A72 |
| B200 HGX air | 2024 | 1,000 | 1,600-1,716 | 58.3-62.5 | air | A11, A67, A71 |
| B200 in GB200 | 2024 | 1,200 | 1,600-1,716 | 69.9-75.0 | liquid | A11, A67, A71 |
| B300 / GB300 | 2025 | 1,400 (press, operator) | 1,600-1,716 | 81.6-87.5 | liquid | A14, A16, A17 |
| Rubin | 2026 | 1,800-2,300 (press) | 1,600-1,716 (assumed) | 104.9-143.8 | liquid | A19, A22 |
| MI100 | 2020 | 300 | 750 | 40.0 | air | A26, A27 |
| MI250X | 2021 | 560 | 1,540 | 36.4 | air (passive OAM) | A27, A28 |
| MI300X | 2023 | 750 | package 5,530 | 13.6 (package) | not established | A29, A31 |
| TPU v2 | 2017 | 280 | < 625 | > 44.8 | air | A41, A46 |
| TPU v3 | 2018 | 450 | < 700 | > 64.3 | liquid | A41, A46 |
| TPU v4 (typical) | 2020 | 200 typical | < 600 | > 33.3 | liquid | A43, A45 |
| WSE-3 | 2024 | 15,000 (press) | 46,225 | 32.4 | liquid | A59, A66 |
| WSE-3T | 2026 | 33,000 (press estimate) | 46,225 | 71.4 | liquid (assumed) | A59, A66 |

Table 1. Average heat flux on compute silicon, computed as power / area. The full 35-row table, with HBM and node fields, is in the records file.

## Engineering view

- [L0] Average flux on a single large die stayed between about 37 and 49 W/cm2 from K20X (2012) to A100 (2020), then rose to 86 W/cm2 with H100 (computed, Table 1). The H100 step is a factor of 1.8 over A100 (computed: 86.0 / 48.4).
- [L0] Blackwell lowered the average die flux at 1,000 W against H100 (58 to 63 against 86 W/cm2, computed). It did so by doubling silicon area. Flux returned to the H100 level only at 1,400 W (B300).
- [L0] If the Rubin press figures hold, Rubin is the first part above 100 W/cm2 averaged over two reticle-class dies. That value depends on an assumed area.
- [L0] HBM capacity grew faster than power: 16 GB (P100, V100) to 288 GB (B300, MI355X, Rubin), a factor of 18 (computed: 288 / 16). HBM stacks add heat at the package edge and limit the cold-plate footprint; the HBM share of package power is not established in this pass.
- [L1] Cooling mode follows power, not flux. Air carries parts up to about 1,000 W [A11][A36]. Parts at 1,200 W and above ship with liquid as the primary mode [A11][A17][A64]. AWS gives the same 1,000 W threshold in reported speech [A53]. The 1,400 W MI355X page still lists passive cooling [A35]; the air-cooled rack product in the series is the 1,000 W MI350X at up to 64 GPUs [A38][A65].
- [L1] Rack-level all-in power per GPU slot (computed) rose from 1.67 kW (GB200 NVL72, 120 kW / 72) to 1.89 kW (GB300 NVL72) to 2.60-3.15 kW (Vera Rubin NVL72) and 3.1-3.4 kW (AMD Helios). Kyber gives 4.17 kW per package slot. These figures include CPU, switch and conversion losses.
- [L0] Packaging, not cooling, appears to set the near-term limit on die count: the reported Rubin Ultra change cites manufacturability [A24] and a package of 7.5 to 8 reticles [A25].
- [L0] Wafer-scale parts show the same pattern as GPUs. WSE-3 at 32.4 W/cm2 (computed) sits below the GPU range; the press estimate for WSE-3T would put it at 71.4 W/cm2, close to the B200 liquid range.
- CFD cross-reference: HT-03 (micro-channel unit cell, 100 and 200 W/cm2) brackets the 2026 average die flux of 105 to 144 W/cm2 (computed). HT-05 models a 700 W cold plate; this equals H100 and H200 power and is half or less of 2025-2026 parts. HT-06 (production-pitch cold plate, not run) is the case where 1,400 W to 2,300 W packages and a manifold belong. All three are in `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`.
- The HT-05 inputs should be extended with a 1,400 W and a 2,300 W load over a two-die footprint of 1,600 to 1,716 mm2. This is a recommendation; the case matrix is not changed by this work package.

## Economic view

- [L1] Liquid cooling is no longer an option at the top of the range. Every rack-scale system found for 2025-2027 is liquid-cooled [A17][A22][A40][A63]. Facility cost for liquid loops therefore follows accelerator choice; the cost figures belong to AIC-04 and AIC-12.
- [L1] Air-cooled variants still exist at lower power (HGX B200 at about 1 kW [A11][A12]; MI350X at 1,000 W [A36]). They trade lower compute density per rack for no facility water. Air-cooled MI350X racks hold up to 64 GPUs; liquid MI355X racks hold up to 128 [A38][A65].
- [L1] Rack power grew from about 60 kW for four DGX B200 systems [A13] to about 120 kW, 136 kW, 187-227 kW, 225-245 kW and about 600 kW [A18][A16][A22][A40][A63]. Each step changes the power and cooling plant per rack; AIC-04 and AIC-05 hold the plant economics.
- [L0] Prices are not given. Vendor price lists are not public; analyst prices are excluded from this note.
- [L0] Vendors increase memory per package faster than power (factor 18 against a factor of 4.7 from 300 W to 1,400 W, computed). The economic value per watt is therefore shifting toward memory capacity and bandwidth; this is an inference, not a sourced finding.

## Projection to 2028 and its basis

- Basis: NVIDIA's March 2025 roadmap for Rubin Ultra in late 2027 [A63], reports of a two-die design [A24][A25], and AMD's MI450 launch in 2026 [A39][A40]. A slip of Kyber to 2028 is reported in a source that could not be read; it is unverified. No shipped product after Rubin is in the data.
- Per-package power: the trend from 700 W (2022) to 1,800 W (2026, as first announced) is a computed compound growth of 27 % a year. Carried two more years, it gives about 2,900 W in 2028 (computed: 1,800 x 1.27^2). On the reported 2,300 W rating the growth is 35 % a year and 2028 gives about 4,200 W (computed: 2,300 x 1.35^2). The upper bound from the Kyber rack is 4.17 kW per package slot, all-in [A63]. A 2028 package range of 2,300 W to about 4,000 W is a projection on this basis, not a sourced value.
- Average die flux: if Rubin Ultra keeps two reticle-class dies [A24][A25] at 2,300 W to 2,900 W, the computed flux is 134 to 181 W/cm2 (2,300 / 17.16 and 2,900 / 16.00). If four dies return, flux stays near Rubin values. The die count is the main uncertainty.
- High-NA EUV halves the exposure field to 26 mm x 16.5 mm [A67][A68]. A move to it would raise die count per package for the same silicon area. ASML supports larger masks that would restore the full field [A67]. The timing for AI accelerators is not established.

## Open questions

- Per-chip TDP for TPU v5p, v6e and v7 is not published by Google in the sources read. A Google paper or Hot Chips deck is needed.
- Die areas for B200, Rubin, MI325X onward, Trainium, Gaudi and GK210 are not disclosed in the sources read. Teardown reports (TechInsights) would settle them; they sit behind registration.
- NVIDIA's own per-GPU power for B300 and Rubin is not found. A datasheet or an OEM thermal design guide would settle it.
- Rubin Ultra die count and package power are not established.
- Hot-spot flux and HBM share of package power are not established. AIC-02 and AIC-03 are the right places.

## Continual improvement

- Check next: replace the six unread sources. The B200 "over 800 mm2" die value and the 350 W first-generation Gaudi figure have no readable source yet; the four AnandTech pages are retired and the DatacenterDynamics page refuses automated fetches.
- Check next: find a public die area for B200 or Rubin. One number replaces the 1,600-1,716 mm2 band and the assumption for Rubin.
- Check next: find a vendor TDP for Ironwood, Trainium3 and MI455X. Each would add a vendor point to the 2025-2026 cohort.
- What would change the conclusions: a vendor Rubin TDP below 1,800 W would lower the 2026 flux below 105 W/cm2. A confirmed four-die Rubin Ultra would hold average die flux near 2026 values through 2028, while package power keeps rising.
- What would change the conclusions: published hot-spot data would shift the cooling question from average flux to local flux, which can be several times higher.
- The digest pass named in the programme should check that the same part has the same power in AIC-02, AIC-03, AIC-04 and AIC-12.

## Sources

The full list, with URLs and status, is in `aic-01-accelerator-power-heat-flux.sources.yaml` (A1 to A77). 71 sources carry `status: read`. Six carry `located_not_read` because the page could not be fetched on 22 Dec 2026: A4, A6, A15 and A54 (retired AnandTech articles), A23 (bot check) and A61 (site down).
