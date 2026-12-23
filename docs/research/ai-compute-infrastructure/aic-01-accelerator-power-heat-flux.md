# AIC-01 Accelerator power and heat-flux progression, 2017-2028

Issue: #5855, work package AIC-01. Levels: L0 chip and package, L1 server and tray.
Records: `aic-01-accelerator-power-heat-flux.records.yaml`. Sources: `aic-01-accelerator-power-heat-flux.sources.yaml`.

## Executive summary

Per-package power of the leading training accelerator rose from 300 W in 2017 (NVIDIA V100 SXM2) [A1] to 1,400 W in 2025 (AMD MI355X, vendor figure; NVIDIA B300, press figure) [A35][A14]. Press reports for the 2026 NVIDIA Rubin give 1,800 W to 2,300 W [A19]. The 300 W to 2,300 W rise is a computed compound growth of 25 % a year over nine years. Average heat flux on the compute silicon rose more slowly: computed values go from 36.8 W/cm2 (V100) to 86.0 W/cm2 (H100) and to about 105 to 144 W/cm2 for Rubin, which rests on an assumed die area. Most of the power growth came from more silicon area per package (two reticle-class dies, then more HBM stacks), not from higher flux on each die. Air cooling carried parts up to about 1,000 W (HGX B200 air chassis) [A12]. The 1,200 W Blackwell rating is tied to liquid cooling [A11], and every 2026-2027 rack-scale product found here is liquid-cooled. The projection to 2028 rests on vendor roadmaps and press reports, not on shipped products; the four-die Rubin Ultra is reported cancelled [A24][A25], and its per-package power is not established. No value in this note was read on the source page: the session network policy blocked page fetches, so every value comes from search-engine summaries and carries status `located_not_read`. A second reader shall confirm the values before merge.

## Scope and method

- The work package names V100 to Rubin Ultra, MI100 to MI450, TPU v2 to v7, Trainium 1 to 3, Gaudi and WSE-3. This pass covers 2017 onward. The 2012-2016 parts (Kepler and Pascal) are not covered; see open questions.
- Power is the vendor TDP or board power where published. Where only a press figure exists, the note says so. A typical (mean) power is labelled typical.
- Area is the compute-die (logic) area. HBM stacks and interposer are excluded. Package area is used once (MI300X) and is labelled.
- Heat flux is computed as power / compute-die area. It is an average. Hot-spot flux is higher and is not established here; it belongs to AIC-02 and AIC-03.
- Reticle-class die area: the maximum exposure field is 26 mm x 33 mm = 858 mm2 [A61][A62]. The B200 dies are reported as "over 800 mm2 each" with no vendor value [A15]. Two-die parts therefore use an area band of 1,600 to 1,716 mm2 (computed: 2 x 800 and 2 x 858).
- Every value cites a source id. Computed values say "computed" and show their inputs.

## Findings

### NVIDIA

- [L0] V100 SXM2 (2017): 300 W SXM2, 250 W PCIe [A1]; die 815 mm2 on TSMC 12 nm FFN, 21.1 billion transistors [A2]; 16 GB or 32 GB HBM2 [A1]. Computed flux: 300 / 8.15 = 36.8 W/cm2.
- [L0] A100 SXM4 (2020): 400 W; die 826 mm2 on TSMC N7 [A3]; five of six HBM sites active, 40 GB HBM2 or 80 GB HBM2e [A4][A5]. Computed flux: 400 / 8.26 = 48.4 W/cm2.
- [L0] H100 SXM5: 700 W; die 814 mm2 on TSMC 4N [A6]; 80 GB HBM3 on five active stacks [A8]. Computed flux: 700 / 8.14 = 86.0 W/cm2. The launch year (2022) is assumed; no gathered source states it.
- [L0] H200: same die and 700 W rating as H100 [A6]; 141 GB HBM3e, "up to 700 W (configurable)" [A7]; the sixth HBM site is enabled [A6]. Computed flux: 86.0 W/cm2, unchanged from H100. The memory grew; the die power did not.
- [L0] B200 (2024): two reticle-class dies, 208 billion transistors in total, TSMC 4NP [A10][A15]; 192 GB HBM3e on eight 8-high stacks [A9]. Die area is not disclosed [A15].
- [L1] B200 power depends on the cooling. Blackwell runs from 700 W to 1,200 W by SKU and cooling; NVIDIA tied 1,200 W to liquid cooling [A11]. An OEM air-cooled 10U HGX chassis is designed for eight 1,000 W GPUs [A12]. A DGX B200 draws about 14.3 kW [A13]. The GB200 NVL72 rack is about 120 kW and is liquid-cooled [A18].
- [L0] B200 computed flux: 1,000 W gives 58.3 to 62.5 W/cm2; 1,200 W gives 69.9 to 75.0 W/cm2 (area band 1,600 to 1,716 mm2).
- [L0] B300 / GB300 (2025): 288 GB HBM3e on eight 12-high stacks [A9]; dual die, 208 billion transistors, TSMC 4NP [A10]. Power is a press claim of 1,400 W [A14]; another press table gives 1,300 W. NVIDIA's public pages found here give no per-GPU figure. Computed flux at 1,400 W: 81.6 to 87.5 W/cm2.
- [L1] GB300 NVL72 is fully liquid-cooled [A17]. One operator gives about 136 kW of IT load per rack [A16]. Computed: 136 kW / 72 GPUs = 1.89 kW per GPU slot, all-in (CPU, switch and losses included).
- [L0] Rubin (2026): 288 GB HBM4 [A20]; 336 billion transistors per GTC 2026 reports [A21]. Power is a press claim: 1,800 W as first announced, 2,300 W for higher SKUs [A19]. No NVIDIA datasheet was found. Die area is assumed to be the same two-reticle band as Blackwell. Computed flux: 104.9 to 143.8 W/cm2 (assumed area).
- [L1] Vera Rubin NVL72 rack: 187 kW (Max-Q) to 227 kW (Max-P) at 45 C liquid inlet, from one secondary report [A22]. Computed: 2.60 to 3.15 kW per GPU slot, all-in.
- [L0] Rubin Ultra (roadmap 2H 2027 [A23]): announced with four compute dies, 16 HBM4E stacks and 1 TB [A24]. Reports in 2026 say the four-die design moved to two dies because of package warpage at TSMC; NVIDIA has not confirmed this [A24][A25]. Per-package power is not established; no source in this pass states it.
- [L1] Rubin Ultra Kyber rack: about 600 kW for 144 packages [A23]. Computed: 600 / 144 = 4.17 kW per package slot, all-in. This is an upper bound on package power, not a TDP.

### AMD

- [L0] MI100 (2020, year assumed): 300 W peak TDP, 32 GB [A26]; one die of about 750 mm2 on TSMC N7 with four HBM2 sites [A27]. Computed flux: 300 / 7.50 = 40.0 W/cm2.
- [L0] MI250X (2021, year assumed): 500 W typical, 560 W peak, 128 GB HBM2e [A28]; two dies of about 790 mm2 each on TSMC N6, an encyclopaedia estimate [A27]. Computed flux at 560 W: 560 / 15.80 = 35.4 W/cm2.
- [L0] MI300X (2023, year assumed): 750 W [A29]; 192 GiB [A30] on eight 24 GB HBM stacks [A29]; eight compute dies on TSMC N5 stacked on four I/O dies on N6 [A32]. Per-die areas sit behind a registration wall [A31]. The package is 76.8 mm x 72.0 mm [A31]. Computed package-level flux: 750 / 55.30 = 13.6 W/cm2. This value is not comparable with the die-level values.
- [L0] MI325X (launched 10 Oct 2024): 1,000 W peak board power, 256 GB HBM3E [A33][A34].
- [L0] MI350X and MI355X (2025): 1,000 W and 1,400 W board power, 288 GB HBM3E, TSMC 3 nm and 6 nm [A35][A36][A37]. Eight compute dies stacked four each on two I/O dies [A38].
- [L1] MI355X reaches 1,400 W with direct liquid cooling; an air option also exists [A37]. Liquid racks hold 128 GPUs; air racks hold 64 [A37]. The MI355X product page lists both passive and active cooling [A35].
- [L0] MI450 / MI455X (2026): 12 HBM4 stacks, 432 GB [A39]; 72 GPUs per liquid-cooled Helios rack [A40]. Board power is not published [A40].
- [L0] Die areas for MI325X onward are not established, so no die-level flux is computed.

### Google TPU

- [L0] TPU v2: 280 W TDP, die under 625 mm2, 16 nm [A41][A42]. Air-cooled [A46]. Computed flux: at least 280 / 6.25 = 44.8 W/cm2 (lower bound, because the area is an upper bound).
- [L0] TPU v3 (deployed 2018 [A44]): 450 W TDP, die under 700 mm2, 16 nm [A41][A42]. First liquid-cooled Google TPU [A44]; its liquid-cooled TDP is 1.6 times that of the air-cooled v2 [A46]. Computed flux: at least 64.3 W/cm2.
- [L0] TPU v4i (inference): 175 W TDP, die under 400 mm2, 7 nm [A41]. Computed flux: at least 43.8 W/cm2.
- [L0] TPU v4 (training): die under 600 mm2, 7 nm [A43]. Typical chip power is about 200 W; the TDP is set higher to avoid throttling and is not established here [A44][A45]. Computed typical flux: at least 33.3 W/cm2.
- [L0] TPU v5p, v6e and v7 (Ironwood): HBM 95 GiB usable of 96, 32 GiB and 192 GiB per chip [A47]. Per-chip TDP is not published by Google in the sources found. Third-party estimates exist but were not traced to a primary source, so they are excluded.
- [L1] Ironwood (Apr 2025): pods of 9,216 liquid-cooled chips span "nearly 10 MW" [A48]. Computed: 10 MW / 9,216 = 1.09 kW per chip, all-in. Google states twice the perf/W of Trillium; this is a vendor claim [A48].

### AWS Trainium

- [L0] Trainium (1): 32 GB HBM [A51]. Node and power are not established.
- [L0] Trainium2: about 500 W, an analyst estimate [A49]; two compute chiplets and four HBM stacks, 96 GiB, run at HBM3 speed [A49]; 64 chips per UltraServer [A50]. Node is TSMC 5 nm by one secondary source and "not published" by another.
- [L1] AWS stated that Trainium2 does not need liquid cooling and that Trainium3 would [A53]. This is reported speech, not a specification.
- [L0] Trainium3: 3 nm, 144 GB HBM3e [A52]. Power is not established: secondary sources give about 750 W and about 1,000 W; AWS has not confirmed either.
- [L0] No Trainium die area is public, so no flux is computed.

### Intel Gaudi

- [L0] Gaudi (2019, year assumed): TSMC 16 nm [A54]; 32 GB [A55]; 350 W in one press table [A54], 400 W in Intel's conference slides [A55].
- [L0] Gaudi 2: TSMC 7 nm, 96 GB HBM, 600 W [A54][A55].
- [L0] Gaudi 3 (Apr 2024): TSMC 5 nm, 128 GB HBM2e [A54][A56]. OAM: 900 W air, 1,200 W liquid in Intel's conference slides [A55]; the white paper gives "up to 900 W" with passive and liquid cooling [A56]. PCIe card: 600 W [A57].
- [L0] No Gaudi die area was found, so no flux is computed.

### Cerebras WSE-3

- [L0] WSE-3 (13 Mar 2024): 46,225 mm2 on TSMC 5 nm, about 4 trillion transistors, 900,000 cores, 44 GB on-chip SRAM and no HBM [A58].
- [L0] Power is a press figure: about 15 kW at the wafer and about 23 kW per CS-3 system [A59]. Cerebras states the CS-3 draws the same power as its predecessor [A58]. Computed wafer flux: 15,000 / 462.25 = 32.4 W/cm2.
- [L1] The CS-3 has built-in liquid cooling [A60]. Whether the coolant is water is not established.

## Computed heat-flux summary

| Part | Year | Power, W | Compute area, mm2 | Average flux, W/cm2 (computed) | Cooling shipped | Sources |
|---|---|---|---|---|---|---|
| V100 SXM2 | 2017 | 300 | 815 | 36.8 | air | A1, A2 |
| A100 SXM4 | 2020 | 400 | 826 | 48.4 | air | A3 |
| H100 SXM5 | 2022 (assumed) | 700 | 814 | 86.0 | air or liquid | A6 |
| B200 HGX air | 2024 | 1,000 | 1,600-1,716 | 58.3-62.5 | air | A12, A15, A61 |
| B200 in GB200 | 2024 | 1,200 | 1,600-1,716 | 69.9-75.0 | liquid | A11, A15, A61 |
| B300 / GB300 | 2025 | 1,400 (press) | 1,600-1,716 | 81.6-87.5 | liquid | A14, A17 |
| Rubin | 2026 | 1,800-2,300 (press) | 1,600-1,716 (assumed) | 104.9-143.8 | liquid | A19, A22 |
| MI100 | 2020 (assumed) | 300 | 750 | 40.0 | air | A26, A27 |
| MI250X | 2021 (assumed) | 560 | 1,580 | 35.4 | air or liquid | A27, A28 |
| MI300X | 2023 (assumed) | 750 | package 5,530 | 13.6 (package) | air | A29, A31 |
| TPU v2 | 2017 (assumed) | 280 | < 625 | > 44.8 | air | A41, A46 |
| TPU v3 | 2018 | 450 | < 700 | > 64.3 | liquid | A41, A44 |
| TPU v4 (typical) | 2021 (assumed) | 200 typical | < 600 | > 33.3 | liquid | A43, A44 |
| WSE-3 | 2024 | 15,000 (press) | 46,225 | 32.4 | liquid | A58, A59 |

Table 1. Average heat flux on compute silicon, computed as power / area. The full 30-row table, with HBM and node fields, is in the records file.

## Engineering view

- [L0] Average flux on a single reticle-class die rose from about 37 W/cm2 to 86 W/cm2 between V100 and H100. That is a factor of 2.3 (computed: 86.0 / 36.8).
- [L0] Blackwell lowered the average die flux at 1,000 W against H100 (58 to 63 against 86 W/cm2, computed). It did so by doubling silicon area. Flux returned to the H100 level only at 1,400 W (B300).
- [L0] If the Rubin press figures hold, Rubin is the first part above 100 W/cm2 averaged over two reticle-class dies. That value depends on an assumed area.
- [L0] HBM capacity grew faster than power: 16 GB (V100) to 288 GB (B300, MI355X, Rubin), a factor of 18 (computed: 288 / 16). HBM stacks add heat at the package edge and limit the cold-plate footprint; the HBM share of package power is not established in this pass.
- [L1] Cooling mode follows power, not flux. Air chassis carry parts up to about 1,000 W [A12][A36]. Parts at 1,200 W and above ship with liquid as the primary mode [A11][A17][A37]. One exception: an air option for the 1,400 W MI355X exists at half the GPUs per rack of the liquid version [A37]. AWS describes the same threshold in reported speech [A53].
- [L1] Rack-level all-in power per GPU slot (computed) rose from 1.67 kW (GB200 NVL72, 120 kW / 72) to 1.89 kW (GB300 NVL72) to 2.60-3.15 kW (Vera Rubin NVL72). Kyber gives 4.17 kW per package slot. These figures include CPU, switch and conversion losses.
- [L0] Packaging, not cooling, appears to set the near-term limit on die count: the reported Rubin Ultra change cites warpage of a four-die package [A24].
- CFD cross-reference: HT-03 (micro-channel unit cell, 100 and 200 W/cm2) brackets the 2026 average die flux of 105 to 144 W/cm2 (computed). HT-05 models a 700 W cold plate; this equals H100 and H200 power and is half or less of 2025-2026 parts. HT-06 (production-pitch cold plate, not run) is the case where 1,400 W to 2,300 W packages and a manifold belong. All three are in `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`.
- The HT-05 inputs should be extended with a 1,400 W and a 2,300 W load over a two-die footprint of 1,600 to 1,716 mm2. This is a recommendation; the case matrix is not changed by this work package.

## Economic view

- [L1] Liquid cooling is no longer an option at the top of the range. Every rack-scale system found for 2025-2027 is liquid-cooled [A17][A22][A23][A40]. Facility cost for liquid loops therefore follows accelerator choice; the cost figures belong to AIC-04 and AIC-12.
- [L1] Air-cooled variants still exist at lower power (HGX B200 at 1,000 W [A12]; MI350X at 1,000 W [A36]; MI355X air racks at 64 GPUs [A37]). They trade lower compute density per rack for no facility water. Air racks hold half as many MI355X GPUs as liquid racks [A37].
- [L1] Rack power grew from about 60 kW of headroom for a DGX B200 [A13] to about 120 kW, 136 kW, 187-227 kW and about 600 kW [A18][A16][A22][A23]. Each step changes the power and cooling plant per rack; AIC-04 and AIC-05 hold the plant economics.
- [L0] Prices are not given. Vendor price lists are not public; analyst prices are excluded from this note.
- [L0] Vendors increase memory per package faster than power (factor 18 against a factor of 4.7 from 300 W to 1,400 W, computed). The economic value per watt is therefore shifting toward memory capacity and bandwidth; this is an inference, not a sourced finding.

## Projection to 2028 and its basis

- Basis: NVIDIA roadmap statements for Rubin Ultra in 2H 2027 [A23], press reports of a slip to 2028 and of a two-die design [A24][A25], and AMD's MI450 schedule for 2026 [A39][A40]. No shipped product after Rubin is in the data.
- Per-package power: the trend from 700 W (2022) to 1,800 W (2026, press) is a computed compound growth of 27 % a year. Carried two more years, it gives about 2,900 W in 2028 (computed: 1,800 x 1.27^2). The upper bound from the Kyber rack is 4.17 kW per package slot, all-in [A23]. A 2028 package range of 2,300 W to about 4,000 W is a projection on this basis, not a sourced value.
- Average die flux: if Rubin Ultra keeps two reticle-class dies [A24][A25] at 2,300 W to 2,900 W, the computed flux is 134 to 181 W/cm2 (2,300 / 17.16 and 2,900 / 16.00). If four dies return, flux stays near Rubin values. The die count is the main uncertainty.
- High-NA EUV halves the exposure field to 26 mm x 16.5 mm [A61][A62]. A move to it would raise die count per package for the same silicon area. The timing for AI accelerators is not established.

## Open questions

- Per-chip TDP for TPU v5p, v6e and v7 is not published by Google in the sources found. A Google paper or Hot Chips deck is needed.
- Die areas for B200, Rubin, MI325X onward, Trainium and Gaudi are not disclosed. Teardown reports (TechInsights) would settle them; they sit behind registration.
- NVIDIA's own per-GPU power for B300 and Rubin is not found. A datasheet or an OEM thermal design guide would settle it.
- Rubin Ultra die count and package power are not established.
- 2012-2016 parts (K20, K80, P100) are outside this pass. They would extend the trend line back to the start date named in the programme.
- Hot-spot flux and HBM share of package power are not established. AIC-02 and AIC-03 are the right places.

## Continual improvement

- Check next: fetch each source page and promote the values that match to `status: read`. Start with the NVIDIA, AMD and Google pages, since most derived numbers rest on them.
- Check next: find a public die area for B200 or Rubin. One number replaces the 1,600-1,716 mm2 band and the assumption for Rubin.
- Check next: find a vendor TDP for Ironwood and Trainium3. Both would add points to the 2025 cohort.
- What would change the conclusions: a vendor Rubin TDP below 1,800 W would lower the 2026 flux below 105 W/cm2. A confirmed four-die Rubin Ultra would hold average die flux near 2026 values through 2028, while package power keeps rising.
- What would change the conclusions: published hot-spot data would shift the cooling question from average flux to local flux, which can be several times higher.
- The digest pass named in the programme should check that the same part has the same power in AIC-02, AIC-03, AIC-04 and AIC-12.

## Sources

The full list, with URLs, is in `aic-01-accelerator-power-heat-flux.sources.yaml` (A1 to A62). All entries are `located_not_read`: the values come from search-engine summaries, because the session network policy blocked direct page fetches.
