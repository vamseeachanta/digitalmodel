# AIC-01 Accelerator power and heat-flux progression, 2012-2028

Issue: #5855, work package AIC-01. Levels: L0 chip and package, L1 server and tray.
Records: `aic-01-accelerator-power-heat-flux.records.yaml`. Sources: `aic-01-accelerator-power-heat-flux.sources.yaml`.

## Executive summary

Per-package rated power of the leading NVIDIA data-centre accelerator rose from 235 W in 2012 (Tesla K20X) [A76] and 300 W in 2016-2017 (P100, V100) [A75][A1] to 1,400 W in 2025. The 2025 value is a vendor rating for the AMD MI355X [A35][A87] and the configurable maximum for the B300 in GB300 NVL72 [A80][A14][A16]; the same B300 in an 8-GPU HGX B300 board is rated 1,100 W [A81][A82]. NVIDIA first announced the 2026 Rubin at 1,800 W; a press report says the rating is now 2,300 W [A19]. The rise from 235 W to 2,300 W is a computed compound growth of 18 % a year over 14 years (computed: (2,300 / 235)^(1/14) - 1 = 17.7 %). Rated power divided by compute-die area, a comparison value and not die heat dissipation, stayed between 37 and 49 W/cm2 from K20X to A100 (2012-2020), reached 86.0 W/cm2 with H100 (2022), and reaches about 105 to 144 W/cm2 for Rubin on an assumed die area. From K20X to Rubin, compute area grew 2.9 to 3.1 times and power per area 2.5 to 3.4 times (computed); the two contributed comparable shares, and which is larger depends on the Rubin endpoint taken. Air cooling carried parts up to about 1,000 W per GPU (air-cooled HGX B200; MI350X) [A11][A87] and the 1,100 W HGX B300 in 8U air-cooled systems [A82]. Parts at 1,200 W and above ship liquid-first, and every 72-GPU-class rack found for 2025-2026 (GB300 NVL72, Vera Rubin NVL72, Helios) uses liquid for the accelerators, as does the planned 2027 Kyber rack of 144 packages [A63]; air-cooled 8-GPU systems and MI350X racks of up to 64 GPUs remain [A65]. The projection to 2028 rests on roadmaps and press reports, not on shipped products. The four-die Rubin Ultra is reported dropped for a two-die design [A24][A25], and its per-package power is not established. Of 90 sources, 83 were read on the page; the 7 that could not be read are replaced where possible, and the values resting only on them are marked unverified.

## Scope and method

- The work package names V100 to Rubin Ultra, MI100 to MI450, TPU v2 to v7, Trainium 1 to 3, Gaudi and WSE-3, over 2012-2028. This note adds K20X (2012), K80 (2014), TPU v1 (2015) and P100 (2016) to cover the start of the period.
- Power is the vendor TDP, TBP or board power where published. These are ratings of the whole module or board, not the heat dissipated in the compute dies. Where only a press figure exists, the note says so. A typical (mean) power is labelled typical.
- Area is the compute-die (logic) area. HBM stacks and interposer are excluded. Package area is used once (MI300X) and is labelled.
- The ratio computed here is rated power / compute-die area, in W/cm2. It is a comparison value between parts, not the average heat flux through the compute dies: the share of the rating dissipated in HBM, I/O dies and board components is not established. For H100, assigning all 700 W to 814 mm2 gives 86.0 W/cm2; if 100 W went elsewhere the die value would be 600 / 8.14 = 73.7 W/cm2 (computed, illustrative). A CFD case that applies the full rating to the compute dies makes that assignment as an assumption. Hot-spot flux is higher again and is not established here; it belongs to AIC-02 and AIC-03.
- Reticle-class die area: the standard exposure field is 26 mm x 33 mm = 858 mm2 (computed) [A67]. NVIDIA describes the B200 dies as reticle-limited and gives no area [A11][A71]. A value of "over 800 mm2 each" rests on an unread source [A15] and is unverified. Two-die parts therefore use an area band of 1,600 to 1,716 mm2 (computed: 2 x 800 and 2 x 858).
- Every value cites a source id. Computed values say "computed" and show their inputs.
- Source status: every source was fetched on 22 Dec 2026, except A89 and A90, fetched on 23 Dec 2026. A source is `read` only when the cited value was found on the page.

## Findings

### NVIDIA

- [L0] K20X (2012): 235 W board power, 6 GB GDDR5 (no HBM), passive server module [A76]; GK110 die 551 mm2 on 28 nm [A74]. Computed rated power per area: 235 / 5.51 = 42.6 W/cm2.
- [L0] K80 (2014): two GK210 GPUs, 300 W maximum board power, 24 GB GDDR5 (no HBM), passive heat sink only [A77]. The GK210 die area is not in the sources read, so no ratio is computed.
- [L0] P100 (2016): 300 W, 16 GB CoWoS HBM2 [A75]; GP100 die 610 mm2 on 16 nm FinFET, four HBM2 stacks [A74]. Computed rated power per area: 300 / 6.10 = 49.2 W/cm2.
- [L0] V100 SXM2 (launched 10 May 2017 [A78]): 300 W SXM2, 250 W PCIe, 16 GB or 32 GB HBM2 (datasheet dated Mar 2018 [A1]); die 815 mm2 on TSMC 12 nm FFN, 21.1 billion transistors [A79][A2]. Computed rated power per area: 300 / 8.15 = 36.8 W/cm2. V100 has a lower ratio than P100 because the die grew by a third at the same rating (computed: 815 / 610 = 1.34).
- [L0] A100 SXM4 (2020): 400 W TDP, 40 GB HBM2 or 80 GB HBM2e [A5]; die 826 mm2 on TSMC N7, five of six HBM2 sites active [A3]. Computed rated power per area: 400 / 8.26 = 48.4 W/cm2.
- [L0] H100 SXM5 (announced 22 Mar 2022 for availability later in 2022 [A70]): 700 W; die 814 mm2 on TSMC 4N; 80 GB HBM3 on five stacks [A72]. Computed rated power per area: 700 / 8.14 = 86.0 W/cm2.
- [L0] H200 (announced 13 Nov 2023, shipping from Q2 2024 [A69]): 141 GB HBM3e, "up to 700 W (configurable)" [A7]; the same GH100 die with 144 GB physical HBM3e [A8]. Computed rated power per area: 86.0 W/cm2, the same as H100. The memory grew and the 700 W limit did not change; equal limits do not establish equal die power, because the HBM share of each rating is not established.
- [L0] B200 (announced 18 Mar 2024): two reticle-limited dies, 208 billion transistors, TSMC 4NP [A71]; 192 GB HBM3e on eight 24 GB stacks [A9]. HGX B200 exposes 180 GB [A21][A22]. Die area is not disclosed.
- [L1] B200 power depends on the cooling. NVIDIA states Blackwell runs from 700 W to 1,200 W by SKU and cooling. Air-cooled HGX and DGX B200 run at about 1 kW per GPU; 1,200 W needs liquid cooling [A11]. OEMs sell air-cooled 8U and 10U HGX B200 systems [A12]. A DGX B200 draws 14.3 kW maximum [A85], and four of them need about 60 kW per rack (computed: 4 x 14.3 = 57.2 kW) [A11][A13]. The GB200 NVL72 rack needs about 120 kW and is liquid-cooled [A18].
- [L0] B200 computed rated power per area: 1,000 W gives 58.3 to 62.5 W/cm2; 1,200 W gives 69.9 to 75.0 W/cm2 (area band 1,600 to 1,716 mm2).
- [L0] B300 (Blackwell Ultra, 2025): 288 GB HBM3e installed on eight 36 GB stacks [A9], 12-high [A14]; two reticle-sized dies, 208 billion transistors, TSMC 4NP [A10]. The rating depends on the platform. The vendor datasheet lists configurable maxima of 1,100 W for HGX B300 and 1,400 W for GB300 NVL72, with 270 GB and 279 GB exposed per GPU [A80]; the datasheet asked for a password on 22 Dec 2026, so these values are as reported by the second reader. An OEM confirms 1,100 W TDP and 270 GB per GPU for HGX B300 [A81][A82]. For GB300, a press report gives a 1,400 W TDP [A14], and an operator gives "~1.2 kW to ~1.4 kW" per GPU from GB200 to GB300 [A16].
- [L0] HGX B300 at 1,100 W: computed rated power per area 64.1 to 68.8 W/cm2 (1,100 / 17.16 and 1,100 / 16.00). Supermicro sells it in 8U air-cooled and 2-OU and 4U direct-liquid-cooled systems [A81][A82].
- [L0] B300 in GB300 NVL72 at 1,400 W: computed rated power per area 81.6 to 87.5 W/cm2 (1,400 / 17.16 and 1,400 / 16.00).
- [L1] GB300 NVL72 is fully liquid-cooled [A17]. One operator gives up to about 136 kW of IT load per rack [A16]. Computed: 136 kW / 72 GPUs = 1.89 kW per GPU slot, all-in (CPU, switch and losses included).
- [L0] Rubin (2026): TSMC 3 nm, dual die, 336 billion transistors [A20][A21]; 288 GB HBM4 in 12-high stacks [A21]. Power is a press claim: NVIDIA first announced 1,800 W, and an analyst note says the rating is now locked in at 2,300 W [A19]. No NVIDIA datasheet was found. Die area is assumed to be the same two-reticle band as Blackwell. Computed rated power per area: 104.9 to 143.8 W/cm2 (1,800 / 17.16 and 2,300 / 16.00, assumed area).
- [L1] Vera Rubin NVL72 rack: 187 kW (Max-Q) to 227 kW (Max-P), all liquid-cooled at a 45 C inlet, from one secondary report [A22]. Computed: 2.60 to 3.15 kW per GPU slot, all-in.
- [L0] Rubin Ultra (announced for late 2027 [A63]): four GPU dies, 16 HBM4e stacks and 1 TB per package as announced [A63] (reported unit kept; 1 TB is not taken as 1,024 GB). A 2026 report says the four-die design was dropped for two dies over manufacturability, with eight HBM4E stacks [A24]. A foundry report says a four-die package would be about 7.5 to 8 times the reticle limit, and that planning stays on two dies on TSMC N3P with CoWoS-L [A25]. NVIDIA has not confirmed either report. Per-package power is not established.
- [L1] Rubin Ultra Kyber rack: about 600 kW for 576 GPU dies [A63], that is 144 four-die packages (computed: 576 / 4). Computed: 600 / 144 = 4.17 kW per package slot, all-in. This is an upper bound on average package power, not a TDP.

### AMD

- [L0] MI100 (launched 16 Nov 2020): 300 W peak TDP, 32 GB HBM2 [A26]; one die of 750 mm2 on TSMC N7 [A27]. Computed rated power per area: 300 / 7.50 = 40.0 W/cm2.
- [L0] MI250X (MI250 series released 8 Nov 2021 [A27]): 500 W typical, 560 W peak, 128 GB HBM2e; the product page's cooling field reads "Passive OAM" [A28], and the datasheet lists passive and liquid cooling at 500 W and 560 W [A83]. Passive OAM describes the module, not the system: Frontier carries four MI250X per node and is liquid-cooled [A84]. Two dies, 1,540 mm2 in total, on TSMC N6, an encyclopaedia value (secondary) [A27]. Computed rated power per area at 560 W: 560 / 15.40 = 36.4 W/cm2.
- [L0] MI300X (commercial version announced Q4 2023 [A29]): 750 W TDP and eight 24 GB HBM stacks [A29]; 192 GiB [A30]. Eight compute dies stacked on four I/O dies; the compute is on TSMC N5 [A29][A32]. Per-die areas sit behind a registration wall. The package is 76.8 mm x 72.0 mm x 4.9 mm [A31]. Computed package-level rated power per area: 750 / 55.296 = 13.5634, shown 13.6 W/cm2 (package: 76.8 x 72.0 = 5,529.6 mm2). This value is not comparable with the die-level values.
- [L0] MI325X (launched 10 Oct 2024): 1,000 W peak board power, 256 GB HBM3E, passive OAM module [A33][A34]. System cooling is not established; air is an inference from the passive module.
- [L0] MI350X and MI355X (launched 12 Jun 2025): 1,000 W and 1,400 W board power, 288 GB HBM3E, TSMC 3 nm and 6 nm [A35][A36][A37]. Eight compute dies (N3P) stacked four each on two I/O dies (N6) [A38][A64][A87].
- [L1] Cooling: AMD's architecture documentation gives the MI350X as 1,000 W air-cooled and the MI355X as 1,400 W direct liquid-cooled, both OAM [A87]. The MI350X page lists passive OAM [A36]; the MI355X page lists passive and active cooling [A35]. At 1.4 kW the MI355X needs liquid cooling to reach full performance [A64]. Liquid MI355X racks hold up to 128 GPUs; air-cooled MI350X racks hold up to 64 [A38][A65].
- [L0] MI450 / MI455X (launched 23 Jul 2026 per secondary sources): 432 GB HBM4 on 12 stacks [A39][A65]; compute dies on TSMC N2P [A39]; 72 GPUs per Helios rack. The MI455X module is direct liquid cooled only; a Schneider Electric and AMD reference design pairs the liquid loop with rear-door heat exchangers and fan walls for the air-side heat [A40]. Board power is not published [A39][A40]. A press report puts the MI455X at about 1,700 W, a projection [A19]. StorageReview reports 225 to 245 kW per Helios rack, depending on workload [A90][A40]; computed: 225 / 72 = 3.1 and 245 / 72 = 3.4 kW per GPU slot, all-in. The reference design is a separate figure, for AI racks of up to 246 kW [A40].
- [L0] Die areas for MI325X onward are not established, so no die-level ratio is computed.

### Google TPU

- [L0] TPU v1 (2015 [A42]): 75 W TDP, die under 330 mm2, 28 nm [A41]. Computed rated power per area: more than 75 / 3.30 = 22.7 W/cm2 (a strict lower bound, because the area is a strict upper bound; displayed values for bounds are rounded down).
- [L0] TPU v2 (2017 [A42]): 280 W TDP, die under 625 mm2, 16 nm [A41]. Air-cooled [A46]. Computed rated power per area: more than 280 / 6.25 = 44.8 W/cm2.
- [L0] TPU v3 (production 2018 [A43]): 450 W TDP, die under 700 mm2, 16 nm [A41]. Google announced liquid cooling for TPU v3 in 2018; the liquid-cooled TPU v3 TDP is 1.6 times that of the air-cooled v2 [A46]. Computed rated power per area: 450 / 7.00 = 64.2857... W/cm2 at 700 mm2, so more than that on the smaller die; shown as > 64.2.
- [L0] TPU v4i (inference, 2020 [A42]): 175 W TDP, die under 400 mm2, 7 nm [A41]. Computed rated power per area: more than 175 / 4.00 = 43.75 W/cm2 (shown as > 43.7).
- [L0] TPU v4 (training, production 2020 [A43][A44]): die under 600 mm2, 7 nm [A43]. Typical chip power is about 200 W; the TDP is set higher to avoid throttling [A45]. Measured ASIC plus HBM power is 170 W mean and 192 W maximum, and the paper lists the TDP as N.A. [A43]. Liquid-cooled [A45][A46]. Computed typical power per area: more than 200 / 6.00 = 33.3 W/cm2.
- [L0] TPU v5p, v6e and v7 (Ironwood): 95 GiB (of 96 physical), 32 GiB and 192 GiB HBM per chip [A47]. The unit is GiB as reported (192 GiB = 206.2 GB, computed: 192 x 2^30 / 10^9). Per-chip TDP is not published by Google in the sources read.
- [L1] Ironwood (Apr 2025): pods of 9,216 liquid-cooled chips span "nearly 10 MW" [A48]. Computed: 10 MW / 9,216 = 1.09 kW per chip, all-in. Google states twice the perf/W of Trillium; this is a vendor claim [A48].

### AWS Trainium

- [L0] Trainium (1): 32 GB HBM [A51]. Node and power are not established.
- [L0] Trainium2: about 500 W, an analyst estimate [A49]; two compute chiplets and four HBM3e stacks, 96 GB, run at HBM3 speed [A49]; 64 chips per UltraServer [A50]. The node is not established in the sources read.
- [L1] AWS stated that Trainium2 does not need liquid cooling, that the next generation would, and that chips above 1,000 W need liquid [A53]. This is reported speech, not a specification.
- [L0] Trainium3: two compute chiplets on a 3 nm-class process (press), 144 GB HBM3E on four stacks [A52]. Power is not established; the press table lists its TDP as unknown [A52].
- [L0] No Trainium die area is public, so no ratio is computed.

### Intel Gaudi

- [L0] Gaudi (first generation): 16 nm, 32 GB, 400 W OAM TDP in Intel's conference slides [A55]. A 350 W press figure rests on an unread source [A54] and is unverified. The launch year is not established in the sources read.
- [L0] Gaudi 2: 7 nm, 96 GB HBM, 600 W OAM [A55][A56].
- [L0] Gaudi 3 (introduced 9 Apr 2024 [A73][A86]): TSMC 5 nm, 128 GB HBM2e on eight stacks [A56]. OAM: 900 W air, 1,200 W liquid in Intel's conference slides [A55]; the white paper gives up to 900 W with passive or liquid cooling [A56]. PCIe card: 600 W [A57].
- [L0] No Gaudi die area was found, so no ratio is computed.

### Cerebras WSE-3

- [L0] WSE-3 (13 Mar 2024): TSMC 5 nm, 4 trillion transistors, 900,000 cores, 44 GB on-chip SRAM and no HBM [A58]; 46,225 mm2 [A66].
- [L0] Power is a press figure: 15 kW TDP at the wafer and 23 kW per CS-3 system [A59]. Cerebras states the CS-3 stays within its predecessor's power envelope [A58]. Computed wafer rated power per area: 15,000 / 462.25 = 32.4 W/cm2.
- [L0] WSE-3T (CS-4, 2026): the same 46,225 mm2 wafer [A66]. A CS-4 system holds three WSE-3 Turbos, each in a Wafer-Scale Backpack with its power conversion, direct liquid cooling and I/O; Cerebras states twice the power to the chip and gives no power figure [A89]. The press estimates 33 kW at the wafer, about 46 kW per backpack, and 120 to 140 kW for a full system [A59]; the article does not show how 33 kW was derived. Computed check: three backpacks give 3 x 46 = 138 kW, inside that range; the wafers alone give 3 x 33 = 99 kW. Computed on the wafer estimate: 33,000 / 462.25 = 71.4 W/cm2.
- [L1] The CS-3 has built-in liquid cooling [A60]. Whether the coolant is water is not established.

## Computed rated power per compute area

| Part | Year | Rated power, W | Compute area, mm2 | Rated power / compute area, W/cm2 (computed) | Cooling, module / system | Sources |
|---|---|---|---|---|---|---|
| K20X | 2012 | 235 | 551 | 42.6 | passive / air (inferred) | A74, A76 |
| TPU v1 | 2015 | 75 | < 330 | > 22.7 | not established | A41, A42 |
| P100 SXM2 | 2016 | 300 | 610 | 49.2 | passive / air (assumed) | A74, A75 |
| V100 SXM2 | 2017 | 300 | 815 | 36.8 | passive / air (assumed) | A1, A78, A79 |
| A100 SXM4 | 2020 | 400 | 826 | 48.4 | air (assumed) | A3, A5 |
| H100 SXM5 | 2022 | 700 | 814 | 86.0 | air or liquid | A70, A72 |
| B200 HGX air | 2024 | 1,000 | 1,600-1,716 | 58.3-62.5 | air / air | A11, A67, A71, A85 |
| B200 in GB200 | 2024 | 1,200 | 1,600-1,716 | 69.9-75.0 | liquid / liquid | A11, A67, A71 |
| B300 in HGX B300 | 2025 | 1,100 (OEM; vendor as reported) | 1,600-1,716 | 64.1-68.8 | air or liquid by system | A80, A81, A82 |
| B300 in GB300 NVL72 | 2025 | 1,400 (vendor as reported; press, operator) | 1,600-1,716 | 81.6-87.5 | liquid / liquid | A14, A16, A17, A80 |
| Rubin | 2026 | 1,800-2,300 (press) | 1,600-1,716 (assumed) | 104.9-143.8 | liquid / liquid | A19, A22 |
| MI100 | 2020 | 300 | 750 | 40.0 | PCIe card / air (assumed) | A26, A27 |
| MI250X | 2021 | 560 | 1,540 | 36.4 | passive or liquid OAM / liquid in Frontier | A27, A28, A83, A84 |
| MI300X | 2023 | 750 | package 5,530 | 13.6 (package) | not established | A29, A31 |
| TPU v2 | 2017 | 280 | < 625 | > 44.8 | air | A41, A46 |
| TPU v3 | 2018 | 450 | < 700 | > 64.2 | liquid | A41, A46 |
| TPU v4i | 2020 | 175 | < 400 | > 43.7 | not established / air (assumed) | A41, A42 |
| TPU v4 (typical) | 2020 | 200 typical | < 600 | > 33.3 | liquid | A43, A45 |
| WSE-3 | 2024 | 15,000 (press) | 46,225 | 32.4 | liquid | A59, A66 |
| WSE-3T | 2026 | 33,000 (press estimate) | 46,225 | 71.4 | liquid / liquid | A59, A66, A89 |

Table 1. Rated power divided by compute-die area, a comparison value and not die heat dissipation. Bounds (">") are strict and rounded down. The full 36-row table, with memory (unit as reported) and node fields, is in the records file.

## Engineering view

- [L0] Rated power per compute area on a single large die stayed between about 37 and 49 W/cm2 from K20X (2012) to A100 (2020), then rose to 86 W/cm2 with H100 (computed, Table 1). The H100 step is a factor of 1.8 over A100 (computed: 86.0 / 48.4 = 1.78).
- [L0] Blackwell lowered the ratio at 1,000 W against H100 (58 to 63 against 86 W/cm2, computed) by doubling silicon area. HGX B300 at 1,100 W stays below H100 (64.1 to 68.8 W/cm2); the ratio returns to the H100 level only for the B300 in GB300 NVL72 at 1,400 W (81.6 to 87.5 W/cm2).
- [L0] Growth attribution, K20X to Rubin, compute area only (HBM excluded): to 2,300 W, power grows 2,300 / 235 = 9.79 times; compute area grows 1,600 / 551 to 1,716 / 551 = 2.90 to 3.11 times; power per area grows the remaining 3.14 to 3.37 times, larger than area throughout. To 1,800 W, power per area grows 2.46 to 2.64 times, less than area. Area and power per area therefore contribute comparable shares (area is 47 % to 56 % of the logarithmic growth, computed), and neither dominates on both endpoints.
- [L0] If the Rubin press figures hold, Rubin is the first part above 100 W/cm2 of rated power per area over two reticle-class dies. That value depends on an assumed area and on assigning the whole rating to the compute dies.
- [L0] HBM capacity grew faster than power: 16 GB (P100, V100) to 288 GB installed (B300, MI355X, Rubin), a factor of 18 (computed: 288 / 16). The B300 exposes 270 GB per GPU in HGX B300 and 279 GB in GB300 NVL72 [A80][A82]. HBM stacks add heat at the package edge and limit the cold-plate footprint; the HBM share of package power is not established in this pass.
- [L1] Module cooling and system cooling are separate fields. A passive module (OAM or SXM heat sink) is cooled by whatever the system provides: the passive-OAM MI250X [A28] runs in liquid-cooled Frontier [A84]. With that distinction, accelerator cooling follows rated power: air carries parts up to about 1,000 W [A11][A87] and the 1,100 W HGX B300 in 8U air systems [A82]; parts at 1,200 W and above ship with liquid as the primary mode [A11][A17][A64][A87]. AWS gives the same 1,000 W threshold in reported speech [A53]. The 1,400 W MI355X page still lists passive cooling [A35]; the air-cooled rack product in the series is the 1,000 W MI350X at up to 64 GPUs [A38][A65].
- [L1] Rack-level all-in power per GPU slot (computed) rose from 1.67 kW (GB200 NVL72, 120 kW / 72) to 1.89 kW (GB300 NVL72, 136 / 72) to 2.60-3.15 kW (Vera Rubin NVL72) and 3.1-3.4 kW (AMD Helios). These are system averages. Kyber gives 4.17 kW per package slot. These figures include CPU, switch and conversion losses.
- [L0] Packaging, not cooling, appears to set the near-term limit on die count: the reported Rubin Ultra change cites manufacturability [A24] and a package of 7.5 to 8 reticles [A25].
- [L0] Wafer-scale parts show the same pattern as GPUs. WSE-3 at 32.4 W/cm2 (computed) sits below the GPU range; the press estimate for WSE-3T would put it at 71.4 W/cm2, inside the B200 liquid range of 69.9 to 75.0 W/cm2.
- CFD cross-reference: HT-03 (micro-channel unit cell, 100 and 200 W/cm2) brackets the 2026 Rubin ratio of 105 to 144 W/cm2 (computed); applying that ratio as die heat flux assumes the whole rating is dissipated in the compute dies. HT-03 missed its limits, HT-05 has a coarse 700 W run and HT-06 is unrun, so no validation is implied. HT-05 models a 700 W cold plate; this equals the H100 and H200 rating and is half or less of parts rated 1,400 W and above (700 / 1,400 = 50 %, 700 / 2,300 = 30 %, computed). It is 70 % of the 1,000 W MI350X (computed: 700 / 1,000). HT-06 (production-pitch cold plate, not run) is the case where 1,400 W to 2,300 W packages and a manifold belong. All three are in `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`.
- The HT-05 inputs should be extended with a 1,400 W and a 2,300 W load over a two-die footprint of 1,600 to 1,716 mm2, with the share of the rating assigned to the dies stated as an assumption. This is a recommendation; the case matrix is not changed by this work package.

## Economic view

- [L1] Liquid cooling is no longer an option at the top of the range. Every 72-GPU-class rack found for 2025-2026 (GB300 NVL72, Vera Rubin NVL72, Helios) uses liquid for the accelerators [A17][A22][A40], and so does the planned 2027 Kyber rack of 144 four-die packages [A63]; the Helios hall still removes part of the heat by air [A40]. Air-cooled racks of up to 64 MI350X remain in the same period [A65]. Facility cost for liquid loops therefore follows accelerator choice; the cost figures belong to AIC-04 and AIC-12.
- [L1] Air-cooled variants still exist at lower power (HGX B200 at about 1 kW [A11][A12]; HGX B300 at 1,100 W in 8U systems [A82]; MI350X at 1,000 W [A36][A87]). They trade lower compute density per rack for no facility water. Air-cooled MI350X racks hold up to 64 GPUs; liquid MI355X racks hold up to 128 [A38][A65].
- [L1] Rack power grew from about 60 kW for four DGX B200 systems [A13][A85] to about 120 kW, 136 kW, 187-227 kW, 225-245 kW and about 600 kW [A18][A16][A22][A90][A63]. Each step changes the power and cooling plant per rack; AIC-04 and AIC-05 hold the plant economics.
- [L0] Prices are not given. Vendor price lists are not public; analyst prices are excluded from this note.
- [L0] Vendors increase memory per package faster than power (factor 18 against a factor of 4.7 from 300 W to 1,400 W, computed: 1,400 / 300 = 4.67). The economic value per watt is therefore shifting toward memory capacity and bandwidth; this is an inference, not a sourced finding.

## Projection to 2028 and its basis

- Basis: NVIDIA's March 2025 roadmap for Rubin Ultra in late 2027 [A63], reports of a two-die design [A24][A25], and AMD's MI450 launch in 2026 [A39][A40]. A slip of Kyber to 2028 is reported in a source that could not be read; it is unverified. No shipped product after Rubin is in the data.
- Per-package power: the trend from 700 W (2022) to 1,800 W (2026, as first announced) is a computed compound growth of 26.6 % a year ((1,800 / 700)^(1/4) - 1). Carried two more years, it gives about 2,890 W in 2028 (computed at full precision: 1,800 x (1,800 / 700)^(1/2) = 2,886 W). On the reported 2,300 W rating the growth is 34.6 % a year and 2028 gives about 4,170 W (computed: 2,300 x (2,300 / 700)^(1/2) = 4,169 W). The Kyber rack gives 4.17 kW per package slot, all-in, a system average [A63]. A 2028 package range of 2,300 W to about 4,000 W is a judgment on this basis, not a sourced or computed value.
- Rated power per compute area: if Rubin Ultra keeps two reticle-class dies [A24][A25] at 2,300 W to 2,900 W, the computed ratio is 134.0 to 181.3 W/cm2 (2,300 / 17.16 and 2,900 / 16.00). If four dies of 800 to 858 mm2 return at the same power, it is 67.0 to 90.6 W/cm2 (2,300 / 34.32 and 2,900 / 32.00), wholly below Rubin's 104.9 to 143.8. The die count is the main uncertainty.
- High-NA EUV halves the exposure field to 26 mm x 16.5 mm = 429 mm2, against 26 mm x 33 mm = 858 mm2 (computed) [A67][A68]. A reticle-class die then needs stitching or a split into more dies per package for the same silicon area; more dies is one outcome, not a certainty. ASML supports larger masks that would restore the full field [A67]. The timing for AI accelerators is not established.

## Open questions

- Per-chip TDP for TPU v5p, v6e and v7 is not published by Google in the sources read. A Google paper or Hot Chips deck is needed.
- Die areas for B200, Rubin, MI325X onward, Trainium, Gaudi and GK210 are not disclosed in the sources read. Teardown reports (TechInsights) would settle them; they sit behind registration.
- NVIDIA's own per-GPU power for Rubin is not found. The B300 values (1,100 W HGX B300, 1,400 W GB300 NVL72) are in a password-protected datasheet [A80]; the 1,100 W value is confirmed by an OEM [A81][A82], the 1,400 W value only by press and an operator [A14][A16]. A datasheet or an OEM thermal design guide would settle it.
- Rubin Ultra die count and package power are not established.
- Hot-spot flux and the HBM and I/O share of the rated power are not established, so die heat flux is not established for any part. AIC-02 and AIC-03 are the right places.

## Continual improvement

- Check next: replace the seven unread sources. The B200 "over 800 mm2" die value and the 350 W first-generation Gaudi figure have no readable source yet; the four AnandTech pages are retired and the DatacenterDynamics page refuses automated fetches.
- Check next: find a public die area for B200 or Rubin. One number replaces the 1,600-1,716 mm2 band and the assumption for Rubin.
- Check next: find a vendor TDP for Ironwood, Trainium3 and MI455X. Each would add a vendor point to the 2025-2026 cohort.
- What would change the conclusions: a vendor Rubin rating below 1,680 W would bring the whole 2026 band below 105 W/cm2 (computed: 105 x 16.00 = 1,680 W); a rating just under 1,800 W does not (1,799 / 16.00 = 112.4 W/cm2). A confirmed four-die Rubin Ultra at 2,300 to 2,900 W would lower the ratio to 67.0 to 90.6 W/cm2, below 2026 values, while package power keeps rising.
- What would change the conclusions: published hot-spot data would shift the cooling question from average flux to local flux, which can be several times higher.
- The digest pass named in the programme should check that the same part has the same power in AIC-02, AIC-03, AIC-04 and AIC-12.

## Sources

The full list, with URLs and status, is in `aic-01-accelerator-power-heat-flux.sources.yaml` (A1 to A90). 83 sources carry `status: read`. Seven carry `located_not_read`: A4, A6, A15 and A54 (retired AnandTech articles), A23 (bot check), A61 (site down) and A80 (password-protected datasheet), as of 22 Dec 2026. The status flags are the author's; a second reader could not confirm some pages at their URLs, and readable alternatives for those values are A81 to A88.
