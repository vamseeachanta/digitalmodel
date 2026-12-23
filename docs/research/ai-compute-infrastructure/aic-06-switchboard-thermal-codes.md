# AIC-06 Switchboard and switchgear thermal design and codes

Issue #5855, work package AIC-06. Levels L3 (row and pod) and L4 (hall and building). Checked 22 Dec 2026.
Sources: `aic-06-switchboard-thermal-codes.sources.yaml`. Provision table: `aic-06-switchboard-thermal-codes.records.yaml`.

## Executive summary

Low-voltage switchboards in an AI data hall are thermally governed by temperature-rise limits, not by current density. The IEC and North American code families set similar limits on different bases.

- **IEC 61439-1/-2.** Temperature rise is verified by test, by derivation from a tested reference design, or by calculation [W1, W2]. Calculation is limited to 630 A for the single-compartment power-loss method and to 1600 A for the IEC TR 60890 method [W1, W2, W3, W5]. Above 1600 A, the 2021 edition of Part 2 allows test, or test combined with a reference design and calculation using measured losses [W2].
- **IEC limits.** The limits are rises above a 35 °C daily-average ambient: 70 K at terminals for external insulated conductors; 30 K or 40 K at accessible enclosures; and a 105 K ceiling for bare copper busbars [W1, W39].
- **North American limits.** Switchgear (IEEE C37.20.1 and C37.20.2) and switchboards (UL 891) work to a 40 °C ambient. Plated bus joints may reach 105 °C total, that is 65 K rise. Unplated joints are held to 70 °C total, that is 30 K rise [W8, W9, W11, W14]. UL 891 also permits sizing by density instead: 1000 A/in² for copper and 750 A/in² for aluminium [W14, W15].
- **What drives the design at AI loads.** Free-air ampacity tables overstate enclosed ratings. A 1/2 x 6 in copper bar carries 3650 A at 65 K in free air [W24], but only 2000 A at 59.7 K in a metal-clad enclosure [W10].
- **Losses.** At 60 Hz the skin effect raises the AC resistance of a thick bar by 1.36 to 1.72 times [W24]. Harmonics shorten the skin depth further. The skin depth of copper falls from 9.35 mm at 50 Hz to 4.18 mm at 250 Hz (computed).
- **Equipment class for AI halls.** 4000 to 6000 A main buses are beyond the 1600 A calculation limit, so they are rated by test [W2, W3].
- **Ambient, altitude and enclosure.** Ambient, altitude and IP rating each cut the rating by a few per cent to about 10 %. These factors are listed in the tables below.
- **Model choice.** A thermal-network model reproduces measured temperatures to within about 2 to 5 K in published work [W34, W35]. CFD adds the air-flow field but has few public validation data sets [W32, W33].
- **Arc flash.** IEEE 1584-2018 now covers 208 V to 15 kV, with five electrode configurations and an enclosure-size correction [W27, W28].

The rest of the note gives the provisions with clause numbers and sources, the engineering and economic views, a comparison of calculation, network and CFD methods, and open questions.

## 1. Findings: verification routes for IEC 61439

| ID | Route | Clause | Limit | Sources | Level | Status |
|---|---|---|---|---|---|---|
| P01 | Test, derivation, calculation | 10.10.2, 10.10.3, 10.10.4 | any rating by test | W1, W2, W5 | L4 | confirmed |
| P02 | Power-loss method, single compartment | 10.10.4.2 | InA ≤ 630 A, f ≤ 60 Hz | W1, W2, W3, W5 | L3 | confirmed |
| P03 | IEC TR 60890 calculation | 10.10.4.3 | InA ≤ 1600 A, f ≤ 60 Hz | W1, W2, W3, W5 | L3 | confirmed |
| P04 | Device loading in calculation routes | 10.10.4.2/.3 | Inc ≤ 80 % of In | W1, W2 | L3 | confirmed |
| P05 | Conductor size in calculation routes | 10.10.4.2/.3 | 125 % of circuit current | W1, W2 | L3 | confirmed |
| P06 | Natural ventilation openings | 10.10.4.3; TR 60890 Cl. 4 | outlet ≥ 1.1 × inlet | W1, W4 | L3 | confirmed |
| P07 | Horizontal partitions | 10.10.4.3; TR 60890 Cl. 4 | ≤ 3 partitions, ≥ 50 % open | W1, W2, W4 | L3 | confirmed |
| P08 | Above 1600 A | IEC 61439-2:2021 per BEAMA 6.9.4.1.3 | test, or test + reference + calculation | W2, W3 | L4 | confirmed |

Table 1. IEC 61439 temperature-rise verification routes. All clause numbers are from the 2011 edition of Part 1 as cited by the sources.

- **Test (10.10.2).** Each circuit type is tested alone at its rated current. The incomer is tested with outgoing groups loaded to the rated diversity factor. Stability is taken as a change of no more than 1 K/h [W1]. A 50 Hz test is valid at 60 Hz up to 800 A; above that, the current is reduced by 5 % unless the measured rises were at most 90 % of the limits [W1]. This is one source only, so the value is assumed.
- **Derivation (10.10.3).** A variant may take the tested rating when it has:
  - the same manufacturer and functional-unit group;
  - the same or larger dimensions;
  - the same or better cooling;
  - the same or less internal separation;
  - the same or lower power loss [W1].
- **Derivation by scaling.** A single-lamination bar may take 50 % of a tested double-lamination rating [W2]. Test results may be scaled to daily-average ambients from 20 °C to 50 °C [W2].
- **Power-loss method (10.10.4.2).** The total loss is compared with the dissipation capability of the enclosure. For a 55 °C device rating, the enclosure data are taken at a 20 K top-of-enclosure rise [W2].
- **IEC TR 60890 (10.10.4.3).** The method gives the air temperature rise at mid-height and at the top from:
  - the effective cooling surface Ae;
  - the enclosure constant k and the exponent x on the power loss;
  - the partition factor d;
  - the distribution factor c (5.3.2 to 5.3.5) [W4].

  The curve family changes at Ae = 1.25 m² [W1, W4]. Sections above 11.5 m² or about 1.5 m wide are split into fictitious sections [W4]; this is one source only, so it is assumed.
- **IEC TR 60890:2022 changes.**
  - AC up to 1600 A at 60 Hz, and DC up to 3200 A [W4]. This is assumed: the change list was read in one source only.
  - Daily-average ambient from 10 °C to 50 °C [W4]; assumed.
  - New annexes on uneven loss, solar radiation, enclosure material and forced ventilation [W4].
  - A filtered opening rated IP5X or higher is treated as closed [W4]; assumed.

## 2. Findings: temperature-rise limits

| ID | Part | IEC 61439-1 Table 6 (35 °C basis) | IEEE C37.20.x / UL 891 (40 °C basis) | Sources |
|---|---|---|---|---|
| P13 | Terminals for external insulated conductors | 70 K | 45 K plated cable connection (90 °C cable), 30 K unplated (C37.20.2) | W1, W39, W9, W13 |
| P16, P20, P21 | Bus and joints | 105 K ceiling for bare copper; otherwise set by the manufacturer | plated 65 K / 105 °C total; unplated 30 K / 70 °C total | W1, W39, W8, W9, W11 |
| P26 | Switchboard bus (UL 891) | n/a | 65 K over 40 °C (manufacturer practice) | W14, W10 |
| P14 | Manual operating means | metal 15 K, insulating 25 K (+25 K if inside) | not established | W1, W39 |
| P15 | Accessible enclosure | metal 30 K, insulating 40 K (+10 K if not touched) | not established | W1, W39 |
| P17 | Ambient | 35 °C daily average, 40 °C peak, ≤ 2000 m | 40 °C, ≤ 1000 m (MV) | W1, W2, W20 |

Table 2. Temperature-rise limits compared. The IEC values are 2011-edition values. Whether IEC 61439-1:2020 changed them is not established, because the 2020 text was not read.

- **Two-basis comparison (computed).** The IEC terminal limit gives 35 + 70 = 105 °C. The C37.20.2 plated cable-connection limit gives 40 + 45 = 85 °C. The two bases differ by 5 K of ambient, so a limit cannot be carried across without re-basing.
- **Ambient above 35 °C (IEC).** Each rise limit is cut by the excess ambient so that ambient plus rise stays constant [W1, W39]. Below 35 °C the same adjustment needs agreement between user and manufacturer [W1].
- **C37.20.1 Table 4 (1993 interpretation).** A joint with one plated and one unplated face takes the lower, unplated limit [W8].
- **C37.20.2-2022.** The cable-compartment air requirement, an implied 65 °C, was deleted [W12, W13].
- **UL 891 limits not confirmed.** Field-terminal and branch-bus limits in UL 891 were found only in an unofficial copy of a 2005 edition. They are not used here and remain assumed.

## 3. Findings: switchgear and switchboard classes (L4)

- **UL 891 switchboards** (with NEMA PB 2):
  - up to 600 V and 6000 A [W16, W19];
  - group-mounted UL 489 or UL 1066 breakers [W16, W17];
  - 3-cycle withstand with no short-time rating [W16, W17];
  - tapered through-bus is standard [W14].
- **UL 1558 switchgear** (with IEEE C37.20.1 and ANSI C37.51 conformance tests):
  - draw-out UL 1066 power breakers only [W17];
  - 30-cycle short-time ratings, and 60 cycles on some designs [W16, W17].
- **Duty and cost.** UL 1558 is preferred where coordination and maintenance under load matter [W18]. One report gives a 1.6 to 2.0 cost ratio between equivalent UL 1558 and UL 891 assemblies. That figure was seen in a search result only and is not verified.
- **IEEE C37.20.2 metal-clad switchgear.** 4.76 kV to 48.3 kV, with main bus ratings of 1200, 2000, 3000 and 4000 A [W12]. This is one source only, so it is assumed.
- **Breakers in switchboards.** Most switchboard breakers are 80 % rated. Devices rated at 100 % need an adequately ventilated enclosure, and are tested at 40 °C [W14, W16].

## 4. Findings: busbar ampacity, copper and aluminium (L3)

| ID | Bar | Basis | Rating | Density (A/in², computed) | Sources |
|---|---|---|---|---|---|
| A01 | Cu 1/4 x 4 in (1.00 in²) | free air, e = 0.4, 40 °C | 1250 A at 30 K; 1950 A at 65 K | 1250; 1950 | W24 |
| A02 | Cu 1/2 x 6 in (3.00 in²) | free air | 2400 A at 30 K; 3650 A at 65 K | 800; 1217 | W24 |
| A03 | Cu 3/4 x 12 in (9.00 in²) | free air | 4900 A at 30 K; 7500 A at 65 K | 544; 833 | W24 |
| A04 | Cu 1/2 x 6 in in metal-clad gear | enclosed, tested | 2000 A at 59.7 K | 667 | W10 |
| A05 | Cu 1/4 x 4 in in metal-clad gear | enclosed, tested | 1200 A at 60 K | 1200 | W10 |
| A06 | Al 6101-T61 channel 4 x 4 x 0.25 in (3.781 in²) | free air, e = 0.35, 40 °C | 2276 A AC at 30 K | 602 | W25 |
| A07 | Al 6101-T61 channel 6 x 6 x 0.375 in (8.6 in²) | free air | 4760 A AC at 30 K (+30 % at 50 K) | 553 | W25 |
| A08 | E-Cu 30 x 10 mm | DIN 43671, 35 °C air, 65 °C bar | 573 A | 1240 (computed, 0.465 in²) | W7 |

Table 3. Busbar ampacity examples. Free-air values are for a single bar on edge, with no external magnetic influence.

- **Enclosure effect.** The same 1/2 x 6 in bar carries 3650 A at 65 K in free air [W24]. In metal-clad gear it was tested at 2000 A for 59.7 K [W10]. That is a ratio of 0.55 (computed). The density rule therefore does not reproduce enclosed behaviour; Powell measured about 60 K at current densities of 500 to 1200 A/in² [W10].
- **Recommended design rise.** CDA recommends designing for a 30 K rise or less for energy efficiency, and advises against rises above 65 K [W23].
- **Plating.** Plating doubles the allowed joint rise, from 30 K to 65 K. Siemens states that bus sized for unplated joints needs about double the material [W9]. Tin is consumed by intermetallic growth with time and temperature. Silver tarnishes in H2S environments [W9, W11].
- **Aluminium.** Aluminium bus is 55 % to 61 % IACS grade 1350 or 6101 [W6]. For equal resistance it needs 1.64 to 1.82 times the copper area (computed as 1/0.61 and 1/0.55). Bare aluminium has a temperature limit about 30 K lower than coated aluminium [W6]. That is one blog source, so it is assumed.
- **Emissivity.** Ampacity rises with surface emissivity [W23, W24]. In IP54 enclosures, Rittal claims 6 % to 10 % more current than the DIN 43671 values for painted bar [W7]. This is a vendor claim.

## 5. Findings: derating for ambient, altitude and IP rating (L4)

| Factor | Value | Basis | Sources | Status |
|---|---|---|---|---|
| Ambient +10 K on a 65 K design rise | current × 0.92 | computed, I ∝ √(allowed rise), losses ∝ I² | W1 (proportional-loss rule) | computed |
| Ambient +5 K on a 65 K design rise | current × 0.96 | computed, same basis | W1 | computed |
| MV switchgear, 2000 m | current 0.985, dielectric 0.91 | IEEE C37.20.2-2015 table | W20 | assumed (one table) |
| MV switchgear, 3000 m | current 0.96, dielectric 0.80 | same | W20 | assumed |
| LV devices, 3000 m | Ie × 0.93; clearance × 1.14 | √(70/80) = 0.935 (computed); IEC 60664-1 Table A.2 | W21 | assumed for current |
| LV devices, 4000 m | Ie × 0.88; clearance × 1.29 | √(62/80) = 0.880 (computed) | W21 | assumed for current |
| IEC 61439 assemblies | valid to 2000 m; above that, derate per the devices | standard service conditions | W1, W2, W40 | 2000 m confirmed |
| IP5X filtered openings | treated as closed in TR 60890 | 5.1 | W4 | assumed |
| IP40 to IP65 panel | blind panels reduce dissipation | qualitative | W1, W5 | confirmed (qualitative) |

Table 4. Derating factors. Computed rows assume that the rise scales with I², the proportional-loss assumption that ABB states for up to 50 °C [W1].

- **IP rating cuts dissipation.** ABB recommends the lowest IP that suits the room [W1]. Rittal states that IP54 leads to significant derating of high-current circuits unless climate control is added [W5]. A sealed IP54 board in a hot aisle loses its ventilation term in TR 60890 [W4].

## 6. Findings: component losses, harmonics, skin and proximity (L3)

| ID | Component | Loss | Sources |
|---|---|---|---|
| L03 | 1600 A ACB, 3 or 4 poles at rated current | 201 W fixed, 400 W withdrawable | W1 |
| L01 | 4000 A ACB | 309 W fixed, 544 W withdrawable | W1 |
| L02 | 6300 A ACB | 767 W fixed, 1550 W withdrawable | W1 |
| L04 | Cu 1/4 x 4 in bar at 1950 A, 105 °C | about 151 W/m per phase (computed) | W24 |

Table 5. Component heat losses. Device losses are measured to IEC 60947 with balanced load at rated current [W1]. The L04 inputs are R20 = 8.23 µΩ/ft and skin ratio 1.10 [W24], with α = 0.00393 /K (assumed).

- **Loss scaling.** Losses scale with I² for breakers and conductors, while coils and electronics have fixed losses [W1, W2]. A circuit at 80 % of In dissipates 64 % of the rated loss (computed).
- **Withdrawable devices.** A withdrawable breaker dissipates about twice the loss of the fixed version, from its disconnect contacts [W1].
- **Skin depth.** CDA gives 9.27 mm for high-conductivity copper at 50 Hz [W26]. About 85 % of the current flows within one skin depth in a thick bar [W26]. The computed skin depths, from δ = √(ρ/(π f µ0)) at 20 °C, are below.

| Frequency | Cu 100 % IACS | Al 61 % IACS |
|---|---|---|
| 50 Hz | 9.35 mm | 11.97 mm |
| 60 Hz | 8.53 mm | 10.92 mm |
| 250 Hz (5th harmonic of 50 Hz) | 4.18 mm | 5.35 mm |
| 350 Hz (7th harmonic of 50 Hz) | 3.53 mm | 4.52 mm |

Table 6. Computed skin depths.

- **Harmonics.** At the 5th harmonic, two copper skin depths come to about 8.4 mm (computed from Table 6). Extra thickness beyond about 10 mm therefore carries little 5th or 7th harmonic current. The data-hall load is rectifier-fed, so its harmonic content is set by UPS and PSU front ends, and this matters for neutral and phase bars. The harmonic spectrum of AI racks is not established here; AIC-05 covers the power chain.
- **Skin and proximity factors.** The AC/DC ratio S is the product of the skin factor and the proximity factor [W26]. CDA Table 1 gives 1.10 to 1.72 for thick bars at 60 Hz [W24]. The 6101 channel at 60 Hz has Rac/Rdc from 1.035 to 1.42 [W25].
- **Eddy currents above 1600 A.** Above 1600 A, IEC 61439-2 adds requirements for eddy-current, proximity and skin losses, which is one reason the calculation route stops at 1600 A [W4].
- **Data-hall DC buses.** 800 VDC and ±400 VDC buses avoid skin and harmonic loss in the bar. IEC TR 60890:2022 now covers DC to 3200 A [W4]. The DC busway practice for AI halls belongs to AIC-05.

## 7. Findings: thermal monitoring (L3, L4)

- **NFPA 70B-2023.** The edition is now a mandatory standard, not a recommended practice [W30, W31]. Section 7.4 requires infrared thermography that records ΔT between similar components under similar load, and against ambient [W30]. Vendor summaries give an annual interval, shorter for equipment in poor condition [W31]. The interval clause number is assumed, because the NFPA text was not read.
- **Comparing a thermograph with Table 6.** A thermograph is not directly comparable with Table 6. The limits apply to the conventional 10.10 test current and ambient, so readings need correction first [W39].
- **Continuous sensing.** IR windows support scanning without opening covers [W31]. Continuous wireless joint sensors are common, but no public field data on detection rates were found. This is an open question.

## 8. Findings: arc flash, IEEE 1584-2018 (L4)

| ID | Item | Value | Sources |
|---|---|---|---|
| P31 | LV model range | 208 to 600 V; 0.5 to 106 kA bolted; gap 6.35 to 76.2 mm; working distance ≥ 305 mm | W27, W28 |
| P32 | Electrode configurations | VCB, VCBB, HCB (enclosed, size-corrected); VOA, HOA (open) | W27, W28, W29 |
| P33 | Enclosure size for correction | height 14 to 49 in; width 4 × gap to 49 in; larger taken as 49 in | W27, W28, W29 |
| P34 | Sustainability threshold | 240 V nominal or less with < 2000 A available is less likely to sustain (replaces 125 kVA) | W27, W28, W29 |
| P35 | Test basis | over 1800 tests, against about 300 for 2002 | W27, W28 |

Table 7. IEEE 1584-2018 values.

- **Tested ranges.** The tested ranges per configuration end at 63 to 80 kA [W27]. Values above that, up to 106 kA, are model range rather than tested range (computed from the two tables in W27). Large AI-hall switchboards fed by 3 to 4 MVA transformers can reach that range.
- **Thermal and arc-flash design interact.** Compartmentalised UL 1558 gear limits fault spread [W16]. Opening covers for thermography exposes workers, which is one argument for IR windows [W31].

## 9. Calculation, thermal network and CFD compared

| Method | Inputs | Output | Effort | Public validation |
|---|---|---|---|---|
| IEC 61439 power-loss method (≤ 630 A) | device losses, enclosure dissipation curve | pass or fail on total loss | hours | none needed; enclosure curve by test per 10.10.4.2.2 [W2] |
| IEC TR 60890 (≤ 1600 A AC) | dimensions, installation type, openings, partitions, losses | air rise at mid-height and top | hours | comparison tests summarised in TR Annex D Fig. D.1 [W4]; data not read |
| Thermal network (lumped) | losses, convection and radiation coefficients, contact resistances | node temperatures | days | Plesca: within 2 °C of measured busbar temperatures [W34]; TU Dresden: +4.4 K / −3.5 K (search summary only) [W35] |
| Coupled EM + CFD | 3D geometry, current, materials, emissivity | full field, hot spots | weeks | Szulborski et al.: LV switchgear at 630 A, "significantly similar" to measurement, no error band published [W32]; Yaman: point measurements against CFD [W33]; Novák and Klimeš: MV busbar compartment (not read) [W36] |

Table 8. Methods for switchboard thermal design.

- **Role of each method.** The code method is a design gate, not a temperature predictor. It gives only air temperature, and only for assemblies up to 1600 A [W4].
- **Where the network model fits.** The thermal network fits the 1600 A to 6300 A range that data halls use. It is fast enough to explore load and ambient cases, but it needs measured contact resistances and losses [W34].
- **What CFD adds.** CFD adds the air path, which matters for partitions, IP5X filters and hot-aisle placement. The public studies are small, give no error statistics, and the 3D model of [W32] is not released. No public data set offers geometry, losses and measured temperatures together for a switchboard above 1600 A. That is the main gap.
- **CFD cross-references.** AIC-15 (SW-01) builds the LV compartment case against IEC TR 60890 as a calculation comparison. The closest existing cases in `docs/domains/cfd/cfd-programme-2026-12-cases.yaml` are:
  - HT-01, tall air cavity natural convection, for the enclosure air;
  - HT-12, engine room ventilation with radiation, for the combined radiation and convection set-up;
  - HT-07 to HT-10, rooms and halls, for the room ambient around the board.

## 10. Engineering view

- **Switchboard currents.** A 2.5 to 3 MVA transformer at 415 V gives about 3500 to 4200 A (computed: I = S / (√3 × V)), and an 800 V supply roughly halves that (computed, 415/800 = 0.52). Both sit above the 1600 A calculation limit [W2, W3]. The switchboard rating therefore rests on the maker's tests and derivations. Before procurement, the test report should be checked for the ambient, the IP rating and the arrangement tested.
- **Room temperature.** Hot-aisle or high-ambient electrical rooms push the daily average above 35 °C, which uses up the IEC rise margin one kelvin for one kelvin [W1, W39]. A 10 K rise in ambient costs about 8 % of current on a 65 K design (computed, Table 4).
- **IP rating.** IP54 rooms or boards with dust filters lose ventilation [W4, W5]. Liquid-cooled halls with no raised-floor air need a decision on whether the electrical room stays air-conditioned.
- **Joints.** Plated joints and verified torque are the main control on long-term temperature [W8, W9, W11]. Annual thermography is the minimum check [W30, W31].

## 11. Economic view

- **Copper use.** Plating halves the copper needed for a given rise limit [W9]. Aluminium needs 1.64 to 1.82 times the copper area (computed). The cost trade between the two depends on metal prices, which were not collected here.
- **UL 891 against UL 1558.** UL 891 boards cost less than UL 1558 switchgear for the same rating [W16, W17]. The often quoted 1.6 to 2.0 cost ratio is unverified. The choice is driven by selective coordination and maintenance without shutdown [W18], both of which carry weight at AI campus availability targets.
- **Loss cost.** A 4000 A withdrawable ACB dissipates 544 W [W1]. At 8760 h per year that is 4.8 MWh (computed). Multiplied over hundreds of feeders, the switchboard loss is a small but real share of PUE overhead.
- **Testing cost.** For new high-current designs, tests are the main cost. Derivation from a tested reference design is the lowest-cost route to a new variant [W1, W2].

## Open questions

1. Did IEC 61439-1:2020 change any Table 6 value or the 630 A and 1600 A thresholds? The 2011 values are confirmed; the 2020 text was not read.
2. What are the UL 891 limits for field-wiring terminals and branch bus in the current edition? Public sources give only the 65 K bus practice.
3. Is there a public switchboard data set above 1600 A with geometry, losses and measured temperatures? None was found.
4. What is the harmonic spectrum at the switchboard for current AI racks, and how much bus derating does it cause?
5. What exact altitude table does IEEE C37.20.1 use for LV switchgear? Only the C37.20.2 table was read.

## Continual improvement

- **What to check next.**
  - Read IEC 61439-1:2020 and IEC 61439-2:2021 Table 6 and 10.10 through a licensed copy, and update P13 to P18 with the edition.
  - Read the clean IEC TR 60890:2022 text to settle the partition count (3 or 5) and the 3200 A DC limit.
  - Obtain the current UL 891 temperature-test table and the NFPA 70B 7.4 interval clause.
  - Read W35 to W37 when the hosts are reachable. The TU Dresden portal is closed until 4 Jan 2027.
- **What would change the conclusions.**
  - A public, measured switchboard data set above 1600 A would allow a validated CFD or network case. It would replace the calculation comparison planned for SW-01.
  - A change to the 1600 A calculation limit in a new edition would move high-current boards from test-only to calculation.
  - Wide use of 800 VDC distribution would remove the skin and harmonic terms, and shift the thermal design to DC contact and joint resistance.
