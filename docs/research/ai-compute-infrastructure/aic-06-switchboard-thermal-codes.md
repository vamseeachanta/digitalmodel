# AIC-06 Switchboard and switchgear thermal design and codes

Issue #5855, work package AIC-06. Levels L3 (row and pod) and L4 (hall and building). Checked 22 Dec 2026.
Sources: `aic-06-switchboard-thermal-codes.sources.yaml`. Provision table: `aic-06-switchboard-thermal-codes.records.yaml`.

## Executive summary

Low-voltage switchboards in an AI data hall are thermally governed by temperature-rise limits, not by current density. The IEC and North American code families set similar limits on different bases.

- **IEC 61439-1/-2.** Temperature rise is verified by test, by derivation from a tested reference design, or by calculation [W1, W2]. Calculation is limited to 630 A for the single-compartment power-loss method and to 1600 A for the IEC TR 60890 method [W1, W2, W3, W5]. Above 1600 A, IEC 61439-2:2020 (adopted as BS EN IEC 61439-2:2021) adds a combined route of test, comparison with a reference design and calculation. It applies only to naturally cooled assemblies from the same manufacturer and design, at ratings not higher than the tested reference, with circuits above 1600 A verified in their position and configuration, of the same general type as the reference, and with measured losses of those circuits, buses included. The design passes only if the calculated air temperature at each device is no higher than the reference design at the corresponding height and no higher than the device's permissible ambient air temperature [W2, W43].
- **IEC limits.** The limits are rises above a 35 °C daily-average ambient: 70 K as a ceiling at terminals for external insulated conductors, lowered to the component maker's limit, or failing that the product-standard limit, where a built-in component terminal also takes the external conductor; 30 K or 40 K at accessible enclosures; and a 105 K ceiling for bare copper busbars, subject to the material, adjacent-equipment and insulation limits [W1, W39].
- **North American limits.** Switchgear (IEEE C37.20.1 and C37.20.2) and switchboards (UL 891) work to a 40 °C ambient. In IEEE switchgear, plated bus joints may reach 105 °C total (65 K rise) and unplated joints are held to 70 °C total (30 K rise) [W8, W9, W11]. Siemens sizes its plated UL 891 switchboard bus to 65 K over 40 °C [W14]; a UL 891 unplated-joint limit is not established, because the UL 891 temperature table was not read. Bus may optionally be sized by density instead: 1000 A/in² for copper and 750 A/in² for aluminium [W14, W15].
- **What drives the design at AI loads.** Free-air ampacity tables overstate enclosed ratings. A 1/2 x 6 in copper bar carries 3650 A at 65 K in free air [W24], but only 2000 A at 59.7 K in a metal-clad enclosure [W10].
- **Losses.** At 60 Hz the skin effect raises the AC resistance of a thick bar by 1.36 to 1.72 times [W24]. Harmonics shorten the skin depth further. The skin depth of copper falls from 9.35 mm at 50 Hz to 4.18 mm at 250 Hz (computed).
- **Equipment class for AI halls.** 4000 to 6000 A main buses are beyond the 1600 A calculation limit. They are rated by test, by derivation from a tested reference design, or, with natural cooling and no uprating, by the 2020 combined route [W1, W2, W43].
- **Ambient, altitude and enclosure.** Ambient and altitude each cut the rating by a few per cent to about 10 % in the cases tabulated below. IP rating also reduces dissipation, but no general percentage ceiling is established [W1, W5].
- **Model choice.** Published thermal-network models for LV assemblies deviate from measurement by +4.4 K / −3.5 K [W35]. A steady one-dimensional busbar model agrees within about 2 °C [W34], and a 2025 MV compartment study reports about 2.8 °C average RMSE [W42]. CFD adds the air-flow field but has few public validation data sets [W32, W33].
- **Arc flash.** IEEE 1584-2018 now covers 208 V to 15 kV, with five electrode configurations and an enclosure-size correction [W27, W28].

The rest of the note gives the provisions with clause numbers and sources, the engineering and economic views, a comparison of calculation, network and CFD methods, and open questions.

## 1. Findings: verification routes for IEC 61439

| ID | Route | Clause | Limit | Sources | Level | Status |
|---|---|---|---|---|---|---|
| P01 | Test, derivation, calculation | 10.10.2, 10.10.3, 10.10.4 | any rating by test | W1, W2, W5 | L4 | confirmed |
| P02 | Power-loss method, single compartment | 10.10.4.2 | InA ≤ 630 A, f ≤ 60 Hz | W1, W2, W3, W5 | L3 | confirmed |
| P03 | IEC TR 60890 calculation | 10.10.4.3 | InA ≤ 1600 A, f ≤ 60 Hz | W1, W2, W3, W5 | L3 | confirmed |
| P04 | Device loading in calculation routes | 10.10.4.2/.3 | Inc ≤ 80 % of In | W1, W2 | L3 | confirmed |
| P05 | Conductor size in calculation routes | 10.10.4.2/.3 | the larger of the size for 125 % of circuit current and the device maker's specified size | W1, W2 | L3 | 125 % confirmed; maker's size assumed (W1 only) |
| P06 | Natural ventilation openings | 10.10.4.3; TR 60890 Cl. 4 | outlet ≥ 1.1 × inlet | W1, W4 | L3 | confirmed |
| P07 | Horizontal partitions | 10.10.4.3; TR 60890 Cl. 4 | ≤ 3 partitions; with compartments and natural ventilation, openings in each partition ≥ 50 % of the compartment's horizontal cross-section | W1, W2, W4 | L3 | confirmed |
| P08 | Above 1600 A, natural cooling | IEC 61439-2:2020 (BS EN IEC 61439-2:2021, BEAMA 6.9.4.1.3) | test, derivation, or test + reference + calculation with no uprating | W2, W43, W1 | L4 | confirmed |

Table 1. IEC 61439 temperature-rise verification routes. All clause numbers are from the 2011 edition of Part 1 as cited by the sources.

- **Test (10.10.2).** Each circuit type is tested alone at its rated current. The incomer is tested with outgoing groups loaded to the rated diversity factor. Stability is taken as a change of no more than 1 K/h [W1]. A 50 Hz test is valid at 60 Hz up to 800 A; above that, the current is reduced by 5 % unless the measured rises were at most 90 % of the limits [W1]. This is one source only, so the value is assumed.
- **Derivation (10.10.3).** A variant may take the tested rating when it has:
  - the same manufacturer and functional-unit group;
  - the same or larger dimensions;
  - the same or better cooling;
  - the same or less internal separation;
  - the same or lower power loss [W1].

  ABB's route chart (W1 Fig. 7.2) sets no current ceiling on comparison with a tested reference design.
- **Combined route above 1600 A (P08).** IEC 61439-2:2020 adds this route for naturally cooled assemblies only [W2, W43]. All of these conditions apply [W2 6.9.4.1.3, pp. 25–26]:
  - (a) same manufacturer and the same generic design and construction as the reference;
  - (b) rated current InA and group rated currents not higher than the reference, so the route gives no uprating;
  - (c) every circuit above 1600 A verified by test or by comparison with a reference design, considering its position and configuration in the assembly;
  - (d) the reference losses of those circuits, main and distribution busbars included, measured in its temperature-rise test;
  - (e) the circuits of the same general type as those in the reference design, for example air circuit-breakers in both.

  The air temperature rise in each section of both designs is then calculated by IEC TR 60890, using (W2 p. 26, items i–iv): the measured losses of circuits above 1600 A; for the main and distribution busbars, the loss measured on the reference, adjusted to the variant's rated current; the device makers' declared losses for other devices with a rating not less than 1600 A (item iii, as printed); and the Annex H and K conductor and cable losses, for circuits not above 1600 A only (item iv). As printed, item iii gives no basis for the losses of devices rated below 1600 A, while item iv covers only their conductors. This may be an editorial error in W2; no correction was found and the IEC clause was not read. Those device losses are not dropped: they are included at the makers' declared values, the input TR 60890 uses (W1 7.2 point 3), but that basis for the combined route is assumed and that part of the verification stays open. Example (hypothetical): a 1250 A feeder with a 40 W device loss in a 2000 A variant is 1600 − 1250 = 350 A below item iii's threshold; its 40 W stays in the sum, its basis open. At exactly 1600 A the device falls under item iii and its conductors under item iv. Each conductor is counted once: in its circuit above 1600 A (item i), in the busbars (item ii) or in a circuit up to 1600 A (item iv). The variant passes only if the calculated air temperature at the mounting height of every device is no higher than **both** of these [W2]:
  - the calculated air temperature at the corresponding height of the reference design;
  - the permissible ambient air temperature declared by the device manufacturer.

  Example (computed): a variant device at 52 °C, the reference at 50 °C and a device limit of 55 °C. The device has 55 − 52 = 3 K of margin, but the variant is 52 − 50 = 2 K hotter than the reference, so it fails. A 2000 A circuit verified only at the bottom of the reference and moved to the top fails condition (c) until that position is verified.

  A 2500 A naturally cooled variant of a 2000 A tested reference therefore cannot be verified by this route or by calculation alone. It needs a test. Calculation alone (TR 60890) stays limited to 1600 A. W3 predates the 2020 route and does not confirm it.
- **Derivation by scaling.** A single-lamination bar may take 50 % of a tested double-lamination rating only when it has the same width and thickness as the tested laminations and all other considerations are the same [W2 6.9.5, p. 26]. Example (computed): two 100 × 10 mm laminations tested at 2000 A carry 2000 / 2000 = 1 A/mm²; one 100 × 10 mm bar at 1000 A keeps 1 A/mm². A 50 × 10 mm bar at 1000 A would run at 1000 / 500 = 2 A/mm², so it is not covered and needs its own basis. Test results may be scaled to daily-average ambients from 20 °C to 50 °C [W2].
- **Prerequisites for both calculation routes (10.10.4.2 and 10.10.4.3).** A loss comparison is valid only when all of these hold; if one fails, the route cannot be used at all, whatever the margin [W1 7.2 point 3, pp. 20–21 (PDF p. 23)]:
  - power-loss data for every built-in component from its manufacturer;
  - an approximately even distribution of power losses inside the enclosure;
  - mechanical parts and equipment arranged so that air circulation is not significantly impeded;
  - conductors carrying above 200 A and the adjacent structural parts arranged so that eddy-current and hysteresis losses are minimised;
  - circuit current not above 80 % of the device rating (P04);
  - every conductor at least the larger of two cross-sections (P05): the one selected for 125 % of the circuit current (cables to IEC 60364-5-52; bars as tested or to Annex N of IEC 61439-1), and any larger one the device manufacturer specifies.

  Check the conductor size before comparing watts, and take the conductor losses from the cross-section actually fitted. Example (computed, hypothetical areas): a 500 A circuit on a 630 A device passes P04, because 0.80 × 630 = 504 A. The sizing target is 1.25 × 500 = 625 A. Suppose the sizing table gives 400 mm² for 625 A but the device instructions require 500 mm². A 400 mm² conductor is 500 − 400 = 100 mm² short, so neither calculation route applies, even with a 10 W loss margin. A 500 mm² conductor meets the check, and its own losses then go into the comparison.

  The TR 60890 route also needs, for natural ventilation, outlet openings at least 1.1 times the inlet (P06), not more than three horizontal partitions, and, with compartments and natural ventilation, openings in each partition of at least 50 % of the horizontal cross-section of the compartment (P07) [W1]. Example (computed): a 500 A single compartment with 90 W of losses and a 100 W enclosure capacity has 100 − 90 = 10 W of margin, with every device rated 55 °C (20 K enclosure data), but if the 90 W sits behind a barrier that blocks circulation the method does not apply, so the margin proves nothing.
- **Power-loss method (10.10.4.2).** The total loss is compared with the dissipation capability of the enclosure. Choose the enclosure capacity before comparing watts [W2 6.9.4.1.1 (a) and (b), pp. 23–25]:
  - simple assessment, only when every device is suitable for a surrounding air temperature of 55 °C: the capacity at a top-of-enclosure air rise not exceeding 20 K, with conductors sized for a 55 °C internal air temperature;
  - detailed assessment, otherwise: take the lowest permissible surrounding air temperature TLM across the devices, KM1 = TLM − 35 °C, and use the highest published enclosure rise below KM1 (strictly below, as W2 step 2(ii) and W3 p. 9 word it; equality is not accepted here, and no published clarification allowing it was found); conductors are then sized for an internal air temperature of 35 °C + KM;
  - in both, confirm that all insulating materials, busbar supports included, can operate at their expected maximum temperatures.

  Example (computed, hypothetical enclosure data): 90 W in total, controls included, 500 mm² fitted, and an enclosure published only at 100 W for 20 K and 75 W for 15 K. With two devices rated 55 °C and 51 °C, the lowest is 51 °C, so KM1 = 51 − 35 = 16 K and the usable point is 15 K. The margin is 75 − 90 = −15 W, so the method does not verify it. Taking the 55 °C device alone would give 20 K and 100 − 90 = +10 W, the wrong answer. Equality case (computed, hypothetical): devices at 50 °C and 55 °C, 70 W in total, enclosure published at 10 K (50 W), 15 K (75 W) and 20 K (100 W). KM1 = 50 − 35 = 15 K; the highest published rise below 15 K is 10 K, so conductors are sized for 35 + 10 = 45 °C and the margin is 50 − 70 = −20 W: not verified. Using 15 K itself would give 75 − 70 = +5 W, which the cited procedure does not support. With only the 15 K and 20 K points, no point qualifies and the method cannot verify the design.
- **IEC TR 60890 (10.10.4.3).** The method gives the air temperature rise at mid-height and at the top from:
  - the effective cooling surface Ae;
  - the enclosure constant k and the exponent x on the power loss;
  - the partition factor d;
  - the distribution factor c (5.3.2 to 5.3.5) [W4].

  The curve family changes at Ae = 1.25 m² [W4, W48]. Sections above about 11.5 m² or about 1.5 m wide are split into fictitious sections [W4, W48]. W48 is ABB's 2006 handbook on the earlier IEC 60890 edition (Annex B, PDF pp. 176–178), so it supports these values historically; the 2022 Figures 1 and 2 were not read here [W47].
- **IEC TR 60890:2022 changes.**
  - AC up to 1600 A at 60 Hz, and DC up to 3200 A [W4]. This is assumed: the change list was read in one source only.
  - Daily-average ambient from 10 °C to 50 °C [W4]; assumed.
  - New annexes on uneven loss, solar radiation, enclosure material and forced ventilation [W4].
  - A filtered opening rated IP5X or higher is treated as closed [W4]; assumed.

## 2. Findings: temperature-rise limits

| ID | Part | IEC 61439-1 Table 6 (35 °C basis) | IEEE C37.20.x / UL 891 (40 °C basis) | Sources |
|---|---|---|---|---|
| P13 | Terminals for external insulated conductors | 70 K ceiling; lower of component limit and 70 K where a built-in component terminal also takes the external conductor | 45 K plated cable connection (90 °C cable), 30 K unplated (C37.20.2) | W1, W39, W9, W13 |
| P16, P20, P21 | Bus and joints | 105 K ceiling for bare copper, subject to the material, adjacent-equipment and insulation limits; otherwise set by the manufacturer | C37.20.x: plated 65 K / 105 °C total; unplated 30 K / 70 °C total | W1, W39, W8, W9, W11 |
| P26 | Switchboard bus (UL 891) | n/a | 65 K over 40 °C for plated bus (manufacturer practice); unplated-joint limit not established | W14, W10 |
| P14 | Manual operating means | metal 15 K, insulating 25 K (+25 K if only reachable with the assembly opened) | not established | W1, W39 |
| P15 | Accessible enclosure | metal 30 K, insulating 40 K (+10 K if not touched) | not established | W1, W39 |
| P17 | Ambient | 35 °C daily average, 40 °C peak, ≤ 2000 m | 40 °C, ≤ 1000 m (MV) | W1, W2, W20 |

Table 2. Temperature-rise limits compared. The IEC values are 2011-edition values. Whether IEC 61439-1:2020 changed them is not established, because the 2020 text was not read.

- **Lower-of terminal rule.** Where a built-in component terminal also takes the external insulated conductor, the limit is the lower of the component maker's limit and 70 K. Without the maker's figure it is the product-standard limit, not above 70 K [W1 Table 7.1 note b]. Example (computed): a component limited to 60 K, measured at a 65 K rise in a 35 °C ambient, reaches 100 °C against a ceiling of 35 + 60 = 95 °C, so it fails although it is below 105 °C.
- **Busbar limits.** The 105 K bare-copper ceiling applies only when the other busbar-row limits are met: mechanical strength of the conducting material, possible effect on adjacent equipment, the permissible temperature of insulating material in contact, the effect on connected apparatus and, for plug-in contacts, the contact surface [W1 Table 7.1, note g].
- **Two-basis comparison (computed).** The IEC terminal limit gives at most 35 + 70 = 105 °C. The C37.20.2 plated cable-connection limit gives 40 + 45 = 85 °C. The two bases differ by 5 K of ambient, so a limit cannot be carried across without re-basing.
- **Ambient above 35 °C (IEC).** Each rise limit is cut by the excess ambient so that ambient plus rise stays constant [W1, W39]. Below 35 °C the same adjustment needs agreement between user and manufacturer [W1].
- **C37.20.1 Table 4 (1993 interpretation).** A joint with one plated and one unplated face takes the lower, unplated limit [W8].
- **C37.20.2-2022.** The cable-compartment air requirement, an implied 65 °C, was deleted [W12, W13].
- **UL 891 limits not confirmed.** Field-terminal and branch-bus limits in UL 891 were found only in an unofficial copy of a 2005 edition. They are not used here and remain assumed.

## 3. Findings: switchgear and switchboard classes (L4)

- **UL 891 switchboards** (with NEMA PB 2):
  - nominally rated 1000 V or less (UL 891 ed. 12, 1.1), so an 800 V board is in scope; PB 2.1-2023 also covers 1000 V or less [W41, W44];
  - no current cap is established in UL 891; W16's 6000 A describes a product range [W16];
  - group-mounted UL 489 or UL 1066 breakers [W16, W17];
  - 3-cycle withstand; UL 891 does not cover short-time current ratings (1.5) [W16, W17, W41];
  - tapered through-bus is standard [W14].
- **UL 1558 switchgear** (with IEEE C37.20.1 and ANSI C37.51 conformance tests):
  - UL 1066 power circuit breakers only [W17], stationary or draw-out mounted in individual compartments [W50, W51]; draw-out mounting is the common design [W17];
  - 30-cycle short-time ratings, and 60 cycles on some designs [W16, W17].
- **Duty and cost.** UL 1558 is preferred where coordination and maintenance under load matter [W18]. One report gives a 1.6 to 2.0 cost ratio between equivalent UL 1558 and UL 891 assemblies. That figure was seen in a search result only and is not verified.
- **IEEE C37.20.2 metal-clad switchgear.** 4.76 kV to 48.3 kV, with main bus ratings of 1200, 2000, 3000 and 4000 A [W12]. This is one source only, so it is assumed.
- **Breakers in switchboards.** Switchboard breakers are commonly 80 % rated; this is product practice, not a code rule. Devices rated at 100 % need an adequately ventilated enclosure, and are tested at 40 °C [W14, W16].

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
| A08 | E-Cu 30 x 10 mm (299 mm², 0.46345 in²) | DIN 43671, uncoated, 35 °C air, 65 °C bar | 573 A (coated column 676 A) | 1236, about 1240 (computed, 299 mm²) | W7 |

Table 3. Busbar ampacity examples. Free-air values are for a single bar on edge, with no external magnetic influence.

- **Enclosure effect.** The same 1/2 x 6 in bar carries 3650 A at 65 K in free air [W24]. In metal-clad gear it was tested at 2000 A for 59.7 K [W10]. That is a ratio of 0.55 (computed). The density rule therefore does not reproduce enclosed behaviour; Powell measured about 60 K at current densities of 500 to 1200 A/in² [W10].
- **Recommended design rise.** CDA recommends designing for a 30 K rise or less for energy efficiency, and advises against rises above 65 K [W23].
- **Plating.** In IEEE switchgear, plating raises the allowed joint rise from 30 K to 65 K, a ratio of 65 / 30 = 2.17 (computed). Siemens states that bus sized for the 30 K unplated limit needs about double the material of bus sized for the 65 K plated limit [W9]. That comparison rests on the change in allowed rise. At a fixed rise limit with equal length, current, resistivity and cooling, halving the area doubles the bar loss I²ρL/A, so plating alone does not halve the copper. Tin is consumed by intermetallic growth with time and temperature. Silver tarnishes in H2S environments [W9, W11].
- **Aluminium.** Aluminium bus is 55 % to 61 % IACS grade 1350 or 6101 [W6]. For equal resistance it needs 1.64 to 1.82 times the copper area (computed as 1/0.61 and 1/0.55). Bare aluminium has a temperature limit about 30 K lower than coated aluminium [W6]. That is one blog source, so it is assumed.
- **Emissivity.** Ampacity rises with surface emissivity [W23, W24]. W7 gives 573 A for the uncoated 30 x 10 mm bar and 676 A in its coated AC column. In IP54 enclosures, Rittal claims 6 % to 10 % more current than the uncoated DIN 43671 values [W7]. This is a vendor claim.
- **A08 worked example (computed).** 573 A × 1.29 (85 °C bar) × 1.08 (mid-range enclosure allowance) = 798.30 A, about 800 A. The density uses W7's 299 mm²: 299 / 645.16 = 0.46345 in², and 573 / 0.46345 = 1236.38 A/in², about 1240.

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

- **Harmonics.** At the 5th harmonic, two copper skin depths come to about 8.4 mm (computed from Table 6). Extra thickness beyond about 10 mm therefore carries little 5th or 7th harmonic current (computed; not a published cutoff). The data-hall load is rectifier-fed, so its harmonic content is set by UPS and PSU front ends, and this matters for neutral and phase bars. The harmonic spectrum of AI racks is not established here; AIC-05 covers the power chain.
- **Skin and proximity factors.** The AC/DC ratio S is the product of the skin factor and the proximity factor [W26]. CDA Table 1 gives 1.10 to 1.72 for thick bars at 60 Hz [W24]. The 6101 channel table at 60 Hz gives Rac/Rdc from 1.020 (4 x 4 x 0.156 in) to 1.420 (10 x 10 x 0.625 in); A06 is 1.035 and A07 1.110 [W25].
- **Eddy currents above 1600 A.** Above 1600 A, IEC 61439-2 adds requirements for eddy-current, proximity and skin losses, which is one reason the calculation route stops at 1600 A [W4].
- **Data-hall DC buses.** Pure DC has no skin loss, so 800 VDC and ±400 VDC buses avoid most skin and harmonic loss in the bar. Rectifier ripple can still add some AC loss. IEC TR 60890:2022 now covers DC to 3200 A [W4]. The DC busway practice for AI halls belongs to AIC-05.

## 7. Findings: thermal monitoring (L3, L4)

- **NFPA 70B-2023.** The edition is now a mandatory standard, not a recommended practice [W30, W31]. Section 7.4 covers the measurement and documentation: infrared thermography that records ΔT between similar components under similar load, and against ambient [W30]. The interval is a separate provision, Table 9.2.2: infrared thermography of all equipment at not more than 12 months for equipment physical condition 1 or 2 and 6 months for condition 3, with the conditions defined in 9.3, where the manufacturer gives no interval and failure presents an unacceptable risk [W45; Eaton W49 gives the same per the reviewer, 403 here]. A condition-3 board inspected only annually is 12 − 6 = 6 months late. Fluke gives only an annual inspection [W31]. The interval rests on one source read here, so it is assumed until the NFPA text is read.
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
| IEC 61439 power-loss method (≤ 630 A) | device losses, enclosure dissipation at the rise set by the lowest device air temperature (55 °C for all devices: rise not exceeding 20 K; otherwise the highest published rise below lowest − 35 °C) [W2] | pass or fail on total loss, only after the prerequisites hold (even losses, unimpeded air, eddy losses above 200 A minimised, conductors not smaller than the 125 % size or the device maker's specified size) [W1] | hours | none needed; enclosure curve by test per 10.10.4.2.2 [W2] |
| IEC TR 60890 (≤ 1600 A AC) | dimensions, installation type, openings, partitions, losses | air rise at mid-height and top | hours | comparison tests summarised in TR Annex D Fig. D.1 [W4]; data not read |
| Thermal network (lumped) | losses, convection and radiation coefficients, contact resistances | node temperatures | days | TU Dresden networks for LV assemblies: +4.4 K / −3.5 K signed deviation from measurement (abstract) [W35] |
| Steady 1-D busbar model | losses, contact resistances, heat-transfer coefficient | temperature along a bar | hours | Plesca: under 2 °C from measured busbar temperatures (one 1600 A terminal point differs by 2.1 °C) [W34] |
| Coupled EM + CFD | 3D geometry, current, materials, emissivity | full field, hot spots | weeks | Szulborski et al.: LV switchgear at 630 A, "significantly similar" to measurement, no error band published [W32]; Yaman: point measurements against CFD [W33]; Novák and Klimeš (2025): MV busbar compartment, about 2.8 °C average RMSE (as reported by the reviewer; article not opened) [W42]; earlier thesis record [W36] |

Table 8. Methods for switchboard thermal design. RMSE values and signed deviation ranges are different statistics and are not compared directly.

- **Role of each method.** The code method is a design gate, not a temperature predictor. Used alone it gives only air temperature, and only for assemblies up to 1600 A [W4]. Above 1600 A it is used only inside the combined route of P08, against a tested reference [W2].
- **Where the network model fits.** The thermal network fits the 1600 A to 6300 A range that data halls use. It is fast enough to explore load and ambient cases, but it needs measured contact resistances and losses [W34, W35]. Plesca's 2 °C agreement validates a one-dimensional busbar equation, not a lumped network [W34].
- **What CFD adds.** CFD adds the air path, which matters for partitions, IP5X filters and hot-aisle placement. Where barriers or dense equipment block circulation, the code calculation is not merely less accurate; it is not applicable [W1], and test or a resolved air-path model is needed. The public studies are small. Error statistics are scarce: one 2025 MV compartment study reports about 2.8 °C average RMSE [W42], while [W32] publishes no error band and its 3D model is not released. No public data set offers geometry, losses and measured temperatures together for a switchboard above 1600 A. That is the main gap.
- **CFD cross-references.** AIC-15 (SW-01) builds the LV compartment case against IEC TR 60890 as a calculation comparison. The closest existing cases in `docs/domains/cfd/cfd-programme-2026-12-cases.yaml` are:
  - HT-01, tall air cavity natural convection, for the enclosure air;
  - HT-12, engine room ventilation with radiation, for the combined radiation and convection set-up;
  - HT-07 to HT-10, rooms and halls, for the room ambient around the board.

## 10. Engineering view

- **Switchboard currents.** A 2.5 to 3 MVA transformer at 415 V gives about 3500 to 4200 A (computed: I = S / (√3 × V)), and an 800 V supply roughly halves that (computed, 415/800 = 0.52). Both sit above the 1600 A calculation limit [W2, W3]. The switchboard rating therefore rests on the maker's tests and derivations. Before procurement, the test report should be checked for the ambient, the IP rating and the arrangement tested.
- **Room temperature.** Hot-aisle or high-ambient electrical rooms push the daily average above 35 °C, which uses up the IEC rise margin one kelvin for one kelvin [W1, W39]. A 10 K rise in ambient costs about 8 % of current on a 65 K design (computed, Table 4).
- **IP rating.** IP54 rooms or boards with dust filters lose ventilation [W4, W5]. Liquid-cooled halls with no raised-floor air need a decision on whether the electrical room stays air-conditioned.
- **Joints.** Plated joints and verified torque are the main control on long-term temperature [W8, W9, W11]. Thermography at no more than 12 months, or 6 months for condition-3 equipment, is the minimum check where NFPA 70B Table 9.2.2 applies [W45].

## 11. Economic view

- **Copper use.** Siemens's roughly twofold material comparison is between bus designed for 30 K (unplated) and 65 K (plated) joint rises [W9]. It is not a saving at a fixed rise limit. Aluminium needs 1.64 to 1.82 times the copper area (computed). The cost trade between the two depends on metal prices, which were not collected here.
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
  - Read IEC 61439-1:2020 and IEC 61439-2:2020 Table 6 and 10.10 through a licensed copy, and update P13 to P18 with the edition.
  - Read the clean IEC TR 60890:2022 text to settle the partition count (3 or 5) and the 3200 A DC limit.
  - Obtain the current UL 891 temperature-test table, and read NFPA 70B-2023 7.4 and Table 9.2.2 directly.
  - Read W35 to W37 when the hosts are reachable. The TU Dresden portal is closed until 4 Jan 2027.
- **What would change the conclusions.**
  - A public, measured switchboard data set above 1600 A would allow a validated CFD or network case. It would replace the calculation comparison planned for SW-01.
  - A change to the 1600 A calculation limit in a new edition would move high-current boards from test, derivation or the combined route to calculation alone.
  - Wide use of 800 VDC distribution would remove most of the skin and harmonic terms, leaving the AC loss from rectifier ripple, and shift the thermal design to DC contact and joint resistance.
