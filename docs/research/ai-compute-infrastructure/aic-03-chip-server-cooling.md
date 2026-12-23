# AIC-03 Chip and server cooling technologies and metrics

Issue: #5855, work package AIC-03. Levels: L0 chip and package, L1 server and tray. Checked 22 Dec 2026.

## Executive summary

Direct-to-chip single-phase cold plates are the production cooling mode for current rack-scale AI trays. Published tray data give a 45 °C liquid inlet on PG25 at about 1.5 L/min per kW [S1][S16][S17]. Air cooling with vapour chambers still serves 700 W-class GPUs in 8U chassis, at about 98 CFM of airflow per kW (computed from [S35]). Vendor single-phase cold plates claim 0.009 K/W at 4 kW [S2]. Vendor two-phase cold plates claim 4.5 kW per socket, limited by the test rig, not the cooler [S37]. Two-phase immersion lost its main fluid supply when 3M completed its PFAS exit at the end of 2025 [S8][S9][S12]. Single-phase immersion in hydrocarbon fluids now carries vendor claims of 1 kW per chip [S27][S28]. Embedded microfluidics is at laboratory scale: Microsoft claims up to three times the heat removal of a cold plate [S13][S14]. Quick disconnects and connection points are named as the dominant leak path; no public failure-rate data were found [S32][S33]. Every source in this note was reached through search-engine extracts only; no page could be opened from this session, so every value is a located claim awaiting a primary read.

## Evidence status

The session network policy refused direct fetches of every source host. Each source in `aic-03-chip-server-cooling.sources.yaml` therefore has `status: located_not_read`. The values below are taken from search-engine extracts of the named pages. A second reader shall open each primary page before any value is used in a deliverable. Standards provisions are marked "assumed" unless two independent extracts agree, and remain "assumed" until a primary is read.

## Findings

### Air with vapour chambers (L1)

- NVIDIA lists the DGX H100 as an 8U system with 1105 CFM front-to-back airflow at 80 % fan PWM and 38,557 BTU/h heat output [S35].
- Computed from [S35]: 38,557 BTU/h × 0.29307 W per BTU/h = 11.30 kW; 1105 CFM = 0.5215 m³/s; airflow per kW = 97.8 CFM/kW.
- Computed air temperature rise across the chassis: 11,300 W / (0.5215 m³/s × 1.2 kg/m³ × 1005 J/kg K) = 18.0 K. Air density and specific heat are assumed handbook values.
- The NVIDIA SuperPOD design guide plans 157 CFM per kW [S36]. The chassis figure (97.8 CFM/kW, computed) is below that planning ratio; the planning ratio carries margin for recirculation and fan states not established here.
- An air-cooled 8-GPU HGX H200 tray draws about 6 kW or more [S54].
- 3D vapour chambers extend the vapour space into the fins, for 2U to 6U heat sinks [S47]. No public per-watt rating was found. The air-cooling ceiling per GPU is not established; a vendor heat-sink curve at a stated airflow is missing.

### Single-phase cold plates (L0, L1)

- The OCP OAI liquid cooling guideline names a 10 °C coolant rise, 1.5 L/min per kW, as the typical design target, within a 7.5 to 12 °C (1.25 to 2.0 L/min per kW) band [S1]. An OAM cold plate operates at about 1 to 2 L/min [S1].
- Computed check for water: 1 kW / (997 kg/m³ × 4180 J/kg K × 10 K) = 1.44 L/min. Water properties are assumed handbook values. The value agrees with the 1.5 L/min per kW target [S1].
- PG25 needs about 4 % more flow than water for the same heat and rise; its specific heat is about 7 % lower and its viscosity about 2.4 times water at 20 °C [S39]. In laminar passages pressure drop scales with viscosity, so PG25 gives roughly 2.5 times the water pressure drop at equal flow [S39].
- A Grace Blackwell superchip cold plate is listed at 45 °C inlet, 1.8 L/min, under 20 kPa, on PG25 [S17]. This is a secondary blog listing.
- A GB200 NVL72 tray document gives a 45 °C maximum liquid inlet, 65 °C maximum return, and up to 130 L/min per rack [S16]. A secondary source estimates 170 to 195 L/min and a 1.5 to 2.5 bar manifold drop [S51]. The flow values disagree; the rack heat load used by each is not established.
- A Lenovo GB300 NVL72 guide, as cited by [S18], lists 45 °C supply, 177 L/min and 18.4 psi rack pressure drop.
- Computed hydraulic pumping power from [S18]: 177 L/min = 2.95 × 10⁻³ m³/s; 18.4 psi = 126.9 kPa; product = 374 W per rack before pump efficiency.
- Vendor thermal resistance claims: CoolIT 4000 W cold plate under 0.009 K/W including the interface [S2]; Wakefield Xeon cold plate 0.0267 K/W at 0 to 3.5 L/min [S3].
- Computed rise from the vendor claims: 4000 W × 0.009 K/W = 36 K [S2]. The claims are not comparable without the same reference temperature points; the definition behind each is not established.
- Production cold-plate fin gaps are about 50 µm, and tighter designs are expected [S42]. An NVIDIA CDU requirement of 25 µm filtration is quoted in an OCP webinar abstract [S41]. The OCP PG25 guideline has a filtration section [S40]; its value was not read.
- Microchannel, pin-fin and jet-impingement designs: a package-integrated two-phase jet impingement server demonstration is published [S55]; a related lidded jet design uses R1233zd [S56]. Single-phase jet-impingement and pin-fin resistance at GPU scale is not established from these extracts; a same-conditions comparison paper is missing.

### Two-phase cold plates (L0, L1)

- Accelsius states that a GPU-socket test vehicle reached 4,500 W with the limit set by the rig power, not the cooler [S37]. This is a vendor claim.
- A comparison on an eight-B200 server reports 48 % lower thermal resistance than single-phase [S38]. This is a vendor-sponsored relative claim.
- A cut sheet gives 0.080 °C cm²/W at 500 W/cm² for a two-phase cold plate on R515B, listing R1233zd(E) as compatible [S19]. This is a vendor claim.
- R1233zd(E) has a GWP of 1 and was tested in a server sled with two 1000 W thermal test vehicles [S21]. Microchannel tests of R1233zd(E) and R1234ze(E) reached 640 kW/m² (64 W/cm²) at up to 30 kg/h [S20].
- A two-phase direct-to-chip system with a 160 kW in-row pumped CDU is studied in [S52].
- Absolute two-phase resistance per socket is not established; the primary text of [S21] or [S52] is missing.

### Immersion and the PFAS exit (L1)

- 3M announced in December 2022 an exit from all PFAS manufacturing by the end of 2025, including fluorinated fluids [S8]. 3M states that the exit was completed at the end of 2025; Novec and Fluorinert lines were discontinued [S9].
- A Belgian 3M plant reported as making about 80 % of world Novec and Fluorinert stopped production after a pollution order [S11]. Its later status is not established.
- Schneider Electric states (May 2026) that no PFAS immersion ban exists yet, but the regulation and the Novec discontinuation have halted growth of two-phase immersion [S12]. Galden, a replacement, is itself a PFAS [S10].
- The EU universal PFAS restriction: RAC final opinion 2 March 2026, SEAC draft 10 March 2026, SEAC final expected by end 2026; RAC keeps volatile PFAS in scope [S43]. Treatment of heat-transfer fluids for immersion is not established; the SEAC final opinion and Commission draft were not located.
- Commercial two-phase immersion on planar copper spreaders delivers about 15 W/cm² [S46]. Critical heat flux of non-polar dielectrics is below 20 W/cm² [S50].
- Computed illustration: a 1000 W device on an assumed 8 cm² spreader face gives 125 W/cm². This is about eight times the 15 W/cm² practical limit [S46], so two-phase immersion needs boiling enhancement or an area multiplier at this power. The 8 cm² area is assumed; AIC-01 gives package areas.
- Single-phase immersion: Iceotope claims 0.039 K/W at 1000 W in Shell S3X at 40 °C, constant from 250 to 1000 W [S27]. Computed rise: 1000 W × 0.039 K/W = 39 K. Submer and Intel describe a forced-convection heat sink for about 1000 W and above [S28].
- PAO 4 cSt is a listed single-phase coolant [S29]. Thermal ageing changes the dissipation factor and resistivity of mineral, PAO and ester fluids [S30].

### Embedded microfluidics (L0)

- Microsoft states laboratory-scale in-silicon channels remove heat up to three times better than cold plates, depending on workload and configuration [S13]. The infographic gives a 65 % reduction in maximum silicon temperature rise [S14]. These are company claims.
- Corintis states its cold-plate approach gives at least 25 % improvement, with larger gains only if channels are etched into silicon [S15].
- DARPA ICECool targeted chip-level removal above 1 kW/cm² and 1 kW/cm³ [S44]. A University of Maryland bonded design reached 700 W/cm² at about 30 % vapour quality and 220 W/cm³ [S45]. The 1 kW/cm² target is met only in press-fit, not bonded, form in that work [S45].

### Thermal interface materials (L0)

- Indium ASTM D5470 values at 100 psi: pure indium 0.0514 cm² K/W at 0.004 in bondline (5.14 mm² K/W); 52In/48Sn 0.0390 cm² K/W (3.90 mm² K/W) [S25]. These are bulk test values, not in-package values.
- Computed illustration: 0.0514 cm² K/W over an assumed 8 cm² gives 0.0064 K/W, or 6.4 K at 1000 W. The interface alone then takes about one sixth of a 39 K budget like [S27]; the budget comparison is illustrative.
- Indium markets liquid-metal TIMs for TIM0 and TIM1 [S26]. An in-package liquid-metal value for a GPU is not established; a published GPU stack measurement is missing.

### Facility and technology water classes (L1 interface)

- ASHRAE's fifth edition renamed the liquid classes by upper supply limit: W17, W27, W32, W40, W45 and W+, all with a 2 °C lower limit [S4][S5]. Status: two independent secondary extracts agree; the ASHRAE primary was not read. Treat as assumed.
- Lenovo adopts OCP tiers: Gold 40 to 45 °C, Silver 27 to 32 °C, Bronze 17 °C facility water [S6]. A Lenovo design pairs a W40 facility loop with a W17 technology loop [S6].
- A Lenovo server rated W+ accepts up to 50 °C inlet to the rack [S7].

### Reliability: leaks and quick disconnects (L1)

- The OCP UQD specification v2.0.0 (September 2026) merges UQD and blind-mate UQDB revision 1.0 [S22]. Its leakage limits were not read.
- Vendor rated flows at 5 m/s: UQD02 2.4 L/min, UQD04 9.4 L/min, UQD06 14.7 L/min, UQD08 23.6 L/min [S23]. CPC lists spillage under 0.03 cm³ per disconnect at 0 psi for UQD04 [S24].
- Leak risk concentrates at hoses, fittings, quick connects, manifolds and service actions [S33]. The OCP leak detection white paper notes that a non-conductive fluid shifts the concern from electronic failure to leak awareness [S32].
- Accelerated-ageing reliability methods for quick disconnects are presented by CPC [S34]; numerical failure rates were not visible.
- Quick-disconnect failure rate per hour is not established; field or qualification data are missing.

Table 1 collects the metrics with their sources, in `aic-03-chip-server-cooling.records.yaml`.

| Metric | Value | Source |
|---|---|---|
| Design flow per kW, 10 K rise | 1.5 L/min | [S1] |
| Tray liquid inlet, GB200 class | 45 °C max | [S16] |
| Rack pumping power, GB300 class | 374 W hydraulic (computed) | [S18] |
| Single-phase cold plate, 4 kW | < 0.009 K/W (claim) | [S2] |
| Two-phase cold plate per socket | 4.5 kW, rig-limited (claim) | [S37] |
| Single-phase immersion, 1 kW | 0.039 K/W (claim) | [S27] |
| Two-phase immersion, planar copper | about 15 W/cm² | [S46] |
| Embedded microfluidics | up to 3 × cold plate (claim) | [S13] |
| Indium TIM, 0.004 in | 5.14 mm² K/W | [S25] |
| Air, DGX H100 | 97.8 CFM/kW (computed) | [S35] |

Table 1. Headline metrics. Full rows with levels and basis are in the records file.

## Engineering view

- Cold-plate performance scales with flow, fin pitch and TIM; at 1 kW and above the TIM and spreading resistance take a large share of a 35 to 40 K budget (computed illustrations above).
- Warm supply (W40, W45) removes chillers from the loop but shrinks the junction margin; the margin at a given TDP is not established without a junction limit, which AIC-01 should supply.
- Fine fins (about 50 µm [S42]) tie performance to fluid cleanliness; filtration (25 µm quoted [S41]) and PG25 chemistry control are reliability items.
- Two-phase cold plates trade water risk (refrigerant is dielectric) for a pumped refrigerant loop; absolute per-socket resistance is not established.
- Two-phase immersion is limited both by heat flux (about 15 W/cm² [S46]) and by fluid supply after the PFAS exit [S9][S12].

## Economic view

- Pumping power at rack scale is small: 374 W hydraulic per GB300-class rack (computed from [S18]); rack IT power for that rack is not established here.
- Fluid supply risk: about 80 % of Novec and Fluorinert came from one plant that stopped [S11], and 3M has exited [S9]. Two-phase immersion carries supply and regulatory risk until the EU restriction is final [S43].
- Cold-plate, CDU, quick-disconnect and fluid costs per kW are not established; no public price list was found. Vendor claims of facility PUE 1.08 for two-phase [S53] are unverified.

## CFD cross-reference

Case ids from `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`:

- HT-03 micro-channel: the 50 µm fin gap [S42] and PG25 viscosity ratio [S39] set the next parametric step.
- HT-05 GPU cold plate at 700 W: compare its resistance with the vendor claims [S2][S3] on a stated reference definition.
- HT-06 production cold plate, not run: the 1.5 L/min per kW target [S1] and the 20 kPa plate drop [S17] give one design point; a vendor curve is still missing.
- HT-11 immersion, not run: the 0.039 K/W at 1000 W claim [S27] is a candidate comparison if the test conditions can be read.

## Open questions

- What are the OCP UQD v2.0.0 leakage and Cv acceptance values [S22]?
- What filtration and chemistry limits does the OCP PG25 guideline set [S40]?
- What absolute junction-to-fluid resistance does a two-phase cold plate reach on a production GPU [S21][S52]?
- How does the final EU restriction treat fluorinated heat-transfer fluids [S43]?
- What is the air-cooled ceiling per GPU at a stated chassis airflow?

## Continual improvement

- Next check: open every source in the sources file and change `located_not_read` to `read` only after the value is confirmed on the page.
- Next check: read the ASHRAE Thermal Guidelines fifth edition to replace "assumed" on the W classes.
- Next check: reconcile rack flow and heat load for GB200 and GB300 with AIC-01 and AIC-04 values.
- The conclusions change if a primary read revises the 1.5 L/min per kW target, the 45 °C inlet, or the 15 W/cm² immersion limit.
- The conclusions change if public quick-disconnect failure-rate data appear, or if the EU exempts immersion fluids.
