# AIC-03 Chip and server cooling technologies and metrics

Issue: #5855, work package AIC-03. Levels: L0 chip and package, L1 server and tray. Checked 22 Dec 2026.

## Executive summary

Direct-to-chip single-phase cold plates are the production cooling mode for current rack-scale AI trays. Published tray data give a 45 °C liquid inlet on PG25 [S16][S17], and the OCP design target is 1.5 L/min per kW at a 10 K rise [S1]. A GB200 NVL72 rack removes 115 kW by liquid at 130 L/min, which works out to about 1.1 L/min per kW and a 13.2 K rise on PG25 (computed from [S16][S39]), 10.1 % above the OCP 12 K upper value [S1]. Air cooling still serves 8-GPU H100 and H200 systems in 8U chassis, at about 98 to 108 CFM per kW (computed from [S35][S36]). The OCP air-cooling limit for an accelerator module is a nominal 450 W, with about 600 W sought through 3D vapour-chamber heat sinks [S1]. Vendor single-phase cold plates claim under 0.009 K/W at 4 kW and 6 L/min [S2]. A vendor two-phase cold plate reached 4.5 kW per socket, limited by the test rig, not the cooler [S37]. Published two-phase jet impingement directly on a GPU die gives 0.05 to 0.056 K/W [S55][S56]. 3M has stopped making Novec fluids [S12]. Schneider Electric reports that PFAS regulation and the end of Novec production have slowed adoption of two-phase immersion cooling [S12]. Separately, 3M's Belgian plant, in controlled standby from 10 December 2026, stopped production after the Flemish government refused a two-year emissions exemption; 3M has appealed [S57][S64]. No source ties that stop to a loss of immersion-fluid output. Single-phase dielectric cooling now carries a vendor claim of 0.039 K/W at 1 kW [S27]. Embedded microfluidics is at laboratory scale: Microsoft claims up to three times the heat removal of a cold plate [S13]. The OCP quick-disconnect specification sets a fluid-loss limit of 0.02 to 0.07 mL per disconnect, by size [S22]. No public field failure rates were found. All 61 sources were attempted: 51 were checked for the values cited from them, 3 of these (S45, S55, S56) at abstract level only, and 10 could not be opened. The values that rest only on those 10 are marked "unverified".

## Evidence status

All 61 sources were attempted: 51 were checked against the values cited from them (`status: read`), and 10 could not be opened (`status: located_not_read`), usually because the site refused automated access. A source has `status: read` only if its page was opened and each value cited from it was found there. `read` does not mean a full-text review: S45, S55 and S56 were checked at abstract level only, and their entries in the sources file say so. S41 was checked on slide 11 of the webinar deck. Where a page refused access, a readable primary or an equivalent was used if one could be found. Each value that rests only on one of them is marked "unverified" in the text. Standards provisions are marked "assumed" unless two independent sources agree.

## Findings

### Air with vapour chambers (L1)

- NVIDIA lists the DGX H100/H200 as an 8U system with eight GPUs, 1105 CFM front-to-back airflow at 80 % fan PWM, and 38,557 BTU/h heat output [S35].
- Computed from [S35]: 38,557 BTU/h × 0.29307 W per BTU/h = 11.30 kW; 1105 CFM = 0.5215 m³/s; airflow per kW = 97.8 CFM/kW.
- The NVIDIA SuperPOD design guide gives the DGX H100 a maximum power of 10.2 kW [S36]. Computed on that power: 1105 CFM / 10.2 kW = 108 CFM/kW. The two NVIDIA documents disagree on the heat: 11.3 kW heat output against 10.2 kW maximum power.
- Computed air temperature rise across the chassis: 11,300 W / (0.5215 m³/s × 1.2 kg/m³ × 1005 J/kg K) = 18.0 K. Air density and specific heat are assumed handbook values.
- The same design guide requires a minimum of 157 CFM (4.445 m³/min) per kW, in general [S36]. Computed: that airflow gives an 11.2 K air rise per kW (same air properties). The chassis figure (98 to 108 CFM/kW, computed) is below this room-level minimum. The guide states that actual requirements vary with the site's environmental conditions and altitude and with the delta T of each component [S36]; it does not state that the 157 CFM/kW value includes a recirculation or altitude margin, and it treats recirculation separately in its airflow chapter. Site airflow is therefore checked per site.
- An air-cooled 8-GPU HGX H200 tray draws about 6 kW or more [S54]. The whole Supermicro 8U system measured just over 2 kW at idle and about 10 kW at peak [S60].
- The OCP OAI guideline cites an air-cooling limit of 450 W per accelerator module, a nominal value under stated boundary conditions [S1]. Some applications ask for about 600 W by air. The ways named are 3D vapour-chamber and EVAC heat sinks, taller heat sinks and more chassis airflow [S1].
- 3D vapour chambers extend the vapour space into the fins, for 2U to 6U heat sinks [S47] (unverified; page not read). No public per-watt heat-sink curve at a stated airflow was found.

### Single-phase cold plates (L0, L1)

- The OCP OAI liquid cooling guideline names a 10 °C coolant rise, 1.5 L/min per kW, as the typical design target. The band is 7.5 to 12 °C (1.25 to 2.0 L/min per kW), based on PG25 properties. An OAM cold plate operates at about 1 to 2 L/min [S1].
- Computed check for water: 1 kW / (997 kg/m³ × 4180 J/kg K × 10 K) = 1.44 L/min. For PG25 (ρcp = 4,017 kJ/m³ K [S39]): 1 kW / (4,017 kJ/m³ K × 10 K) = 1.49 L/min. Both agree with the 1.5 L/min per kW target [S1].
- The OCP guideline lists straight, pin and offset fins as cold-plate enhancement structures [S1]. For a 1000 W module, 70 to 80 % of power comes from the main chip, or roughly 60 to 80 W/cm² [S1].
- PG25 needs about 4 % more flow than water for the same heat and rise. Its specific heat is about 7 % lower and its viscosity about 2.4 times water at 20 °C [S39]. The source estimates that laminar-passage pressure drop is about 2.5 times water at 20 °C, as a rough upper bound [S39].
- A Grace Blackwell superchip cold plate is listed at 2700 W TDP, 45 °C inlet, 1.8 L/min, under 20 kPa and under 0.03 °C/W, on PG25 with UQD04 connectors [S17]. This is a secondary blog listing. Computed: 2700 W at 1.8 L/min of PG25 gives a 22 K coolant rise.
- A GB200 NVL72 rack document gives a 45 °C maximum liquid inlet, 65 °C maximum return, and up to 130 L/min per rack. The rack needs 115 kW of liquid cooling and 17 kW of air cooling [S16].
- Computed from [S16]: 130 L/min / 115 kW = 1.13 L/min per kW; coolant rise = 60,000 × 115 kW / (4,017 kJ/m³ K × 130 L/min) = 13.2 K, on PG25 properties from [S39]. This is 13.213 / 12 − 1 = 10.1 % above the OCP upper value of 12 K [S1]. The same 115 kW would need 143.1 L/min at 12 K or 171.8 L/min at 10 K (computed).
- A secondary source states that the rack draws 120 to 130 kW of electrical power, and estimates 170 to 195 L/min at a 10 K rise and a 1.5 to 2.5 bar manifold drop [S51]. It gives no liquid fraction. [S16] splits the rack heat into 115 kW to liquid and 17 kW to air, 132 kW in total. The two are compatible: at 10 K, 170 L/min of PG25 carries 4,017 × 170 × 10 / 60,000 = 113.8 kW (computed), which leaves about 6 kW of a 120 kW draw to air. A flow of 179.2 to 194.2 L/min at 10 K (computed) assumes all of the 120 to 130 kW enters the liquid; that assumption is not stated by [S51].
- A Lenovo GB300 NVL72 guide, as cited by [S18], lists 45 °C supply, 177 L/min and 18.4 psi rack pressure drop. At 25 °C supply the same table lists 59 L/min and 2.3 psi [S18]. Lenovo's own guide gives 135 kW TDP, up to 155 kW peak, with about 90 % of the heat to liquid [S62]; its flow table (Table 27) does not tie the rows to a heat load [S62].
- Conditional calculation for [S62], assuming the 90 % liquid split applies to the 45 °C row: 0.9 × 135 = 121.5 kW and 0.9 × 155 = 139.5 kW to liquid; at 177 L/min of PG25 the rises are 10.3 K and 11.8 K (computed, rise = 60,000 × kW / (4,017 × L/min)). Without that assumption the comparison is open: 177 L/min falls in the OCP 7.5 to 12 K band only for 88.9 to 142.2 kW to liquid (computed).
- Computed hydraulic pumping power from [S18]: 177 L/min = 2.95 × 10⁻³ m³/s; 18.4 psi = 126.9 kPa; product = 374 W per rack before pump efficiency.
- Vendor thermal resistance claims:
  - CoolIT: a 4000 W cold plate under 0.009 °C/W, capturing over 97 % of the heat at 6 L/min, with an 8 psi full-loop pressure drop including fittings and quick disconnects [S2]. That the value includes the TIM and is taken from case to inlet rests on the unread technical brief (unverified).
  - Wakefield: a Xeon cold plate with 0.0267 °C/W at 700 W, 45 °C inlet water and 1.6 L/min; Tcase 55.4 °C; water rise 3.5 °C [S3].
- Computed checks on the claims:
  - CoolIT: 4000 W at 6 L/min of PG25 gives a 10.0 K rise; 4000 W × 0.009 K/W = 36 K [S2].
  - Wakefield: the listed case and inlet temperatures give (55.4 − 45) / 700 = 0.015 K/W, not 0.0267 K/W [S3]. 700 W at 1.6 L/min of water gives a 6.3 K rise, not 3.5 K. The sheet's definitions are not stated, so its figures are not comparable as published.
- Production cold-plate fin gaps are about 50 µm, and tighter designs are expected [S42]. An OCP webinar slide lists "NVIDIA CDU requirements: 25 µm filtration" [S41, slide 11]. No NVIDIA document was read for it, so it is unverified as an NVIDIA specification.
- The OCP PG25 guideline (revision 2.0, September 2026) gives filtration guidance, not requirements [S40]:
  - fluid makers filter at 50 µm or finer, with 25 µm or finer preferred;
  - sidestream filtration takes 5 to 15 % of the flow, filtering the whole volume at least once in 24 h;
  - sidestream filtration is strongly recommended above 250 gallons of fluid;
  - CDU inline filters are typically 25 or 50 µm.
- The same guideline lists representative values for new PG25 [S40]:
  - pH 8.0 to 10.5 (non-OAT) or 7.0 to 10.5 (OAT);
  - chloride under 5 ppm, sulfate under 10 ppm, hardness under 25 ppm;
  - freeze point −13 to −10 °C.
- For flush water, the same guideline gives conductivity under 25 µS/cm and bacteria under 100 CFU/mL [S40].
- Jet impingement:
  - direct-on-die two-phase jet impingement with R1233zd(E) on an NVIDIA V100 gave 0.056 °C/W junction to coolant. An air-cooled plate gave 0.1709 °C/W, so the jet is 67 % lower (computed) [S55]. The theoretical pumping power was 0.172 W, against 39.9 W of fan power, over 200 h of stable operation [S55];
  - a lid-compatible multi-jet manifold on a V100 at up to 300 W reached 0.05 K/W at 37.5 °C saturation [S56].
- Single-phase jet-impingement and pin-fin resistance at GPU scale, under the same conditions, was not found.

### Two-phase cold plates (L0, L1)

- Accelsius states that a GPU-socket test vehicle reached 4,500 W, stopping at the power limit of the test rig, not the cooler. A second test cooled a 250 kW rack with an in-row two-phase CDU [S37]. These are vendor claims.
- A secondary source repeats an Accelsius claim of 0.020 °C/W per socket and a facility PUE target of 1.08 [S53]. These are unverified vendor claims.
- Accelsius reports third-party tests on an eight-B200 server over about 40,000 operating points [S38]:
  - junction temperatures 9 °C lower than the factory single-phase system;
  - 14 °C lower when facility water flow rises from 1.5 to 3.0 L/min;
  - two-phase with 54 °C facility water matches single-phase with 45 °C water.
- The 48 % lower thermal resistance figure rests on the white paper itself [S58], which was not read (unverified). These are vendor-sponsored claims.
- A cut sheet gives 0.080 °C cm²/W at 500 W/cm² and 0.8 L/min per kW for a two-phase cold plate on R515B. It lists R1336mzz(Z) and R1233zd(E) as compatible [S19]. This is a vendor claim.
- A pumped two-phase system with a 160 kW in-row CDU on R-134a was tested with heaters of 250 to 2500 W per cold plate [S52]:
  - the highest cold-plate resistance, case to saturation temperature, was 0.012 °C/W;
  - the peak heater case temperature was 56.4 °C;
  - the highest exit vapour quality was 58 %.
- R1233zd(E) has a GWP of 1 and was tested in a server sled with two 1000 W thermal test vehicles [S21] (unverified). Microchannel tests of R1233zd(E) and R1234ze(E) reached 640 kW/m² (64 W/cm²) at up to 30 kg/h [S20] (unverified).

### Immersion and the PFAS exit (L1)

- 3M announced in December 2022 that it would exit all PFAS manufacturing by the end of 2025, including fluorinated fluids [S8]. Schneider Electric states (May 2026) that 3M has phased out production of chemicals such as Novec [S12]. That the exit was completed at the end of 2025 rests on an unread 3M page [S9] (unverified).
- In March 2022 3M halted PFAS production at its Zwijndrecht, Belgium, plant under an emissions order [S11][S63]. Trade press then reported the plant as 80 % of the world's semiconductor coolant output, a coolant used in chip-manufacturing processes such as etching; EE Times attributes the figure to Business Korea [S63], and Supply Chain Dive gives it without attribution [S11]. Neither establishes a share of two-phase immersion fluid or of Novec alone. On 10 December 2026 3M placed the site in controlled standby and planned production there until 2029, with earlier closure if it did not obtain a temporary exemption from Flemish emission limits by 12 December [S57]. Flemish environment minister Jo Brouns refused the two-year exemption for volatile organic compound emissions shortly before that deadline; 3M stopped production at the site at once and, as reported on 22 December 2026, has appealed [S64]. The appeal outcome is not established. PFAS production there stopped in 2023 to 2024 [S57]. This is separate from the EU PFAS restriction below.
- Schneider Electric states that no PFAS immersion ban exists yet. Schneider Electric reports that PFAS regulation and the end of Novec production have slowed adoption of two-phase immersion cooling [S12]. Galden, a replacement, is itself a PFAS [S10] (unverified).
- EU universal PFAS restriction:
  - RAC published its final opinion in March 2026, and SEAC adopted its final opinion unanimously; ECHA had published it by 14 December 2026 [S43];
  - the next step is a Commission proposal [S43];
  - the exact dates (RAC 2 March 2026, SEAC draft 10 March 2026) rest on an unread source [S59] (unverified);
  - how heat-transfer fluids for immersion are treated is not established; the opinion text was not read.
- Commercial two-phase immersion on planar copper spreaders delivers about 15 W/cm² [S46]. The same paper targets over 100 W/cm² with lotus-type porous copper and Galden HT-55 [S46]. Critical heat flux of non-polar dielectrics is below about 20 W/cm² [S50].
- Computed illustration: a 1000 W device on an assumed 8 cm² spreader face gives 125 W/cm². This is about eight times the 15 W/cm² practical limit [S46], so two-phase immersion needs boiling enhancement or a larger area at this power. The 8 cm² area is assumed; AIC-01 gives package areas.
- Single-phase dielectric: Iceotope claims 0.039 K/W at 1000 W and 7.01 L/min [S27]:
  - fluid to Tcase, on an Intel thermal test vehicle with Shell S3X at 40 °C;
  - constant from 250 to 1000 W;
  - 11.4 % better than a like-for-like tank-immersion forced-flow heat sink.

  This is precision (chassis-level) liquid cooling, not tank immersion. Computed rise: 1000 W × 0.039 K/W = 39 K.
- Submer and Intel describe a forced-convection heat sink for single-phase immersion. It targets about 1000 W and above, where natural convection reaches about 400 W [S28].
- PAO 4 cSt is a listed single-phase coolant [S29] (unverified). Thermal ageing changes the dissipation factor and resistivity of mineral, PAO and ester coolants. In the base-oil ageing test (ester L759, 100 °C, six months) breakdown voltage changed little, 77 to 76 kV; aged with server hardware materials it fell from 77 to 56 kV, 27.3 % lower (computed) [S30].

### Embedded microfluidics (L0)

- Microsoft states that laboratory-scale in-silicon channels remove heat up to three times better than cold plates, depending on workload and configuration. Microfluidics also cut the maximum silicon temperature rise in a GPU by 65 % [S13][S14]. These are company claims.
- Corintis believes its cold-plate approach improves results by at least 25 %. It expects up to tenfold gains if channels are carved into the silicon [S15]. These are company claims.
- DARPA ICECool targeted chip heat flux above 1 kW/cm² and hot spots above 5 kW/cm² [S44].
- The fundamentals metrics also included superheat below 30 K, vapour quality above 90 %, pressure drop below 10 % of absolute pressure, and 1 kW/cm³ heat density [S45].
- University of Maryland FEEDS coolers [S45]:
  - a press-fit chip exceeded 1 kW/cm² at 45 % vapour quality;
  - bonded chips reached 700 W/cm² at about 30 % vapour quality and 220 W/cm³.

  Neither met the 90 % vapour quality metric.

### Thermal interface materials (L0)

- Indium Heat-Spring values at 100 psi: pure indium 0.0514 cm² °C/W at 0.004 in thickness (5.14 mm² K/W); 52In/48Sn 0.0390 cm² °C/W (3.90 mm² K/W). Indium's bulk conductivity is 86 W/m K [S25]. These are bulk test values, not in-package values.
- Computed illustration: 0.0514 cm² K/W over an assumed 8 cm² gives 0.0064 K/W, or 6.4 K at 1000 W. The interface alone then takes about one sixth of a 39 K budget like [S27]; the budget comparison is illustrative.
- Indium markets liquid metals for TIM0 and TIM1 on CPUs and GPUs, liquid above 7.6 to 17 °C [S26]. An in-package liquid-metal value for a GPU was not found.
- Direct-on-die jet cooling removes the TIM altogether: 0.056 °C/W junction to coolant on a V100 [S55].

### Facility and technology water classes (L1 interface)

- ASHRAE's fifth edition (2021) renamed the liquid classes by upper supply limit: W17, W27, W32, a new W40, W45 and W+ [S5][S6]. Compliance with a class means full, unthrottled operation across it [S5]. Status: two independent sources agree, and the ASHRAE reference card lists the same classes [S61].
- The earlier W1 to W4 classes had a 2 °C lower limit [S4][S5]. The ASHRAE fifth-edition reference card gives a 2 °C minimum water temperature for all renamed classes [S61].
- The same card describes W32 and W40 as typically operated without chillers in most locations, though some locations may still require chillers; W45 and W+ are typically operated without chillers [S61].
- Lenovo adopts OCP tiers for facility water: Gold 40 to 45 °C, Silver 27 to 32 °C, Bronze 17 °C [S6]. A Lenovo Gold design pairs a W40 facility loop with a W17 technology loop for rear-door heat exchangers [S6]. The Gold diagram includes an optional chiller as an intermediate heat extraction stage [S6].
- The Lenovo SD650 V3 tray is rated W45: up to 45 °C inlet to the rack, 4.4 bar maximum, 1.0 to 3.0 L/min per tray by processor. Its water-cooled power supplies are rated W+: up to 50 °C inlet [S7]. Fill water is filtered at 50 µm [S7].

### Reliability: leaks and quick disconnects (L1)

- The OCP UQD specification v2.0.0 (effective 22 September 2026) merges UQD and blind-mate UQDB revision 1.0 [S22]. For sizes 02, 04, 06 and 08 it sets:
  - maximum operating pressure 6.89 bar(g), minimum burst 20.68 bar(g);
  - rated flow 2.27, 6.44, 11.36 and 17.79 L/min;
  - minimum Cv 0.30, 1.1, 2.2 and 3.6;
  - maximum fluid loss per disconnect 0.02, 0.03, 0.04 and 0.07 mL;
  - at least 5,000 coupling cycles;
  - operating temperature 5 to 65 °C;
  - 10-year service life.
- The OCP specification does not set a maximum flow. It directs the user to the QD supplier, with a general recommendation to limit flow to the volume derived from the minimum cross-section at 5 m/s [S22]; this is guidance. Separately, its seal washout test (9.1.5) runs 20 coupling cycles in each direction at twice rated flow, 12.88 L/min for size 04 (computed: 2 × 6.44), at 6.9 bar(g) and 60 °C, with no leakage or seal washout as acceptance [S22]. Its hydrostatic leak test holds pressure for at least 3 minutes with no visible leakage [S22].
- Danfoss lists flows at 5 m/s of 2.4, 9.4, 14.7 and 23.6 L/min for UQD02 to UQD08, and states that this reference flow is not the maximum allowable flow [S23]. Its rated flows are 2.1, 6.4, 11.4 and 17.8 L/min, its Cv values 0.33, 1.37, 2.37 and 5.32, and its maximum fluid loss 0.007, 0.01, 0.022 and 0.03 cm³ [S23]. These are vendor values.
- CPC lists spillage under 0.03 cm³ per disconnect at 0 psi for UQD04 [S24] (unverified). This matches the OCP limit for size 04 [S22].
- The OCP leak detection white paper states that each connection point is a potential leak risk [S32]. With a non-conductive fluid, the concern shifts from electronic failure to leak awareness [S32].
- Schneider Electric names manufacturing defects in hoses and fittings, design issues and corrosion as causes of leaks [S33].
- CPC presents accelerated-ageing reliability methods for quick disconnects [S34] (unverified; no values used).
- Quick-disconnect failure rate per hour was not found; field or qualification data are missing.

Table 1 collects the metrics with their sources, in `aic-03-chip-server-cooling.records.yaml`.

| Metric | Value | Source |
|---|---|---|
| Design flow per kW, 10 K rise | 1.5 L/min | [S1] |
| GB200 NVL72 rack, liquid | 115 kW at 130 L/min; 1.13 L/min per kW (computed) | [S16] |
| Tray liquid inlet, GB200 class | 45 °C max | [S16] |
| Rack pumping power, GB300 class | 374 W hydraulic (computed) | [S18] |
| Single-phase cold plate, 4 kW | < 0.009 °C/W at 6 L/min (claim) | [S2] |
| Two-phase cold plate per socket | 4.5 kW, rig-limited (claim) | [S37] |
| Two-phase jet on die, V100 | 0.056 °C/W | [S55] |
| Single-phase dielectric, 1 kW | 0.039 K/W (claim) | [S27] |
| Two-phase immersion, planar copper | about 15 W/cm² | [S46] |
| Embedded microfluidics | up to 3 × cold plate (claim) | [S13] |
| Indium TIM, 0.004 in | 5.14 mm² K/W | [S25] |
| UQD04 fluid loss per disconnect | 0.03 mL max | [S22] |
| Air, DGX H100 | 97.8 CFM/kW (computed) | [S35] |
| Air, accelerator module limit | 450 W nominal | [S1] |

Table 1. Headline metrics. Full rows with levels and basis are in the records file.

## Engineering view

- Cold-plate performance scales with flow, fin pitch and TIM. At 1 kW and above, the TIM and spreading resistance take a large share of a 35 to 40 K budget (computed illustrations above). Direct-on-die cooling removes the TIM [S55].
- Warm supply (W40, W45) can enable chiller-free operation where site conditions permit [S61]; some W40 locations still need chillers [S61], and a Lenovo Gold design keeps an optional chiller [S6]. Warm supply also shrinks the junction margin. The margin at a given TDP is not established without a junction limit, which AIC-01 should supply. The vendor claim that two-phase at 54 °C matches single-phase at 45 °C [S38] is one route to warmer water.
- Rack flow follows heat and design rise together. 130 L/min for 115 kW gives 13.2 K, 10.1 % above the OCP 12 K upper value [S1][S16]. The GB300 row of 177 L/min at 45 °C supply [S62] falls in the 7.5 to 12 K band only if 88.9 to 142.2 kW goes to liquid; on Lenovo's 90 % liquid split of 135 to 155 kW it gives 10.3 to 11.8 K (conditional, computed). Supply temperature alone does not set the rise.
- Fine fins (about 50 µm [S42]) tie performance to fluid cleanliness. Filtration (25 µm [S40]; listed as an NVIDIA CDU requirement on a webinar slide [S41]) and PG25 chemistry (pH, chloride, sulfate [S40]) are reliability items.
- Two-phase cold plates trade water risk for a pumped refrigerant loop, since the refrigerant is dielectric. Published resistances are 0.012 °C/W on heaters [S52] and 0.05 to 0.056 K/W on a V100 die [S55][S56]. These are not on the same reference points.
- Two-phase immersion is limited by heat flux (about 15 W/cm² [S46]). Schneider Electric reports that PFAS regulation and the end of Novec production have slowed adoption of two-phase immersion cooling [S12].
- Quick disconnects now have an open acceptance basis [S22]. The basis is per coupling cycle and in a short hydrostatic test; it is not a field failure rate.

## Economic view

- Pumping power at rack scale is small: 374 W hydraulic per GB300-class rack (computed from [S18][S62]), about 0.3 % of 121.5 to 139.5 kW to liquid on the conditional split above. Table 27 does not tie the flow row to a heat load [S62].
- Facility water flow is a cost lever for two-phase. Raising it from 1.5 to 3.0 L/min widened the claimed advantage from 9 to 14 °C [S38]. Accelsius also claims about 4 % annual energy saving per 1 °C of warmer facility water [S38]; this is unverified.
- Fluid supply risk: 3M has stopped making Novec fluids [S12], and its Belgian plant stopped production after an emissions exemption was refused, which 3M has appealed [S57][S64]. No public share of two-phase immersion fluid supply was found. Two-phase immersion carries supply and regulatory risk until the Commission proposal is final [S43].
- Cold-plate, CDU, quick-disconnect and fluid costs per kW were not found; no public price list was found. A vendor facility PUE target of 1.08 for two-phase [S53] is an unverified claim.

## CFD cross-reference

Case ids from `docs/domains/cfd/cfd-programme-2026-12-cases.yaml`:

- HT-03 micro-channel: the 50 µm fin gap [S42] and PG25 viscosity ratio [S39] set the next parametric step.
- HT-05 GPU cold plate at 700 W: compare its resistance with the vendor claims [S2][S3] on a stated reference definition. The Wakefield sheet gives one 700 W, 45 °C, 1.6 L/min point, but its resistance does not match its listed temperatures [S3].
- HT-06 production cold plate, not run: the 1.5 L/min per kW target [S1], the 20 kPa plate drop [S17] and CoolIT's 4 kW, 6 L/min, 8 psi loop point [S2] give design points. A vendor curve is still missing.
- HT-11 immersion, not run: the 0.039 K/W claim [S27] now has stated test conditions: 1000 W, 7.01 L/min, Shell S3X at 40 °C, fluid to Tcase. It is a candidate comparison.
- Proposed for AIC-13: a two-phase jet impingement case against the V100 data, 0.05 to 0.056 K/W [S55][S56].

## Open questions

- How does the EU Commission proposal treat fluorinated heat-transfer fluids [S43]?
- What absolute junction-to-fluid resistance does a two-phase cold plate reach on a production B200 or GB200 [S38][S58]?
- What is the air-cooled ceiling per GPU at a stated chassis airflow, beyond the 450 W nominal module limit [S1]?
- What thermal resistance definition do the Wakefield and CoolIT sheets use [S2][S3]?
- Are there public field failure rates for quick disconnects?

## Continual improvement

- Next check: read the ten `located_not_read` sources, or replace them. These are S9, S10, S20, S21, S24, S29, S34, S47, S58 and S59. Most refuse automated fetches. A browser read would lift the "unverified" marks.
- Next check: the outcome of 3M's appeal against the refused Zwijndrecht exemption [S64].
- Next check: read the SEAC final opinion and any Commission draft for heat-transfer fluids.
- Next check: reconcile rack flow and heat load for GB200 and GB300 with AIC-01 and AIC-04 values; a Lenovo statement of the heat load behind Table 27 would close the GB300 comparison. The 11.3 kW against 10.2 kW DGX H100 heat figures also need one value across notes.
- The conclusions change if a primary read revises the 1.5 L/min per kW target, the 45 °C inlet, or the 15 W/cm² immersion limit.
- The conclusions change if public quick-disconnect failure-rate data appear, or if the EU exempts immersion fluids.
