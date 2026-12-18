# Mooring industry practice survey

Survey for #1807. The initial review covered M1–M48 on 2026-10-11. The follow-up on 2026-12-17 added M49–M68 and checked the conference and incident evidence.

**Key finding.** Agreement on vessel motion can conceal disagreement on dynamic line tension [M45]. In two investigations of parted lines, testing the recovered links revealed different causes, hydrogen embrittlement in one case and probable crown fatigue in the other [M67]. Check line response separately from hull response and retain inspection and material records alongside the model.

- **Read** means the cited page, abstract or identified part of a report was examined. The [source list](#sources-read) identifies the evidence for each claim. Search summaries alone are marked *(unverified)*. Items under “Located, not read” do not support the conclusions.
- Vendor data describe particular products. Catalogue examples do not establish project capacities. References to priced standards and guidance use public catalogue descriptions.
- References prefixed with `#1806` use the separate numbering of the [academic inventory](mooring-academic-references.md).

## 1. What practitioners do today (workflows and tool classes)

**1.1 Analysis chain.** Practitioners use three types of analysis.

| Tier | What it is | Who is on record using or offering it |
|---|---|---|
| Quasi-static / frequency-domain screening | Catenary statics, linearised stiffness, frequency-domain motions | Sesam Mimosa, described by DNV as "static and dynamic analysis of moored vessels and mooring systems" [M35]; BV Ariane, "static, time-domain based, multi-body", using catenary line models [M36][M37]; open-source MoorPy (quasi-static, catenary) [M26][M27]; MAP++ (static cable library) [M29]; RAFT with MoorPy for floating wind arrays [M33] |
| Time-domain de-coupled or coupled line dynamics | Lumped-mass or finite-element lines driven by, or coupled to, vessel motion | OrcaFlex (lumped-mass line model) [M9]; Sesam DeepC built on Simo and Riflex for coupled floater, mooring and riser analysis [M35]; MoorDyn (lumped-mass) coupled to OpenFAST, FAST.Farm, WEC-Sim and DualSPHysics [M25] |
| Monitoring-driven assessment | Measured position/motion plus a numerical model in place of load cells | MARIN MoniMoor JIP (2022, three years) [M40]; a physics-based condition monitoring system applied to a pilot floating wind park [M42]; operator-deployed machine-learning predictor on a turret-moored unit [M47] |

**1.2 Where the tiers disagree.** Two comparisons show why the output being checked matters.
- In the OC6 Phase IV validation (17 partners, 19 numerical models, 1:43 basin test of a tetrahedral-spar floating wind unit) platform motions were estimated "reasonably", but the authors report "a significant dispersion in the dynamic loading for the upwind mooring line" across participants [M45].
- In the 2025 frequency-domain array model verification, differences in tension against the time-domain reference are attributed to the quasi-static mooring model omitting drag and line dynamics; shared-line tension standard deviations show the largest relative differences [M33].
- A 2025 journal comparison reporting 40 to 50 % higher peak tensions from a fully dynamic line model than from a quasi-static one was seen only in a search summary *(unverified, publisher page refused access; unread list)*.

**1.3 Fatigue.** Current research examines both chain condition and loading history.
- BV lists the MoorLife JIP, aimed at reducing uncertainty in chain fatigue life through corrosion-state quantification, variable-amplitude loading and finite-element models with residual stress [M37].
- OTC 2026 carries a ClassNK/University of Tokyo paper on out-of-plane and in-plane bending effects on chain fatigue from scaled tank tests, and a paper on fatigue damage during installation and retrieval of drag anchors (titles only read) [M39].
- Mean-load and corrosion effects on chain fatigue (NTNU/SINTEF work) and a TWI study on grade R4 versus R5 in seawater were located but not readable (unread list), so no finding is drawn from them here.

**1.4 Integrity practice.** Public guidance and operational reports increasingly emphasise risk-based inspection throughout service.
- The 2015 DeepStar study (two years, started December 2013) reported the annual probability of single-line failure at about 20 times what mooring codes typically assume and multiple-line failure at about 400 times; fatigue was the leading mechanism; single-line failures cost roughly USD 3 to 15 million each; the resulting guideline introduced risk-based inspection and was released to API as the basis of a mooring integrity recommended practice [M32].
- DNV-RP-E308 (edition 2021-10) covers integrity management over design, manufacture, installation and operation, including life extension and relocation [M30].
- A July 2026 trade interview with an installation contractor's senior engineer states the shift to risk-based programmes that combine inspection, engineering assessment, monitoring data and remaining-life evaluation, with photogrammetry, subsea measurement tools and digital twins as aids, and the caution that these "do not replace engineering judgment or physical inspection" [M31].
- A 2023 Norwegian regulator audit of two production floaters found no non-conformities but five improvement points, including "low reliability for detection of anchor line rupture" on one unit and no continuous measurement and logging of line stretch on either [M3]. Line-failure detection therefore remains an open item even on a mature shelf.

## 2. Vendor capability matrix (published properties and the page they come from)

| Vendor / product family | Published capability | What to confirm for a project | Source |
|---|---|---|---|
| Vryhof STEVPRIS Mk6 | Drag anchor with three fluke settings for a range of clay strengths | Fluke setting and uplift allowance for the intact and damaged load angles | [M10][M11] |
| Vryhof STEVSHARK REX | Four settings and an optional ballasted fluke for hard clay, dense sand and cemented carbonate | Site-specific penetration, drag distance and holding capacity | [M13] |
| Vryhof STEVMANTA | Vertical load anchor with single-line or double-line installation | Installation load and transition to vertical loading | [M12] |
| Bridon-Bekaert Spiral Strand | Permanent mooring wire with opposed helical layers and internal corrosion protection. The catalogue lists 60–147 mm sizes and separate sheathed weights in air and seawater. | Grade, sheath, termination and axial stiffness. The reviewed wire catalogue did not establish a Bridon offshore chain range. | [M50][M51] |
| Ramnäs chain | Preferred production range of 76–165 mm. The catalogue separates proof and break loads by grade and describes flash weld recording and proof testing of each link. | Link geometry, grade, test certificates and heat treatment traceability | [M14][M15][M16][M52] |
| Vicinay Marine chain | Grades R3 through R6 and diameters up to 220 mm across plants | Availability of the requested grade and size at the selected plant | [M17][M18][M19] |
| Sotra Anchor & Chain | Stocks new and used equipment including stud and studless chain. At 76 mm the catalogue lists 126 kg/m with studs and 116 kg/m without. | Link type, certificate, remaining section and service history for used stock | [M20][M53][M54] |
| Lankhorst Offshore polyester | Cabral 512 uses a 12×1 construction. The supplier reports less twist and slightly higher stiffness and breaking strength than the earlier GAMA98 deepwater design. | Load history, working stiffness and length change after peaks | [M22][M23][M55][M59] |
| Bexco DeepRope | High-tenacity polyester, subrope stiffness tests, installation trials and quayside reel handling | Assembly test basis, segment lengths and installation loads | [M21] |

**Installation evidence.** In a Vryhof trial at 1,430 m, the crew cross-tensioned two STEVSHARK anchors and read a load pin through an acoustic link. Bubbles and noise interrupted some transmissions. Depth readings were more reliable than pitch and strain [M49]. A useful installation record separates measured force from inferred anchor movement and identifies gaps in telemetry. The vendor case note supplements the product pages. Access to the full manual and a separate technical bulletin series remains unverified.

**Rope selection.** Lankhorst also discusses nylon for shallower permanent moorings and identifies internal abrasion, marine growth ingress, seabed contact and damage at steel interfaces as research topics [M24]. Section 4 covers a nylon field trial and a separate polyester operating case.

**Open substitutes for vendor tables.** The following sources supply preliminary properties for screening.
- OrcaFlex line-type wizard, chain: mass per length 19.9 d^2 (studless) and 21.9 d^2 (stud link) te/m, axial stiffness 0.854e8 d^2 and 1.01e8 d^2 kN, with d in metres (units are stated on the page for the stud-link values); normal drag coefficient 2.4 / 2.6 on diameter d; axial drag 1.15 / 1.4 on d/pi; normal added mass 1.0, axial 0.5; outer contact diameter 3.35 d / 3.6 d; seabed friction "typically 0.4 to 0.8" [M7]. The contact diameters match the chain maker's published link widths [M15]. At 0.076 m the mass formulae give about 115 kg/m studless and 126 kg/m stud link, close to the 116 and 126 kg/m catalogue entries [M54]. That comparison checks mass only.
- OrcaFlex rope/wire wizard covers nylon, polyester and polypropylene (8-strand) and 6x19 wire with fibre or wire core, as functions of nominal diameter, "based on data from a catalogue published by Marlow Ropes Ltd (1995)", with the advice to use supplier data where available [M8]. The 6x19 model does not describe the spiral strand in [M50].
- MoorPy ships "a library of mooring component property and cost coefficients" and reference properties for common line materials and anchor types under a BSD-3-Clause licence [M26][M27]. The coefficient page itself returned "not found", so values are not quoted.

## 3. Software comparison (named in the public record; no ranking implied)

| Tool | Class | Line model and scope, as stated | Licence | Source |
|---|---|---|---|---|
| OrcaFlex (Orcina) | Time domain | Lumped-mass lines with spring segments, clump weights and buoyancy. Chain and rope wizards support initial line definition | Commercial | [M7][M8][M9] |
| Sesam Mimosa | Static and dynamic | Composite lines, slow drift and maximum dynamic tension. Imports transfer functions and drift coefficients from Wadam. | Commercial | [M35][M56] |
| Sesam DeepC (Simo + Riflex) | Coupled time domain | Non-linear analysis of single or multi-body floaters with moorings and risers | Commercial | [M35] |
| Ariane (BV), v8.2.8 of July 2026 | Static and time domain | Multi-body analysis with drift loads, thrusters and fenders for side-by-side and jetty mooring | Commercial | [M36] |
| Ansys AQWA | Coupled hydrodynamics and mooring | Dynamic composite catenary elements include drag, mass, elastic tension and bending. Vessel motion and cable forces interact in both directions. This formulation assumes a flat seabed with nodal springs. | Commercial | [M48][M57] |
| MoorDyn v2 | Time domain | Lumped-mass dynamics, point-mass and rigid-body objects, Morison hydrodynamics; couples to OpenFAST, FAST.Farm, WEC-Sim, DualSPHysics. A 2024 summary of the wind-energy coupling adds synthetic-rope visco-elasticity, non-linear springs, dynamic cables, buoyancy cans, seabed friction and line-loss events | BSD-3-Clause | [M25][M28][M43] |
| MoorPy | Quasi-static | Catenary equilibrium and stiffness matrices using semi-analytic Jacobians. Platform hydrostatics are linear. | BSD-3-Clause | [M26][M27] |
| MAP++ | Static | Cable loads and geometry through an API | Apache 2.0 | [M29] |
| RAFT (with MoorPy) | Frequency domain | Floating wind dynamics with quasi-static moorings, including array studies with shared lines | Apache 2.0 | [M33][M68] |

**Choosing a model.** The open-source options cover static cables (MAP++), equilibrium (MoorPy), floating wind response (RAFT) and line dynamics (MoorDyn). For a layout sweep, compare restoring curves and equilibrium offsets in MoorPy or Mimosa. When line inertia, drag or a sudden loss of restraint matters, compare the fairlead tension history in a dynamic model. Match pretension, unstretched lengths, rope stiffness and seabed assumptions before comparing solvers. Check mean, peaks and spectra separately [M33][M45][M57][M59].

## 4. Conference papers, 2022–2026

The table summarises public abstracts and opening pages. OMAE numbers refer to ASME technical paper entries. The final column gives questions for a design review.

| Conference and paper | Method and finding | Review question | Source |
|---|---|---|---|
| ISOPE 2022 · TPC-0686 · Pan & Cheng | OpenFAST simulations isolated wind and wave loading on a 15 MW spar. Wind speed dominated tension fatigue at this site. Wind alone generally gave higher fatigue loads than combined forcing. | Does the same ranking hold for the local wind and wave distribution? | [M58] |
| ISOPE 2023 · TPC-0632 · Gabrielsen et al. | The authors tracked length and stiffness in an operating taut polyester system. A new peak load can leave permanent extension and change mean tension and storm offset. | Which peak loads and winch adjustments occurred since installation? | [M59] |
| OMAE 2024 · 126265 · Kamizawa | A one-year field trial paired two taut lines with two buoy-and-sinker catenaries on a 1:9 floater in about 20 m of water. Both used nylon between chain sections. The abstract describes motion monitoring but gives no service-life estimate. | How do measured excursions compare with the design response for each layout? | [M60] |
| OMAE 2025 · 157068 · Silva | Simulated line and thruster losses on a drilling unit affected the eight-point layout more than the twelve-point layout. Higher mean tension stiffened the remaining fibre ropes and amplified the dynamic response. | Does the damaged case update rope stiffness as loads redistribute? | [M61] |
| OMAE 2025 · 157554 · Das | The authors synchronised position and motion measurements to estimate line loads with a physics model on a pilot wind farm. They updated properties for creep and corrosion. The abstract gives no error distribution. | Which independent measurements can test the inferred loads? | [M42] |
| OTC 2025 · OTC-35814-MS · Sirkis et al. | Three ten-turbine optimisation runs combined MoorPy, wake modelling, cable routing and soil-dependent anchor sizing. Allowing several anchor types changed the resulting free layout. | Would fixing the anchor type too early exclude a lower-cost layout? | [M62] |
| OMAE 2026 · 175535 · Wei | In session 09-02-02, frequency- and time-domain models of a shared 2×2 array both showed several low-frequency response peaks. The single-turbine reference had one dominant peak. | Can the analysis resolve the coupled surge and sway modes? | [M63] |
| OMAE 2026 · 180753 · Kim | In session 09-02-03, the authors passed interlink moments into a local fracture model. Adding in-plane and out-of-plane bending accelerated crack growth relative to axial cycling alone. | Are link rotation and local flaws represented at the critical location? | [M64] |

**Other proceedings.** OTC programmes list further work on failure detection, top-chain replacement and diverless cutting in 2025 [M38], and anchor installation fatigue, marine growth and remote inspection in 2026 [M39]. These titles establish topics only. The search found no verifiable 2022–2026 Deep Offshore Technology (DOT) mooring programme.

### Other research and presentations

The following items are outside the conference paper count.

- The OMAE 2024 OpenFAST presentation described rope viscoelasticity, line-loss events and seabed friction [M43].
- Journal comparisons cover shared-line spectra [M33] and scatter in dynamic tension [M45]. Section 1.2 summarises the results.
- Subscale tests found polyester stiffer and less susceptible to creep than nylon at 30–60% of breaking strength. Missing stiffness units limit quantitative reuse [M44].
- A 2025 preprint describes a motion and tension predictor for a turret-moored unit [M47]. The authors withdrew a separate chain fatigue preprint [M34].

## 5. Benchmarks, code comparisons, round robins since 2018

| Exercise | Headline | Source |
|---|---|---|
| OC6 Phase IV (2024) | 19 models; wide spread in upwind-line dynamic tension, good agreement on keel-line tension | [M45] |
| Array model versus time-domain farm model (2025) | Mean offsets and fairlead tensions agree; quasi-static lines miss drag and dynamics in tension spectra | [M33] |
| Blind focused-wave test with taut-moored bodies (2021, reported under #1800) | Wide scatter even among like methods; mooring load was one of the compared quantities | see #1800 note |
| Open-source versus commercial line dynamics (2016, older than the window) | Fairlead loads from two open modules "largely equivalent" to the commercial reference | *(unverified, search summary; unread list)* |

No multi-participant mooring round robin for oil and gas units (as opposed to floating wind) was found on an open page. That absence is itself a finding: public cross-code evidence is concentrated in the wind-energy collaborations.

## 6. Problem areas and incident-driven changes

- **High-strength chain on mobile units.** A DNV review commissioned by the Norwegian regulator (published December 2022) covers 18 incidents, mostly on that shelf, with hydrogen embrittlement as the most probable leading mechanism and four contributing factors: material susceptibility, chain handling, high tensile load, and hydrogen from cathodic protection. It notes little systematic research and no established best practice [M1][M2]. The report PDF (which names the grades) could not be read.
- **Detection of a failed line** remains weak in practice [M3], and operators are publishing new detection technology [M38].
- **Codes versus observed failure rates.** See the DeepStar figures in 1.4 [M32].
- **Floating wind redundancy.** The Carbon Trust programme's fifth phase (2024) ran a moorings redundancy, reliability and integrity project that "clarifies what redundancy means" for three-cluster systems with one or two legs per cluster [M4]; the following phase (2025) developed an integrity management strategy for commercial-scale farms and studied marine growth prevention [M5]. Both summary PDFs were located but not readable.
- **OGUK / OEUK guidance.** Offshore Energies UK lists Mooring Integrity Guidelines Issue 3 for floating production, storage and offloading vessels. The catalogue describes a 2013–14 revision that incorporated incident lessons. The priced text was outside this review [M6].
- **UK Health and Safety Executive (HSE).** The Mooring Integrity Joint Industry Project (JIP) ran its second phase in 2008–2012 with 35 participants. RR1090 summarises the work. The companion reports cover remotely operated vehicle inspection (RR1091), wear calculation (RR1092), monitoring (RR1095) and the effects of wear and corrosion (RR1096) [M65][M66].
- **MIRP attribution.** No public output could be verified under the exact name “Mooring Integrity Reliability Project” (MIRP). HSE identifies its own JIP by name [M65]. The DeepStar study [M32] and MARIN MoniMoor [M40] also have separate identities.
- **Joint-industry work in progress** (class society list): remote subsea detection of corrosion and fatigue damage in chain towards a digital twin; chain fatigue life uncertainty; nylon rope behaviour and degradation; fatigue-accumulation monitoring; real-time line-health feedback [M37]; monitoring without load cells [M40].

### Two chain failures with different causes

The [mooring incident seeds](../../knowledge/seeds/mooring/README.md) identify the reports and evidence to retain for each case. The Bureau of Safety and Environmental Enforcement (BSEE) lists both reports by date [M67].

| Public investigation | Observation and probable cause | Operational lesson |
|---|---|---|
| AC 25, July 2021, line 4 | The crew felt the spar shake. The recovered link had high hardness and low toughness. BSEE attributed fracture to hydrogen embrittlement and identified heat treatment as a likely factor. | Trace adjacent links to production records. A visual survey of the other lines found no anomalies, yet hardness tests near the break found elevated readings. |
| MC 941 A, June 2023, line 9 | A scheduled underwater inspection revealed slack. Analysis pointed to fatigue starting at the crown. Corrosion of the fracture surface prevented confirmation of a hydrogen contribution. | Check how quickly monitoring can distinguish slack from ordinary excursions. Review access to repair services, since BSEE identified contractor availability as a source of delay. |

## 7. Openly available data and models

- Line-property coefficient sets: section 2 [M7][M8][M26].
- Reference floating wind designs and shared-mooring cases in a public code organisation (five repositories listed) [M28].
- Validation data from the wind collaborations (basin tests with mooring tensions) [M45]; access conditions were not confirmed.
- The [chain degradation review](ffs-mooring-chain-degradation-screen.md) identifies a published series of full-scale chain fatigue tests under its reference S1. This survey found no equivalent full-scale rope series.

## 8. Trends, each tied to a source

| Trend | Evidence |
|---|---|
| Risk-based, life-cycle integrity management replacing fixed-interval inspection | [M30][M31][M32] |
| Monitoring by motion/position plus model, instead of load cells | [M40][M42] |
| Machine-learning surrogates for tension and fatigue, some in operation | [M47]; research stage [M34] |
| Floating wind driving shared lines, shallow-water nylon, redundancy definitions and farm-scale integrity strategy | [M33][M24][M4][M5] |
| Material limits of very high-strength chain under scrutiny | [M1]; hydrogen-service alloy R&D at a chain maker [M19] |
| Open-source line dynamics maturing (visco-elastic rope, line-loss events) | [M25][M43] |

Regulatory status that could not be verified on an open page: a 2024 fourth edition of the API stationkeeping practice, a 2019 API mooring integrity management practice reaffirmed in 2025, and the safety-factor and consequence-class content of the floating wind structure standard *(all unverified; unread list)*. The 2018 press release for the latter confirms only that its scope runs to "mooring and anchors of the complete wind farm" [M41].

## 9. Gap analysis for a small consultancy with strong open analysis capability

| Area | Verdict | Basis |
|---|---|---|
| Concept and screening (catenary statics, stiffness, offsets, array layouts) | **Open methods meet concept and screening needs** | MoorPy and MAP++ cover static line response [M26][M29]. RAFT supports array studies [M68] with a published time-domain comparison [M33] |
| Line dynamics for extreme and fatigue tension | **Cross-check dynamic tension predictions** | MoorDyn models dynamic lines [M25]. The spread in predicted tensions [M45] warrants a second model or sensitivity study. |
| Component properties (break load, stiffness, fatigue curves, anchor capacity) | **Obtain certified component data** | Published tables [M51][M52][M54] support screening. Final inputs depend on the certified assembly and site-specific anchor capacity [M13] |
| Code-compliant design reports for class approval | **Confirm the approval basis** | The public tool descriptions in section 3 do not establish class acceptance. Confirm the rules, verification evidence and reporting format for the project. |
| Integrity: detection of line failure and tension estimation from motion data | **Validate detection performance** | A regulator identified detection issues [M3]. Joint projects [M37][M40] and a pilot [M42] explore indirect monitoring. Validate alarms against known events. |
| Second opinion / independent verification of mooring analyses | **Check assumptions independently** | Compare predicted tensions across models [M45] and document the basis of the failure assumptions [M32]. |
| High-strength chain material assessment (hydrogen embrittlement) | **Include metallurgical testing** | Hardness, toughness and fracture evidence distinguish mechanisms that can give similar symptoms [M1][M67]. |

## 10. Cross-reference to existing knowledge seeds

Start with the [chain failure records](../../knowledge/seeds/mooring/README.md) for the two cases in section 6. The [chain degradation screen](../domains/asset-integrity/mooring-chain-degradation-screen.md) records dimensional evidence and flags unresolved mechanisms. Diameter measurements alone cannot distinguish the causes in those records.

| Question | Existing research entry | Related evidence here |
|---|---|---|
| How do inspection findings affect the integrity review? | [#1806 M1](mooring-academic-references.md#a-textbooks-handbooks-and-guidance-documents) and [degradation mechanisms](ffs-mooring-chain-degradation-screen.md#2-damage-mechanisms-that-drive-the-work) | [M65][M67] |
| How do local flaws and bending affect chain fatigue? | [#1806 M37–M40](mooring-academic-references.md#f-fatigue-cycle-counting-chain-t-n-data-out-of-plane-bending) | [M64] |
| What changes rope stiffness in service? | [#1806 M18–M22](mooring-academic-references.md#c-synthetic-polyester-rope-behaviour) | [M59][M61] |
| What controls anchor selection and installation? | [#1806 M30–M31](mooring-academic-references.md#e-anchors-and-embedded-chain) | [M49][M62] |
| How can line dynamics be checked? | [#1806 M16](mooring-academic-references.md#b-line-statics-and-dynamics) | [M45][M63] |

## Sources read

- [M1] Usability and suitability of high strength mooring chains (project report page). Norwegian Ocean Industry Authority (Havtil), 2022. https://www.havtil.no/en/explore-technical-subjects2/technical-competence/reports-from-projects/2022/usability-and-suitability-of-high-strength-mooring-chains/
- [M2] DNV investigates mooring lines failures. Offshore magazine, 2022. https://www.offshore-mag.com/business-briefs/equipment-engineering/article/14287387/dnv-investigates-mooring-lines-failures
- [M3] Audit report: follow-up of anchoring systems on two production floaters. Havtil, 2023. https://www.havtil.no/en/supervision/audit-reports/2023/aker-bp--skarv-and-alvheim--follow-up-of-anchoring-systems/
- [M4] Floating Wind Joint Industry Programme: Phase V summary report (landing page). Carbon Trust, 2024. https://www.carbontrust.com/our-work-and-impact/guides-reports-and-tools/floating-wind-joint-industry-programme-phase-v-summary-report
- [M5] Floating Wind Stage 3 Phase 1 summary report (landing page). Carbon Trust, 2025. https://www.carbontrust.com/our-work-and-impact/guides-reports-and-tools/floating-wind-stage-3-phase-i-summary-report
- [M6] Mooring Integrity Guidelines, Issue 3 (catalogue page). Offshore Energies UK, undated. https://oeuk.org.uk/product/mooring-integrity-guidelines-issue-3/
- [M7] OrcaFlex help: Chain. Orcina, current web help. https://www.orcina.com/webhelp/OrcaFlex/Content/html/Chain.htm
- [M8] OrcaFlex help: Rope/wire. Orcina. https://www.orcina.com/webhelp/OrcaFlex/Content/html/Ropewire.htm
- [M9] OrcaFlex help: Lines. Orcina. https://www.orcina.com/webhelp/OrcaFlex/Content/html/Lines.htm
- [M10] Anchors (product overview). Delmar Vryhof, 2026. https://delmarvryhof.com/products/anchors/
- [M11] STEVPRIS Mk6 product page. Delmar Systems, 2026. https://delmarsystems.com/products/anchors/stevpris-mk6/
- [M12] STEVMANTA product page. Delmar Systems, 2026. https://delmarsystems.com/products/anchors/stevmanta/
- [M13] STEVSHARK REX product page. Delmar Systems, 2026. https://delmarsystems.com/products/anchors/stevshark-rex/
- [M14] Products. Ramnäs Bruk, 2026. https://ramnas.com/products/
- [M15] Studless mooring chain. Ramnäs Bruk, 2026. https://ramnas.com/products/mooring-chains/studless/
- [M16] Downloads (list of 17 documents). Ramnäs Bruk, 2026. https://ramnas.com/downloads/
- [M17] Home page. Vicinay Marine, 2026. https://www.vicinaymarine.com/
- [M18] Marine and mooring chains manufacture. Vicinay Marine, 2026. https://www.vicinaymarine.com/business-units/marine-and-mooring-chains-manufacture/
- [M19] Key R&D projects. Vicinay Marine, 2026. https://www.vicinaymarine.com/business-units/engineering-and-innovation/research-and-development/key-rd-projects/
- [M20] Chains (product category and table index). Sotra Anchor & Chain, 2026. https://www.sotra.net/products/chains
- [M21] Deepwater mooring (Bexco). Bekaert, 2026. https://ropes.bekaert.com/gb/en/bexco/industries/oil-and-gas/deepwater-mooring
- [M22] Home page. Lankhorst Offshore, 2026. https://www.lankhorstoffshore.com/
- [M23] Deepwater mooring: rope selection. Lankhorst Offshore, 2026. https://www.lankhorstoffshore.com/markets/deepwater-mooring/rope-selection
- [M24] Nylon ropes for floating wind taut and semi-taut moorings: a progress report. Lankhorst Offshore, 2025. https://www.lankhorstoffshore.com/about-us/news-events/nylon-ropes-for-fowt-taut-and-semi-taut-moorings-a-progress-report
- [M25] MoorDyn documentation. MoorDyn project, current. https://moordyn.readthedocs.io/en/latest/
- [M26] MoorPy documentation. United States national laboratory (wind software stack), current. https://moorpy.readthedocs.io/en/latest/
- [M27] MoorPy repository. https://github.com/NREL/MoorPy
- [M28] FloatingArrayDesign organisation (repository list). https://github.com/FloatingArrayDesign
- [M29] MAP++ documentation. https://map-plus-plus.readthedocs.io/en/latest/
- [M30] DNV-RP-E308 Mooring integrity management (catalogue page, edition 2021-10). DNV. https://www.dnv.com/energy/standards-guidelines/dnv-rp-e308-mooring-integrity-management/
- [M31] Mooring integrity requires life-cycle thinking as deepwater projects grow more complex. Offshore magazine, 2026. https://www.offshore-mag.com/subsea/article/55393856/intermoor-mooring-integrity-requires-life-cycle-thinking-as-deepwater-projects-grow-more-complex
- [M32] DeepStar mooring study to form basis of new API RP. Offshore magazine, 2015. https://www.offshore-mag.com/business-briefs/equipment-engineering/article/16758300/deepstar-mooring-study-to-form-basis-of-new-api-rp
- [M33] Hall, Carmo, Lozon: Frequency-domain modeling of floating wind arrays with shared mooring lines. Wind Energy Science 10, 3027-3043, 2025. https://wes.copernicus.org/articles/10/3027/2025/
- [M34] Ludot et al.: Data-driven surrogate models for real-time fatigue monitoring of chain mooring lines in floating wind turbines (preprint, withdrawn). Wind Energy Science Discussions, 2025. https://wes.copernicus.org/preprints/wes-2024-162/
- [M35] Sesam software for mooring and risers. DNV, 2026. https://www.dnv.com/services/sesam-software-for-mooring-and-risers-2310/
- [M36] Ariane: advanced mooring software. Bureau Veritas Marine & Offshore, 2026. https://marine-offshore.bureauveritas.com/node/362
- [M37] Mooring integrity (research and development page). Bureau Veritas Marine & Offshore, 2026. https://marine-offshore.bureauveritas.com/research-development/mooring-integrity
- [M38] Technical programme session: Technological Advancements in Mooring Systems Design, Failure Detections and Repair Case Studies. Offshore Technology Conference, 2025. https://2026.otcnet.org/2025-technical-program/technological-advancements-in-mooring-systems-design-failure-detections-and-repair-case-studies
- [M39] Technical programme session: Advances in Floating Systems, Design, Monitoring, and Integrity Management. Offshore Technology Conference, 2026. https://2027.otcnet.org/2026-technical-program/advances-in-mooring-systems-design-monitoring-and-integrity-management
- [M40] MoniMoor JIP. MARIN, 2022. https://www.marin.nl/en/jips/monimoor
- [M41] Press release on the revised floating wind turbine structure standard and certification guideline. DNV, 2018. https://www.dnv.com/news/2018/dnv-gl-launches-revised-design-standard-and-new-certification-guideline-for-floating-wind-turbines-130237/
- [M42] Advanced Sensors and Digital Twin Technology for Reliable Mooring Integrity Assessment Through Physics Based Models (submission 157554). ASME OMAE 2025 session gallery. https://omae.secure-platform.com/a/solicitations/246/sessiongallery/20278/application/157554
- [M43] Recent Floating Wind Modelling Enhancements in OpenFAST (submission 123909). ASME OMAE2024 session gallery. https://omae.secure-platform.com/a/solicitations/214/sessiongallery/15604/application/123909
- [M44] Zeng et al.: Mechanical behavior of synthetic fiber ropes for mooring floating offshore wind turbines. PLoS One 20(2), e0318190, 2025. https://pmc.ncbi.nlm.nih.gov/articles/PMC11801622/
- [M45] Bergua et al.: OC6 project Phase IV: validation of numerical models for novel floating offshore wind support structures. Wind Energy Science 9, 1025-1051, 2024. https://wes.copernicus.org/articles/9/1025/2024/
- [M47] Morris-Thomas, Martens: An application of machine learning to the motion response prediction of floating assets. arXiv 2506.15713, 2025. https://arxiv.org/abs/2506.15713
- [M48] Aqwa product page. Ansys (Synopsys), 2026. https://ansys.synopsys.com/products/structures/ansys-aqwa
- [M49] Vryhof. Testing anchoring procedures by using STEVTENSIONER with acoustic telemetry, project case. https://delmarsystems.com/project-case-testing-anchoring-procedures-by-using-stevtensioner-with-acoustic-telemetry/
- [M50] Bridon-Bekaert. Bridon Spiral Strand, permanent mooring lines. https://ropes.bekaert.com/gb/en/home/products/spiral-strand
- [M51] Bridon-Bekaert. Offshore Energy catalogue, spiral strand, pp. 60–61. https://ropes.bekaert.com/content/dam/bridon-bekaert/en/product-catalog/pdfs/brochures/Offshore%20Energy%20-%20Bekaert2024.pdf#page=60
- [M52] Ramnäs. Product catalogue, quality control and proof and break load tables, PDF pages 3 and 8. https://ramnas.com/wp-content/uploads/2012/11/Ramnas-Technical-Broschure.pdf
- [M53] Sotra Anchor & Chain. Offshore moorings, stock and services. https://www.sotra.net/markets/offshore/
- [M54] Sotra Anchor & Chain. Catalogue, weight for stud link and studless chain, p. 18. https://www.sotra.net/wp-content/uploads/2021/08/Catalogue-8.pdf#page=18
- [M55] Lankhorst Offshore. Deepwater Moorings, the first 25 years, 2024. https://www.lankhorstoffshore.com/about-us/news-events/deepwater-moorings-lankhorst-first-25-years-the-drive-for-innovation
- [M56] DNV. Mimosa, mooring system and individual mooring line analysis. https://www.dnv.com/services/mooring-system-and-individual-mooring-line-analysis-mimosa-2313/
- [M57] Ansys. Aqwa Theory Manual, 2025 R2, §9.7 Dynamic Composite Catenary Mooring Line. https://ansyshelp.ansys.com/public/Views/Secured/corp/v252/en/aqwa_thy/aqwathy_moorfend_dynamiccatenary.html
- [M58] Pan & Cheng. Sensitivity Analysis of Mooring Tension Fatigue for a 15 MW Spar-type Floating Offshore Wind Turbine. ISOPE 2022, TPC-0686. https://publications.isope.org/proceedings/ISOPE/ISOPE%202022/data/pdfs_Vol1/146-TPC-0686.pdf
- [M59] Gabrielsen et al. Polyester Mooring Lines – Change-in-Length and Stiffness Properties in Operation. ISOPE 2023, TPC-0632. https://publications.isope.org/proceedings/ISOPE/ISOPE%202023/data/pdfs/285-2023-TPC-0632.pdf#page=1
- [M60] Kamizawa (presenter). The Field Test of a Shallow-Water Mooring System for FOWT Using Nylon Synthetic Fiber Ropes. OMAE 2024, 126265. https://omae.secure-platform.com/a/solicitations/214/sessiongallery/15869/application/126265
- [M61] Silva (presenter). Survivability Analysis of a MODU Platform With Fibre Ropes and Automatic Thruster-Assisted Mooring, Intact and Damaged Conditions. OMAE 2025, 157068. https://omae.secure-platform.com/a/solicitations/246/sessiongallery/20240/application/157068
- [M62] Sirkis et al. Floating Offshore Wind Farm Array Optimization considering Mooring Lines, Anchors, and Array Cables. OTC 2025, DOI 10.4043/35814-MS. https://research-hub.nlr.gov/en/publications/floating-offshore-wind-farm-array-optimization-considering-moorin-2/
- [M63] Wei (presenter). Low Frequency Dynamic Response of Floating Offshore Wind Farms With Shared Mooring Systems. OMAE 2026, 175535. https://omae.secure-platform.com/a/solicitations/267/sessiongallery/23516/application/175535
- [M64] Kim (presenter). Characterisation of Localised Flaws in FOWT Mooring Chains Under In-Plane and Out-Of-Plane Bendings via Engineering Critical Assessment. OMAE 2026, 180753. https://omae.secure-platform.com/a/solicitations/267/sessiongallery/23520/application/180753
- [M65] UK HSE. Research report series 1001 to 1100, entries RR1090–RR1098. https://www.hse.gov.uk/research/rrhtm/1001-1100.htm
- [M66] FABIG. HSE RR1090, Mooring integrity for floating offshore installations, Phase 2 summary. https://www.fabig.com/external-publications/hse-rr1090/
- [M67] BSEE. District Investigation Reports, entries 07-18-2021 (AC 25) and 06-19-2023 (MC 941 A). See sections 17–19 in each linked accident report. https://www.bsee.gov/what-we-do/incident-investigations/offshore-incident-investigations/district-investigation-reports
- [M68] NLRWindSystems. RAFT repository, model description and licence. https://github.com/NLRWindSystems/RAFT

## Located, not read (kept out of conclusions)

- HSE full reports RR444 and RR1090–RR1098. The index and Phase 2 summary are covered separately [M65][M66].
- DNV report 2022-1060 for the Norwegian regulator (PDF, 7.4 MB): https://www.havtil.no/contentassets/a55d5b8c269b4d7e9dc164b781ef2022/2022_1060-rapport-usability-and-suitability-of-high-strength-mooring-chains-rev.-1-signed.pdf
- Carbon Trust Phase V collated summary (PDF, 55 pages) and Stage 3 Phase 1 summary (PDF, 82 pages): https://www.carbontrust.com/sites/default/files/2024-03/Collated-Summary-Report.pdf and the link on [M5].
- Energy Institute, Guidance for the management of mooring integrity part 1: chain systems (2021): access refused.
- OTC-25273 (2014 industry survey of failures and pre-emptive replacements) and the consultancy summaries of it: "not found" or paywalled.
- API stationkeeping practice (fourth edition, 2024) and mooring integrity management practice (2019, reaffirmed 2025): retailer listings in search summaries only.
- Floating wind structure standard (2021 edition): consequence classes and factors seen only on third-party slides.
- ABS fibre-rope guidance notes (June 2021) and position-mooring requirements (2022/2023): PDFs.
- Industry drilling-contractor safety alert 24-3 (2024) on a moored semi-submersible losing lines in a storm and United States safety alerts 259 and 296.
- Australian regulator information paper on mooring integrity: timed out.
- Vryhof anchor manual and brochure behind a request form.
- NTNU doctoral thesis (2023) and SINTEF papers on mean-load and corrosion effects in chain fatigue; TWI report 1135/2020 on high-strength chain in seawater: records opened but no abstract text returned.
- MDPI J. Mar. Sci. Eng. 13(12) 2407 (2025), two-solver comparison including mooring peak tensions: access refused.
- National-laboratory deep-water shared-anchor report (2025): host did not resolve.
- MoorDyn features/theory pages and MoorPy coefficient page: "not found".
- OTC 2025/2026 paper abstracts for [M38][M39] (titles only read).

## Coverage

The survey uses **67 source entries** and summarises **8 conference papers**. The unread list contains **16 groups**. Sections 2, 4 and 6 record gaps in vendor coverage, DOT proceedings and MIRP attribution.
