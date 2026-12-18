# Hydrodynamics industry practice survey

**Teams converge on how to model first-order waves and differ on how to predict resonance and extreme loads.** Panel methods for large hulls and Morison loading for slender members recur across the studies [H3][H6][H19]. In the Offshore Code Comparison Collaboration (OC6), teams reproduced platform motions reasonably well, yet their predictions of dynamic tension in the upwind line varied widely [H3]. Check the response that drives the design, whether that is a motion response amplitude operator (RAO), line tension or local impact pressure.

This survey for #1800 covers conference work from 2022–2025 and developments through 2026. The original review checked H1–H37 on 2026-10-11. The review on 2026-12-17 added H38–H64 and revisited the conference records, benchmark data and software documentation. The [source list](#sources-read) links to the public evidence. Most paper summaries use abstracts. Vendor pages establish capabilities. The case studies show use on particular problems and cannot establish market share or an operator's fleet-wide policy.

## 1. Tool landscape (what's used where)

| Engineering question | Tools used in published work | What was compared or measured | Source |
|---|---|---|---|
| How does a floating production, storage and offloading unit (FPSO) respond to waves? | Ansys Aqwa, WAMIT and HydRA | Added mass, radiation damping and motion RAOs at two loading conditions and five headings. The abstract describes a planned basin comparison. | [H9] |
| How do several connected floats interact? | OREGEN-BEM, WAMIT, Wadam and OrcaWave | Four configurations of a hinged wave energy converter, with experimental data alongside the code comparison | [H41] |
| Which loads matter on a floating wind platform? | OpenFAST, Bladed, OrcaFlex, SIMA, DeepLines Wind and others | OC6 Phase IV compared 19 models from 17 partners against a 1:43 basin model. Table 6 identifies each team's code and hydrodynamic assumptions. | [H3] |
| How do turbine controls, waves and moorings interact? | Bladed coupled to OrcaFlex, or a coupled framework such as QBlade-Ocean | Turbine kinematics, tower loads and line response in a coupled model, with basin validation reported separately for QBlade-Ocean | [H43][H4] |
| How do teams study run-up and roll damping? | Computational fluid dynamics (CFD) in OpenFOAM for run-up, plus CFD free-decay simulations for roll | Monopile run-up and installation-vessel roll damping compared with experiments | [H45][H49] |
| How is response estimated in service? | A regression model coupled to a heading solver | A 2025 preprint reports deployment for real-time monitoring on a turret-moored unit in 400 m water depth. | [H29] |

**From coefficients to motions.** A frequency-domain boundary element method (BEM) solves wave radiation and diffraction. For example, one team converted NEMOH results to WAMIT files with BEMRosetta for OpenFAST. The files separate added mass and damping (`.1`), wave excitation (`.3`) and hydrostatic restoring (`.hst`) [H13][H21]. HydroDyn can represent the history of radiated waves by convolution or a state-space model. It can also combine potential flow for large bodies with Morison drag on individual members [H22]. Other documented routes include OrcaWave into OrcaFlex and Sesam DeepC with Simo and Riflex for coupled floater, riser and mooring analysis [H17][H37].

## 2. Method convergence vs. divergence

**Where practice converges**

- **Start with the geometry.** Teams use panel methods for large volumes where the body scatters waves and strip theory for slender members. Most OC6 teams chose Morison loading for the slender spar structure. Nearly all teams using potential flow added viscous drag [H3][H22].
- **Compare like quantities.** Studies compare first-order coefficients across open and commercial solvers on shared geometries [H6][H12][H13]. Model tests add a separate check on the physical response. DNV's public description of RP-0286 explicitly links basin testing to calibration and validation of coupled wind models [H62].
- **Separate responses by frequency.** A quadratic transfer function (QTF) relates pairs of incident waves to second-order loading. The difference terms include mean and slow drift. The sum terms can excite higher frequencies [H3][H7].

**Where practice diverges**

| Decision | Evidence of disagreement | What to check |
|---|---|---|
| How to model viscous damping | OC6 teams used different wave-stretching methods but held coefficients fixed across cases. In OC7, fitting to motion in waves improved low-frequency predictions. Heave and pitch tuning still varied. [H3][H52][H53] | Compare free decay and wave-driven response by sea state and motion component. |
| Which second-order forces to include | HydroDyn supports full QTFs or a Newman-type approximation for difference frequencies [H22]. Only one OC6 Phase IV participant added both sum and difference forces to its linear potential-flow model [H3]. | Compare the approximation with full QTFs for wave pairs close to resonance. |
| How much coupling to retain | In focused waves, a linear model underestimated surge and pitch [H40]. In a separate FPSO study, omitting free-surface forcing worked for the cases tested, but isolating roll lost important coupling [H48]. | Test each simplification against the relevant motion components. |
| How to represent line dynamics | Quasi-static models missed inertial and hydrodynamic contributions to line loads in OC6 [H3]. A shared-line study found less high-frequency tension content with a quasi-static model [H5]. | Compare tension spectra as well as motion RAOs. |
| When CFD adds value | A blind focused-wave comparison found substantial scatter even between similar methods. One model with CFD-informed viscous terms performed competitively [H30]. | Compare wave generation and the local response against measurements before extrapolating to extremes [H45][H64]. |

**Two research teams used WAMIT differently.** One estimated damping from flow separation at a moonpool entrance and checked gap and vessel motions against basin measurements [H38]. Another estimated roll damping from decay tests and compared several QTF calculations against bichromatic tests [H48]. Both checked resonance against experiments. Their different treatments of damping reflect different mechanisms and hulls. These studies do not identify a preferred method across operators.

## 3. Key state-of-art papers (2024+)

### OMAE and ISOPE proceedings

These 12 papers span the ASME International Conference on Ocean, Offshore and Arctic Engineering (OMAE) and the International Ocean and Polar Engineering Conference (ISOPE). The first seven cover 2024–2025. The five earlier papers give context for the recent work.

| Conference | Problem | Approach | Finding or limit | Source |
|---|---|---|---|---|
| OMAE 2025 | Monopile wave run-up | Christensen et al. compared two OpenFOAM free-surface treatments with measurements and second-order diffraction. | Direct surface description gave closer agreement. The authors identify near-crest velocity and basin wave generation as possible sources of error. | [H45] |
| ISOPE 2025 | Current acting on a wind semi-submersible | Xue et al. simulated the OC4 5 MW system with waves2Foam and a coupled CFD solver at three current speeds. | In the strongest current case, surge offset increased while heave amplitude fell. The wave-facing line saw larger tension oscillations. | [H46] |
| OMAE 2024 | Accuracy for thin and slender geometry | Ancellin and Nguyen compared Capytaine, NEMOH, HAMS and WAMIT on cylinders, a heave plate and multiple bodies. | They added a direct formulation and adjustable Green-function tabulation to Capytaine. The abstract gives no overall error ranking. | [H6] |
| OMAE 2024 | Hinged wave energy converters | Li and Stansby imposed joint constraints in OREGEN-BEM and compared four M4 layouts against tests and three commercial solvers. | They report agreement and use the method to screen further layouts. The abstract gives no numerical error bound. | [H41] |
| ISOPE 2024 | Second-order force on a fixed cylinder | Delizisis et al. compared a semi-analytical solution with Aqwa and viscous CFD in finite depth. | The oscillating forces agreed for the restrained device. Radiation from a moving device remained an open question. | [H42] |
| ISOPE 2024 | Coupled analysis of a 15 MW turbine | Alexandre et al. let Bladed integrate the motion while OrcaFlex calculated hydrodynamic and mooring loads. | They evaluated tower and mooring loads without rebuilding equivalent component models in a single program. | [H43] |
| ISOPE 2024 | Slamming on a cylindrical FPSO | Bai et al. measured local impacts in irregular waves with current across three return periods. | They estimated extreme loads by position on the flare barriers. The abstract gives no universal impact coefficient. | [H44] |
| OMAE 2023 | FPSO in 2,100 m water depth | Sridhar et al. compared Aqwa, WAMIT and HydRA in ballast and loaded conditions, with and without viscous damping. | The abstract outlines the comparison and planned tests. It gives no measured error. | [H9] |
| ISOPE 2023 | Transient response after a focused wave | Zheng et al. used a second-order time-domain model with pontoon drag derived from two-dimensional CFD and spring moorings. | It reproduced low-frequency surge and pitch in the tank. The linear model underestimated the oscillations after the wave passed. | [H40] |
| OMAE 2022 | Moonpool resonance | Ravinthrakumar et al. added linearised damping from inlet separation to WAMIT and compared with a freely floating model. | The correction reduced the overprediction of water motion in the opening and improved vessel response. | [H38] |
| OMAE 2022 | Full QTFs in NEMOH | Kurnia et al. combined quadratic products of first-order quantities with a second-order potential solution. | They checked sum and difference loads against cylinder and hemisphere references and compared a wind platform with published results. | [H7] |
| ISOPE 2022 | Tendon failure on a tension-leg platform | Ren et al. tested a 1:50 model in decay, regular and random wave tests and simulated tendon loss. | Tension rose substantially in the tendons next to the failed one. | [H39] |

**Other conference evidence.** At OTC Houston 2023, Udoh et al. tested a passive rotary damper on a 1:60 model of a 15 MW tension-leg platform in operational and extreme seas. They found attenuation over a broad frequency range and flagged scale effects in the control hardware [H47]. Jonkman's OMAE 2024 presentation described displaced-position wave kinematics and multiple potential-flow bodies in OpenFAST [H8]. The 2026 OMAE study by De Mello et al. tested the FPSO roll simplifications discussed in section 2 [H48]. These three records are outside the proceedings table.

### Journals and emerging methods

| Publication | Result and scope | Source |
|---|---|---|
| Applied Ocean Research (2024) | Kjær et al. compared CFD roll decay with installation-vessel tests. Empirical methods overestimated damping near resonance. Viscous scale effects also inflated damping on the 2 m model. | [H49] |
| Wind Energy Science (2024–2025) | OC6 highlighted dynamic line loads. Simulations of three floater concepts showed how viscous modelling affected low-frequency response. A shared-line array study found discrepancies in pitch and roll spectra when strip theory omitted radiation and scattering. | [H3][H4][H5] |
| Marine Structures (2025) | Ding et al. simulated two fixed barges. Increasing aligned current amplified the peak gap response in beam seas. In head seas the peak fell slightly and moved downstream. | [H50] |
| Journal of Offshore Mechanics and Arctic Engineering (2025) | Wu et al. incorporated a breaking suppression model into a nonlinear solver for a submerged cylinder. Downstream wave harmonics agreed generally with published data. This comparison concerns wave profiles and harmonics, leaving impact pressures unvalidated. | [H51] |
| Ocean Engineering (2025) | Wang et al. report better low-frequency predictions under non-operating conditions in OC7. Filtering pontoon velocity before calculating drag reduced the need to retune damping between sea states. | [H52] |
| Ocean Engineering (2026; preprint read) | Van Essen and Seyffert screened rare events before running expensive simulations. With tuned settings across four cases, including green water and slamming, most probable maxima were within 2–15% of brute-force Monte Carlo estimates using about 1–3% of its high-fidelity simulation time. | [H25] |

**Further reading.** A 2024 conference journal article compares open BEM codes for wave energy devices [H10]. Preprints explore directional focusing in basin tests and CFD [H24], displaced-node kinematics [H27], drag coefficients by frequency band [H28] and the use of total body motion in a nonlinear wave-load model [H26]. Their results are specific to the studied cases.

## 4. Vendor capability matrix

The table compares documented solver options, including NEMOH as an open reference. A capability can depend on the selected solver, release and other settings. The last column links to the documentation through the [source list](#sources-read).

| Tool | Frequency-domain model | Drift and second order | Time domain, coupling or limitation | Source |
|---|---|---|---|---|
| OrcaWave (Orcina) | Solves an integral equation for the diffraction potential. Radiation modes cover six rigid-body degrees of freedom per body. | Full QTFs combine quadratic loads with loads from the second-order potential. | OrcaFlex imports the results. A resonance damping lid cannot be used in the full QTF calculation. | [H17][H54][H55] |
| Ansys Aqwa (2026 R1) | Aqwa-Line computes radiation and diffraction for individual or interacting structures. Aqwa-Fer handles linearised frequency statistics. | The near-field solution is required for full QTFs or interacting structures. | Aqwa-Drift includes slow drift. Aqwa-Naut evaluates nonlinear incident and hydrostatic pressures. Time-domain response can include radiation convolution. | [H36][H57][H58][H59] |
| WAMIT | The v7.4 manual covers low- and higher-order panel methods, multiple bodies and generalised modes. | Mean drift by momentum flux. The vendor documents complete bichromatic, bidirectional second-order analysis for 6S. | Coefficients can feed HydroDyn. Higher panel order describes the numerical approximation and does not establish second-order wave loading. | [H18][H60][H22] |
| HydroD / Wadam (DNV Sesam) | HydroD runs Wadam for stationary structures. Panels for radiation and diffraction can be combined with linearised Morison beams. | Mean drift transfer functions and an optional full second-order solution | Transfers loads to structural analysis. For time-domain seakeeping, Wasim uses Rankine panels on the hull and free surface and supports forward speed. | [H19][H61] |
| HydroStar (Bureau Veritas 8.4.1) | Three-dimensional potential flow, forward speed, side-by-side interaction and generalised modes | The overview does not specify the QTF formulation. | Couples internal tank liquid motion to vessel motion. Check the intended gap model for close vessels. | [H20][H50] |
| NEMOH (Centrale Nantes v3) | First-order potential flow with irregular-frequency removal | Extension computes sum- and difference-frequency QTFs. | An independent study converted output for use in OpenFAST. Its second-order WAMIT comparison covered head seas only. | [H7][H11][H12][H13] |

**Practical checks from vendors and class societies**

- Orcina's L06 example varies body and free-surface resolution to check first- and second-order results. Convergence of first-order loads alone leaves the QTF discretisation unchecked [H56].
- DNV-RP-0286 lists model selection, load cases and basin validation in its public scope [H62]. A DNV team illustrates the division of work between turbine and hydrodynamic solvers in the Bladed–OrcaFlex paper [H43].
- The Bureau Veritas hydrodynamics bulletin covers low-frequency loading in multidirectional seas and tank sloshing [H63]. For semi-submersibles, ABS discusses model tests and numerical estimates of relative deck clearance, including local wave enhancement and run-up [H64]. These sources describe different problems and predate the recent case studies.

## 5. Open-source landscape (NEMOH, Capytaine)

| Tool | Best-supported use in this survey | Limit or dependency | Source |
|---|---|---|---|
| NEMOH v3.0 (GPLv3) | First-order BEM and full QTF studies. The authors compared cylinder, heave-plate, spar and semi-submersible cases with WAMIT, DIODORE and HydroStar. | Independent OC4 results agree more closely at first order than at second order. Check the wave pairs and headings that matter for slow drift. | [H7][H11][H12][H13] |
| Capytaine v3.1.0 (Apache 2.0, November 2026) | Python-based linear BEM for multiple bodies and generalised modes. Includes near- and far-field mean drift, irregular-frequency removal and NetCDF output. | Forward speed is approximate. The feature list documents mean drift but does not establish full off-diagonal QTF capability. | [H6][H14][H15] |
| HAMS (Apache 2.0) | Independent first-order panel calculation using Fortran and OpenMP | Linear frequency-domain analysis | [H6][H16] |
| BEMRosetta (GPLv3) | Inspect meshes and convert coefficients between solver formats | A successful conversion leaves the physical accuracy of the input unresolved. | [H13][H21] |
| OpenFAST HydroDyn | Coupled wind simulations with strip theory, potential flow or both | The frequency-to-time approach requires externally computed panel coefficients. | [H22][H3] |
| WEC-Sim | Time-domain simulation of interacting wave energy devices | Requires MATLAB, Simulink and Simscape Multibody. | [H23] |

**Choosing an open workflow.** For a first-order comparison in Python, start with Capytaine and compare the same hull, depth, reference point and wave headings in a second solver. For slow drift, use NEMOH when the calculation needs interactions between different frequencies. Mean drift alone covers the diagonal of the difference-frequency QTF. In the OC4 example the NEMOH files span 0–180°, but the published second-order WAMIT reference covers only 0°. The remaining headings still need independent checks [H13][H15][H22].

## 6. Benchmarks, code comparisons and blind tests since 2018

| Exercise | Type | Headline | Source |
|---|---|---|---|
| OC6 Phase I (2020) | Basin validation of component loads | Improved load prediction did not always improve moored motions. Subsequent OpenFAST work explored modified drag. | [H1][H2] |
| Blind focused-wave series 2 (2021) | Predictions submitted before comparison with measurements | Heave amplitude was comparatively easy to reproduce. WEC-Sim with CFD-informed viscous terms performed comparably to stronger Navier–Stokes solvers. | [H30][H31] |
| Four-code panel benchmark (2024) | Code comparison | Thin and slender bodies motivated tests of alternative integral equations and Green-function interpolation. | [H6] |
| OC6 Phase IV (2024) | Basin validation of 19 models | Most teams reproduced keel line tension well. Upwind mooring dynamics showed greater scatter. | [H3] |
| NEMOH verification (2023) and independent OC4 comparison (2025) | Code comparison | Good first-order agreement at 0° coexisted with larger second-order deviations. | [H12][H13] |
| OC7 Phase I (2025) | Comparison with measured motions in waves | Sea-state-dependent drag and damping improved some low-frequency predictions. | [H52] |

## 7. Problem areas and incident-driven changes of practice

On 30 December 2015 a wave struck the forward box girder of a semi-submersible, breaking 17 windows. One person died and four were injured. The regulator identified weaknesses in how designers used wave-force calculations. Several estimates of the air gap for the same unit differed [H32][H33].

DNV issued guidance on air-gap prediction in June 2016 and requested updated documentation for about 100 rigs. In some cases it called for modifications or operating limits [H34]. DNV now lists RP-0613 and RP-0614 as the replacements for the air-gap and horizontal impact guidelines [H35]. ABS distinguishes relative deck clearance from local run-up along a column [H64].

## 8. Openly available data and model-test resources

- The OC4 archive provides converted coefficients under CC BY 4.0 [H13]. The NEMOH verification archive describes four test geometries [H12]. See #1839 for the benchmark hull register and [#1799](hydrodynamics-academic-references.md) for the academic inventory.
- The CCP-WSI catalogue lists fixed and floating focused-wave benchmarks [H31]. The series 2 paper reports the blind comparison [H30].
- The 1:43 OC6 and 1:70 FOCAL campaigns are described in public papers [H3][H27]. This review did not verify reuse terms for the underlying measurements.

## 9. Trends, each tied to a source

| Trend | Evidence |
|---|---|
| Moving from free-decay calibration to tests in waves across sea states | [H1][H2][H3][H52] |
| Comparing open and commercial solvers at both first and second order | [H6][H11][H12][H13] |
| Using CFD to estimate viscous corrections for faster models | [H30][H40] |
| Screening rare impacts before committing high-fidelity simulation time | [H25] |
| Testing motion prediction on an operating asset | [H29] |
| Extending second-order theory to account for large body motions | [H26] |
| Coupling specialised turbine and mooring models | [H43] |
| Revising air-gap and wave-impact guidance after an incident | [H32][H34][H35] |

## 10. Gap analysis for a small consultancy with strong open analysis capability

| Area | Verdict | Basis |
|---|---|---|
| First-order diffraction/radiation, hydrostatics, motion transfer functions for stationary floaters | **Open tools support benchmark comparisons** | The published comparisons cover specific shapes [H6][H12][H13]. Capytaine and HAMS offer permissive licences [H14][H16]. |
| Difference-frequency (slow-drift) QTFs | **Open methods usable with independent checks** | NEMOH has published verification against three codes [H12]. The independent head-sea comparison shows larger deviations at second order [H13]. |
| Coupled time-domain floater and mooring analysis | **Check dynamic line loads separately** | Low-frequency platform response and mooring tension present different validation problems [H1][H3]. |
| Forward-speed seakeeping, hydroelastic load transfer to structural models, tank sloshing coupling, side-by-side operations | **Confirm coverage for each operation** | Commercial solvers document specialised options [H18][H19][H20][H61]. Capytaine lists approximate forward speed [H15]. |
| Extreme events (air gap, wave impact, green water) | **Seek validation for the local response** | Class guidance addresses clearance and impact separately [H35][H64]. Blind comparisons show solver scatter [H30]. |
| Independent verification of supplied coefficient sets and transfer functions (format conversion, re-run on an open code, documented differences) | **Reproduce a reference case before comparing files** | Conversion tools exist [H21]. Public comparisons document differences across solvers [H6][H13]. |
| Calibrated mid-fidelity models for low-frequency response (documented viscous tuning against public basin data) | **Check calibration across sea states** | Published work covers modified drag, coupled effects, frequency filtering and sea-state dependence [H1][H2][H4][H28][H52]. |
| Surrogate models for operations (heading, motions, mooring response) | **Plausible, but needs asset data** | The reported deployment used about a million training samples [H29]. |

## Sources read

- [H1] [Robertson et al.: OC6 Phase I: Investigating the underprediction of low-frequency hydrodynamic loads and responses of a floating wind turbine. J. Phys.: Conf. Ser. 1618, 032033, IOP, 2020.](https://backend.orbit.dtu.dk/ws/portalfiles/portal/221107770/Robertson_2020_J._Phys._Conf._Ser._1618_032033.pdf)
- [H2] [Wang, Robertson, Jonkman, Yu: OC6 phase I: Improvements to the OpenFAST predictions of nonlinear, low-frequency responses of a floating offshore wind turbine platform. Renewable Energy 187, 282-301, Elsevier, 2022 (bibliographic record with abstract).](https://ideas.repec.org/a/eee/renene/v187y2022icp282-301.html)
- [H3] [Bergua et al.: OC6 project Phase IV: validation of numerical models for novel floating offshore wind support structures. Wind Energy Science 9, 1025-1051, Copernicus, 2024.](https://wes.copernicus.org/articles/9/1025/2024/)
- [H4] [Behrens de Luna et al.: Quantifying the impact of modeling fidelity on different substructure concepts for floating offshore wind turbines, Part 1. Wind Energy Science 9, 623-649, 2024.](https://wes.copernicus.org/articles/9/623/2024/)
- [H5] [Hall, Carmo, Lozon: Frequency-domain modeling of floating wind arrays with shared mooring lines. Wind Energy Science 10, 3027-3043, 2025.](https://wes.copernicus.org/articles/10/3027/2025/)
- [H6] [Ancellin, Nguyen: Case Studies of BEM Solver Accuracy With the Open-Source Code Capytaine (submission 127995). OMAE 2024, ASME abstract.](https://omae.secure-platform.com/a/solicitations/214/sessiongallery/15622/application/127995)
- [H7] [Kurnia, Ducrozet, Gilloteaux: Second Order Difference- and Sum-Frequency Wave Loads in the Open-Source Potential Flow Solver NEMOH (submission 79163). OMAE 2022, ASME abstract.](https://omae.secure-platform.com/a/solicitations/165/sessiongallery/10383/application/79163)
- [H8] [Jonkman: Recent Floating Wind Modelling Enhancements in OpenFAST (submission 123909). OMAE 2024, ASME presentation only.](https://omae.secure-platform.com/a/solicitations/214/sessiongallery/15604/application/123909)
- [H9] [Sridhar, Sannasiraj, Sundaravadivelu: Hydrodynamic Response Analysis of Ultra-Deep Water FPSO System Using Ansys Aqwa, Wamit, and HydRA (submission 100687). OMAE 2023, ASME abstract.](https://omae.secure-platform.com/a/solicitations/190/sessiongallery/13822/application/100687)
- [H10] [Raghavan, Lavidas, Metrikine: Comparing Open-Source BEM solvers for analysing wave energy converters. J. Phys.: Conf. Ser. 2647, 072002, 2024 (repository record).](https://tethys-engineering.pnnl.gov/publications/comparing-open-source-bem-solvers-analysing-wave-energy-converters)
- [H11] [Release of NEMOH v3.0.0. LHEEA, Centrale Nantes, 2022/2023.](https://lheea.ec-nantes.fr/lheea/news-and-events/release-of-nemoh-v3-0-0)
- [H12] [Kurnia, Ducrozet: NEMOH: Open-source boundary element solver for computation of first- and second-order hydrodynamic loads in the frequency domain (data set). Mendeley Data, 2023.](https://data.mendeley.com/datasets/k9v4hjb5xj/1)
- [H13] [Al-Ghuwaidi, Pribadi: Benchmark study of NEMOH vs WAMIT for the OC4-DeepCwind semi-submersible FOWT (data set, CC BY 4.0). Zenodo, 2025.](https://zenodo.org/records/16940342)
- [H14] [Capytaine documentation, version 3.1.0, November 2026.](https://capytaine.org/stable/)
- [H15] [Capytaine documentation: Features, v3.1.0, November 2026.](https://capytaine.org/stable/features.html)
- [H16] [HAMS repository.](https://github.com/YingyiLiu/HAMS)
- [H17] [OrcaWave help: Introduction. Orcina.](https://www.orcina.com/webhelp/OrcaWave/Content/html/Introduction.htm)
- [H18] [WAMIT home page. WAMIT, Inc.](https://www.wamit.com/)
- [H19] [Frequency domain hydrodynamic analysis of stationary vessels: Wadam. DNV.](https://www.dnv.com/services/frequency-domain-hydrodynamic-analysis-of-stationary-vessels-wadam-2412/)
- [H20] [HydroStar v8.4.1. Bureau Veritas Marine & Offshore, October 2026.](https://marine-offshore.bureauveritas.com/hydrostar-software-powerful-hydrodynamic)
- [H21] [BEMRosetta repository.](https://github.com/BEMRosetta/BEMRosetta)
- [H22] [OpenFAST documentation: HydroDyn user guide.](https://openfast.readthedocs.io/en/main/source/user/hydrodyn/index.html)
- [H23] [WEC-Sim documentation.](https://wec-sim.github.io/WEC-Sim/main/index.html)
- [H24] [Aliyar et al.: Directional focused wave group response of a Floating Wind Turbine: Harmonic separation in experiment and CFD. arXiv 2412.16718, 2024.](https://arxiv.org/abs/2412.16718)
- [H25] [van Essen, Seyffert: Design loads for wave impacts. The Probabilistic Adaptive Screening (PAS) method for extreme non-linear hydrodynamic loads and responses of maritime structures. Ocean Engineering 357, 125440, 2026 (author abstract and journal reference).](https://arxiv.org/abs/2511.23156)
- [H26] [Dermatis et al.: A time-domain approach for motion-explicit evaluation of loads on floating structures in fully nonlinear waves. arXiv 2604.09247, 2026.](https://arxiv.org/abs/2604.09247)
- [H27] [Sarker et al.: Hydrodynamic Modeling Improvements for Floating Offshore Wind Turbines with Validation Results. arXiv 2508.01093, 2025.](https://arxiv.org/abs/2508.01093)
- [H28] [Sakif et al.: Enhanced Hydrodynamic Modeling of Offshore Wind Turbines using Morison's Equation with Frequency-Dependent Coefficients. arXiv 2509.12536, 2025.](https://arxiv.org/abs/2509.12536)
- [H29] [Morris-Thomas, Martens: An application of machine learning to the motion response prediction of floating assets. arXiv 2506.15713, 2025.](https://arxiv.org/abs/2506.15713)
- [H30] [Ransley et al.: Focused wave interactions with floating structures: a blind comparative study. Proc. ICE Engineering and Computational Mechanics 174(1), 46-61, 2021 (repository record).](https://researchportal.bath.ac.uk/en/publications/focused-wave-interactions-with-floating-structures-a-blind-compar/)
- [H31] [CCP-WSI data repository: test cases.](https://www.ccp-wsi.ac.uk/test_cases/)
- [H32] [Investigation of incident with fatal consequences on a mobile unit (investigation summary page). Havtil, 2016.](https://www.havtil.no/en/supervision/investigation-reports/2016/cosl-drilling---coslinnovator---investigation-of-incident-with-fatal-consequences/)
- [H33] [PSA cites air gap inconsistencies in rig damage study. Offshore magazine, 2016.](https://www.offshore-mag.com/vessels/article/16770375/psa-cites-air-gap-inconsistencies-in-rig-damage-study)
- [H34] [Modifications or operational limitations for a limited number of rigs (press release). DNV, 2016.](https://www.dnv.com/news/2016/modifications-or-operational-limitations-for-a-limited-number-of-rigs-77136/)
- [H35] [Offshore technical guidance documents. DNV, 2026.](https://www.dnv.com/maritime/offshore-classification/technical-guidance-otg/)
- [H36] [Ansys Aqwa 2026 R1. Graphical Supervisor Introduction, chapter 1, mapping between solver modules and Workbench analysis types.](https://ansyshelp.ansys.com/public/Views/Secured/corp/v261/en/aqwa_ags/aqwa_ags_intro.html)
- [H37] [Sesam software for mooring and risers. DNV, 2026.](https://www.dnv.com/services/sesam-software-for-mooring-and-risers-2310/)
- [H38] [Ravinthrakumar et al. A Physical-Based Damping Model of Gap and Moonpool Resonance in WAMIT. OMAE 2022, 79673, ASME abstract.](https://omae.secure-platform.com/a/solicitations/165/sessiongallery/10383/application/79673)
- [H39] [Ren et al. Experimental Study of a TLP-Type Floating Offshore Wind Turbine with Tendon Failure. ISOPE 2022, p. 182, proceedings abstract.](https://publications.isope.org/proceedings/ISOPE/ISOPE%202022/data/pdfs_Vol1/135-TPC-0273.pdf)
- [H40] [Zheng et al. Motion Analysis of a Moored Semi-submersible Floating Offshore Wind Turbine in Focused Waves by a Consistent Second-order Hydrodynamic Model. ISOPE 2023, p. 260, proceedings abstract.](https://publications.isope.org/proceedings/ISOPE/ISOPE%202023/data/pdfs/153-2023-FOWT-11.pdf)
- [H41] [Li and Stansby. Hydrodynamic Analysis of Different Configurations of the M4 Wave Energy Converter System Using Oregen. OMAE 2024, 123824, ASME abstract.](https://omae.secure-platform.com/a/solicitations/214/sessiongallery/15621/application/123824)
- [H42] [Delizisis et al. Second-Order Forces on a Cylindrical Wave Energy Converter Using Theoretical, Numerical and CFD Formulations. ISOPE 2024, p. 766, proceedings abstract.](https://publications.isope.org/proceedings/ISOPE/ISOPE%202024/data/pdfs/211-2024-TPC-0598.pdf)
- [H43] [Alexandre et al. Load analysis on the Floating Wind System UMaine Volturn US-S using a novel coupling between two simulation tools Bladed and OrcaFlex. ISOPE 2024, p. 1037, proceedings abstract.](https://publications.isope.org/proceedings/ISOPE/ISOPE%202024/data/pdfs/246-2024-TPC-0882.pdf)
- [H44] [Bai et al. Investigation of Wave Slamming Loads on Cylindrical FPSO through Mooring Model Tests. ISOPE 2024, p. 2749, proceedings abstract.](https://publications.isope.org/proceedings/ISOPE/ISOPE%202024/data/pdfs/490-2024-TPC-0287.pdf)
- [H45] [Christensen et al. Numerical Prediction of Wave-Runup on a Monopile with the Direct Surface Description Method. OMAE 2025, 157440, ASME, conclusion.](https://backend.orbit.dtu.dk/ws/portalfiles/portal/413274672/v003t06a015-omae2025-157440.pdf)
- [H46] [Xue et al. Numerical Analysis of Effects of Wind-Wave-Current Interactions on the Performance of Floating Offshore Wind Turbine. ISOPE 2025, proceedings paper, abstract.](https://dcwan.sjtu.edu.cn/userfiles/143-2025-DCW-054.pdf)
- [H47] [Udoh et al. Model Testing of a Passively Controlled 15 MW Floating Wind Tension Leg Platform. OTC 2023, Houston, 32368-MS, MARIN abstract.](https://www.marin.nl/en/publications/model-testing-of-a-passively-controlled-15-mw-floating-wind-tension-leg-platform)
- [H48] [De Mello et al. Assessing the Performance of a Frequency-Domain Numerical Model for the Prediction of 2nd Order Roll Motions of an FPSO. OMAE 2026, 180863, ASME abstract.](https://omae.secure-platform.com/a/solicitations/267/sessiongallery/23077/application/180863)
- [H49] [Kjær, Shao and Walther. Experimental and CFD analysis of roll damping of a wind turbine installation vessel. Applied Ocean Research 143, 103857, 2024, DTU abstract.](https://orbit.dtu.dk/en/publications/experimental-and-cfd-analysis-of-roll-damping-of-a-wind-turbine-i/)
- [H50] [Ding et al. CFD modeling of three-dimensional gap resonances between side-by-side barges under combined wave and current excitation. Marine Structures 103, 103826, 2025, abstract.](https://backend.orbit.dtu.dk/ws/portalfiles/portal/403862881/1-s2.0-S0951833925000504-main.pdf)
- [H51] [Wu et al. Fully Nonlinear Interaction of Water Waves and a Submerged Cylinder With Wave Breaking Detection and Suppression. Journal of Offshore Mechanics and Arctic Engineering 147(5), 051202, 2025, abstract.](https://backend.orbit.dtu.dk/ws/portalfiles/portal/391847463/omae_147_5_051202.pdf)
- [H52] [Wang et al. OC7 phase I. Toward practical sea-state-dependent modeling of hydrodynamic viscous drag and damping. Ocean Engineering 336, 121745, 2025, SINTEF abstract.](https://www.sintef.no/en/publications/publication/0198cc5d93de-ae7bf5a4-9569-4ef0-923c-64d17cc4e51e/)
- [H53] [IEA Wind TCP. Task 56, Offshore Code Comparison Collaboration 7, Phase I, scope.](https://iea-wind.org/task-56-oc7-project-offshore-code-comparison-collaboration-7/)
- [H54] [Orcina. OrcaWave theory, first-order equations, diffraction and multibody radiation potentials.](https://www.orcina.com/webhelp/OrcaWave/Content/html/Theory,First-orderequations.htm)
- [H55] [Orcina. OrcaWave calculation and output, solve types and resonance damping lid.](https://www.orcina.com/webhelp/OrcaWave/Content/html/Data,Calculationandoutput.htm)
- [H56] [Wilkin. New Full QTF diffraction analysis example, L06. Orcina, 19 November 2025.](https://www.orcina.com/news/new-full-qtf-diffraction-analysis-example/)
- [H57] [Ansys Aqwa 2026 R1. Hydrodynamic Diffraction System, §4.2.](https://ansyshelp.ansys.com/public/Views/Secured/corp/v261/en/wb_aqwa/AQWA_HD_Analysis.html)
- [H58] [Ansys Aqwa 2026 R1. Hydrodynamic Diffraction Settings, §5.11.2.](https://ansyshelp.ansys.com/public/Views/Secured/corp/v261/en/wb_aqwa/AQWA_analysis_options_HD.html)
- [H59] [Ansys Aqwa 2026 R1. Hydrodynamic Response Settings, §5.11.3.](https://ansyshelp.ansys.com/public/Views/Secured/corp/v261/en/wb_aqwa/aqwa_analysis_options_htr.html)
- [H60] [WAMIT User Manual v7.4. Chapters 6–9, panel methods, multiple bodies and generalised modes.](https://www.wamit.com/manualv7.4/images/wamit_v74manual.html)
- [H61] [DNV Sesam. Linear and non-linear hydrodynamic analysis of vessels including forward speed, Wasim.](https://www.dnv.com/services/linear-and-non-linear-hydrodynamic-analysis-of-vessels-including-forward-speed-wasim-2413/)
- [H62] [DNV-RP-0286. Coupled analysis of floating wind turbines, 2019, amended 2021. Public scope and objectives.](https://www.dnv.com/energy/standards-guidelines/dnv-rp-0286-coupled-analysis-of-floating-wind-turbines/)
- [H63] [Bureau Veritas. Hydrodynamics & Mooring Technical Bulletin 2010, overview and contents.](https://marine-offshore.bureauveritas.com/node/269)
- [H64] [ABS. Guidance Notes on Air Gap and Wave Impact Analysis for Semi-Submersibles, May 2020, section 1.](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/current/offshore/249-gn-airgapanalysis-semisubmersibles-2018/air-gap-analysis-gn-may20.pdf)

## Located, not read (kept out of conclusions)

- United States wind laboratory data portals for the OC series and the 1:70 control co-design basin campaign.
- ITTC 2024 Ocean Engineering and Seakeeping committee reports: not searched to a readable page.
- University data set for a first floating-wind comparative study at 1:70 scale: "not found" at the handle returned by search.
- Blind focused-wave series 3 paper (Int. J. Offshore and Polar Engineering 30(1), 2020): repository records only.
- Raghavan et al. 2022 three-code comparison; a university repository study of two open codes against WAMIT with incomplete and overlapped panels: search summaries only.
- Kurnia and Ducrozet journal paper on bi-directional QTFs for wind platforms; companion CFD paper on difference-frequency excitation (Sustainability, 2021).
- Full texts of DNV-RP-0613 and DNV-RP-0614. The public replacement notice is listed separately.
- OMAE papers on CFD credibility for green water and breaking-wave impact, and on a joint-industry CFD verification effort: seen in a reference list only.
- Two-solver comparison in J. Mar. Sci. Eng. 13(12), 2407 (2025). The original review could not access the paper.
