# Viscous Roll Damping of Barges and Ships, Analysis Report

**Document:** I-0500-RD, revision 5 (living report). **Family:** engineering report, diffraction and vessel motions.

| Rev | Date | Description |
|---|---|---|
| 5 | 12 Nov 2026, 17:19 UTC (11:19 CST) | Generic report: the literature review (r1) and the Chakrabarti (2001) evaluation (r4) combined into one document; project data moved out; benchmark acceptance bands, recommendation matrix, method survey, charts and the roll damping database added |
| 4 | 12 Nov 2026, 00:16 UTC (11 Nov, 18:16 CST) | Chakrabarti (2001) evaluation after the calculator's code review |
| 3 | 11 Nov 2026, 23:55 UTC (17:55 CST) | Chakrabarti (2001) evaluation after review-gate run 2 |

Earlier revisions and the internal review record are in Appendix E.

**Prepared:** Naval Architect Deckhand. **Checked:** Editor Deckhand (technical review and review gate, Appendix E). **Approved:** Vamsee Achanta (pending).

**Status:** internal living report. It is updated as new tests, CFD results and papers arrive; each update adds a row to Appendix E. Any outward use of this report needs the approval of the internal naval architecture mentor reviewer first.

## 1 Executive Summary

### 1.1 Purpose

A diffraction solver such as OrcaWave or AQWA gives only the wave (radiation) part of roll damping. Near the roll natural period of a ship or barge, the viscous parts govern the response, and they must be added as an external damping. This report gives the methods that estimate them, checks the digitalmodel calculator against published numbers and measurements, and states which method and which damping value to use for each type of hull and condition. It is a generic report: a project applies it in its own project document.

### 1.2 Key results

The roll damping of a generic barge at 10 deg roll is shown by method in Figure 1.1. The findings are summarized below:

- The bilge shape decides the method. For the 0.90 m sharp rectangle at B/T 6, the sharp-cornered barge formula (Ikeda, Fujiwara and Katayama 1993, Chakrabarti 2001 eq. 35) gives 8.59 % at 10 deg and 12.88 % at 15 deg with the roll axis at the waterline. The 10.6 % decay fit spans declining amplitudes and remains ungraded. On a rounded-bilge box (R/T 0.31) it is 6 to 14 times the measurement [[R]], while the sectional Ikeda formula stays below the measured total and within 0.6 percentage points of it [[G]];
- Of the paper's ten printed numbers, three are reproduced within their bands [[G]] and one is close [[A]]. The six others [[R]] lack the inputs the paper does not print, or show its misprinted eq. 25;
- On the generic barge (L 100 m, B/T 6.0, sharp bilge, no keels), the viscous damping by eq. 35 is 19.2 % of critical at 10 deg, 9.6 % at 5 deg and 28.8 % at 15 deg. It is proportional to roll amplitude. Above 10 % it carries the house warning for resonant roll;
- The result is most sensitive to the assumed roll inertia: a 10 % change in kxx changes the percentage by 17 % to 23 % (sensitivity factor -1.7 to -2.3). Amplitude and linearisation frequency follow with a factor of 1.0;
- The published practice band for a sharp-bilge barge without keels is about 6 % to 13 % of critical total damping at 5 to 10 deg for B/T 4 to 6, rising to about 18 % at 15 deg (Journée fit, G at the waterline; Gu and Day 10.6 % from a 15 deg release at B/T 6). ABS gives 10 % viscous as a default when no data exist; no other code gives a number;
- Ikeda-family barge formulas overestimate damping on wide, shallow, high-KG hulls above B/T about 8 (Kjaer et al. 2024). There a test or CFD is needed;
- The online survey of 12 Nov 2026 added eight entries to the method landscape (marked † in Table 5.2). One is in common use for barges and not yet in digitalmodel: the Robinson and Stoddart bilge vortex-shedding model built into AQWA;
- The benchmark data, the acceptance bands and the recommendation matrix are kept as maintained tables in digitalmodel `data/roll_damping/` (PR #3966, open) and in the wiki (PR #1016, open), not only in this report.

{{FIG:methods}}

***Figure 1.1 – Roll damping of the generic barge by method, 10 deg, [study script, Appendix D]***

### 1.3 Recommendations

- Choose the method by scenario from Table 6.4. State the bilge radius, KG, roll inertia, added inertia and amplitude with every value;
- Add only the viscous part to the solver. Iterate the amplitude with the response in the governing sea state;
- Where the result governs, or the hull is wide, shallow or high-KG, confirm the damping by a decay test or 2-D CFD forced roll;
- Grade every new comparison against the bands of Table 4.3 and add it to the benchmark table.

The governing guidance is ITTC Recommended Procedure 7.5-02-07-04.5 (2024) for the component method and ABS DLA Sec. 4/5.7 for the default value.

## 2 Introduction

### 2.1 Background

The owner asked for an evaluation of Chakrabarti's empirical roll damping method and its sources on 11 Nov 2026, and for a literature review of other roll damping studies on the same day. Both were issued as separate review copies. On 12 Nov 2026 the owner asked for one generic, holistic roll damping report that is updated as data arrive, with each project's use kept in a separate project document. This revision 5 is that report.

Roll damping enters every frequency-domain motion analysis of a ship-shaped or barge hull. It sets the roll response at resonance, and with it the motion criteria, the accelerations on deck cargo and the seafastening loads. The method in this report applies from concept screening through detailed design and into operations, when a hull carries new cargo or works at a new draught.

Sections 1 to 3 give the answer. Section 4 gives the hulls, data and acceptance criteria; Section 5 the methods; Section 6 the results.

### 2.2 Scope of work

- Describe the component roll damping method of Chakrabarti (2001) and its sources, and the forms implemented in the digitalmodel calculator;
- Reproduce the paper's printed numbers and grade each against a stated acceptance band;
- Compare the calculator with measured barge damping from the literature;
- Survey other roll damping methods, guidance and test practice, including an online search for methods not yet covered;
- Run two illustrative hulls (a generic barge and a container-like ship) with one-at-a-time sensitivity and sweeps in amplitude, B/T, bilge radius and roll inertia;
- State the weaknesses of each method and how to work around them;
- Give a recommendation matrix of method and damping by scenario;
- Keep the benchmark data, acceptance bands and recommendation matrix as maintained tables in the ecosystem.

### 2.3 Limitations

- No diffraction or time-domain run is made. The wave (radiation) part is not computed, so calculated viscous damping is compared with measured total damping, which includes the wave part.
- The roll inertia and added inertia of the illustrative hulls are assumed (Table 4.2). The percentage of critical is inversely proportional to them (Appendix C).
- The paper does not print the station data, roll inertia or KG behind most of its examples. Those numbers can be bracketed but not reproduced.
- The formulas come from small-amplitude, mostly two-dimensional model tests on conventional forms; the paper puts their range at about 5 deg (p. 924).
- All measured benchmarks are at model scale. Full-scale barge decay data were not found.
- Several primary sources were not obtained (Section 4.2): among them Ikeda, Fujiwara and Katayama (1993), the source of eq. 35, and Standing (1991).
- The final texts of IMO MSC.1/Circ.1627, DNV-ST-N001 (2023) and DNV-RP-C205 (2025) were not opened.

### 2.4 Abbreviations and symbols

| Term | Meaning |
|---|---|
| A44 | Roll added inertia at the roll natural frequency |
| B44, B_eq | Equivalent linear roll damping coefficient (N m s/rad) |
| B/T | Beam to draught ratio (B/d in the paper) |
| C_R | Sectional eddy pressure coefficient (Ikeda) |
| CFD, URANS | Computational fluid dynamics; unsteady Reynolds-averaged Navier-Stokes |
| H0 | Half-beam to draught ratio, B/2T |
| HERM | Harmonic excited roll motion test |
| I, I44 | Roll inertia; kxx is the roll radius of gyration |
| KC | Keulegan-Carpenter number |
| OG | Distance from the waterline down to the roll axis (negative when G is above the waterline) |
| R | Bilge radius |
| σ | Midship area coefficient |
| φa | Roll amplitude |
| % of critical | B44 / (2 √(C44 (I44 + A44))) × 100 |

## 3 Summary

This section gives the results with their criteria, the conclusions and the way forward.

### 3.1 Results

#### 3.1.1 Benchmarks

- Reproduction of the paper (Table 6.1): rows 1, 2 and 4 are green, row 5 amber, rows 3 and 6 to 10 red. Row 3 is red by design: it shows the misprint in eq. 25. Rows 6 to 10 lack inputs the paper does not print.
- Measured barges (Table 6.2): on the sharp rectangle eq. 35 gives 12.88 % at 15 deg for the assumed waterline axis. The 10.6 % experimental decay fit has no matched-amplitude grade. On the rounded-bilge box the sectional prediction stays below the measured total at all three amplitudes (green under the one-sided criterion). Eq. 35 exceeds the red threshold at each amplitude.
- Eq. 35 is 13 % to 43 % above Journée and Massie's barge decay fit across B/T 3 to 10 with G at the waterline. It is a bracket, not graded: the fit's model inertia is not known.

#### 3.1.2 Illustrative hulls

- Generic barge, 10 deg: 19.2 % of critical viscous, almost all eddy making (friction 0.07 %). With a 0.3 m bilge keel over half the length: 30.3 %.
- Container-like ship, 10 deg: 2.2 % of critical viscous, of which the bilge keel is 81 %.
- Sensitivity factors (Appendix C): amplitude and frequency 1.0; kxx -1.7 to -2.3; barge draught -0.8 to -1.0; barge KG 0.5; ship bilge radius -0.8 to -1.0; ship KG 1.4.

#### 3.1.3 Method landscape

- The component method, its barge formula and the Journée and Massie fit cover the barge cases with a sharp or a clearly rounded bilge. The transition range of bilge radius, wide shallow high-KG hulls, large amplitude and current are covered by no formula with test evidence.
- The online survey added eight entries (marked † in Table 5.2): the Robinson and Stoddart bilge vortex-shedding model (in AQWA), shallow-draught and wide-beam Ikeda corrections, the hard-chine extension, data-driven corrections, Schmitke's component method for naval ships, the IMO weather criterion's bilge factor, class wording (BV and ClassNK), and the OrcaWave roll damping target.

### 3.2 Conclusions

- For a sharp-cornered barge without keels at zero speed and B/T up to about 8, eq. 35 provides an estimate of eddy damping. The B/T 6 rectangle supplies a decay-fit reference for total damping. An amplitude-specific measurement or the same decay fit applied to a predicted roll history is needed to grade the comparison.
- For a barge with a clearly rounded bilge (tested at R/T 0.31), eq. 35 must not be used: it is 6 to 14 times the measured damping. The sectional formula stays below the measured total and within 0.6 percentage points of it. No test covers a small radius between a sharp corner and R/T 0.31.
- At B/T 6 and 10 deg the eq. 35 value on the generic barge (19.2 % viscous) lies above the practice band of about 6 % to 13 % total and above the ABS default of 10 %. It is the amplitude: at 5 deg eq. 35 gives 9.6 %, inside the band. A frequency-domain value must therefore be iterated on the amplitude of the governing sea state.
- The percentage of critical is only as good as the roll inertia behind it (factor about -2 on kxx). An absolute B44 with its stated inertia is the transferable quantity.
- The weaknesses in Section 6.4 (Table 6.3) are of four kinds: of the method itself (bilge-shape scope, ends, speed, validity range), of practice in applying it (amplitude, frequency, inertia basis), of missing evidence (high B/T, full scale), and of the sources (misprints in the paper and the ITTC prints). Each has a workaround.

### 3.3 Recommendations and way forward

- **Use** the recommendation matrix (Table 6.4) and the bands of Table 4.3 for every roll damping input; trigger: any OrcaWave or AQWA motion analysis.
- **Reproduce the remaining printed numbers.** Each needs one input the paper does not print:
  - container-ship model (rows 9 and 10): the section offsets, GM and inertia of the model test that the paper cites from Ikeda, Himeno and Tanaka (1978); obtain that report or Himeno (1981) through a library loan;
  - 16.9 ft derrick barge (row 8): the loading condition. With eq. 35 alone, a roll mass coefficient of 2.6 in place of 2.0 gives the text's 14 %; that is a fit, not a reproduction, and the wave part would lower the eddy share further;
  - sectional rows 6 and 7: the paper's station file; without it, the derrick barge's raked ends cannot be modelled.
- **Close the evidence gaps**, in this order:
  - run a 2-D URANS forced-roll benchmark of a sharp rectangle at B/T 6 and 8 and of a rounded box (R/B 0.10) with OpenFOAM, graded with the cfd_vs_model_test band; this also covers the bilge-radius transition;
  - compare eq. 35 with AQWA's Robinson and Stoddart option on the generic barge at 5, 10 and 15 deg;
  - obtain Ikeda, Fujiwara and Katayama (1993) and Standing (1991) (ISOPE papers; purchase needs spend approval);
  - add the simplified Ikeda regression and the ITTC 2024 KC-number bilge-keel C_D to the calculator, with the regression's range checks.
- **Maintain the database.** Add each new measured or CFD value, read in full, to `benchmark_cases.csv`, and each new sensitivity factor to the sensitivity register, in the same change as the report update.
- **Project use.** A project document cites this report and its revision, gives its own hull inputs, applies the matrix row that fits, and keeps all project data out of this report.

## 4 Design Data

The hulls, data, assumed values and acceptance criteria are given in this section.

### 4.1 Codes and standards

| Document | Edition | Clause used | What it gives |
|---|---|---|---|
| ITTC Recommended Procedure 7.5-02-07-04.5 | rev 00 (2011), rev 01 (2021), rev 02 (2024) | whole procedure | Ikeda component method; barge model; simplified Ikeda; large-amplitude bilge keel; KC-number keel C_D (2024) |
| ABS Guide for DLA, FPSO installations | 2010, Jan 2017 consolidation | Sec. 4/5.7, p. 19 | 10 % of critical overall viscous roll damping when no data |
| ABS Guide for SafeHull DLA, vessels | May 2018 | Sec. 4/5.7, p. 26 | Same, 10 % |
| DNV-RP-C205 | 2010 | 7.1.8.9; 10.9.2.2 | Viscous damping from models, tests or CFD; sharp edges limit scale effects |
| DNV-RP-C206 | 2010 | Sec. 6.6; Sec. 4.2 | Iterate damping on roll angle; viscous damping matters for T_n 6 to 15 s |
| DNV-RP-H103 | 2011 | 2.3.7.9 | Same as C205 |
| DNVGL-ST-N001 | 2016 | [5.6.12.1], [11.3.5.1], [11.7.2.1] | Justify damping; cargo immersion raises damping; no number |
| Noble Denton 0030/ND | rev 6.1 (2016) | 7.6.1, 7.7.1 | Motion programs validated against tests; no number |
| IMO 2008 IS Code, MSC.267(85) | 2008 | Part A 2.3.4; limits 2.3.5 | Weather-criterion roll angle with bilge factor k (0.7 sharp bilge); the formula's limits include B/d below 3.5 (edition of the limit to be confirmed) |
| IMO MSC.1/Circ.1627 | 2020 | second-generation criteria | Simplified Ikeda prescribed (draft wording read; final text not opened) |
| BV NR667, Parametric roll assessment | Dec 2024 | Sec. 3.2.5, 3.3.3 | Decay, forced roll or validated CFD; linear plus quadratic; do not count wave damping twice |
| ClassNK Guidelines on parametric rolling | Feb 2023 | Level 2-C1 | Damping from components, in principle by simplified Ikeda |

<p class="note"><strong><em>Table 4.1 – Codes, standards and guidance on roll damping, editions as read (current editions of DNV, DNVGL and Noble Denton documents to be confirmed), [1]-[12]</em></strong><br>Deckhand: making engineering enjoyable again.</p>

### 4.2 Data status

All data in this report are public or calculated with digitalmodel. The hulls are given in Section 4.3, the benchmark data in Section 4.3.2, the assumed values in Section 4.4 and the acceptance criteria in Section 4.5.

- **Held and used:** Chakrabarti (2001) (publisher copyright, private copy); ITTC 7.5-02-07-04.5 (2011, 2021, 2024; free copies); Journée and Massie (2001); the 31 held studies of the literature database; the class and code documents of Table 4.1 except where stated.
- **Not obtained** (no free copy; no sign-in, form or paywall used): Himeno (1981); Ikeda, Himeno and Tanaka (1978a, b); Ikeda (1984); Ikeda, Fujiwara and Katayama (1993); Kawahara, Maekawa and Ikeda (2009), used through ITTC; Kato (1965); Tanaka (1957-1961); Miller (1974); Schmitke (1978); Standing (1991); Robinson and Stoddart (1986); Jung, Chang and Jo (2006). The online survey read some through citing papers or documentation (Table 5.2 says which).
- **Database:** the literature bibliography (79 studies) and reported values (36 rows) are kept in the wiki dataset `naval-architecture/datasets/roll-damping-literature-2026-11` (llm-wiki PR #1016, open). The public benchmark subset, acceptance bands and recommendation matrix are in digitalmodel `data/roll_damping/` (PR #3966, open) [16].

### 4.3 System

#### 4.3.1 Illustrative hulls

Two hulls are used to show sizes and sensitivity; neither is a design case. The sections and symbols are shown in Figure 4.1. The barge has a sharp bilge; the ship has a bilge radius and a bilge keel at the bilge-circle midpoint.

{{FIG:schematic}}

***Figure 4.1 – Barge and ship sections with the symbols used (not to scale)***

- **Generic barge:** the digitalmodel hull-library `generic_barge` (L 100 m, B 30 m, depth 7.2 m, box form, C_B 1.0) at a draught of 5.0 m (B/T 6.0). KG 7.0 m, GM 10.5 m, mass 15,375 t, kxx 10.5 m (0.35 B), A44 = 0.25 I44, sharp bilge, no bilge keel, roll amplitude 10 deg, T_n 7.27 s.
- **Container-like ship:** the paper's container-ship model scaled ×100 in main dimensions: L 175 m, B 25.4 m, T 9.5 m (B/T 2.67), 21 Lewis stations giving C_B 0.64, midship σ 0.97, bilge radius 4.1 m from σ, KG 10.5 m, GM 1.0 m, kxx 0.40 B, A44 = 0.20 I44, bilge keel 0.45 m over 0.25 L, 10 deg, T_n 22.3 s.

#### 4.3.2 Benchmark data

Twenty-one measured or fitted values are held in digitalmodel `data/roll_damping/benchmark_cases.csv`. Four are compared in this revision (the Kim bare hull at 5, 10 and 15 deg, and Gu and Day), giving six graded Kim comparisons and four ungraded Gu and Day predictions; the Journée fit is compared as a bracket through the B/T sweep. The keel, Kjaer and CFD rows are held for the next comparisons:

- Kim, Kim and Ha (2015): box barge model, L 1.00 m, B 0.25 m, T 0.08 m (B/T 3.1), bilge radius 25 mm (R/B 0.10), bare and with three keel sizes; damping 1.0 % to 14.9 % total at 5 to 15 deg (Tables 3-6, pp. 466-467; evaluated here from the published fit);
- Gu and Day (2015): 2-D sharp rectangle, B 0.30 m, T 0.05 m (B/T 6), released from 15 deg; 10.6 % total from the experiment and 10.3 % from CFD (p. 5);
- Kjaer, Shao and Walther (2024): barge-like installation vessel, B/T 8.2 at 1:80; about 5.3 % total in the lowest-KG condition (Table 5, p. 6);
- Journée (1991) in Journée and Massie (2001) eq. 7.174: rectangular barges with G at the waterline, B/T up to 10; 6.4 % to 17.0 % total at 5 and 10 deg for B/T 4 to 8 (evaluated here, φa in radians).

All are total decay damping and include the wave part.

### 4.4 Assumed values

| Item | Value | Unit | Reason | Sensitivity |
|---|---|---|---|---|
| Roll inertia, generic barge | kxx = 0.35 B = 10.5 | m | Typical for a loaded barge; no mass data | factor -1.7 to -2.3 (Appendix C) |
| Roll added inertia | 0.25 I44 (barge); 0.20 I44 (ship) | – | Solver A44 not run | 0.15 I to 0.40 I: +8.7 % to -10.7 % |
| KG, generic barge | 7.0 | m | Deck cargo near deck level | factor 0.5 |
| Roll amplitude | 10 | deg | The paper's examples | factor 1.0 |
| Linearisation frequency | ω_n of the assumed mass | rad/s | Resonance governs | factor 1.0 |
| Sea water density; kinematic viscosity | 1025; 1.19 × 10⁻⁶ | kg/m³; m²/s | Standard values | friction only: 0.3 % of the total (barge), 1.8 % (ship) |
| Paper reproduction: roll inertia | 2 m (B² + D²)/12 | – | "Roll mass coefficient 2.0" and "simple formula of a rectangular box" (p. 928) | row 8: 2.6 in place of 2.0 gives the printed 14 % |
| Paper reproduction: KG | equal to the draught | – | Stated for the ship (p. 928) | Fig. 5 C_R 110.7 to 128.0 for OG -20 ft to +5 ft |
| Journée and Massie φa unit | radians | – | Degrees give κ = 5 at 10 deg | – |
| Gu and Day roll axis | at the waterline (also 25 mm above) | – | Not stated in Gu and Day (2015) | Eq. 35 at 10 deg gives 8.59 % or 10.14 % of critical, respectively |
| Gu and Day inputs | I′ 0.364 kg m², ω_n 6.746 rad/s, b 0.503 (CFD) and 0.519 (test) kg m s, model length 0.90 m, beam 0.30 m, draught 0.05 m | – | [Ju (2017), §7.2.1 and Table 7.2](https://stax.strath.ac.uk/downloads/2z10wq47t?locale=en#page=121) gives the Jung model dimensions and dry inertia of 0.236 kg m². [Gu and Day (2015), §4.4](https://www.shipstab.org/files/Proceedings/STAB/STAB2015/Papers/10.3-3-Gu.pdf#page=4) gives the added inertia of 0.128 kg m² | Eq. 35 uses the 0.90 m span with the whole-model virtual inertia |
| Kim et al. inputs | KG 7.7 cm, GM 2.96 cm, T_n 1.2 s | – | Kim et al. (2015) text p. 463, Table 1 p. 464, Table 3 | – |
| Paper reproduction: derrick barge | L 400 ft, B 120 ft, C_B 0.923, ρ 1.99 slug/ft³, ω 0.5 rad/s | – | Paper's derrick-barge example as read in revision 4 | – |
| Paper reproduction: container model | L 1.75 m, B 0.254 m, T 0.095 m, C_B 0.571, keel 4.5 mm over 0.25 L | – | Paper's container-ship model as read in revision 4 | – |

***Table 4.2 – Assumed values with their reasons and sensitivity, [study script]***

### 4.5 Acceptance criteria

Each comparison is graded on the magnitude of its deviation, |calculated / reference - 1|, against the band of its quantity. Green means reproduced or agrees; amber means the same order, with the basis to be checked; red means not reproduced, not to be used without a cause. A value given as a range is graded at the end furthest from the reference. The bands are proposals; they are kept in digitalmodel `data/roll_damping/acceptance_criteria.yaml` and are applied by `roll_damping_benchmarks.verdict`.

| Check | Green | Amber | Red | Source and rationale |
|---|---|---|---|---|
| Identity or restated coefficient | ≤ 0.5 % | ≤ 2 % | > 2 % | Arithmetic only; three significant figures round to under 0.5 % |
| Value read from a printed figure | ≤ 10 % | ≤ 25 % | > 25 % | Plot reading carries 5 % to 10 % (± 10 on 120 in Fig. 5) |
| Printed table or text value | ≤ 10 % | ≤ 25 % | > 25 % | Two significant figures (about 3 %) plus an assumed inertia basis |
| Damping ratio against model test or CFD (like for like) | ≤ 20 %, or within 0.5 points | ≤ 50 % | > 50 % | CFD reproduces tests within 2 % to 20 % [Koop 2019, 2022; Kjaer 2024 -4.6 % to +14.2 %]; an empirical method cannot be held tighter. The 0.5 point floor covers decay-fit scatter near 1 % |
| A calculated part (eddy only) against measured total damping, one-sided | at or below the total, or ≤ 20 % above | ≤ 50 % above | > 50 % above | The omitted wave and friction parts are non-negative, so only an excess shows overprediction; a low value is consistent but not confirmed |
| CFD against model test | ≤ 10 % | ≤ 20 % | > 20 % | 2-D CFD within 2 % to 3.2 %; 3-D and multi-verifier spread 20 % |
| Same damping applied in two solvers | ≤ 1 % | ≤ 5 % | > 5 % | Identical input; a difference is a unit, axis or basis error |
| Roll natural period, two routes | ≤ 2 % | ≤ 5 % | > 5 % | A 0.25 s period grid at 7 s to 12 s resolves 2 % to 3.5 % |

***Table 4.3 – Benchmark acceptance criteria, three-colour bands, [16]***

## 5 Analysis Methodology

The software, the methods and their assumptions, the method landscape and the checks are given in this section.

### 5.1 Software and model

- digitalmodel (public), module `digitalmodel.hydrodynamics.roll_damping_components`, merged on main with PR #3925 (merge commit 8daecd55, 12 Nov 2026). It carries the paper's components with the ITTC forms where the paper's print departs, input-domain checks, flags and structured citations.
- digitalmodel PR #3966 (open): `roll_damping_benchmarks` (loaders and verdicts), `data/roll_damping/` and the study script `examples/hydrodynamics/roll_damping/generic_roll_damping_study.py`, which regenerates every calculated number in Sections 3, 6 and the appendices, except one carried from revision 4: C_R 76 for the ITTC γ print (Table B.1), which has no selectable variant.
- The percentage of critical uses `damping_to_percent_critical` of the AQWA and OrcaWave conversion module, so the basis is the one used for solver input.

### 5.2 Method

#### 5.2.1 What the component method assumes

- Roll damping is the sum of five independent parts: friction, eddy making, lift, wave and bilge keel (eq. 5). Interaction between them is ignored (pp. 917, 931).
- Each part is an equivalent linear coefficient. A quadratic term is linearised by equal energy per cycle of harmonic roll, `B_eq = B1 + (8/3π) B2 ω φa + (3/4) B3 (ω φa)²` (eq. 4). The result depends on the amplitude φa and the frequency ω.
- The coefficients come from model tests, mostly on 2-D sections with end plates, at small amplitude: about 5 deg (p. 924); the paper's examples use 10 deg.
- Full-scale use assumes a scale correction on friction only (pp. 917, 931).
- The wave part at zero speed is the solver's radiation damping; only the viscous parts are added to it.
- The paper validates nothing against measurement. Its support is Ikeda's agreement for conventional ships and Ikeda et al. (1993) for the barge formula (p. 924).

#### 5.2.2 Components and formulas

| Part | Formula (paper eq.) | Depends on | Stated or known validity |
|---|---|---|---|
| Friction | Kato laminar (6-7); turbulent `0.787 ρ S r_f² √(ων) {1 + 0.00814 (r_f² φa² ω/ν)^0.386}` (10); speed factor `1 + 4.1 U/(ωL)` (12) | S, r_f (ship regressions, eqs. 8-9), ν | Ship regressions; Reynolds dependent; up to about 3 % of the total at full scale (ITTC 2024) |
| Eddy, sectional | `B'_E0 = (4/3π) ρ d⁴ φa ω C_R`, C_R from the Lewis form, R, σ, OG (18-34); speed factor `K²/(1+K²)`, `K = 0.04 ωL/U` (36) | H0, σ, R, OG | Conventional sections; fails for high-σ rectangular barges (p. 924, Table 1) |
| Eddy, barge | `B_E0 = (2/π) ρ L d⁴ (H0² + 1 - OG/d)(H0² + (1 - OG/d)²) φa ω` (35) | H0, OG | Sharp-cornered rectangular barge; no bilge-radius term |
| Lift | `B_L = (0.15/2) ρ U L d³ k_N (1 - 2.8 OG/d + 4.667 (OG/d)²)` (37-38) | U, C_M | Zero at zero speed |
| Wave | `B_W0` from diffraction; speed factor (39-43) | ω²d/g, Uω/g | Flat-plate doublet model |
| Bilge keel | Normal force `(8/3π) ρ l³ b_BK ω φa f² C_D`, `C_D = 22.5 b_BK/(π l φa f) + 2.4` (47-49), plus hull pressure (50-58) | b_BK, l, σ, R, OG | Keel at the bilge-circle midpoint; keel wave making and speed effect neglected |

***Table 5.1 – Components implemented in the calculator, with the paper's equation numbers, [17]***

#### 5.2.3 How each part scales

- **Eddy:** proportional to φa ω. Its damping ratio at resonance, B / (2 ω_n (I + A)), does not depend on frequency and grows linearly with roll amplitude.
- **Bilge keel:** proportional to ω but not to φa. C_D has a term in 1/φa, and the pressure length S0 depends on φa (eqs. 48 and 58).
- **Lift:** depends on neither ω nor φa.
- **Friction:** varies as √ω × [1 + 0.00814 (r_f² φa² ω/ν)^0.386] (eq. 10).
- **On a sharp barge:** friction rises about 45 % from 5 to 10 deg on the generic barge, but it is 0.3 % of the total.

#### 5.2.4 Alternative routes in the calculator

- **Drag-coefficient route** (eqs. 13-17): carried with the drag coefficient as an input. The paper's C1 and C2 tables are held as CSV tables in the private wiki (marine-engineering dataset of the paper) and indexed from digitalmodel `data/roll_damping/wiki_tables.csv`; their values are not copied into the public repository.
- **Force to damping:** the paper does not give the conversion of the eq. 13 force to a damping coefficient. The calculator takes the moment F r and linearises it by eq. 4, and says so in the docstring.
- **Miller's bilge-keel regressions** (eqs. 44-45): not implemented. They are dimensional and the paper states no units.

#### 5.2.5 Method landscape

The methods, guidance and practice found in the literature review and the online survey of 12 Nov 2026 are listed in Table 5.2. The verification level of each is stated: opened (full text read), abstract, or citation only.

| Method or document | Source | Estimates | Barges | In digitalmodel |
|---|---|---|---|---|
| Ikeda component method | Ikeda, Himeno and Tanaka (1978); Himeno (1981); ITTC 7.5-02-07-04.5 (2011, 2021, 2024); Chakrabarti (2001) (opened, ITTC and paper) | Five components, linear equivalent, zero speed and speed | Sectional eddy fails for sharp barges | Calculator |
| Sharp-cornered barge eddy | Ikeda, Fujiwara and Katayama (1993), via Chakrabarti eq. 35 and ITTC (opened via both) | Eddy part, zero speed | Yes, sharp bilge | Calculator |
| Simplified Ikeda regression | Kawahara, Maekawa and Ikeda (2009), via ITTC (opened); limits C_B 0.5-0.85, C_M 0.90-0.99, B/T 2.5-4.5, OG/T -1.5 to 0.2 (Alexandersson et al. 2021, opened) | All components by regression | No: barges are outside its range | Not yet (way forward) |
| Barge decay fit | Journée (1991) in Journée and Massie (2001) eq. 7.174 (opened) | Total damping κ, G at the waterline | Yes, B/T up to 10 | Benchmark table |
| Bilge vortex shedding † | Robinson and Stoddart (1986), as built into AQWA's nonlinear roll damping (AQWA documentation opened; paper citation only) | Quadratic eddy damping with a shedding criterion and bilge radius | Yes, written for transport barges | In AQWA; comparison planned |
| Barge viscous damping | Standing (1991), cited by Kjaer et al. (2024) as the basis of the ITTC barge model (citation only) | Eddy part of barges | Yes | No (paywalled) |
| Discrete vortex method | Downie, Bearman and Graham (1988) (abstract); Cozens (1987); Hajiarab (2013) (citations) | Coupled sway, heave, roll with shedding | Yes; overestimates as bilge radius grows (Cozens) | No (research) |
| Shallow-draught and wide-beam corrections † | Katayama et al. (2019), Ocean Eng. 188; Yildiz et al. (2016) (citations and reference lists opened) | Corrections to the Ikeda keel and eddy parts | Partly (round bilge, high B/T) | No |
| Hard-chine extension † | Ikeda and Katayama (2000), STAB (citation) | Chine eddy term | Chine physics only | No |
| Large-amplitude bilge keel | Bassler and Reed (2009, 2010) (opened 2009); in ITTC since 2011 | Keel damping with emergence | Only with keels | No |
| KC-number keel C_D | Wassermann et al. (2016), in ITTC 2024 (opened ITTC) | Keel drag for KC 0.3 to 20 | Only with keels | Not yet (way forward) |
| Data-driven corrections † | Alexandersson, Mao and Ringsberg (2021) (opened) | Corrections to simplified Ikeda from about 250 decay tests | No | No |
| Component method, naval ships † | Schmitke (1978) (citation via DRDC report, opened) | Components with speed | No | No |
| Weather-criterion roll angle † | IMO IS Code 2008 Part A 2.3.4, limits 2.3.5 (opened, OCR copy) | Roll amplitude with k = 0.7 for a sharp bilge and k from 1.0 to 0.70 with keel area | Out of range: B/d must be below 3.5 | No |
| Class wording † | ABS DLA (10 % default); BV NR667 (2024) and ClassNK (2023), survey;  DNV; Noble Denton (opened, Table 4.1) | Defaults or required routes | ABS only gives a number | Table 4.1 |
| OrcaWave roll damping target † | OrcaWave help, "Roll damping" (opened) | Extra linear damping to meet a % of critical at the period of largest roll | Use with care: a % of critical target hides the inertia and amplitude basis; state both | Solver input |
| Decay and forced-roll tests | Log decrement, extinction curve, energy methods, HERM, internal-mass excitation (Appendix F) | Total damping at T_n | Yes | Benchmark source |
| CFD | 2-D URANS forced roll; 3-D decay; SPH not practical (Appendix F) | Total damping | Yes | Way forward |
| Morison elements | Drag on columns and pontoons | Quadratic drag | Semisubmersibles | Solver input |
| Stochastic linearisation | √(8/π) σ_φ̇ in place of (8/3π) ω φa | Equivalent linear damping in irregular seas | Yes | Caller |

***Table 5.2 – Method landscape for roll damping; † added by the online survey of 12 Nov 2026, [1]-[34]***

### 5.3 Load cases

- Reproduction of the paper: the ten printed numbers of Table 6.1, with the paper's derrick barge (400 × 120 ft) and container-ship model.
- Benchmarks: four of the 21 rows of Section 4.3.2 (Kim bare hull at 5, 10 and 15 deg; Gu and Day) and the generic barge with G at the waterline at B/T 3 to 10 against the Journée fit.
- Illustrative hulls: base cases of Section 4.3.1; one-at-a-time variations in amplitude, frequency, draught, KG, kxx, A44, bilge keel and bilge radius (Appendix C); sweeps in amplitude (2 to 20 deg), B/T (3 to 10), bilge radius (R/T 0.01 to 0.3) and kxx (0.30 B to 0.45 B).

### 5.4 Checks and reproduction of this report

- The calculator carries 73 tests on main (component and domain suites); PR #3966 adds 50, which pin the benchmark rows to their published fits, the bands and their edges, the verdicts, fail-closed loading (duplicate headers, keys and Q6 rows included), the domain flags and the study's base case (Appendix B).
- Every calculated number in this report is regenerated by one command from the public repository:
  `python examples/hydrodynamics/roll_damping/generic_roll_damping_study.py --out study.json --wiki-root <wiki clone>`
  The wiki root lets `barge_roll_damping` resolve its citations, fail-closed. The report figures are drawn from `study.json`.
- The reusable prompt is in Appendix D.

## 6 Results

### 6.1 Reproduction of the paper's printed numbers

The calculator against each number the paper prints is given in Table 6.1 and Figure 6.1. Rows 1 and 2 have all their inputs stated; row 4 depends on an inertia and KG that the paper's text bounds tightly (Table 4.2). A row with a range is graded at the end furthest from the printed value.

| # | Paper item | Paper | Calculator | Deviation | Band | Verdict | Inputs |
|---|---|---|---|---|---|---|---|
| 1 | Eq. 6-7 coefficient against eq. 10 (p. 920) | 0.787 | 0.7873 | +0.04 % | identity | [[G]] | complete |
| 2 | Fig. 5 midbody C_R, derrick barge B 120 ft, D 19 ft, R 1.97 ft, σ 0.999 | about 120 (read, ±10) | 123.5 (OG 0); 110.7 to 128.0 for OG -20 to +5 ft | +3.0 % | figure | [[G]] | complete |
| 3 | Same, eq. 25 bracketed as printed | about 120 | 21.3 | -82 % | figure | [[R]] | complete: shows the misprint |
| 4 | Table 1, eq. 35 and end factor, reduced rakes | 0.16 | 0.166 (0.168 prismatic) | +3.6 % | table | [[G]] | partly: inertia and KG assumed |
| 5 | Table 1, eq. 35 and end factor, high rakes | 0.20 | 0.166 (rakes not modelled) | -17 % | table | [[A]] | partly: rakes not modelled |
| 6 | Table 1, sectional formula, σ 0.999, high rakes | 0.59 | 0.115 (prismatic midbody) | -80 % | table | [[R]] | no: raked ends dominate (Fig. 5 ends exceed C_R 600) |
| 7 | Table 1, sectional formula, σ 0.99, reduced rakes | 0.225 | 0.026 (R 1.97 ft); 0.021 (R 7.3 ft from σ) | -88 % to -91 % | table | [[R]] | no: station data not printed |
| 8 | Text p. 931: barge at 16.9 ft, total without keel, zero speed | 14 % (Fig. 6 reads about 16.5 %) | eddy alone 18.3 % | +31 % (+11 % against Fig. 6) | table | [[R]] | no: inertia and KG not printed |
| 9 | Fig. 4, container-ship model, Fn 0, eddy part | about 2.7 % | 0.64 % to 0.86 % (simplified Ikeda C_R, C_M 0.95 to 0.99) | -76 % to -68 % | figure | [[R]] | no: sections, GM, inertia not printed |
| 10 | Fig. 4, same model, bilge-keel part | about 2.1 % | 1.27 % to 3.00 % (midship section × keel length) | -39 % to +43 % | figure | [[R]] | no: keel section not printed |

***Table 6.1 – Calculator against the numbers printed in Chakrabarti (2001), [13], [study script]***

{{FIG:reproduction}}

***Figure 6.1 – Deviation of each reproduction from the printed value, coloured by verdict (row 1 uses the identity band, 0.5 % / 2 %)***

- **Row 3:** the printed eq. 25 has a bracket misprint; as printed it gives about one sixth of the paper's own Fig. 5. ITTC 7.5-02-07-04.5 (2011 and 2024) prints the bracket on the whole expression, which reproduces the figure (row 2).
- **Row 7:** with σ 0.99 the sectional formula gives about one quarter of its σ 0.999 value, because `f3 = 1 + 4 exp(-1.65×10⁵ (1 - σ)²)` falls from 4.4 to 1.0 between them. The paper's program gives more at σ 0.99 (0.225) than the calculator at σ 0.999 (0.115). The cause is not established; candidates are station data near the ends and a different program implementation.
- **Row 8:** the paper is not self-consistent here: the text gives 14 % and 18 % (with keel), Fig. 6 reads about 16.5 % and 20 %.
- The sources the paper restates disagree in eleven places (Appendix B, Table B.1). The calculator follows the paper or the ITTC print, whichever reproduces the paper's own figures, and makes the other forms selectable.

### 6.2 Comparison with measured barge damping

The calculator against measured barge damping is given in Table 6.2 and Figure 6.2. The measurements are total decay damping and include the wave part; the calculator values are the eddy part only.

| Case | Measured (total) | Calculator (eddy) | Deviation | Verdict |
|---|---|---|---|---|
| Kim et al. (2015), rounded box R/B 0.10, 5 deg, sectional formula | 1.0 % | 0.41 % | -59 % (below the total) | [[G]] |
| Same, 10 deg, sectional formula | 1.2 % | 0.82 % | -31 % (below the total) | [[G]] |
| Same, 15 deg, sectional formula | 1.3 % | 1.24 % | -5 % (below the total) | [[G]] |
| Same box, 5 / 10 / 15 deg, eq. 35 | 1.0 / 1.2 / 1.3 % | 6.2 / 12.5 / 18.7 % | 6 to 14 times | [[R]] |
| Gu and Day (2015), sharp rectangle B/T 6, roll axis at the waterline, 15 deg (release amplitude), eq. 35 | 10.6 % (decay fit) | 12.88 % | – | ungraded (decay fit) |
| Same, 10 deg | 10.6 % (decay fit) | 8.59 % | – | ungraded (decay fit) |
| Same, roll axis 25 mm above the waterline, 10 / 15 deg | 10.6 % (decay fit) | 10.14 / 15.21 % | – | ungraded (decay fit) |
| Journée and Massie fit, generic barge, G at the waterline, B/T 3 / 6 / 10, 10 deg | 9.9 / 13.4 / 21.7 % | 14.2 / 16.8 / 24.5 % | +43 % / +25 % / +13 % | bracket, not graded (model inertia unknown) |

***Table 6.2 – Calculator eddy part against measured total barge damping, graded one-sided (Table 4.3) where the condition matches the test; deviations against the tabulated values to one decimal, [17]-[20], [study script]***

{{FIG:benchmarks}}

***Figure 6.2 – Deviation of the calculator from the amplitude-specific Kim measurements, coloured by verdict. Table 6.2 lists the ungraded Gu and Day decay comparison***

- **Rounded bilge (Kim et al.):** the sectional formula is the right model. The residual between measured total and predicted eddy damping is 0.59, 0.38 and 0.06 percentage points at 5, 10 and 15 deg, respectively. It remains unallocated because the eddy-model error is unknown. Radiation damping requires an independent diffraction calculation, and skin friction requires a separate estimate. Eq. 35 does not apply to a bilge radius of this size (R/T 0.31).
- **Sharp corner (Gu and Day):** the waterline-axis prediction at 15 deg is 12.88 % of critical. This is 21.5 % above the 10.6 % experimental decay fit on a purely numerical basis. The experiment began at 15 deg, and the fit to successive swings covers decreasing amplitudes. Grading requires a predicted decay reduced by the same fit or an amplitude-specific measurement. The test roll-axis height is also unconfirmed. [Gu and Day (2015), Figs. 6–7 and eqs. 10–11](https://www.shipstab.org/files/Proceedings/STAB/STAB2015/Papers/10.3-3-Gu.pdf#page=4)
- **Barge decay fit (Journée and Massie):** eq. 35's eddy part alone exceeds the fitted total by 13 % to 43 %, most at small B/T. Part of the gap is the inertia basis: the fit carries the models' true inertia, the calculator an assumed one (kxx 0.35 B, A44 0.25 I). The B/T sweep is shown in Figure 6.3.

{{FIG:bt}}

***Figure 6.3 – Eq. 35 against the Journée and Massie decay fit, G at the waterline, 10 deg***

- **Wide shallow high-KG hulls:** Kjaer et al. (2024) report that the ITTC 2011 barge model "significantly overestimated" damping for their B/T 8.2 hull (p. 15). That case is not run: its bilge radius is not given.

### 6.3 Illustrative hulls

The viscous damping of the two illustrative hulls is shown by component in Figure 6.4 and against amplitude in Figure 6.5.

{{FIG:components}}

***Figure 6.4 – Share of each viscous component, generic barge and container-like ship, 10 deg***

- **Generic barge:** friction 2.4 and eddy 701.3 MN m s/rad; total 703.7 MN m s/rad = 19.2 % of critical at T_n 7.27 s. The value exceeds 10 % of critical, so it carries the house warning for resonant roll: a model test is recommended if resonance falls in the operating range.
- **Container-like ship:** friction 0.79, eddy 7.26 and bilge keel 34.74 MN m s/rad; total 42.8 MN m s/rad = 2.21 % of critical at T_n 22.3 s. Two of 21 stations have a sectional C_R slightly below zero and are left out (10 % of the length), and the result carries the calculator's flag for this.

{{FIG:amplitude}}

***Figure 6.5 – Viscous roll damping against roll amplitude, with and without bilge keels***

- The barge's eddy part is linear in amplitude: 3.9 % at 2 deg, 9.6 % at 5 deg, 19.2 % at 10 deg, 28.8 % at 15 deg. It enters the practice band of 6 % to 13 % between about 3 and 7 deg.
- The ship's damping is mostly bilge keel and rises faster than linearly: 1.07 % at 5 deg, 3.57 % at 15 deg.
- Eq. 35 has no bilge-radius term. The sectional formula falls steeply as the radius grows (Figure 6.6): from 11.6 % at R/T 0.01 to 1.5 % at R/T 0.3, against 19.1 % from eq. 35. The two differ by a factor of 1.6 at the smallest radius and 12.7 at R/T 0.3.

{{FIG:radius}}

***Figure 6.6 – Eddy part of the generic barge against bilge radius: eq. 35 and the sectional formula***

### 6.4 Known weaknesses and how to work around them

Each weakness is classed as a weakness of the method itself, of practice in applying it, or of missing evidence. The class decides the workaround.

| # | Weakness | Class | Effect | Workaround |
|---|---|---|---|---|
| 1 | Each eddy formula covers one bilge shape: eq. 35 a sharp corner, the sectional formula a rounded bilge; its f3 term switches off between σ 0.999 and 0.99 | Method | Factor 1.6 to 12.7 between the two on the generic barge (R/T 0.01 to 0.3) | State R. Sharp: eq. 35. Clearly rounded (tested at R/T 0.31): sectional. Between: bracket with both, use the lower for motion checks, decide by 2-D CFD of the midship section |
| 2 | End stations and rakes: the paper's 30 % end reduction and H0 cap are empirical (p. 930) | Method | Factor 2 to 3 at σ 0.8 in the paper's Table 1 | Prismatic midbody plus a stated end factor, with the factor as a sensitivity; CFD for strongly raked ends |
| 3 | Forward speed and current: eq. 36 halves the eddy part where 0.04 ωL/U = 1; no test basis for current | Method and evidence | Fig. 6: barge total falls from about 16.5 % to 6 % by Fn 0.1 | Use zero-speed damping with its basis stated; apply the speed factors only with a test |
| 4 | Amplitude dependence: an equivalent linear coefficient holds for one amplitude | Practice | Eddy part doubles from 5 to 10 deg | Iterate the amplitude with the RAO in the governing sea state; in irregular seas use stochastic linearisation; in time domain use the quadratic form B2 = (3π/8) B_E0/(ω φa) |
| 5 | Linearisation frequency: the coefficients scale with ω, critical damping does not | Practice | ±20 % in ω gives ±20 % in the percentage | Evaluate at ω_n from the solver's A44(ω_n) |
| 6 | Percentage basis: the percentage needs I + A44 | Practice | kxx ±10 % gives -17 % to +23 % | Report the absolute B44 with the stated I and A44; take A44 from the solver; ask for mass data |
| 7 | Validity range: about 5 deg, 2-D tests, conventional forms, no interaction between parts | Method | Values above 10 deg are extrapolation | The calculator flags amplitudes above 10 deg; treat results as screening; test or CFD for design |
| 8 | Wide, shallow, high-KG hulls: Ikeda-family barge formulas overestimate | Evidence | Kjaer et al. (2024): "significantly overestimated" at B/T 8.2 | Upper bound only; test or CFD |
| 9 | Model-scale data may overstate full scale | Evidence | Kjaer et al. (2024): 62 % to 90 % lower at full scale | For sharp edges, scale effects are small (DNV-RP-C205 10.9.2.2); for rounded bilges treat model data as an upper bound |
| 10 | Misprints in the paper and the ITTC prints (eq. 25 bracket, γ, keel f, wave tanh) | Source | Up to a factor of 6 (row 3) | The calculator uses the form that reproduces the paper's figures; variants selectable; tests pin them (Appendix B) |

***Table 6.3 – Weaknesses of the methods, of practice and of the evidence, with workarounds***

### 6.5 Recommended method and damping by scenario

The recommended route, cross-check and screening damping for each scenario are given in Table 6.4. The matrix is kept in digitalmodel `data/roll_damping/method_matrix.csv` and loaded by `roll_damping_benchmarks.load_method_matrix`. For motion and acceleration checks the lower end of a range is the conservative choice, because the roll response at resonance is inversely proportional to damping.

| Scenario | Use | Cross-check | Roll damping to use (screening) | Avoid |
|---|---|---|---|---|
| Barge, sharp bilge (no measurable radius), no keels, zero speed, B/T 3 to 8 | Eq. 35 plus friction, added to the solver's radiation damping; amplitude iterated | Journée and Massie eq. 7.174; Gu and Day (2015) | About 6 % to 13 % total at 5 to 10 deg for B/T 4 to 6, about 18 % at 15 deg (Journée fit); eq. 35 about 1.9 % per deg on the generic barge, iterated, not capped | Sectional formula |
| Barge, clearly rounded bilge (tested at R/T 0.31), no keels | Sectional Ikeda C_R with the actual R, by stations | Kim et al. (2015) | 1 % to 2 % total at 5 to 15 deg | Eq. 35 |
| Barge, small bilge radius (between a sharp corner and R/T 0.31; no test) | Both formulas; the lower for motion checks until a test or 2-D CFD decides | 2-D URANS forced roll | Between the two; they differ by a factor of 1.6 to 13 on the generic barge | One formula without the radius |
| Barge with bilge keels or skegs | Eddy part by bilge shape plus the Ikeda keel terms (eqs. 46-60); ITTC 2024 KC-number C_D | Kim et al. K1 to K3; Kjaer et al. keel factor 3.7 to 5.7 on the quadratic term | 3 % to 15 % total at 5 to 15 deg | Ikeda keel-hull term at large amplitude; keels near the surface |
| Wide, shallow hull, B/T above about 8, or high KG | Decay test or CFD; formulas as an upper bound | Kjaer et al. (2024) | Below 5 % total until justified | Eq. 35 or Journée as design values |
| Conventional ship (B/d 2.5 to 4.5, C_B 0.5 to 0.85) | Full Ikeda by stations with keels (ITTC 2024) | Simplified Ikeda in its range; decay test | 2 % to 5 % viscous at 10 deg with keels; 5 % to 15 % total in model decays | Simplified Ikeda outside its range |
| FPSO, FSO, barge-type floater | Ikeda for screening; test or 2-D CFD with keels for design | Koop et al. (2019): 2-D CFD within 2 % | 10 % viscous when no data (ABS) | A default carried into design |
| Forward speed or current | Zero-speed parts with the Ikeda speed factors | None for barges in current | Zero-speed value with its basis | Speed factors on drift or current without a test |
| Amplitude above about 15 to 20 deg | Large-amplitude keel model or URANS | Yildiz et al. (2016) | None from formulas | Linear extrapolation of eq. 35 |
| Semisubmersible or column-stabilised unit | Morison drag on columns and pontoons; forced-oscillation CFD | Model tests | No ship-type value | Ship formulas |
| Irregular seas, frequency domain | Stochastic linearisation, iterated with the response | Time-domain run | Iterated value at the design sea state | One harmonic amplitude |
| Time-domain or nonlinear barge run (AQWA) | Robinson and Stoddart bilge vortex shedding, with R stated | Eq. 35 or sectional at the simulated amplitude | Report the equivalent % of critical | The option without its R and shedding criterion |
| No data at concept stage | ABS 10 % viscous, then the matching row above | Practice band | 10 %; flag any value above 10 % | Quoting the default as a finding |

***Table 6.4 – Recommendation matrix: method and roll damping by scenario, [16]***

## 7 References

### 7.1 Codes and standards

- [1] ITTC, Recommended Procedure 7.5-02-07-04.5, Numerical Estimation of Roll Damping, rev 00, 2011; rev 01, 2021; Estimation of Roll Damping, rev 02, 2024.
- [2] ABS, Guide for the Dynamic Loading Approach for FPSO Installations, 2010, consolidated Jan 2017.
- [3] ABS, Guide for SafeHull-Dynamic Loading Approach for Vessels, May 2018.
- [4] DNV, DNV-RP-C205 Environmental Conditions and Environmental Loads, 2010.
- [5] DNV, DNV-RP-C206 Fatigue Methodology of Offshore Ships, 2010.
- [6] DNV, DNV-RP-H103 Modelling and Analysis of Marine Operations, 2011.
- [7] DNV GL, DNVGL-ST-N001 Marine Operations and Marine Warranty, 2016.
- [8] GL Noble Denton, 0030/ND Guidelines for Marine Transportations, rev 6.1, 2016.
- [9] IMO, International Code on Intact Stability 2008, resolution MSC.267(85).
- [10] IMO, MSC.1/Circ.1627 Interim Guidelines on the Second Generation Intact Stability Criteria, 2020.
- [11] Bureau Veritas, NR667 Parametric Roll Assessment, Dec 2024.
- [12] ClassNK, Guidelines on Preventive Measures against Parametric Rolling, Feb 2023.

### 7.2 Project references

- [13] I-0500-RD revision 4, Component roll damping after Chakrabarti (2001): evaluation and calculator, 12 Nov 2026 (superseded by this report).
- [14] I-0500 roll damping literature review, revision 1, 11 Nov 2026 (superseded by this report).
- [15] digitalmodel PR #3925, roll_damping_components, merged 12 Nov 2026.
- [16] digitalmodel PR #3966, roll damping benchmark database, acceptance bands and method matrix (open).

### 7.3 External references

- [17] Chakrabarti S., Empirical calculation of roll damping for ships and barges, Ocean Engineering 28 (2001) 915-932.
- [18] Kim N., Kim Y.J. and Ha Y., Experimental study of the free roll decay test for the evaluation of roll damping coefficients, J. Society of Naval Architects of Korea 52(6) (2015) 460-470.
- [19] Gu Y. and Day S., A study on the effects of bilge keels on roll damping coefficient, STAB 2015, Glasgow.
- [20] Journée J.M.J. and Massie W.W., Offshore Hydromechanics, 1st edition, Delft University of Technology, 2001.
- [21] Kjaer R.B., Shao Y. and Walther J.H., Experimental and CFD analysis of roll damping of a wind turbine installation vessel, Applied Ocean Research 143 (2024) 103857.
- [22] Ikeda Y., Himeno Y. and Tanaka N., A prediction method for ship roll damping, Osaka Prefecture University, 1978 (not obtained).
- [23] Himeno Y., Prediction of ship roll damping: state of the art, University of Michigan report 239, 1981 (not obtained).
- [24] Ikeda Y., Fujiwara T. and Katayama T., Roll damping of a sharp-cornered barge and roll control by a new-type stabilizer, ISOPE 1993 (not obtained).
- [25] Robinson R.W. and Stoddart A.W., An engineering assessment of the role of non-linearities in transportation barge roll response, RINA Spring Meeting 1986, paper 8 (also cited as The Naval Architect, 1987) (citation only).
- [26] Standing R.G., Prediction of viscous roll damping and response of transportation barges in waves, 1st ISOPE, 1991 (citation only).
- [27] Downie M.J., Bearman P.W. and Graham J.M.R., Effect of vortex shedding on the coupled roll response of bodies in waves, J. Fluid Mechanics 189 (1988) 243-261.
- [28] Alexandersson M., Mao W. and Ringsberg J.W., Analysis of roll damping model scale data, Ships and Offshore Structures 16(S1) (2021) 85-92.
- [29] Bassler C.C. and Reed A.M., An analysis of the bilge keel roll damping component model, STAB 2009.
- [30] Katayama T. et al., effect of the half-breadth to draught ratio on the bilge-keel roll damping component, Ocean Engineering 188 (2019) 106283.
- [31] Koop A. et al., Predicting roll damping for barge-type FPSO using CFD, OMAE 2019 (abstract).
- Further studies: the 79-row bibliography of the wiki dataset (Section 4.2); Appendix F cites from it by author and year.

### 7.4 Web references

- [32] ANSYS, Aqwa Theory Manual, Nonlinear roll damping, ansyshelp.ansys.com, read 12 Nov 2026.
- [33] Orcina, OrcaWave help, Results: Roll damping, orcina.com/webhelp/OrcaWave, read 12 Nov 2026.
- [34] Koop A., Loubeyre S. et al., Development and verification of modelling practice for CFD calculations to obtain hydrodynamic damping of offshore vessels, OMAE 2022, Hamburg (abstract, MARIN publication page).

## Appendix A Detailed results

### A.1 One-at-a-time sensitivity, full table

| Case | Variation | Total B change | % critical change | % critical |
|---|---|---|---|---|
| Barge | base | – | – | 19.21 |
| Barge | draught -10 % (B/T 6.67) | +5.1 % | +9.6 % | 21.06 |
| Barge | draught +10 % (B/T 5.45) | -4.2 % | -7.9 % | 17.70 |
| Barge | roll amplitude 5 deg | -49.9 % | -49.9 % | 9.62 |
| Barge | roll amplitude 15 deg | +49.9 % | +49.9 % | 28.80 |
| Barge | frequency -20 % | -20.0 % | -20.0 % | 15.37 |
| Barge | frequency +20 % | +20.0 % | +20.0 % | 23.05 |
| Barge | KG -10 % | -1.6 % | -4.7 % | 18.31 |
| Barge | KG +10 % | +1.6 % | +5.2 % | 20.20 |
| Barge | kxx -10 % | +11.1 % | +23.4 % | 23.72 |
| Barge | kxx +10 % | -9.1 % | -17.3 % | 15.88 |
| Barge | A44 0.15 I | +4.3 % | +8.7 % | 20.88 |
| Barge | A44 0.40 I | -5.5 % | -10.7 % | 17.15 |
| Barge | bilge keel 0.3 m over 0.5 L | +57.5 % | +57.5 % | 30.25 |
| Barge | bilge keel 0.6 m over 0.5 L | +79.3 % | +79.3 % | 34.45 |
| Ship | base | – | – | 2.21 |
| Ship | draught -10 % | -7.3 % | +3.0 % | 2.27 |
| Ship | draught +10 % | +9.4 % | -0.6 % | 2.20 |
| Ship | bilge radius -30 % | +30.2 % | +30.2 % | 2.87 |
| Ship | bilge radius +30 % | -23.8 % | -23.8 % | 1.68 |
| Ship | bilge keel breadth -30 % | -17.3 % | -17.3 % | 1.83 |
| Ship | bilge keel breadth +30 % | +20.1 % | +20.1 % | 2.65 |
| Ship | roll amplitude 5 deg | -51.5 % | -51.5 % | 1.07 |
| Ship | roll amplitude 15 deg | +61.7 % | +61.7 % | 3.57 |
| Ship | frequency -20 % | -19.9 % | -19.9 % | 1.77 |
| Ship | frequency +20 % | +19.9 % | +19.9 % | 2.65 |
| Ship | KG -2 % | +7.0 % | -2.7 % | 2.15 |
| Ship | KG +2 % | -8.6 % | +2.8 % | 2.27 |

***Table A.1 – One-at-a-time sensitivity of total viscous damping and of % critical, [study script]***

For the ship, a KG change moves the natural frequency, and the coefficients scale with it, so the coefficient and the percentage move in opposite directions.

### A.2 Practice range from the literature

| Case | Damping, % critical | Source |
|---|---|---|
| Rounded-bilge box (R/B 0.10, B/T 3.1), bare, 5-15 deg, model scale | 1.0 to 1.3 | Kim et al. 2015, Table 3, p. 466 (evaluated here) |
| Same box with bilge keels, small to large, 5-15 deg | 2.6 to 14.9 | Kim et al. 2015, Tables 4-6 |
| Sharp rectangle B/T 6, bare, 15 deg release, model scale | about 10 | Gu and Day 2015, p. 5 |
| Barge-like vessel B/T 8.2, bare, lowest-KG condition, 7 deg release | about 5.3; other conditions lower | Kjaer et al. 2024, Table 5, p. 6; p. 7 |
| Same vessel, full scale | 62 % to 90 % below model scale | Kjaer et al. 2024, p. 14 |
| Rectangular barges, G at the waterline | B/T 4: 6.4 and 10.8; B/T 6: 9.0 and 13.4; B/T 8: 12.7 and 17.0 at 5 and 10 deg | Journée and Massie eq. 7.174 (evaluated here) |
| Ship models generally, zero speed | 5 to 15 | Smith 2019, p. 1 |
| Class default when no data | 10 (viscous) | ABS DLA Guides |

***Table A.2 – Practice range of roll damping, total decay damping except the ABS default, [14]***

Leads not used (search snippets only): a jacket-transport barge study with 3 % additional roll damping; a transport-barge paper with extra damping of about 5 times the potential damping.

## Appendix B Verification and further checks

- **Calculator tests:** 73 on main (PR #3925, component and domain suites); PR #3966 adds 50. With the component and domain suites, 123 pass at PR #3966 head 1dc6aa50d; head fe57174ea changes only one source title in `sources.csv` and its manifest digest.
- **Citations:** `barge_roll_damping` resolves its citations against the wiki source page before it returns; the study ran with the wiki at main plus the dataset of llm-wiki PR #1016 (open), which holds the Q6 table it reads.
- **Second-provider code reviews:** PR #3925 passed at c1efdb34 before merge. PR #3966 and the wiki PR are under review (Appendix E).

| Item | Paper (2001) | ITTC 2011 | ITTC 2024 | Effect, and form used in the calculator |
|---|---|---|---|---|
| Eddy C_R bracket (eq. 25) | on the first product only | on the whole bracket | on the whole bracket | Printed form gives C_R 21 against 124 for Fig. 5; whole-bracket form used |
| OG term in C_R | `1 - OG/d - f1 R/d` | `1 - OG/d` | `1 - (3/2) OG/d - f1 R/d` | Fig. 5 barge, OG -10 ft: 116.3, 117.3, 118.9 (≤ 3 %); all selectable |
| γ in eq. 20 | `r_max + (2M/H) √(A² + B²)` | `(r_max + 2M/H) √(A² + B²)` | same as 2011 | ITTC print gives C_R 76 for Fig. 5; paper form used |
| OG term, eq. 35 | `H0² + 1 - OG/d` | same | `H0² + 1 - (3/2) OG/d` | Generic barge: 19.15 % against 19.51 % (+1.9 %); selectable |
| A1, B1 third term | minus; a2 for a3 | plus; a3 | plus; a3 | ITTC form used |
| Lewis argument ψ | ψ2 only | larger of r_max(0), r_max(ψ2) | same, with tan⁻¹ H0 | ITTC 2024 rule used |
| Bilge-keel normal force | f² | f | f² | Paper and 2024 form used |
| B0 in keel hull pressure | m4³/(...) | m2²/(...) | m4³/(...) | Paper and 2024 form used |
| Wave speed tanh argument | 20 (τ - 0.3) | 20 Ω - 0.3 | 20 Ω - 0.3 | ITTC print fails at zero speed; paper form used |
| Bilge-keel C_D | 22.5 b/(π l φa f) + 2.4 | same | adds KC-number fit | Paper form used; KC fit is way forward |
| Simplified Ikeda | not covered | not covered | regression, x2 = C_M in the eddy term | C_B is needed there; barges are outside the range |

***Table B.1 – Differences between the paper and the ITTC revisions, [1], [17]***

## Appendix C Sensitivity analysis

The sensitivity factor is the percent change in the percentage of critical for a 1 % change in the input, at the base cases of Section 4.3.1. The factors are added to the sensitivity register of the reporting rules.

| Hull | Input | Range tested | Sensitivity factor |
|---|---|---|---|
| Generic barge | Roll amplitude | 5 and 15 deg | 1.00 |
| Generic barge | Linearisation frequency | ±20 % | 1.00 |
| Generic barge | kxx | ±10 % | -2.3 (decrease), -1.7 (increase) |
| Generic barge | Draught | ±10 % | -1.0, -0.8 |
| Generic barge | KG | ±10 % | 0.5 |
| Ship | Roll amplitude | 5 and 15 deg | 1.0, 1.2 |
| Ship | Bilge radius | ±30 % | -1.0, -0.8 |
| Ship | Bilge keel breadth | ±30 % | 0.6, 0.7 |
| Ship | KG | ±2 % | 1.4 |
| Ship | Draught | ±10 % | -0.3, -0.1 |

***Table C.1 – Sensitivity factors, [study script]***

{{FIG:sensitivity}}

***Figure C.1 – Sensitivity factors of the two illustrative hulls***

{{FIG:kxx}}

***Figure C.2 – Generic barge: viscous damping against the assumed roll radius of gyration, 10 deg***

## Appendix D Reusable prompts

> Estimate the equivalent linear viscous roll damping of a barge or ship for input to OrcaWave or AQWA. Pick the scenario row of `data/roll_damping/method_matrix.csv` that fits the hull (bilge radius, B/T, KG, keels, speed). For a sharp-bilge barge use `barge_roll_damping` (eq. 35); for a rounded bilge integrate `eddy_damping_strip` with the actual radius; add the bilge-keel terms where keels exist. Evaluate at the roll natural frequency from the solver's A44(ω_n), at 5, 10 and 15 deg, and report each component in N m s/rad and the total as % of critical with the inertia stated. Grade any comparison with `roll_damping_benchmarks.verdict` against `acceptance_criteria.yaml`. Repeat with kxx ±10 % and KG ±10 %, and state every assumed input.
>
> Data: digitalmodel `data/roll_damping/benchmark_cases.csv` (21 measured or fitted barge damping values from Kim, Kim and Ha 2015; Gu and Day 2015; Kjaer, Shao and Walther 2024; Journée and Massie 2001; publishers' copyright on the papers, values cited with page; read 11 Nov 2026), `acceptance_criteria.yaml` and `method_matrix.csv` (own work, 12 Nov 2026).
>
> Code: github.com/vamseeachanta/digitalmodel, `src/digitalmodel/hydrodynamics/roll_damping_components.py`, `roll_damping_benchmarks.py` and `examples/hydrodynamics/roll_damping/generic_roll_damping_study.py` (the last two in PR #3966, not merged).

## Appendix E Revision history and internal reviews

### E.1 Living-report update log

| Revision | Date | Change |
|---|---|---|
| 5 | 12 Nov 2026, 17:19 UTC (11:19 CST) | Generic report created from the r4 evaluation and the r1 literature review; see E.3 |
| r1 (literature review) | 11 Nov 2026, 23:20 UTC (17:20 CST) | Literature review: 79 studies, 36 reported values; review gate run 1 FAIL 9 (fixed), run 2 FAIL 1 (fixed) |
| 4 | 12 Nov 2026, 00:16 UTC (11 Nov, 18:16 CST) | After the calculator's second-provider code review (5 P2, 2 P3, all fixed); Table 6.1 row 3 moved from 19.1 to 21.3 |
| 3 | 11 Nov 2026, 23:55 UTC (17:55 CST) | After review-gate run 2 (4 wrong statements fixed) |
| 2 | 11 Nov 2026 | After review-gate run 1 (10 items fixed) |
| 1 | 11 Nov 2026, 23:10 UTC (17:10 CST) | First issue of the Chakrabarti evaluation |

***Table E.1 – Update log***

### E.2 Internal reviews of revision 5

| Review | Result | Action |
|---|---|---|
| Technical reviewer (numbers and provenance), 12 Nov 2026 | FAIL: 25 findings (6 wrong, 6 unverified, 13 minor) | All generic findings applied in this revision, among them the practice band (6 % to 13 %), the survey count (eight entries marked †), the direction of the eq. 35 and Journée comparison, the benchmark count, one-sided shading in Figure 6.2, bar bases in Figure 1.1 and the inputs added to Table 4.2; the project-specific findings were applied in the separate project note |
| Codex second-provider review, digitalmodel PR #3966 | Runs 1 to 6 FAIL, all findings fixed; run 7 at 1dc6aa50d PASS, no findings | Run 8 on the source-title commit fe57174ea: PASS, no findings |
| Codex second-provider review, llm-wiki PR #1016 | Run 4 PASS with one P3 nit (fixed) | – |
| Codex second-provider review, fleet-ops PR #271 (sensitivity register) | PASS | – |
| Review gate run 1, 12 Nov 2026 | FAIL: 10 findings across both documents (survey list, section pointer and weakness classes, wiki status, Koop 2022 reference, Gu and Day 11 %, CST stamps; project note: prompts appendix, reference wording, KG rounding) | All applied in this revision; run 2 FAIL on one line (a project code in this table), fixed |

***Table E.2 – Internal reviews of revision 5***

The internal naval architecture mentor review is still needed before any outward use.

### E.3 Owner comments of 12 Nov 2026 and what changed

| # | Comment (summary of his words) | Change in revision 5 |
|---|---|---|
| General (evaluation) | A full roll damping analysis report, updated as more information and data are found | One generic living report; update log E.1; way forward 3.3 |
| General (literature review) | Review together with the evaluation; make the generic report flow as one comprehensive, holistic report | The two documents combined into the standard report sections; the literature digest in Section 5.2.5, Table 6.2, Table A.2 and Appendix F |
| 1 | Separate bullet for the non-reproduced values; find how to reproduce them, or add a way forward | Own bullets in Section 6.1 and 3.1.1; reproduction way forward per item in Section 3.3; reproduction command in Section 5.4 |
| 2 | No human review needed; reviews only for final reports | The review request is removed; no actions for the owner in this report |
| 3 | Open a separate project report for the project questions; keep this an independent roll damping report | All project data and questions moved to a separate project document; none remain here |
| 4 | Make the scaling paragraph into bullet points | Section 5.2.3 is bullets, one per component |
| 5 | Maintain the tables and databases in the right ecosystem location | digitalmodel `data/roll_damping/` (PR #3966); wiki dataset (literature database); C1 and C2 tables indexed from the public repository |
| 6 | Colour-code the verdicts against benchmark acceptance criteria, with ranges of percentages and three colours | Table 4.3 bands (eight quantities); verdict tags in Tables 6.1 and 6.2; Figures 6.1 and 6.2 |
| 7 | Add a chart where available; add charts where the calculations permit | Figures 1.1, 6.1 to 6.6, C.1, C.2 (nine chart figures with ten panels) and the schematic, Figure 4.1 |
| 8 | Add bar charts where calculations permit | Bar charts: Figures 1.1, 6.1, 6.2, 6.4, C.1 |
| 9 | Research online for any other leading method to add | Online survey of 12 Nov 2026; Table 5.2 adds eight entries, marked † |
| 10 | Recommend which method applies where, as a matrix, with the right roll damping per scenario | Table 6.4 (13 scenarios), also kept as `method_matrix.csv` |
| 11 | Is the weakness one of practice or of the method, and how to work around it | Table 6.3 classes each weakness (method, practice, evidence, source) with its workaround |
| 12 | Separate the project completely; one generic layer and one project document | No project name, hull or value in this report; the illustrative barge is the generic hull-library barge |
| 13 | Keep the applicability section generic; project documents refer to this report | The project applicability section is removed; Section 3.3 states how a project document uses this report |

***Table E.3 – Owner comments of 12 Nov 2026 and the changes made***

### E.4 Writing rules applied

Report standard (report-sections.md), writing principles r7, the technical-writer charter, the diffraction and vessel-motions family rules (no naval architecture family file exists), the engineering register of digitalmodel, and the sensitivity register.

## Appendix F Literature digest

### F.1 Barges and sharp-bilge sections

- Kim, Kim and Ha (2015): six decays per configuration from 5, 10 and 15 deg; the relative- and log-decrement methods agree; ζ = r + s·φa (Tables 3-10).
- Gu and Day (2015): CFD of the Jung, Chang and Jo (2006) 2-D sharp rectangle within 3.16 % of the experiment (p. 5). Jung et al. (abstract) report that eddy making strongly cut roll near resonance and that corner separation amplified roll at longer periods.
- Brown, Eatock Taylor and Patel (1983): potential flow matched every motion of flat-bottomed barges except roll near resonance (abstract).
- Kjaer et al. (2024): damping fell as KG rose (Table 7); a large keel raised the quadratic coefficient 3.7 to 5.7 times and cut roll angles by 18 % to 40 %; CFD within -4.6 % to +14.2 % of experiment above 3 deg (p. 14).
- Haver (2016, abstract): Journée's κ-formula held for B/T 5 to 7.5; at B/T 10 the barge model was inappropriate and the κ-formula held only below about 2.5 deg.
- Hajiarab (2013, abstract): potential flow overestimates rectangular-body roll RAOs; skin friction negligible.
- Devolder et al. (2019): OpenFOAM decay of a jack-up installation vessel; bilge keels had little influence in 2-D.

### F.2 Bilge keels

- Location matters: on a 2-D FPSO section, damping by keel position ranged from 0 on the flat bottom to 1.036 kg m s at 45 deg on the bilge, against 0.2196 bare (Gu and Day 2015, Table 2).
- Keels near the free surface shed weaker vortices; Ikeda then overestimates (Yildiz and Katayama 2017, abstract; Yildiz et al. 2019).
- The Ikeda keel-hull interaction term behaves unreasonably at large amplitude and keel size (Bassler and Reed 2009, p. 380).

### F.3 Floaters, CFD and benchmarks

- Koop et al. (2019, abstract): 2-D CFD within 2 % of a 2-D experiment for a barge-type FPSO; 3-D 7 % lower at 15 deg. Koop et al. (2022, abstract): CFD quadratic coefficients from several verifiers within 20 % of each other and of the test.
- Benchmarks: DTMB 5415/5512 decay with keels and speed (Irvine, Longo and Stern 2013); DTC container ship with HERM (Handschel et al. 2015). No multi-institution CFD benchmark on a barge was found.
- SPH: no validated roll damping study for a barge was found.

### F.4 Extracting damping from decay tests

- Methods: log decrement (constant linear damping); relative decrement or extinction curve (Froude; Lewandowski 2004, pp. 268-270); energy methods (Bass and Haddara 1988; Spouge 1988); parameter identification (Alexandersson et al. 2021); curve fitting of heavily damped records (Smith 2019); HERM; internal-mass excitation.
- Biases: decay samples damping only at T_n; scatter is large below 2 deg; fits can return negative coefficients; unmodelled nonlinear restoring is absorbed into damping; few peaks in heavily damped records.
- A quadratic model reproduces most of about 250 decay tests (Alexandersson et al. 2021, p. 9). Where a solver accepts only a quadratic coefficient, the fit must pass through the origin (Kjaer et al. 2024, p. 9).

### F.5 Gaps

- No open full-scale roll decay data set for a transport barge (Stewart and Ewers, BOSS 1979, reported a North Sea barge less damped at full scale than predicted; snippet only).
- No published multi-institution CFD benchmark on a barge.
- B/T above about 8 with a high KG is poorly covered.
- Bilge-keel effectiveness at shallow draught on barges is not quantified.
