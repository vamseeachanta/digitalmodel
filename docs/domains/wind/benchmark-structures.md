# Benchmark structures: how far wind codes differ

Four structures, each run through several wind bases with the same storm (issue #4974, phase 2).
The codes give forces that differ by a factor of 1.8 to 2.2. The averaging period and gust factor cause most
of that in all four cases (in the ship case by construction, because only the period changes). Two single decisions outside that comparison matter more: whether vortex
resonance is checked on the stack, and whether downwind planes of the pipe rack are counted.

<!-- generated:summary -->
| Structure | Lowest force (kN) | Highest force (kN) | Max/min | Largest step (share) |
| --- | ---: | ---: | ---: | ---: |
| Steel stack, along-wind | 39 (API RP 2A-WSD) | 89 (EN 1991-1-4) | 2.25 | averaging and gust (62 %) |
| Pipe-rack bay | 18 (API RP 2A-WSD) | 35 (EN 1991-1-4) | 1.95 | averaging and gust (77 %) |
| Moored ship, beam wind | 794 (1 h, Durst) | 1401 (30 s (MEG4, UFC)) | 1.76 | averaging and gust (100 %) |
| Jacket topsides block | 586 (API / ISO, 1 h static) | 1271 (API, 1 min, sides of buildings) | 2.17 | averaging and gust (58 %) |
<!-- /generated:summary -->

Table 1: lowest and highest wind force for each structure. The last column gives the step with the largest share of the spread.

All forces are nominal wind forces, before load factors and combinations. The geometry, masses and design
winds are inputs chosen for this benchmark; they do not describe a real project. The results are for
comparing codes, not for design.

## How the spread is assigned

Each structure is split into elements. Every element goes through the phase 1 runner
(`digitalmodel.wind.comparison.evaluate_basis`), and the forces are summed. The total is then written as

```
F = F0 x [averaging and gust] x [height profile] x [air density] x [force coefficient] x [shielding]
F0 = sum of 0.5 rho0 U_design^2 A,  rho0 = 1.225 kg/m3 (a normaliser that cancels out)
```

The share of a step is `ln(m_high / m_low) / ln(F_max / F_min)`, where `m_high` and `m_low` are the
multipliers of the step in the highest and the lowest basis. Shares sum to 100 %. A negative share means that
the step narrows the gap. The averaging conversion and the gust factor form one step, because codes divide the
same gust differently: EN 1991-1-4 uses a 10 min mean and a large gust factor, and ASCE 7-02 uses a 3 s gust
and a factor near 1. The EN gust factor falls with height while its mean profile rises, so part of
the height effect in the EN rows sits in the first step.

## 1. Steel stack

Input: height 50 m, diameter 2 m, shell 12.000 mm, unlined, welded, no insulation, 60 kg/m attached mass.
Wind: 28 m/s, 10 min mean at 10 m, open terrain (EN category II, ASCE exposure C). The natural frequency is
0.76 Hz by EN 1991-1-4 Expression (F.3).

<!-- generated:stack -->
| Basis | Averaging period | Force (kN) | Force / lowest | Averaging and gust | Height profile | Air density | Force coefficient |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| EN 1991-1-4 | 10 min | 88.6 | 2.25 | 2.49 | 1.35 | 1.02 | 0.54 |
| ASCE 7-02 | 3 s | 86.1 | 2.19 | 2.18 | 1.17 | 1.00 | 0.70 |
| DNV-RP-C205 | 5 s | 50.9 | 1.29 | 1.50 | 1.09 | 1.00 | 0.64 |
| API RP 2A-WSD | 5 s | 39.4 | 1.00 | 1.50 | 1.09 | 1.00 | 0.50 |
| **max/min** |  |  | **2.25** | 1.65 | 1.23 | 1.02 | 1.40 |
| **share of the spread** |  |  | **100 %** | 62 % | 26 % | 3 % | 9 % |
<!-- /generated:stack -->

Table 2: along-wind force on the stack. Multipliers are relative to the nominal force F0.

![Stack: force by basis and share of the spread](figures/benchmark-stack.png)

Figure 1: along-wind force on the stack and the steps behind the spread between EN 1991-1-4 and API RP 2A-WSD.

- The two onshore codes agree within 3 %, although their steps differ: EN has the larger gust step and ASCE the
  larger force coefficient (0.70 against 0.54).
- The two offshore bases have no dynamic factor. DNV-RP-C205 5.6.1.1 asks for a dynamic analysis of high towers
  and flare booms, so its static row is incomplete for this stack and is shown to size the omission. The EN
  structural factor is 1.15 and the ASCE gust effect factor is 1.07, on different gust definitions.
- The API coefficient of 0.5 for cylinders is the lowest of the four.

### Vortex shedding

<!-- generated:vortex -->
| Basis | Averaging period | Speed at the top (m/s) | Shedding frequency there (Hz) | Critical speed (m/s) | Reduced velocity | Scruton number | Shall be investigated |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| EN 1991-1-4 | 10 min | 36.7 | 3.31 | 8.47 | 24.1 | 3.11 | yes |
| DNV-RP-C205 | 1 min | 35.4 | 3.54 | 7.62 | 23.2 | 3.17 | yes |
<!-- /generated:vortex -->

Table 3: vortex-shedding check at the top of the stack. The last column is the code's trigger for an investigation, not a statement of resonance at the design speed.

Resonance occurs near 8 m/s, a common wind, not at the design speed. Both codes require an investigation: the
critical speed is below 1.25 times the design mean speed (EN 1991-1-4 E.1.2(2)), and the Scruton number is
below the limit of 15 (DNV-RP-C205 9.5.4.8). That limit applies only when the Reynolds number at onset
(0.8 times the critical speed) is at least 5e5; for this stack it is 8.4e5. Below 5e5 the module takes no
Scruton exemption, because the clause's criterion at lower Reynolds numbers is not transcribed. DNV states its check for the 1-year, 1 min wind; the design
wind is used here because no 1-year wind is defined.

<!-- generated:crosswind -->
| Load case | Tip amplitude (m) | Base shear (kN) | Base moment (kN m) | Moment / along-wind |
| --- | ---: | ---: | ---: | ---: |
| Along-wind, EN 1991-1-4, at the design wind |  | 89 | 2419 | 1.00 |
| Cross-wind, EN 1991-1-4 approach 1, at 8.5 m/s | 0.31 | 77 | 2875 | 1.19 |
| Cross-wind, EN 1991-1-4 approach 2, at 8.5 m/s | 0.98 | 244 | 9149 | 3.78 |
<!-- /generated:crosswind -->

Table 4: base loads of the stack from the along-wind gust and from vortex resonance (EN 1991-1-4 Annex E).

![Stack: cross-wind base moment against Scruton number](figures/benchmark-stack-crosswind.png)

Figure 2: base moment from vortex resonance against the Scruton number, for the two approaches of EN 1991-1-4 Annex E.

- **Vortex resonance governs this stack.** Its base moment exceeds the along-wind moment by either approach.
- The two approaches of the same standard differ by a factor of 3.2 here. That is wider than the spread between
  codes for the along-wind force. Annex E does not allow them to be mixed and leaves the choice to the National
  Annex.
- Approach 2 uses the aerodynamic damping for zero turbulence. By the note to
  E.1.5.3(4) this overpredicts the displacement when the wind is turbulent. An amplitude of half a diameter means that the stack needs added damping, more mass or
  aerodynamic devices; it is not a usable design state.
- Both moments fall as the Scruton number rises, and approach 2 drops sharply near 4 pi Ka = 12.6. The
  structural damping is therefore the input to measure or justify first. It is 0.012 here (log decrement, EN 1991-1-4 Table F.2).

## 2. Pipe-rack bay

Input: bay 6 m, width 6 m, height 7 m, two pipe levels with six pipes each (0.114 m to 0.610 m), one 0.3 m
column per line and one 0.3 m deep longitudinal beam per level and line. Wind: 28 m/s, 10 min mean at 10 m,
normal to the pipes. Beams parallel to the wind are left out.

<!-- generated:pipe_rack -->
| Basis | Averaging period | Force (kN) | Force / lowest | Averaging and gust | Height profile | Air density | Force coefficient | Shielding |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| EN 1991-1-4 | 10 min | 35.0 | 1.95 | 2.52 | 0.77 | 1.02 | 1.10 | 1.00 |
| ASCE 7-02 | 3 s | 29.1 | 1.62 | 1.73 | 0.88 | 1.00 | 1.20 | 1.00 |
| DNV-RP-C205 | 5 s | 24.0 | 1.34 | 1.50 | 0.91 | 1.00 | 1.14 | 0.97 |
| API RP 2A-WSD | 5 s | 17.9 | 1.00 | 1.50 | 0.91 | 1.00 | 0.83 | 1.00 |
| **max/min** |  |  | **1.95** | 1.67 | 1.18 | 1.02 | 1.45 | 1.03 |
| **share of the spread** |  |  | **100 %** | 77 % | -24 % | 4 % | 43 % | 0 % |
<!-- /generated:pipe_rack -->

Table 5: wind force on one bay. Multipliers are relative to the nominal force F0.

![Pipe rack: force by basis and share of the spread](figures/benchmark-pipe-rack.png)

Figure 3: wind force on the pipe-rack bay and the steps behind the spread between EN 1991-1-4 and API RP 2A-WSD.

**Shielding rule used in Table 5.** The rack is treated as parallel planes normal to the wind: the windward
column line, six planes of pipes, and the leeward column line.

- DNV-RP-C205: every plane behind the first carries its force times the factor of Table 5-1 (5.3.3). The factor uses
  the solidity of the windward line (0.13) and the spacing over the rack height.
- The other three bases: no reduction. EN 1991-1-4 7.7 and ASCE 7-02 Figure 6-21 give no shielding factor for
  such planes. API RP 2A-WSD 2.3.2.f leaves shielding to the designer's judgement.

<!-- generated:shielding -->
| Basis | No shielding (kN) | DNV Table 5-1 on all planes behind the first (kN) | Windward plane only (kN) | None / windward only |
| --- | ---: | ---: | ---: | ---: |
| EN 1991-1-4 | 35.0 | 33.8 | 10.2 | 3.4 |
| ASCE 7-02 | 29.1 | 28.0 | 7.2 | 4.0 |
| DNV-RP-C205 | 24.8 | 24.0 | 6.7 | 3.7 |
| API RP 2A-WSD | 17.9 | 17.4 | 5.3 | 3.4 |
<!-- /generated:shielding -->

Table 6: the same bay with one shielding rule forced on all bases. "Windward plane only" is a lower bound, not a code rule.

- Counting only the windward plane cuts the force by a factor of 3.4 to 4.0. This decision is larger than the whole
  spread between codes (1.95).
- The only tabulated rule gives a reduction of 3 % to 4 %, because the windward line is open. These sources
  give no support for designing such a rack on its windward plane alone.
- API RP 2A-WSD is lowest because of its cylinder coefficient of 0.5. At these diameters part of the pipes lie
  near or below the drag crisis, where EN, ASCE and DNV give up to 1.2 to 1.3.
- The ASCE guide for wind loads on petrochemical facilities, which covers pipe racks, is not public and was not used.

## 3. Moored ship

Input: waterline length 230 m, hull wind area 2300 m2, superstructure 600 m2 up to 30 m. Wind on the beam,
60 kn as a 30 s mean at 10 m. This is the OCIMF MEG4 criterion (section 3.2.2). MEG4 is not public, so the value is an
input here. UFC 4-159-03 (Digital UFC, version 12/04/2026, 3-7.1) sets the same 30 s period at 10 m. The force
coefficient is Equation 4-2 of the superseded 12 March 2020 UFC 4-159-03 (p. 55) for a typical ship in every row, so
only the averaging period changes. The current UFC moved its chapter 4 force methods to UFS 4-159-03, which is not
public, so the coefficient, the air density (Table 4-1) and C (Table 4-2) are not established in the current edition.

<!-- generated:ship -->
| Basis | Averaging period | Force (kN) | Force / lowest | Averaging and gust |
| --- | ---: | ---: | ---: | ---: |
| 30 s (MEG4, UFC) | 30 s | 1401.0 | 1.76 | 1.00 |
| 1 min, Durst | 1 min | 1237.3 | 1.56 | 0.88 |
| 1 min, Froya | 1 min | 1322.7 | 1.67 | 0.94 |
| 1 h, Durst | 1 h | 794.4 | 1.00 | 0.57 |
| 1 h, Froya | 1 h | 906.1 | 1.14 | 0.65 |
| **max/min** |  |  | **1.76** | 1.76 |
| **share of the spread** |  |  | **100 %** | 100 % |
<!-- /generated:ship -->

Table 7: beam wind force for the same storm, by the averaging period of the steady wind.

![Ship: force by basis and by averaging period](figures/benchmark-ship.png)

Figure 4: beam wind force by basis, and force against averaging period by two conversion models.

- A steady analysis on the 1 h mean gives 57 % to 65 % of the 30 s force. A 1 min basis gives 88 % to 94 %.
- The two conversion models differ by 14 % on force at 1 h. The offshore profile turns 60 kn into 48.3 kn; the
  onshore curve gives 45.2 kn. The exposure of the berth decides which one applies.
- The UFC coefficient ranges from 0.82 to 1.02 by ship type (Table 4-2), which changes the force by up to 24 %.

<!-- generated:mislabel -->
| 60 kn read as | Durst, force factor | Froya, force factor |
| --- | ---: | ---: |
| 30 s | 1.00 | 1.00 |
| 1 min | 1.13 | 1.06 |
| 10 min | 1.55 | 1.32 |
| 1 h | 1.76 | 1.62 |
<!-- /generated:mislabel -->

Table 8: force error when "60 kn" is taken as another mean and then converted to 30 s. A wind speed without its averaging period is ambiguous by up to 76 % on force.

## 4. Jacket topsides block

Input: block 40 m across the wind, 25 m deep, 15 m high, underside 20 m above mean sea level. Wind:
35 m/s, 1 h mean at 10 m.

<!-- generated:topsides -->
| Basis | Averaging period | Force (kN) | Force / lowest | Averaging and gust | Height profile | Air density | Force coefficient |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| API / ISO, 1 h static | 1 h | 586.2 | 1.00 | 1.00 | 1.31 | 1.00 | 1.00 |
| API / ISO, 1 min dynamic | 1 min | 847.4 | 1.45 | 1.57 | 1.21 | 1.00 | 1.00 |
| NORSOK N-003, 1 min | 1 min | 847.4 | 1.45 | 1.57 | 1.21 | 1.00 | 1.00 |
| DNV-RP-C205, 1 min | 1 min | 816.5 | 1.39 | 1.57 | 1.20 | 1.00 | 0.96 |
| API, 5 s gust | 5 s | 1029.3 | 1.76 | 1.98 | 1.16 | 1.00 | 1.00 |
| API, 1 min, sides of buildings | 1 min | 1271.1 | 2.17 | 1.57 | 1.21 | 1.00 | 1.50 |
| **max/min** |  |  | **2.17** | 1.98 | 1.12 | 1.01 | 1.56 |
| **share of the spread** |  |  | **100 %** | 58 % | -11 % | 0 % | 52 % |
<!-- /generated:topsides -->

Table 9: wind force on the topsides block. Multipliers are relative to the nominal force F0.

![Topsides: force by basis and share of the spread](figures/benchmark-topsides.png)

Figure 5: wind force on the topsides block and the steps behind the spread between the highest and lowest basis.

- API, ISO, NORSOK and DNV use the same wind profile and gust model. The DNV comparison for BOEMRE (TA&R 677, section
  2.5) states this for API, ISO and NORSOK, and the coefficients read from API 2INT-MET and DNV-RP-C205 differ
  only in one rounding (0.15 against 0.148). ISO 19901-1, ISO 19902 and NORSOK N-003 were not read directly.
- The spread comes from two choices inside the codes: the averaging period and the shape coefficient. API and ISO allow a 1 h
  wind when the dynamic response is negligible and 1 min when it is not; NORSOK requires 1 min. That choice
  alone changes the force by 1.45.
- API gives 1.0 for the overall projected area of a platform and 1.5 for the sides of buildings (2.3.2.e). Using 1.5 on a
  clad block adds 50 %. DNV Table 5-5 gives 0.96 for this shape, but for a body standing on a surface; the air gap
  below a deck is not covered.
- DNV-RP-C205 does not fix the averaging period of a global load. 1 min is an assumption of this page.

## Assumptions and limits

1. The stack and the rack use a 5 s gust for DNV and API. API RP 2A-WSD 2.3.2.b.3 gives 5 s for total loads on structures under 50 m
   and 15 s above (the code switches when the stack height input exceeds 50 m);
   DNV-RP-C205 names no period, so the API rule is applied to both.
2. The design winds of cases 1 and 2 are 10 min means over open land. The two offshore bases then apply an
   over-sea profile to them, as they would at a coastal site.
3. The ASCE directionality factor is left out. ASCE 7-02 6.5.4.4 allows it only with its own load combinations. The importance
   factor is 1.0.
4. Both gust response factors of the stack use the same total damping: structural 0.012 plus aerodynamic 0.047
   (Expression F.18).
5. National Annexes are not applied. EN values are the recommended ones.
6. Editions: ASCE 7-02, DNV-RP-C205 (October 2010), EN 1991-1-4:2005+A1:2010 and API RP 2A-WSD 21st edition are the
   editions with public copies. Later editions of ASCE 7 and DNV-RP-C205 exist and were not checked.
7. The Durst curve and the end-effect factor are read from printed figures, with a reading error of about
   0.005.

## Sources and checks

Every code number is in `src/digitalmodel/wind/data/wind_basis_register.yml` with its document, edition, clause
or table, and page. Each was read from the page image of a public copy. The register also gives the download address.

| Check | Printed value | Calculated |
|---|---|---|
| ASCE 7-02 Table C6-5, gust effect factor example | 1.01 | 1.01 |
| EN 1991-1-4 Figure D.5, steel chimney with liner, 67 m by 10 m | 1.00 | 1.00 |
| EN 1991-1-4 Figure D.5, 89 m by 10 m | 1.10 | 1.10 |
| EN 1991-1-4 Figure D.4, concrete chimney, 59.5 m by 10 m | 0.95 | 0.95 |
| UFC 4-159-03 (12 March 2020) section 4-4.1, destroyer example, Cyw / C | 0.940 | 0.940 |

Table 10: printed examples reproduced by the module (`tests/wind/test_wind_benchmarks.py`). The EN values are read from contour charts.

The cross-wind response has no printed example in these sources. It is checked by hand calculation only.

To rebuild the tables, the CSV files in `figures/` and the figures:

```
python -m digitalmodel.wind.benchmark_report
```
