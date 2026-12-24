# Mooring wind basis: 1 m2 comparison

**The codes agree on the wind and differ on what to do with it.** For one storm, a
steady mooring check gives between 505 N and 666 N on 1 m2 outside hurricanes. Of that
161 N range, 82 N is the UFC gust ratio, 46 N is the BS 6349-1 factor and 33 N is the choice
of one minute or 30 s. For a permanent mooring, API RP 2SK and
DNV-OS-E301 ask for the hourly mean with a gust spectrum instead of a steady gust. OCIMF
MEG4 checks a ship at a standard berth with a steady 30 s wind, 583.6 N here.

Four checks before any mooring run:

1. Set the design intent first: a standard design to the OCIMF MEG4 and PIANC criteria, or a
   project-specific design on the site's environment with the method its code sets (step 1 of
   "How to choose a code", Figure 9).
2. State the averaging period with every speed. A one-hour 60 kn used as a 30 s wind
   understates the force by a factor of 1.62 (Table 7, Figure 4).
3. Pick the method from the kind of mooring, not from the largest force (Tables 4 and 12, Figure 9).
4. Take squalls separately. No conversion or spectrum on this page applies to them.

These are wind-basis comparisons, not complete mooring design loads. Capacity, allowable
load, margin and governing jurisdiction are not established; project geometry, resistance
and design criteria are missing.

Reference study, revision 7, 23 December 2026, issue #5003 extending #4974. Revision 3 adds time
traces of the averaging periods (Figures 1 and 4), colour figures linked to their tables, two
gust-ratio plots (Figures 6 and 7), a decision tree for the choice of code (Figure 9) and the spread
about the governing code (Figure 10, Table 13). Revision 4 adds an animation of the averaging periods
(Animation 1, HTML edition) and the formula behind each ratio table, in proper notation. Revision 5
runs the animation over the strongest 500 s only, explains gusts, squalls and changes of direction,
qualifies the 30 s convention by vessel dynamics, records the UFC 2020 check and adds the sources and
status of each code provision (Table 14). No value of revision 2, 3 or 4 changes.
Revision 6 sets the design intent, standard or project-specific, as the first step and the first
decision of Figure 9, with new rows in Tables 12 and 14; no value of revisions 2 to 5 changes.
Revision 7 follows the second reading of revision 6: the naval case splits by UFC service type
(types III and IV need a dynamic design whatever the ship size), step 5 applies the governing
checks of the design chosen, wind sheltering between bodies is no longer taken from diffraction,
and the picker commits a case only under an explicit design intent. After the second round,
current sheltering needs its own current evidence (wind data alone give no current reduction), and
bodies moored close together take a coupled dynamic analysis as this study's choice, not as a code
requirement; the UFC types I and II steady check applies where UFC Tables 3-9 and 3-10 allow it.
No value changes.
[HTML edition](mooring-wind-basis.html), with the code summary shown on each code name.

The sibling page [Environmental loads as pressure](loads-as-pressure.md) follows wind and current from
speed to pressure to force code by code, and finds which step moves the force most.

## Basis and method

The input is exactly 60 kn as a 30 s mean at 10 m, the published OCIMF
ship mooring criterion. With 1 kn = 0.514444 m/s it is 30.86664 m/s. Inverting the
existing Froya model gives 24.822786 m/s = 48.251678 kn (48.252 kn rounded).
Calculations retain full precision. At 10 m:

<!-- generated:formula-basis -->
```math
\begin{aligned}
& I_{u} = 0.06 \left( 1 + 0.043 U_{0} \right) \\
& U \left( t \right) = U_{0} \left[ 1 - 0.41 I_{u} \ln  \left( \frac{t}{t_{0}} \right) \right] \qquad t_{0} = 3600 \text{ s} \\
& F = \frac{1}{2} \rho {U \left( t \right)}^{2} C_{f} A
\end{aligned}
```

- U0: hourly mean speed at 10 m in m/s; t: averaging period in s; Iu: turbulence intensity at 10 m (DNV-RP-C205 2.3.2.12, p. 16-17; ISO 19901-1 A.3 and A.4, p38; 7.2 p18 and A.7.2 p37).
<!-- /generated:formula-basis -->

Density is 1.225 kg/m3, projected area is 1 m2 and Cf is 1.0 for every row.
The module reuses `wind.averaging` and `wind.loads`; the BS speed factor
0.85 becomes a force factor 0.7225 after conversion to 3 s. All other force
factors are 1. The BS period shown in the machine table is the precursor 3 s;
the resulting design speed is its one-minute rule. PIANC is a 30 to 60 s
range, with both endpoints retained. MEG4 has no intrinsic conversion;
Froya is the study's external bridge. The UFC ratios act on the common
one-hour mean, so its 30 s result differs from the original 60 kn input.

Animation 1 shows what the averaging periods mean, over the 500 s of the storm where it matters: 900 s
to 1400 s, the zoom of Figure 1, which holds the largest 1 min, 30 s and 3 s means of the whole hour.
The record and its running 1 min and 30 s means draw themselves at a steady pace. Each period's largest
mean of the hour appears once, when the trace reaches the end of its window, and stays; the hourly mean
and the largest 10 min mean, whose window spans the view, are fixed references. The right panel divides
each largest speed by the hourly mean (the gust factor) and squares it to give the force ratio: a 3 s
gust 37 % above the hourly mean gives 88 % more force. The last frame is the zoom of Figure 1 and Table 1.

<!-- widget:wind-animation -->

Animation 1 (HTML edition). The strongest gusts of the hour and their averaging periods, at 10 m: play,
pause or drag the time slider (900 s to 1400 s). With reduced motion set, the page opens on the last frame. Numbers:
[Table 1](#table-1); formula: [Table 8](#table-8).

## What each averaging period means

A wind speed is a mean over a stated time. In one hour of one storm the hourly mean is the
lowest value, and the shorter the averaging period, the higher its largest value in that hour: a
3 s gust sits on a 30 s mean, which sits on a one-minute mean. Figure 1 draws one simulated hour of
the storm on this page, with the window of the largest mean on each period at its level. Table 1
gives the conversion formula beside the record, and the codes that use each period.

The record is synthetic: the NPD (Froya) one-point spectrum about the hourly mean of 24.823 m/s at
10 m, seed 0 of the ten records in Table 9. API RP 2SK recommends this spectrum (Appendix B, p59);
ISO 19901-1 gives the one-point spectrum in the same form (A.7.4, p38-39) and DNV-RP-C205 names it
the Froya spectrum (2.3.4.12, p20). The equation and the simulation are described under "Steady
against spectrum wind" below.

![One hour of wind and its averaging periods](figures/mooring-averaging-trace.svg)

Figure 1. One simulated hour (top) and a zoom on its strongest gusts (bottom). Each thick bar spans
the window of the largest mean on that period, at its level; the triangles give the conversion
formula. Numbers: [Table 1](#table-1).

<!-- generated:trace -->
| Averaging period | Formula speed (m/s) | Formula force (N) | This record, largest mean (m/s) | Window in the record (s) | Codes that use it |
| --- | ---: | ---: | ---: | ---: | --- |
| 1 h | 24.823 | 377.4 | 24.823 | 0 to 3600 | API RP 2SK Method 2, DNV-OS-E301, ISO 19901-1: the base for the spectrum |
| 10 min | 27.085 | 449.3 | 26.510 | 954.5 to 1554.5 | DNV-RP-C205 climate statistics; EN 1991-1-4 mean wind |
| 1 min | 29.992 | 550.9 | 29.102 | 1048.5 to 1108.5 | API RP 2SK Method 1, BS 6349-1, PIANC WG 153B upper end |
| 30 s | 30.867 | 583.6 | 30.603 | 1069.5 to 1099.5 | OCIMF MEG4, UFC 4-159-03, PIANC WG 153B lower end |
| 3 s | 33.773 | 698.6 | 34.076 | 1315.5 to 1318.5 | One member (API RP 2A, ISO 19901-1); ASCE 7 gust |
<!-- /generated:trace -->

Table 1. Largest mean in the hour on each averaging period, at 10 m: conversion formula and the
record of Figure 1. Force on 1 m2 at Cf 1 and 1.225 kg/m3.

- One record is one sample of the storm. Its largest means scatter about the formula; Table 9 and
  Figure 8 give ten records.
- In this record the largest 30 s mean lies inside the largest one-minute mean, and the largest
  3 s gust comes about four minutes later. The code's averaging period decides which of these the
  design takes.
- MEG4 takes the 30 s mean on the basis that a typical moored ship responds too slowly to follow
  shorter gusts (9.3.4.1, p208); a single member does follow a 3 s gust (API RP 2A-WSD 2.3.2.b.3, p19).
  The 30 s is a convention, not a physical cutoff. How much of a gust a moored vessel follows depends on
  its natural periods in surge, sway and yaw (mass and added mass against the stiffness of its lines and
  fenders), on the damping and on the line stiffness itself. UFC 4-159-03 ties the 30 s wind to ships of
  about 1000 tons displacement and above and notes that smaller craft, with shorter natural periods,
  respond to shorter gusts (3-8.1, p38); DNV-OS-E301 and the ABS position-mooring requirements treat the
  gust part as a driver of low-frequency motion near the moored unit's natural period (see Sources and
  status below). A stiff or small mooring should be checked against shorter gusts, and a soft mooring
  against slower ones.

### Gusts, squalls and changes of direction

- **Gust.** A brief rise of the wind above its mean. Meteorological services report the gust as the
  largest 3 s running mean in the observing period (WMO). In this page a gust is the largest t-second
  mean in one hour of a stationary storm: the 3 s, 30 s and 1 min rows of Table 1. The gust factor G(t)
  is that mean over the hourly mean.
- **Squall.** A sudden strong rise of the wind that lasts minutes, then dies away, usually from a
  passing convective storm. The National Weather Service (United States) threshold is a rise of at least 16 kn
  (8 m/s) to a sustained 22 kn (11 m/s) or more for at least one minute; the ABS position-mooring
  requirements use the same 8 m/s and 11 m/s. A squall is not a stationary storm: its mean changes
  within the hour, so neither the period conversions nor the gust spectrum on this page apply
  (ISO 19901-1 A.7.3 Note 3; DNV-RP-C205 2.3.2.18). It is analysed as a time history of speed and
  direction (DNV-OS-E301 Ch.2 Sec.1 B306; ABS).
- **Change of direction.** In a storm the direction wanders about its mean; in a squall it can swing
  through tens of degrees within minutes. The National Weather Service calls a change of 45 degrees or
  more in under 15 minutes, at 10 kn or more, a wind shift; a clockwise change is veering and an
  anticlockwise one backing. A moored ship's wind force depends on the angle of the wind to the ship,
  so a turning wind can load lines that the mean direction leaves slack, and a single-point mooring
  yaws to follow it. DNV-OS-E301 has a squall approach from any direction unless documented otherwise;
  MEG4 takes its 60 kn from any direction for the same reason.
- **Wind rose.** A wind rose shows how often the wind blows from each direction, in speed bands, at one
  site over years (National Weather Service glossary). It describes the site climate and sets the design
  directions; it is project data, so no rose is drawn here. The storm on this page has no direction
  record: it is a speed record about a fixed mean direction, and the codes compared here take the wind
  from the most onerous direction or from any direction.

## Forces and steps

<!-- generated:mooring -->
| Basis | Speed (m/s) | Hour base (N) | Averaging step (N) | Code factor step (N) | Force (N) |
| --- | ---: | ---: | ---: | ---: | ---: |
| One-hour mean | 24.823 | 377.4 | 0.0 | 0.0 | 377.4 |
| BS 6349-1 (2000) | 28.707 | 377.4 | 321.2 | -193.9 | 504.8 |
| API RP 2SK (2005) Method 1 | 29.992 | 377.4 | 173.5 | 0.0 | 550.9 |
| PIANC WG 153B (2022), 60 s | 29.992 | 377.4 | 173.5 | 0.0 | 550.9 |
| PIANC WG 153B (2022), 30 s | 30.867 | 377.4 | 206.2 | 0.0 | 583.6 |
| OCIMF MEG4 (2018) | 30.867 | 377.4 | 206.2 | 0.0 | 583.6 |
| UFC (2016), non hurricane | 32.965 | 377.4 | 288.2 | 0.0 | 665.6 |
| UFC (2016), hurricane | 35.160 | 377.4 | 379.8 | 0.0 | 757.2 |
| DNV-RP-C205 (2010), global | 29.992 | 377.4 | 173.5 | 0.0 | 550.9 |
| ISO 19901-1 (2005), local | 33.773 | 377.4 | 321.2 | 0.0 | 698.6 |
| ISO 19901-1 (2005), global minute | 29.992 | 377.4 | 173.5 | 0.0 | 550.9 |
| ISO 19901-1 (2005), global hour | 24.823 | 377.4 | 0.0 | 0.0 | 377.4 |
| API RP 2A-WSD, component | 33.773 | 377.4 | 321.2 | 0.0 | 698.6 |
| UFC (2016) Figure 3-5, 3 s speed step | 37.745 | 377.4 | 495.2 | 0.0 | 872.6 |
<!-- /generated:mooring -->

Table 2. Forces and additive steps. The steps sum to the final force.
[Full precision CSV](mooring-wind-basis.csv).

![Waterfall from the hour mean](figures/mooring-waterfall.svg)

Figure 2. Force steps from the hour-mean force: hour base, averaging step and code factor step.
The BS code factor is a reduction, drawn back over the averaging step. Numbers: [Table 2](#table-2).

![Forces grouped by application](figures/mooring-forces.svg)

Figure 3. Force by code, coloured by the kind of action: mooring rows together, global and
component actions apart. The onshore row is a speed step only. Numbers: [Table 2](#table-2).

## Source evidence and discrepancies

The mooring register entries were read from held copies on 19 December 2026.
The table gives values and locators only.
The API RP 2SK, DNV, ISO and API RP 2A clauses behind Tables 4 and 5 were read again on
21 December 2026.

<!-- generated:sources -->
| Basis | Locator | Document and edition |
| --- | --- | --- |
| One-hour mean | 2.3.2.12, p. 16-17 | DNV-RP-C205 Environmental conditions and environmental loads (October 2010) |
| BS 6349-1 (2000) | 34 p79 (July 2000 print) | BS 6349-1 (2000) |
| API RP 2SK (2005) Method 1 | 3.3 p15; Appendix B B.2.1 p59 | API RP 2SK (2005) |
| PIANC WG 153B (2022), 60 s | 7.3 p7-152 | PIANC WG 153B (2022) |
| PIANC WG 153B (2022), 30 s | 7.3 p7-152 | PIANC WG 153B (2022) |
| OCIMF MEG4 (2018) | 3.2.2 p49-50; 9.3.4.1 p208 | OCIMF Mooring Equipment Guidelines (4 (2018)) |
| UFC (2016), non hurricane | Figure 3-5, p39 | UFC 4-159-03 (2016 Change 2) |
| UFC (2016), hurricane | Figure 3-5, p39 | UFC 4-159-03 (2016 Change 2) |
| DNV-RP-C205 (2010), global | 2.1.1 p14; 5.1 p47 | DNV-RP-C205 Environmental conditions and environmental loads (October 2010) |
| ISO 19901-1 (2005), local | 7.2 p18; A.7.2 p37 | ISO 19901-1 Petroleum and natural gas industries - Specific requirements for offshore structures - Part 1 Metocean design and operating considerations (2005) |
| ISO 19901-1 (2005), global minute | 7.2 p18; A.7.2 p37 | ISO 19901-1 Petroleum and natural gas industries - Specific requirements for offshore structures - Part 1 Metocean design and operating considerations (2005) |
| ISO 19901-1 (2005), global hour | 7.2 p18; A.7.2 p37 | ISO 19901-1 Petroleum and natural gas industries - Specific requirements for offshore structures - Part 1 Metocean design and operating considerations (2005) |
| API RP 2A-WSD, component | 2.3.2.b.3, p. 19 | API RP 2A-WSD Planning, Designing and Constructing Fixed Offshore Platforms - Working Stress Design (21st edition with Errata and Supplements 1-3 (2000-2007)) |
| UFC (2016) Figure 3-5, 3 s speed step | Figure 3-5, p39 | UFC 4-159-03 (2016 Change 2) |
<!-- /generated:sources -->

Table 3. Editions and locators; value-only transcription.

- MEG4 native density is 1.28 kg/m3 (2018, Appendix A2 p235), compared with
  1.225 here. Existing DNV density 1.226, API 1.2198 and UFC 1.221 are retained.
- DNV's existing lookup member row uses 3 s borrowed from API. The confirmed
  sustained global basis is 60 s: 5.1 p47 asks for a sustained speed on the
  whole structure, and 2.1.1 p14 gives one minute as the usual meaning of sustained.
  Revision 1 cited 5.2.1, which is the pressure formula. Both remain
  labelled; the global evidence does not establish a DNV local component period.
- UFC's registered 2020 period is 30 s (3-8.1 p36; Table 3-9 p27), agreeing with
  the supplied 2016 period. The 2016 Figure 3-5 readings are V3600/V30 =
  0.753 non-hurricane and 0.706 hurricane, V3/V30 = 1.145 and 1.175.
  The check against the 2020 edition, 22 December 2026: the 2020 edition (12 March 2020) keeps
  Figure 3-5 under the same title, "Ratio of Wind Speeds for Various Gusts", and the 3 s readings
  1.145 and 1.175 are the values printed in the table of the 2005 base edition's Figure 3-5 (after
  ASCE 7-95), according to official-domain search extracts of the archived 2005 edition on wbdg.org,
  so the 3 s ratios are taken as unchanged from 2005 to the 2016 change. The 2020 figure's
  own values were not read: wbdg.org, which hosts it, was not reachable from this run. The 2020
  edition was itself superseded on 4 December 2026 by the Digital UFC, which moves the design
  methods to UFS 4-159-03, not public on 21 December 2026. The ratios used here are therefore
  assumed to hold in 2020 and later; the 1 h and 60 s ratios rest on the 2016 desk reading alone.
- ISO 2005 A.3 and A.4 p38 now supply the 10 m conversion. Only the supplied
  10 m formula is confirmed; the model rejects other heights. Zero height
  terms in its adapter disable untranscribed profile coefficients.
- The 3 s speed step comes from UFC Figure 3-5: 1.145 / 0.753 = 1.5206, or 872.6 N.
  The registered ASCE 7-02 curve (C6-2, p298) reads 1.521, or 873.1 N. The two agree
  within 0.1%, inside the reading error of the curve. The row is an onshore speed step
  only. It carries no exposure, directionality or gust-effect factor.

## What each code asks for

Each entry is paraphrased, with the clause and page. The codes are licensed
documents, so their text is not reproduced here; open your own copy at the page given.

<!-- generated:methods-mooring -->
| Code | What it asks for on a mooring | Reference speed and averaging | What is steady, what is peak |
| --- | --- | --- | --- |
| API RP 2SK | Permanent mooring: Method 2. Mobile mooring: either method (3.3, p15) | One-minute mean for Method 1, one-hour mean for Method 2, both at 10 m above still water (3.3, p15) | Method 1 holds one speed constant. Method 2 holds the hourly mean constant and adds a varying part from a gust spectrum (3.3, p15) |
| DNV-OS-E301 | Hourly mean plus NPD/ISO spectrum. A steady one-minute wind is accepted only in place of a missing squall record (Ch.2 Sec.1 B302 to B307, p24-25) | One-hour mean at 10 m, normally the 100-year value (Ch.2 Sec.1 B301, p23, and B304, p24) | Hourly mean plus a gust part that drives slow motion. The mean and the gust force are both included (Ch.2 Sec.1 B302, p24, and C103, p29) |
| OCIMF MEG4 | Steady 60 kn check of the ship's lines for a standard berth (3.2.2, p49-50) | 60 kn from any direction, as a 30 s mean at 10 m (3.2.2, p49-50) | The 30 s speed is held constant. Shorter gusts are left out on the basis that a typical moored ship responds too slowly to follow them; whether a given ship follows them depends on its natural periods, damping and line stiffness (9.3.4.1, p208) |
| PIANC WG 153B | Static check early, dynamic mooring analysis before the design is final (p7-152 and p7-163) | Site wind. 30 s to 60 s mean where no other guidance applies (7.3, p7-152) | Constant speed for the static check, wind time series for the dynamic one (7.3, p7-152) |
| BS 6349-1 | Steady one-minute wind on the ship (34, p79) | One-minute speed for ships, taken as 0.85 of the 3 s gust (34, p79) | The one-minute speed is held constant (34, p79) |
| UFC 4-159-03 | Steady 30 s wind for service types 1 and 2, dynamic analysis considered above them (3-3.1 and 3-3.2, p28-29) | 30 s mean at 10 m for ships of about 1000 tons displacement and above. Smaller craft follow shorter gusts (3-8.1, p38) | The 30 s speed is held constant for mooring service types 1 and 2 (3-3.1, p28) |
| DNV-RP-C205 | Slow wind force on an anchored floater comes from a wind spectrum (5.6.1.2, p51) | Climate given as a ten-minute mean at 10 m. Names the one-minute mean as the usual meaning of sustained wind (2.1.1 and 2.1.2.1, p14) | Sustained speed for the load on the whole structure, a shorter mean for one component (5.1, p47) |
| ISO 19901-1 | Floating structures: wind in detail, with the gust spectrum about the hourly mean (7.2, p18; A.7.2, p36-37) | One-hour mean at 10 m. Defines sustained wind as a mean over ten minutes or longer (3.37, p7; A.7.3, p37) | Local load: 3 s gust. Whole structure: 5 s below 50 m wide, 15 s above. With extreme waves: one minute, or one hour if the structure hardly responds (A.7.2, p37) |
| API RP 2A-WSD | Written for fixed platforms; no mooring rule in the wind clause (2.3.2, p18-20) | One-hour mean at 32.8 ft (10 m). A speed needs its height and duration to mean anything (2.3.2.a and b, p18-19) | 3 s for a member, 5 s for a structure below 50 m wide, 15 s above. With extreme waves: one minute, or one hour if it hardly responds (2.3.2.b.3, p19) |
| API RP 2MET | not established | One-hour mean at 10 m. For squalls, the peak one-minute mean (A.7.3.2, p49; A.7.3.4, p51) | Same choice of period by use as ISO (A.7.2, p48-49) |
| ASCE 7 | Buildings and other structures; not a mooring code | 3 s gust; the averaging clause itself is not established (Commentary Figure C6-2, p298) | A gust-effect factor of 0.85 lowers the 3 s pressure on a rigid structure (6.5.8.1, p30) |
| EN 1991-1-4 | Buildings and other structures; not a mooring code | Mean wind; 600 s averaging in the structural-factor procedure (Annex B, p102-105) | Peak pressure is the mean pressure times 1 + 7 Iv, with Iv the turbulence intensity (4.5, Expression 4.8, p22-23) |
<!-- /generated:methods-mooring -->

Table 4. Mooring requirement, reference speed and what is held steady.

<!-- generated:methods-dynamic -->
| Code | Conversion between periods | Gust spectrum | When a dynamic analysis is asked for | Squalls |
| --- | --- | --- | --- | --- |
| API RP 2SK | Largest t-second mean in one hour from the hourly mean, falling with the logarithm of t; same constants as ISO (B.2.1, Eq. B.1 to B.4, p59) | NPD spectrum recommended. The older API spectrum, at its upper bound, may be considered when the response period is above 500 s, where NPD is uncertain (Appendix B, p59) | Final design of a permanent mooring uses the gusting wind unless the steady minute is shown to be more severe (3.3, p15) | not established |
| DNV-OS-E301 | Refers to DNV-RP-C205 (Ch.2 Sec.1 B305, p24) | NPD/ISO spectrum at every location. Stated range is periods of 2 s to 600 s; longer periods are flagged as uncertain (Ch.2 Sec.1 B303 and its guidance note, p24) | Always for the gust part, because the load is defined as mean plus spectrum (Ch.2 Sec.1 B302, p24) | Time history of speed and direction, about one hour long. Without one, a constant one-minute 100-year speed and no spectrum (Ch.2 Sec.1 B306, p24, and B307, p25) |
| OCIMF MEG4 | None of its own (9.3.4.1, p208) | none; the standard criteria are steady (3.2.2, p49-50) | Not needed for the standard criteria (3.2.2, p49-50; 9.3.4.1, p208) | not established |
| PIANC WG 153B | Refers to other documents (7.3, p7-152) | Time series asked for; the spectrum is not established (7.3, p7-152) | Recommended in the later design phases unless the site is benign (p7-163) | not established |
| BS 6349-1 | One factor, 0.85, from 3 s to one minute (34, p79) | not established | not established | not established |
| UFC 4-159-03 | Ratios to the 30 s speed, separate for hurricane and other winds, independent of speed (Figure 3-5, p39) | not established | Discussed for service types 3 and 4 and for extreme events (3-3.2, p29) | Short-lived events such as gust fronts are treated as non-stationary, outside the 30 s method (3-8.1, p38) |
| DNV-RP-C205 | Froya model from the hourly mean, which keeps the return period. A second formula from the ten-minute mean does not. Suggests adding a margin for conversion uncertainty (2.3.2.11 and 2.3.2.12, p16; 2.3.2.21, p17) | Froya spectrum over water when slow response matters, down to a period of 40 minutes (2.3.4.12, p20) | When the wind has energy near a natural frequency. Notes slow surge, sway and yaw of anchored floaters (5.1, p47; 5.6.1.2, p51) | The conversions do not apply (2.3.2.18, p17) |
| ISO 19901-1 | Shorter means from the hourly mean, falling with the logarithm of the period. Turbulence grows with speed (A.7.3, Eq. A.3 and A.4, p38) | One-point spectrum stated for periods of 2 s to 600 s (A.7.4, p38-39) | Considered when the structure responds strongly at periods above 20 s. Floating structures need the wind studied in detail (7.2, p18; A.7.2, p37) | Needs a time series; neither the conversion nor a spectrum applies (7.4, p19; A.7.3 Note 3, p38) |
| API RP 2A-WSD | Same form as ISO, in foot units (2.3.2.b.1, Eq. 2.3.2-1 to -3, p19) | Same form as NPD, in foot units. API RP 2SK reports errors in this printing (2.3.2.b.2, p19; API RP 2SK Appendix B, p59) | When the wind has energy near the platform's natural frequencies (2.3.2.a, p18) | not established |
| API RP 2MET | Depends on the storm: Froya for winter storms, a separate gust and turbulence model for tropical cyclones, a fixed step from one minute to 3 s for squalls (A.7.3.1 to A.7.3.4, p49-52) | Not applicable to squalls (7.4, p22) | Considered above a 20 s period of excitation (A.7.2, p48-49) | Time series, on a one-minute reference speed (7.4, p22; A.7.3.4, p51) |
| ASCE 7 | Curve of short means over the hourly mean, independent of speed (Commentary Figure C6-2, p298) | not established | not established | not established |
| EN 1991-1-4 | Through turbulence intensity, not through an averaging period (4.5, p22-23) | Used inside the structural-factor procedure (Annex B, p102-105) | not established | not established |
<!-- /generated:methods-dynamic -->

Table 5. Conversion, gust spectrum, dynamic analysis and squalls.

<!-- generated:methods-evidence -->
| Code | Edition used | How it is known | Not established |
| --- | --- | --- | --- |
| API RP 2SK | 3rd edition, October 2005 | clause read in the edition named, 21 December 2026 | squalls |
| DNV-OS-E301 | October 2010 | clause read in the edition named, 21 December 2026 | nothing open |
| OCIMF MEG4 | 4th edition, 2018 | desk notes made with the document open, 19 December 2026; not read again | squalls |
| PIANC WG 153B | 2022 | desk notes made with the document open, 19 December 2026; not read again | gust spectrum, squalls |
| BS 6349-1 | 2000 | desk notes made with the document open, 19 December 2026; not read again | gust spectrum, when a dynamic analysis is asked for, squalls |
| UFC 4-159-03 | 2005 with Change 2, June 2016 | desk notes made with the document open, 19 December 2026; not read again | gust spectrum |
| DNV-RP-C205 | October 2010 | clause read in the edition named, 21 December 2026 | nothing open |
| ISO 19901-1 | 2005, final draft text | clause read in the edition named, 21 December 2026 | nothing open |
| API RP 2A-WSD | 21st edition with supplements | clause read in the edition named, 21 December 2026 | squalls |
| API RP 2MET | 2nd edition, January 2021 | desk notes made with the document open, 19 December 2026; not read again | what it asks for on a mooring |
| ASCE 7 | 7-02 (2002) | confirmed register entries only | reference speed and averaging, gust spectrum, when a dynamic analysis is asked for, squalls |
| EN 1991-1-4 | 2005 with A1:2010, recommended values | confirmed register entries only | when a dynamic analysis is asked for, squalls |
<!-- /generated:methods-evidence -->

Table 6. Edition behind each entry and what is still open.

Three differences matter most:

- **"Sustained" has two meanings.** DNV-RP-C205 uses it for one minute (2.1.1, p14). ISO
  19901-1 defines it as ten minutes or longer (3.37, p7). At this storm the two differ by
  a factor of 1.23 on force. Quote the period, not the word.
- **Steady gust or mean plus spectrum.** MEG4, BS 6349-1 and UFC service types 1 and 2 hold
  one short mean constant. DNV-OS-E301 defines the load as mean plus spectrum. API RP 2SK
  accepts a steady minute for a permanent mooring only if it is shown to be more severe.
- **Slow response is where the spectrum is least certain.** ISO and DNV-OS-E301 state the spectrum
  for periods up to 600 s and DNV-RP-C205 up to 40 minutes. API RP 2SK calls it uncertain
  above about 500 s. A soft mooring can respond in that range, so its slow motion rests on the part
  of the spectrum with the least data behind it.

## What a wrong averaging period costs

The same number, 60 kn, means a different storm on each averaging period. Each row takes
60 kn as quoted on one period. Each column gives the force on the period needed, divided by
the force from using 60 kn unchanged. Above 1 the unchanged number is too low. In symbols:

<!-- generated:formula-mixup -->
```math
\begin{aligned}
& V_{q} = U_{0} G \left( t_{q} \right) \qquad \text{(solved for } U_{0} \text{; } I_{u} \text{ depends on } U_{0} \text{)} \\
& \frac{F_{\text{need}}}{F_{q}} = {\left( \frac{V_{\text{need}}}{V_{q}} \right)}^{2} = {\left( \frac{G \left( t_{\text{need}} \right)}{G \left( t_{q} \right)} \right)}^{2}
\end{aligned}
```

- V_q: the quoted 60 kn; t_q: the period it is quoted on; t_need: the period the check needs. Same density, coefficient and area, 10 m, offshore formula G(t) as above Table 8.
- Worked, 1 h row and 30 s column: U0 = 30.867 m/s, G(30 s) = 1.274, ratio 1.274^2 = 1.62.
<!-- /generated:formula-mixup -->

<!-- generated:mixup -->
| 60 kn quoted as | needed as 3 s | needed as 30 s | needed as 1 min | needed as 10 min | needed as 1 h |
| --- | ---: | ---: | ---: | ---: | ---: |
| 3 s | 1.00 | 0.84 | 0.79 | 0.65 | 0.55 |
| 30 s | 1.20 | 1.00 | 0.94 | 0.77 | 0.65 |
| 1 min | 1.27 | 1.06 | 1.00 | 0.81 | 0.68 |
| 10 min | 1.59 | 1.32 | 1.24 | 1.00 | 0.83 |
| 1 h | 1.98 | 1.62 | 1.52 | 1.22 | 1.00 |
<!-- /generated:mixup -->

Table 7. Force ratio from a period mix-up at 60 kn and 10 m, offshore formula (DNV, ISO, API).

The worst case is an hourly mean taken as a 3 s gust: the force is understated by a factor
of 1.98. The reverse nearly doubles it: 1 / 0.55 = 1.81.

![The same number read on two periods](figures/mooring-mixup-trace.svg)

Figure 4. 60 kn read as a 30 s mean (A) and as an hourly mean (B) are two storms. B's hourly mean
sits on the quoted 60 kn; only A's strongest gusts reach it. On a 30 s basis B gives 1.62 times
A's force, the 1 h row and 30 s column of [Table 7](#table-7).

## How the gust ratio changes with wind speed

The offshore formula makes the sea rougher as the wind rises, so its gust ratio grows with
speed. The UFC and ASCE curves use one ratio at every speed. The force ratio of Table 8 and
Figure 7 is the gust factor squared:

<!-- generated:formula-ratios -->
```math
\begin{aligned}
& \frac{F_{t}}{F_{\text{1 h}}} = \frac{\frac{1}{2} \rho {V_{t}}^{2} C_{f} A}{\frac{1}{2} \rho {V_{\text{1 h}}}^{2} C_{f} A} = {\left( \frac{V_{t}}{V_{\text{1 h}}} \right)}^{2} = {G \left( t \right)}^{2} \\
& U \left( t , z \right) = U_{0} \left[ 1 + C \ln  \left( \frac{z}{H} \right) \right] \left[ 1 - 0.41 I_{u} \left( z \right) \ln  \left( \frac{t}{t_{0}} \right) \right] \\
& C = 0.0573 {\left( 1 + 0.148 U_{0} \right)}^{0.5} \qquad I_{u} \left( z \right) = 0.06 \left( 1 + 0.043 U_{0} \right) {\left( \frac{z}{H} \right)}^{- 0.22} \\
& \text{at } z = H = 10 \text{ m:} \qquad G \left( t \right) = \frac{U \left( t \right)}{U_{0}} = 1 - 0.41 I_{u} \ln  \left( \frac{t}{t_{0}} \right) \\
& \text{UFC Figure 3-5:} \qquad G \left( t \right) = \frac{r_{t / \text{30 s}}}{r_{\text{1 h/30 s}}} \\
& \text{older API:} \qquad G \left( t \right) = 1 + \left[ 3 + 0.6 \ln  \left( \frac{\text{3 s}}{t} \right) \right] 0.15 {\left( \frac{z}{\text{20 m}} \right)}^{- 0.125}
\end{aligned}
```

- Force follows the square of the speed, so density, coefficient and area cancel: the force ratio is the gust factor G(t) squared.
- Offshore formula, the NPD (Froya) form: DNV-RP-C205 2.3.2.12, p. 16-17 with height; ISO 19901-1 A.3 and A.4, p38; 7.2 p18 and A.7.2 p37, confirmed here at 10 m only. U0 is the hourly mean at H = 10 m in m/s, t the averaging period in s, t0 = 3600 s, z the height in m.
- Worked, hourly mean 60 kn = 30.867 m/s: Iu = 0.1396, G(3 s) = 1.406, so the force ratio is 1.406^2 = 1.98; G(30 s) = 1.274 gives 1.62 (Table 8).
- UFC 4-159-03 (2016) Figure 3-5 gives r, the speed over the 30 s speed, for each period; dividing by r for one hour gives G(t). ASCE 7-02 Commentary Figure C6-2, p298, gives G(t) directly as a curve.
- Older API gust factor: API RP 2SK B.3.1, Eq. B.11 to B.13, p60, for t up to 60 s; independent of the wind speed.
<!-- /generated:formula-ratios -->

<!-- generated:ratios -->
| Basis | 1 min speed | 30 s speed | 3 s speed | 1 min force | 30 s force | 3 s force |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Froya / ISO / NPD, hourly mean 20 kn | 1.145 | 1.170 | 1.252 | 1.31 | 1.37 | 1.57 |
| Froya / ISO / NPD, hourly mean 40 kn | 1.190 | 1.222 | 1.329 | 1.42 | 1.49 | 1.77 |
| Froya / ISO / NPD, hourly mean 60 kn | 1.234 | 1.274 | 1.406 | 1.52 | 1.62 | 1.98 |
| Froya / ISO / NPD, hourly mean 80 kn | 1.279 | 1.326 | 1.483 | 1.64 | 1.76 | 2.20 |
| Froya / ISO / NPD, hourly mean 100 kn | 1.324 | 1.378 | 1.560 | 1.75 | 1.90 | 2.43 |
| UFC (2016), non hurricane, any speed | 1.246 | 1.328 | 1.521 | 1.55 | 1.76 | 2.31 |
| UFC (2016), hurricane, any speed | 1.320 | 1.416 | 1.664 | 1.74 | 2.01 | 2.77 |
| ASCE 7-02 curve, any speed | 1.248 | 1.328 | 1.521 | 1.56 | 1.76 | 2.31 |
| Older API gust factor, any speed | 1.197 | 1.265 | 1.491 | 1.43 | 1.60 | 2.22 |
<!-- /generated:ratios -->

Table 8. Short-mean speed and force divided by their hourly values, at 10 m.

![Gust ratio against wind speed](figures/mooring-gust-ratios.svg)

Figure 5. Speed ratio against hourly mean speed. The offshore 3 s ratio meets the UFC value near
90 kn hourly mean. Numbers: [Table 8](#table-8).

![Gust factor against averaging period](figures/mooring-gust-periods.svg)

Figure 6. Gust factor against averaging period. Every curve drawn to one hour meets 1 at the hourly
mean; the older API gust factor is defined only up to 60 s (API RP 2SK B.3.1, p60), so its curve stops
there and is not extended to the hour. The offshore formula rises with the hourly mean speed; the UFC
and ASCE 7 curves do not. Numbers at 3 s, 30 s and
one minute: [Table 8](#table-8).

![Force ratio by basis and period](figures/mooring-gust-bars.svg)

Figure 7. Force on the largest short mean over the hourly force, by basis and period: the speed
ratios of Table 8 squared. Numbers: [Table 8](#table-8).

- ISO 19901-1 (7.1, p17) expects the ratio of gust to hourly mean over the sea to stay below about
  1.5. The formula passes that near 84 kn hourly mean, so treat higher speeds as extrapolation.
- DNV-RP-C205 (2.3.2.15, p17) bases the formula on winter storms in the Norwegian Sea and
  advises caution elsewhere.
- The older API gust factor (API RP 2SK B.3.1, p60) gives 1.491 at 3 s where the current
  formula gives 1.361 for this storm: 20% more force. Check which one a program applies when
  it offers an "API" wind.

## Steady against spectrum wind

API RP 2SK (2005), 3.3 p15 and B.2.1 p59, separates Method 1 steady
one-minute wind from Method 2 one-hour mean plus spectrum. This example uses
the NPD spectrum, which Appendix B p59 recommends. The older API RP 2A (1993) spectrum is a
different formulation; Appendix B keeps it, at its upper bound, for periods above 500 s.
The two are run side by side on a generic 25 m/s hourly mean, with the same seeds, in
[API and NPD gust spectra, side by side](loads-as-pressure.md#api-and-npd-gust-spectra-side-by-side).
The equations are independently available in
[OrcaFlex Wind spectra](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Windspectra.htm).
At 10 m, one-sided PSD S has units (m/s)^2/Hz:

```
S(f) = 320 (U0/10)^2 / [1 + f_reduced^0.468]^[5/(3 x 0.468)]
f_reduced = 172 f (U0/10)^(-0.75)
```

NumPy PCG64 seeds 0 to 9 generate 3600 s records at dt = 0.5 s using
random phases and fixed amplitudes sqrt(2 S df), df = 1/3600 Hz. DC and
Nyquist bins are zero. Frequencies run from 1/3600 to below 1 Hz, which is wider
than the 1/600 to 0.5 Hz stated by ISO 19901-1 (A.7.4, p39) and extrapolates at both ends.
Each record therefore has exactly the specified mean and discrete spectral
variance. No normalization to Froya gust targets, clipping or spatial averaging
is applied. Rolling rectangular means use all complete windows without wrapping.
Peak force is the sampled instantaneous quasi-static force, not a 3 s mean
force or a dynamic response. Cutoffs and sampling affect it; no continuous-time
extreme or return-period load is established from ten realizations.

<!-- generated:spectrum -->
| Metric | Mean across seeds | Sample SD | Minimum | Maximum |
| --- | ---: | ---: | ---: | ---: |
| mean_m_s | 24.823 | 0.000 | 24.823 | 24.823 |
| max_60s_m_s | 29.705 | 0.925 | 28.311 | 31.472 |
| max_30s_m_s | 30.990 | 0.765 | 29.966 | 32.065 |
| max_3s_m_s | 34.821 | 1.105 | 33.572 | 37.459 |
| mean_force_N | 384.319 | 0.000 | 384.319 | 384.319 |
| peak_N | 837.750 | 39.145 | 782.634 | 891.450 |
| peak_over_steady | 1.436 | 0.067 | 1.341 | 1.528 |
<!-- /generated:spectrum -->

Table 9. Between-seed scatter. Speeds in m/s, peak in N, ratio dimensionless.
[Per-seed results](mooring-spectrum-seeds.csv). The steady 30 s comparator is
30.866640 m/s and 583.559 N. Random largest 30 s means need not equal that
conversion-model value. The peak ratio is only a comparison to steady force.

### Mean, gust and peak side by side

The record columns of Table 10 and the peak ratio of Table 9:

<!-- generated:formula-peaks -->
```math
\begin{aligned}
& \overline{V}_{t} \left( \tau \right) = \frac{1}{n} \sum_{k=0}^{n-1} V \left( \tau + k \Delta t \right) \qquad n = \frac{t}{\Delta t} \\
& \frac{F_{\text{max, } t}}{F_{\text{1 h}}} = {\left( \frac{\max_{\tau} \overline{V}_{t} \left( \tau \right)}{U_{0}} \right)}^{2} \\
& \frac{\overline{F}}{F \left( U_{0} \right)} = \frac{\overline{{V}^{2}}}{{U_{0}}^{2}} = 1 + {I_{\text{u,rec}}}^{2} \qquad I_{\text{u,rec}} = \frac{\sigma_{V}}{U_{0}} \\
& \frac{F_{\text{peak}}}{F_{\text{30 s}}} = \frac{\max_{k} \frac{1}{2} \rho {V_{k}}^{2} C_{f} A}{\frac{1}{2} \rho {\left( U_{0} G \left( \text{30 s} \right) \right)}^{2} C_{f} A}
\end{aligned}
```

- V(tau): the simulated record, sampled every dt = 0.5 s; the running mean uses complete windows only.
- Records / hourly mean (Table 10): the largest running mean of each record, squared, over U0 squared. The one-hour row is the mean of the sampled force over the force of the mean speed.
- Worked: the record's turbulence intensity is 0.1354 (Table 11), so the mean force is 1 + 0.1354^2 = 1.0183 times the force of the hourly mean: the 1.02 of Table 10.
- peak_over_steady (Table 9): the largest sampled force over the steady 30 s force.
<!-- /generated:formula-peaks -->

<!-- generated:peaks -->
| Force on 1 m2 | Formula (N) | Records, mean (N) | Records, range (N) | Records / hourly mean |
| --- | ---: | ---: | ---: | ---: |
| One-hour mean | 377.4 | 384.3 | 384.3 to 384.3 | 1.02 |
| Largest 60 s mean | 550.9 | 540.9 | 490.9 to 606.7 | 1.43 |
| Largest 30 s mean | 583.6 | 588.6 | 550.0 to 629.7 | 1.56 |
| Largest 3 s mean | 698.6 | 743.3 | 690.3 to 859.5 | 1.97 |
| Largest instant, 0.5 s sample | none | 837.8 | 782.6 to 891.4 | 2.22 |
<!-- /generated:peaks -->

Table 10. The conversion formula against ten simulated hours of the same storm.

![From hourly mean to peak](figures/mooring-mean-to-peak.svg)

Figure 8. Formula and records from the hourly mean to the largest instant; the band hue gives the
period, as in Figure 1. Numbers: [Table 10](#table-10).

- The formula and the records agree within 2% on average at one minute and 30 s. One record can sit
  11% below or 10% above the formula at one minute.
- At 3 s the records run 6% higher on average, up to 23% in one record. The codes give no value for the
  instantaneous peak; 838 N is the mean of ten records and depends on the 0.5 s sample.
- The gusts add 1.8% to the mean force, because force follows the square of the speed.

<!-- generated:turbulence -->
| Turbulence intensity at 10 m | Value |
| --- | ---: |
| Gust formula, ISO Eq. A.4 | 0.1240 |
| NPD spectrum, periods 2 s to 600 s | 0.1242 |
| Simulated record, periods just over 1 s to one hour | 0.1354 |
<!-- /generated:turbulence -->

Table 11. Why the records are gustier than the formula. Over the range the codes state, the
spectrum and the formula carry the same turbulence. The record adds slower and faster gusts
from outside that range.

Conversions and stationary spectra are not valid for squalls (ISO 19901-1:2005
A.7.3 Note 3; DNV-RP-C205:2010 2.3.2.18). A structure's dynamic response is
outside this page. Coherence, aerodynamic admittance and mooring response
are not evaluated.

## Which wind for which analysis

| Analysis | Wind to use | Basis | Watch for |
| --- | --- | --- | --- |
| Ship at a standard berth, steady check | 30 s mean, constant | OCIMF MEG4 3.2.2; UFC 4-159-03 3-3.1, service types I and II | Convert the site speed to 30 s first. For UFC types I and II, only where the case suits it: the notes of UFC Table 3-9 hold and no condition of UFC Table 3-10 applies (for example wind above 65 kn for larger vessels, current above 3 kn); for multiple or nested ships, consider specialised tools (3-2.6) |
| Naval berth, service types III and IV | Site wind for the design storm, in a dynamic analysis designed case by case | UFC 4-159-03 (2016 and 2020) 3-2.6 | Ship size sets only the gust duration of a quasi-static check, not the method; the dynamic results govern |
| Mobile offshore mooring, steady check | One-minute mean, constant | API RP 2SK 3.3, Method 1 | Not for final design of a permanent mooring by default |
| Permanent mooring, dynamic analysis | One-hour mean plus NPD/ISO spectrum | API RP 2SK 3.3, Method 2; DNV-OS-E301 B302 to B304 | Low-frequency damping strongly affects the result; use ten or more records |
| Berth in the later design phase | Wind time series | PIANC WG 153B p7-163 | The spectrum to use is not established there |
| Squall | Measured or scaled time history; without one, constant one-minute speed | DNV-OS-E301 B306 and B307; ISO 19901-1 7.4 | No spectrum and no period conversion |
| One component | 3 s gust, constant | ISO 19901-1 A.7.2; API RP 2A 2.3.2.b.3 | Not the whole-ship force |
| Standard berth design | 60 kn from any direction, 30 s mean at 10 m, constant, with each standard current case: 3 kn at 0 or 180 deg, 2 kn at 10 or 170 deg, 0.75 kn at the heading of greatest beam load | OCIMF MEG4 3.2.2; PIANC WG 153B 7.3 (static check; oil, gas and petrochemical terminals) | Motions, lines, winches, hooks, fittings (bitts) and fenders against the guideline limits that apply; MEG5 is in preparation and no single moored-fender limit is established (assumed); not the site's own environment |
| Project-specific berth design | Site wind from all directions, by the site's directional statistics, as a time series or a spectrum about the site hourly mean; squalls, current and water levels from site data | PIANC WG 153B p7-163; PIANC WG 186 (assumed); API RP 2SK 3.3, Method 2, applied at a berth as a modelling choice | The spectrum is not established in PIANC; directions and return periods come from site data |
| Bodies moored close together (side by side, nested, ship at a moored unit) | As the project-specific row, on every body, in one multi-body analysis; a coupled dynamic analysis is this study's choice | Method: UFC 4-159-03 (2020) 3-2.6 asks that specialised tools be considered for multiple or nested ships; no code read here makes proximity alone require a dynamic analysis. Wave interaction: a coupled radiation and diffraction analysis in 6N degrees of freedom, with each body's damping; resonance in the gap can occur (DNV-RP-H103 2.3.5). Sheltering: not from diffraction; UFC 4-159-03 (2020) Figures 2-4 and 2-5 note blockage by adjacent ships without a value. Wind: credit only from directional aerodynamic data for the configuration, wind tunnel or CFD (assumed). Current: credit only from direction- and configuration-specific current data, such as the multiple-ship model tests UFC 4-6 cites, or a validated hydrodynamic current model (assumed); wind data alone give no current reduction | Each load needs its own evidence: load each body in full with the load that lacks it, from every direction; sheltering varies with direction and relative position; the wave coupling can raise the relative motion |
| Dolphins, piles and spuds in a project-specific design | Any of the rows above | Foundation stiffness from site geotechnical data representative of the design life: BS 6349-2:2019 and BS 6349-1-3 (assumed) | A rigid foundation changes the natural periods and the share of load between lines and fenders |
| Simplified screening study | Steady 30 s wind force of the standard row against the force of gust records from the same hourly mean: a wind-only screen | This page (Tables 9 and 13) | Neither intent: no mooring response or component utilisation, rigid foundations, no multi-body interaction, no site directionality; name what the design removes |

Table 12. Screening guide to the choice of wind. The project's own criteria and the edition
in force decide. "Ten or more records" is this study's advice, not a code value. Rows marked
assumed rest on official-domain search extracts, not on the clause read (Table 14).

For the next analysis, run the steady check of the governing mooring code and one
mean-plus-spectrum case from the same hourly mean, and report both on the same storm. The
wind alone raises the peak force by a factor of about 1.44 over the steady 30 s force (Table 9).
A larger rise in line tension comes from the response of the moored system. The
[dynamic unit check](../environmental-loads/dynamic-check.md) shows that effect by period and damping.

## How to choose a code

A comparison shows the spread; a design needs one basis and a reason for it. Five steps:

1. **Set the design intent: standard or project-specific.** Whoever owns the design basis, the
   client or the design authority, sets it before any further analysis; a berth mooring design is
   one of the two kinds.
   - **Standard design** to the OCIMF MEG4 and PIANC guidelines. Inputs: the guidelines' standard
     environmental criteria (MEG4 3.2.2: 60 kn from any direction as a 30 s mean at 10 m, with each
     of its standard current cases: 3 kn at 0 or 180 deg, 2 kn at 10 or 170 deg, 0.75 kn at the
     heading of greatest beam load). Method: quasi-static. Acceptance: the ship's motions and its
     lines, winches, hooks, fittings (bitts) and fenders against the guideline limits that apply. MEG4
     (2018) is current and MEG5 is in preparation; this page does not hold a complete set of those
     limits, and no single fender limit for a moored ship is established (assumed).
   - **Project-specific (custom) design.** Inputs: the site's actual environment (wind with its
     directionality, gusts as a spectrum or a time series, squalls, current and water levels) and
     foundation (geotechnical) data for dolphins, piles and spuds representative of the design life
     (assumed). Method: the method the code chosen in step 2 sets for the case: a dynamic
     analysis where it requires one (UFC service types III and IV, 3-2.6; a permanent offshore
     mooring), a quasi-static check where it allows one and the case suits it (UFC service types I
     and II, where the notes of UFC Table 3-9 hold and no condition of UFC Table 3-10 applies).
     For bodies moored close together, UFC 3-2.6 asks that specialised tools be considered for
     multiple or nested ships and DNV-RP-H103 2.3.5 describes a coupled wave analysis in which
     resonance can occur; no code read here makes proximity alone require a dynamic analysis. A
     coupled dynamic multi-body analysis is this study's choice, with the wave interaction from a
     coupled diffraction analysis and the damping of each body. Diffraction gives no sheltering.
     Wind sheltering is credited only from directional aerodynamic data for the configuration
     (wind tunnel or CFD). Current sheltering is credited only from direction- and
     configuration-specific current data or a validated hydrodynamic current model; wind data
     alone give no current reduction. Without the evidence for a load, each body takes that load
     in full. Acceptance: the governing checks of that code and the project's criteria.
   - **A simplified screening study** is neither. The example on this page is one: a wind-only
     screen that sets the steady MEG4 wind force against the force of gust records from the same
     hourly mean (Table 9), with rigid foundations, one body and no mooring response or component
     utilisation solved. A standard design replaces the screen with a quasi-static mooring analysis
     that checks every line, fitting and fender against the guideline limits; a project-specific
     design replaces the standard criteria with site data, the rigid foundations with site
     geotechnical stiffness and the single body with the multi-body system. A screening study
     states which of these remain.
2. **Take the code written for what is moored, and where.** A ship at a berth: OCIMF MEG4
   for the ship's lines and fittings, PIANC WG 153B for the berth. A permanent offshore
   mooring: API RP 2SK or DNV-OS-E301. A naval facility: UFC 4-159-03. A port designed to
   British practice: BS 6349-1. Codes for fixed platforms, members or buildings (API RP 2A,
   ISO 19901-1 local actions, ASCE 7, EN 1991-1-4) give the wind, not the mooring method.
3. **Match the wind to the response.** Use the averaging period and gust treatment the chosen
   code gives for the analysis (Table 12), and quote the period with every speed. Use the
   coefficients written for the body (MEG4 gives them for ships), not a generic Cf, and the
   code's own height and shielding rules.
4. **Check against the most onerous code that could apply, and explain the gap.** Run the
   other applicable mooring codes on the same storm. A gap that comes from the averaging
   period, the gust ratio or a code factor is convention: keep the governing code's value and
   state the gap. A gap that comes from physics, such as a soft mooring that follows slow
   gusts or a squall, needs its own analysis: the mean-plus-spectrum case or a squall time
   history.
5. **Apply the selected design's governing checks, and report one comparison.** The acceptance
   checks of the design set in steps 1 and 2 decide. Where that design is quasi-static (a standard
   design; UFC service types I and II where the notes of Table 3-9 hold and no condition of
   Table 3-10 applies), the steady value of its code is the design basis, and a dynamic case from
   the same hourly mean shows whether the moored system amplifies it. Where the code requires a
   dynamic analysis (UFC service types III and IV, whatever the ship size; a permanent offshore
   mooring), or the study chooses one (bodies moored close together: this study's choice), the
   dynamic results are the design basis and the steady check is a comparison only. Run the
   dynamic case with several seeds and report each seed's maximum and their mean. Take squalls separately.

![How to choose a code](figures/mooring-choose-code.svg)

Figure 9. How to choose a code: the design intent first, standard (MEG4 and PIANC, steady) or
project-specific (site data, the method its code requires); then from what is moored, and where, to the code
and its wind, then steps 3 to 5. In the HTML edition each leaf box is a button once the design intent
is set, and the picker below makes the same choice in three steps. Clauses: [Table 4](#table-4) and [Table 5](#table-5); winds: [Table 12](#table-12).

<!-- widget:choose-code -->

At the storm on this page (60 kn as a 30 s mean), a standard design takes MEG4 for a ship at a berth:
583.6 N on 1 m2 at Cf 1 and the common density 1.225 kg/m3 (609.8 N at MEG4's own 1.28 kg/m3).
These are wind forces only, not a solved mooring response. The other mooring codes bracket it
from 504.8 N (BS 6349-1, 13.5 % lower) to 665.6 N (UFC, non-hurricane, 14.1 % higher), and all
three causes of that range (gust ratio, code factor, averaging period) are convention. A design
that follows MEG4 and states this range has considered the alternatives; it does not need to
adopt the largest.

![Spread about the governing code](figures/mooring-spread.svg)

Figure 10. Steady force of each mooring code against the governing code, MEG4 in this example.
Numbers and causes: [Table 13](#table-13). The percentage in Table 13:

<!-- generated:formula-spread -->
```math
\frac{F_{c}}{F_{\text{MEG4}}} - 1 = {\left( \frac{k_{c} V_{t_{c}}}{V_{\text{30 s}}} \right)}^{2} - 1 \qquad V_{t_{c}} = U_{0} G \left( t_{c} \right)
```

- k_c: the code's speed factor, 0.85 for BS 6349-1 on the 3 s gust (34 p100), 1 otherwise; t_c: the code's averaging period. UFC takes V_c = U0 / r(1 h/30 s) from Figure 3-5.
- Worked, API RP 2SK Method 1: (V_1min / V_30s)^2 - 1 = -5.6 % (Table 13).
<!-- /generated:formula-spread -->

<!-- generated:spread -->
| Basis | Force on 1 m2 (N) | Against OCIMF MEG4 | Cause of the difference |
| --- | ---: | ---: | --- |
| BS 6349-1 (2000) | 504.8 | -13.5 % | 0.85 factor on the 3 s gust (convention) |
| API RP 2SK (2005) Method 1 | 550.9 | -5.6 % | One-minute mean instead of 30 s (convention) |
| PIANC WG 153B (2022), 60 s | 550.9 | -5.6 % | One-minute mean instead of 30 s (convention) |
| PIANC WG 153B (2022), 30 s | 583.6 | 0 % | Same period |
| OCIMF MEG4 (2018) | 583.6 | 0 % | Governing code in this example |
| UFC (2016), non hurricane | 665.6 | +14.1 % | UFC gust ratio to the 30 s speed (convention) |
| UFC (2016), hurricane | 757.2 | +29.8 % | Hurricane gust ratio; only where the design storm is a hurricane |
<!-- /generated:spread -->

Table 13. Mooring codes against the governing code at 60 kn as a 30 s mean, 10 m, 1 m2, Cf 1 and
1.225 kg/m3. A gust spectrum raises the peak to about 1.44 times the steady force (Table 9); that
gap is physics, so the dynamic case analyses it rather than stating it.

## Sources and status of each provision

Each provision the page relies on, with independent official sources checked on 22 December 2026:
publisher, standards-body, regulator, government or class-society pages only, no unofficial copy of
a standard. **Confirmed** means the clause was read in the held copy named in Table 6 on
21 December 2026. **Assumed** means it rests on desk notes, a draft text or a secondary source, and
the clause itself was not read again; the sources then show agreement, not the code's own text.
wbdg.org, dnv.com, rules.dnv.com and the ISO preview pages were not reachable from this run, so the
sources below were checked through official-domain search extracts, not read in full.

| Provision | Status | Independent sources | Editions since |
| --- | --- | --- | --- |
| OCIMF MEG4 3.2.2: 60 kn from any direction, 30 s mean at 10 m | assumed (desk notes, 19 Dec) | [OCIMF MEG4 page](https://www.ocimf.org/publications/books/mooring-equipment-guidelines-meg4) (standard environmental criteria); [INTERTANKO MSMP guidance, IRClass](https://www.irclass.org/media/3984/intertanko-guidance-on-mooring-system-management-plans-msmp-mooring_.pdf) (60 kn, any direction, with the current cases); [IACS Rec. 10 Rev.4, ABS](https://ww2.eagle.org/content/dam/eagle/regulatory-news/2022/IACS-Rec-10.pdf) (30 s mean at 10 m, any direction) | MEG4 (2018) current; MEG5 in preparation ([OCIMF newsletter 163](https://www.ocimf.org/news-and-events/newsletter/issue-163-september-2026)) |
| OCIMF MEG4 9.3.4.1: shorter gusts left out because a moored ship does not follow them | assumed; not found on any OCIMF page | UFC 4-159-03 (2020) text: about 30 s gusts govern ships of about 1000 t and above, shorter natural periods follow shorter gusts; [DNV-OS-E301 (2010)](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/OS-E301.pdf): gust part drives low-frequency motion; [ABS position mooring requirements (2022)](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/archives/offshore/292-position-mooring-systems/292-position-mooring-reqts-july22.pdf): natural period from mass and mooring stiffness. None states a hard 30 s cutoff | as above |
| PIANC WG 153B 7.3: 30 s to 60 s mean where no other guidance applies; dynamic analysis in later phases | assumed (desk notes; report not public) | [PIANC USA report list](https://pianc.us/new-pianc-working-group-reports-available/) (title and date, October 2022); [PIANC WG 153C page](https://www.pianc.org/publication/recommendations-for-the-design-and-assessment-of-liquid-and-gas-marine-terminals-handling-fossil-based-and-clean-alternative-fuels-and-cargoes/) (successor). Neither shows the averaging period | succeeded by WG 153C (2025) |
| BS 6349-1 (2000) 34: one-minute speed on ships is 0.85 of the 3 s gust | assumed (desk notes; clause text not public) | [BSI, BS 6349-1:2000](https://shop.bsigroup.com/ProductDetail/?pid=000000000030055558) (withdrawn 30 June 2016); [BSI, BS 6349-1-2:2016+A1:2017](https://knowledge.bsigroup.com/products/maritime-works-general-code-of-practice-for-assessment-of-actions) (actions); [BSI, BS 6349-4:2026](https://knowledge.bsigroup.com/products/maritime-works-design-of-fendering-and-mooring-systems-code-of-practice) (mooring). Where the factor sits now is not established | withdrawn; actions in BS 6349-1-2, mooring in BS 6349-4:2026 |
| UFC 4-159-03 3-8.1: 30 s mean at 10 m for ships of about 1000 t and above | confirmed (2016 Change 2, 3-8.1 p38, and 2020, 3-8.1, read 23 Dec 2026) | UFC 4-159-03 (2020) and (2005) text on [WBDG](https://www.wbdg.org/ffc/dod/unified-facilities-criteria-ufc/ufc-4-159-03); [IACS Rec. 10 Rev.4](https://ww2.eagle.org/content/dam/eagle/regulatory-news/2022/IACS-Rec-10.pdf) (30 s at 10 m) | 2020 edition, marked superseded on its WBDG copy; WBDG lists a 4 Dec 2026 UFC; supersession by a separate UFS 4-159-03 not confirmed |
| UFC 4-159-03 Figure 3-5: V3/V30 = 1.145 and 1.175 | assumed (desk notes) | UFC 4-159-03 (2005) Figure 3-5 table on [WBDG](https://www.wbdg.org/ffc/dod/unified-facilities-criteria-ufc/ufc-4-159-03): same values, after ASCE 7-95; 2020 edition keeps Figure 3-5 under the same title, values not read | as above |
| UFC 4-159-03 Figure 3-5: V3600/V30 = 0.753 and 0.706, V60/V30 = 0.938 and 0.932 | assumed (desk notes); no independent source found | none found; the 3 s step they give agrees with the ASCE 7-02 curve within 0.1 % (Source evidence) | as above |
| API RP 2SK 3.3: Method 1 steady one-minute mean, Method 2 hourly mean plus gust spectrum | confirmed | [ABS position mooring guide (2022)](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/archives/offshore/292-position-mooring-systems/position-mooring-guide-apr22.pdf) and [ABS SPM rules (2025)](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/current/offshore/8-rules-for-building-and-classing-single-point-moorings-2025/8-spm-rules-jul25.pdf) (the same two wind approaches); [30 CFR 250.198](https://www.ecfr.gov/current/title-30/chapter-II/subchapter-B/part-250/subpart-A/subject-group-ECFR5497b5f3f229fb9/section-250.198) (3rd edition incorporated) | 4th edition, February 2024 ([API catalog 2025](https://www.api.org/-/media/files/publications/2025-catalog/02_exploration-and-production_2025.pdf)); 30 CFR 250 still names the 3rd |
| API RP 2SK Appendix B: NPD spectrum recommended | confirmed | [ABS FOWT guide (2025)](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/current/offshore/195-guide-for-building-and-classing-floating-offshore-wind-turbines-2025/195-fowt-guide-aug25.pdf) (NPD recommended by API RP 2MET); [DNV-OS-E301 (2010)](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/OS-E301.pdf) (NPD/ISO spectrum) | as above |
| DNV-OS-E301 Ch.2 Sec.1 B301 to B307: hourly mean plus spectrum; squall as a time history, else a constant one-minute 100-year speed | confirmed (October 2010) | [DNV-OS-E301 (2008, amended 2009)](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2009-10/OS-E301.pdf) (same provisions); [ABS position mooring requirements (2022)](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/archives/offshore/292-position-mooring-systems/292-position-mooring-reqts-july22.pdf) (same one-minute fallback, squall time series) | later editions (ULS/ALS method 2018, FLS 2024, [DNV news](https://www.dnv.com/news/2026/dnv-led-research-results-incorporated-into-international-standard-for-offshore-mooring-systems/)); retention of these clauses not checked |
| DNV-RP-C205 2.1.1 and 2.3.2: one minute is the usual meaning of sustained; Froya conversion; not for squalls | confirmed (October 2010) | [DNV-RP-C205 (2014)](https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2014-04/RP-C205.pdf) (same wording); [DNV-OS-E406 (2009)](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2009-04/OS-E406.pdf) (one-minute sustained). The squall clause has no independent source | current edition 2025-04, amended 2026-03 ([DNV page](https://www.dnv.com/energy/standards-guidelines/dnv-rp-c205-environmental-conditions-and-environmental-loads/)) |
| ISO 19901-1 A.7.2 and 3.37: 3 s local, 5 s or 15 s global; sustained is ten minutes or longer | assumed (read in the 2005 final draft text, not the published edition) | [ISO 29400:2015](https://www.iso.org/obp/ui/#iso:std:iso:29400:ed-1:en) (gust duration by structure size, after ISO 19901-1); [ISO 19901-1:2026](https://www.iso.org/standard/85222.html) (edition record) | 2005 and 2015 withdrawn; ISO 19901-1:2026, edition 3 |
| API RP 2A-WSD 2.3.2.b.3: 3 s member, 5 s or 15 s structure, one minute with extreme waves | confirmed (21st edition) | [ISO 29400:2015](https://www.iso.org/obp/ui/#iso:std:iso:29400:ed-1:en) (same durations by structure size) | not checked |
| API RP 2MET A.7.3.4 and 7.4: squall as a time series on a one-minute reference speed | assumed (desk notes) | [ABS position mooring requirements (2022)](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/archives/offshore/292-position-mooring-systems/292-position-mooring-reqts-july22.pdf) (squall as a time series, no spectrum); [30 CFR 250](https://www.ecfr.gov/current/title-30/chapter-II/subchapter-B/part-250) (2nd edition, January 2021, incorporated) | 2nd edition (2021) current |
| ASCE 7-02: 3 s gust basis; Durst ratio curve; gust-effect factor 0.85 for a rigid structure | assumed (register entries) | [NIST TN 1903](https://nvlpubs.nist.gov/nistpubs/TechnicalNotes/NIST.TN.1903.pdf) (V3/V3600 = 1.52); [FEMA ASCE 7-22 tornado guide](https://www.fema.gov/sites/default/files/documents/fema_asce-7-22-tornado-loads-design-guide_012023.pdf) (G = 0.85, 26.11.1) | ASCE 7-22; clause numbers moved from Chapter 6 to Chapter 26 |
| EN 1991-1-4: ten-minute mean basic velocity; peak pressure (1 + 7 Iv) times the mean pressure | assumed (register entries) | [JRC Eurocodes handbook 3](https://eurocodes.jrc.ec.europa.eu/sites/default/files/2021-12/handbook3.pdf) (ten-minute mean at 10 m); [JRC second-generation workshop (2025)](https://eurocodes.jrc.ec.europa.eu/sites/default/files/2025-08/2025_2G-Eurocodes-Workshop_EN%201991_FRicciardelli_website.pdf) (peak pressure form changes). The 1 + 7 Iv form is not shown | BSI lists BS EN 1991-1-4:2026 ([BSI](https://knowledge.bsigroup.com/products/eurocode-1-actions-on-structures-wind-actions)); its clauses not read |
| Design intent: a standard design to the MEG4 standard environmental criteria, or a project-specific design on the site's environment and terminal | assumed (owner's direction, 23 Dec 2026; MEG4 not read again) | [OCIMF MEG4 page](https://www.ocimf.org/publications/books/mooring-equipment-guidelines-meg4) (4th edition, 2018; operational analyses verify the ship under the standard criteria against motion limits and the loads on hooks, lines, fittings and winches); [INTERTANKO MSMP guidance, IRClass](https://www.irclass.org/media/3984/intertanko-guidance-on-mooring-system-management-plans-msmp-mooring_.pdf) (B.2, p10: 60 kn from any direction with each current case, 3 kn at 0 or 180 deg, 2 kn at 10 or 170 deg, 0.75 kn at greatest beam load, for new ships; existing ships get a gap review; read by the second reader, 23 Dec 2026); [DNV, Safe Mooring](https://www.dnv.com/maritime/insights/topics/safe-mooring/service/) (terminal-specific mooring load and environmental limit beyond the standard criteria) | MEG4 (2018) current; MEG5 in development, survey and comment register closing 23 Oct 2026 ([OCIMF newsletter 163](https://www.ocimf.org/news-and-events/newsletter/issue-163-september-2026)); the set of guideline limits on this page is not complete |
| PIANC WG 153B (2022): scope | confirmed (title and scope read, 23 Dec 2026) | [PIANC Report of the Commissions 2022](https://www.pianc.org/wp-content/uploads/2023/08/Report-of-the-Commissions-2022.pdf) (design and assessment of marine oil, gas and petrochemical terminals, published October 2022); [PIANC WG 153C page](https://www.pianc.org/publication/recommendations-for-the-design-and-assessment-of-liquid-and-gas-marine-terminals-handling-fossil-based-and-clean-alternative-fuels-and-cargoes/) (successor). The 7.3 time range, p7-163 and any blanket rigid-foundation assumption remain assumed | succeeded by WG 153C (2025) |
| PIANC WG 186 (2025): mooring assessment of large ships at quay walls, with passing-ship, time-varying wind and wave effects | confirmed for title, date and scope (press release read, 23 Dec 2026); content assumed (report not held) | [PIANC, Mooring of large ships at quay walls](https://www.pianc.org/publication/mooring-of-large-ships-at-quay-walls/); [PIANC WG 186 press release](https://www.pianc.org/wp-content/uploads/2025/01/MarCom-WG-186-Press-Release-v2.pdf) (23 January 2025; container and cruise berths; Chapter 3 case studies with a passing ship, time-varying wind and waves) | published January 2025 |
| PIANC WG 211 (2024): fender guidelines | confirmed for scope (publication page read, 23 Dec 2026); no single moored-fender limit is established | [PIANC Fender Guidelines 2024](https://www.pianc.org/publication/pianc-fender-guidelines-2024/) (March 2024; design, manufacture and testing of fender systems for controlled berthing; completely supersedes WG 33, 2002; recommends site-specific information); [PIANC newsletter, April 2025](https://www.pianc.org/wp-content/uploads/2025/04/SAILING-AHEAD-APRIL-2025.pdf) (recently published) | supersedes WG 33 (2002); transition period to 1 May 2026 |
| UFC 4-159-03 3-2.6: service types I and II can often use quasi-static tools; types III and IV must be designed case by case with dynamic methods; 3-3.1 and Table 3-9: 30 s at 10 m with static tools for typical ships, waves neglected (dynamic analyses recommended where waves matter); Table 3-10: conditions requiring special analysis, such as wind above 39 kn for small craft or 65 kn for larger vessels, current above 3 kn and forcing within 80 to 120 % of a natural period | confirmed (both texts read, 23 Dec 2026; Tables 3-9 and 3-10 in the 2020 text, p27-28) | [UFC 4-159-03 (2016, Change 2)](https://www.wbdg.org/FFC/DOD/UFC/ARCHIVES/ufc_4_159_03_2016_c2.pdf) 3-2.6 p23, 3-3.1 p28, 3-8.1 p38; [UFC 4-159-03 (2020)](https://www.wbdg.org/FFC/DOD/UFC/ufc_4_159_03_2020.pdf#page=36) 3-2.6 p22, 3-3.1 and Table 3-9, 3-8.1: the same provisions | 2020 copy marked superseded on WBDG; separate UFS supersession not confirmed |
| UFC 4-159-03 (2020): specialised tools to be considered for passing ships and multiple or nested ships, not a dynamic mandate for proximity; adjacent ships block part of the load on the downstream ship (Figures 2-4 and 2-5) | confirmed (2020 text read, 23 Dec 2026): blockage is described, not quantified | [UFC 4-159-03 (2020)](https://www.wbdg.org/FFC/DOD/UFC/ufc_4_159_03_2020.pdf) Table 2-1(b), p4, and 3-2.6; [UFC 4-159-03 (2016, Change 2)](https://www.wbdg.org/FFC/DOD/UFC/ARCHIVES/ufc_4_159_03_2016_c2.pdf) (same wording) | as above |
| Multi-body diffraction: floaters close together solved as one system in 6N degrees of freedom, with strong interaction side by side | confirmed (2010 text read, 23 Dec 2026: 2.3.5, p14, wave interaction by radiation and diffraction only; no wind term) | [DNV-RP-H103 (2010)](https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2010-04/RP-H103.pdf#page=14); [DNV-RP-C205 (2010)](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/rp-c205.pdf) contents, multi-body hydrodynamic interaction (7.3.6, text not read) | later editions not checked |
| Sheltering between bodies moored close together: wind sheltering credited only from directional aerodynamic data for the configuration; current sheltering only from direction- and configuration-specific current data or a validated hydrodynamic current model, so wind data alone give no current reduction; never from diffraction | assumed (method rule of this page); UFC current and multiple-ship clauses confirmed (2020 text read, 23 Dec 2026) | [MARIN, wind shielding of a vessel side by side, SNAME Offshore Symposium 2018](https://www.marin.nl/en/publications/wind-shielding-estimation-of-a-vessel-in-side-by-side-configuration-using-disturbed-velocity-field-from-cfd) (abstract: wind forces; wake from CFD, checked against wind tunnel tests; the force varies strongly with relative position); [UFC 4-159-03 (2020)](https://www.wbdg.org/FFC/DOD/UFC/ufc_4_159_03_2020.pdf#page=82) 4-5.1, p68 (transverse current force from water velocity, draft, under-keel clearance and current drag) and [4-6, p79](https://www.wbdg.org/FFC/DOD/UFC/ufc_4_159_03_2020.pdf#page=93) (multiple ships: model-test results for wind and for current, NFESC TR-6003-OCN); Figures 2-4 and 2-5 (blockage without a value) | not applicable |
| Foundation design of quay walls, jetties and dolphins (piles) and geotechnical design for maritime works | assumed (product pages only) | [BSI, BS 6349-2:2019](https://knowledge.bsigroup.com/products/maritime-works-code-of-practice-for-the-design-of-quay-walls-jetties-and-dolphins) (supersedes 2010; Eurocode limit states for foundations); [BSI, BS 6349 series](https://landingpage.bsigroup.com/LandingPage/Series?UPI=BS+6349) (BS 6349-1-3, geotechnical design). Foundation data representative of the design life is the owner's direction; no clause is established | BS 6349-2:2019 current |

Table 14. Code provisions, status and independent official sources, checked 22 December 2026; the
last nine rows (revisions 6 and 7) checked 23 December 2026. Revision 7 read the UFC 4-159-03
2016 and 2020 texts, DNV-RP-H103 (2010) 2.3.5 and the PIANC WG 153B, WG 186 and WG 211 pages;
the others rest on official-domain search extracts and stay assumed.
Definitions of gust, squall, wind shift and wind rose: [WMO OSCAR, wind gust](https://space.oscar.wmo.int/variables/view/wind_gust),
[NWS glossary, squall](https://forecast.weather.gov/glossary.php?word=SQUALL),
[NWS glossary, wind shift](https://forecast.weather.gov/glossary.php?word=WIND),
[NWS glossary, wind rose](https://forecast.weather.gov/glossary.php?word=WIND+ROSE).

## How a project uses this

A project keeps its site wind, areas, coefficients and results in its own input
and result files, and cites this page and the module version. Generic methods
remain here. The synthetic example contains no project information. Wind is
in m/s at 10 m; averaging period in seconds, density in kg/m3 and area in m2.

```sh
python -m digitalmodel.wind.mooring_report --input examples/wind/mooring-site.json
python -m digitalmodel.wind.mooring_report --write
```

The command prints the installed digitalmodel version and comparison. Replace
the example values with the site's inputs; no implicit height conversion is
made. Positive finite site winds are accepted, subject to the conversion
model's engineering applicability. `digitalmodel.code_sensitivity` registers
`wind_basis`; it compares steady nominal global/mooring forces without a
capacity verdict. Spectrum peaks and local component actions are excluded
from that steady-code spread.

## Verification

The tests invert the 30 s formula by hand, compute each force from the source
factors and check each to 0.05 N. The spectrum tests check the one-sided PSD,
the variance, seed reproducibility and the moving maxima. The tables on this
page are regenerated by script and checked against the engine. The HTML edition is rendered
from this file, and a test fails if the two, the data or the charts differ. The figures are
dependency-free SVG written by `digitalmodel.wind.mooring_figures`; each period keeps one colour
across the figures (Okabe-Ito hues, checked for colour-vision deficiency), and every mark is named
on the figure or in its table.

## Continual improvement

1. Read MEG4, PIANC, BS 6349-1, UFC and API RP 2MET again with the document open, and close the
   entries marked not established in Table 6 and the provisions marked assumed in Table 14.
2. Read the values of UFC 2020 Figure 3-5 (wbdg.org) and, when it is public, the matching method in
   UFS 4-159-03; record whether the 1 h and 60 s ratios changed.
3. Move each code to its current edition (Table 14) and record what changed.
4. Run the older API spectrum on this page's storm and mooring rows; the two spectra are compared
   side by side, on a generic 25 m/s hourly mean, on the pressure page (#5810).
5. Check spectral bandwidth and sampling against measured site wind; ten seeds illustrate
   scatter and do not establish design extremes.
6. Add a squall time history case, scaled to the same one-minute speed.
7. Add the MCP lookup tool for #5003, checked against this Python code.
8. Draw a measured site record beside the synthetic one in Figure 1 when a project supplies one.
9. Add the squall time history of item 6 to Figure 1, so a squall is seen against the stationary storm.
10. Check the figures in print and in a forced-colours display; add a texture to the bars if either
   loses the colour.
11. Read MEG4 3.2.2 and 9.3.4.1, its Appendix A density and its acceptance limits, PIANC WG 153B 7.3
   and p7-163, the WG 186 and WG 211 reports and BS 6349-2 with the documents open, and confirm or
   correct the rows of Table 14 still marked assumed.
12. Add a project-specific berth case: site wind from all directions as a time series, two bodies
   moored close together with wave coupling from diffraction, wind sheltering from directional
   aerodynamic data only and current sheltering from configuration-specific current data or a
   validated current model only (wind data alone give no current reduction), and dolphin stiffness from site
   geotechnical data, run beside the screening study of this page.
