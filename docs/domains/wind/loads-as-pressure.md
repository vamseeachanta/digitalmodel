# Environmental loads as pressure: wind and current, code by code

**Every wind and current load in these codes is a pressure on an area: F = q C A, with q = 0.5 rho V^2.
The codes agree on that formula and differ in four inputs: the speed (its averaging period and height),
the density, the coefficient and the area.** On a generic ship at a berth, the inputs move the beam
force by these factors:

- **Wind: the averaging period moves the force most.** The steady mooring bases differ by a factor of 1.50
  (BS 6349-1 one-minute to UFC 2016 Change 2 Figure 3-5 hurricane 30 s), and by 2.01 against the hourly
  mean (API RP 2SK Method 2, DNV-OS-E301, and ISO 19901-1 where dynamic response is negligible). Both
  factors vary the speed alone, gust conversion included; the hourly figure excludes the fluctuating
  load that a gust spectrum adds. The UFC end is a mixed-edition sensitivity: 2016 Change 2 gust
  ratios with 2020 density and drag. Next come the area (1.40, laden against ballast windage, a project
  input) and the coefficient model (1.30). The height treatment gives 1.11, the air density 1.05 and the
  direction over the 60 to 120 deg beam sector 1.05.
- **Current: the coefficient moves the force most.** UFC's coefficient grows by a factor of 3.51 from deep
  water to a keel at 80 % of the water depth, with K = 2. At the same T/d the exponent K moves it by 1.54,
  a sensitivity and not a further factor on 3.51: K = 3 and 5 come from few tests on particular hulls.
  Next come the draft (1.71), the speed profile over the draft (1.18) and fresh against salt water (1.03).
  No code read here converts a current between averaging periods. DNV-RP-C205 4.1.7.2 (p45) treats a
  record of ten minutes or longer as sufficient for mean circulation, large-eddy and tidal current,
  and notes that dynamic response can need shorter windows; it sets no universal minimum.
- **The pressures are of the same size.** 60 kn of wind as a 30 s mean gives 584 Pa at 1.225 kg/m3.
  A current of 1.07 m/s (2.07 kn) in sea water gives the same pressure, because water is about 840
  times denser than air. At MEG4's 1.28 kg/m3 the wind gives 610 Pa, matched by 1.09 m/s of current. On a laden ship with little water under the keel, 1 m/s of current exceeds
  the 60 kn wind (Table 10).

The clauses read for this page settle the speed basis for every code. They settle the air density
only for MEG4, UFC 4-159-03, DNV-RP-C205 and API RP 2A-WSD. For PIANC WG 153B, BS 6349-1 and API RP 2SK
Method 1 the page assumes 1.225 kg/m3 (BS 6349-1 42.2, p92, gives a range over 0 to 30 degC rather than
one value; the PIANC and API RP 2SK density clauses were not read), and the hourly row applies DNV's 1.226 kg/m3 to API RP 2SK and
ISO 19901-1 as an assumption (Table 4). Water density is settled for UFC and DNV. The clauses
settle the coefficient only for UFC 4-159-03, DNV-RP-C205 and API RP 2A-WSD. MEG4, PIANC WG 153B,
BS 6349-1, API RP 2SK and ISO 19901-1 give their own coefficients, and those clauses were not read here
(Tables 1 and 2). Those codes' coefficients are not established on this page.

Reference study, 22 December 2026, issue #5003. This page is a sibling of
[Mooring wind basis](mooring-wind-basis.md), which covers the averaging periods in depth. It uses the
same storm: 60 kn as a 30 s mean at 10 m. [HTML edition](loads-as-pressure.html).

These are nominal loads before any load or safety factor, on generic systems that describe no project.
Capacity, allowable load and governing jurisdiction are not established.

## The chain from speed to force

![From a speed to a force](figures/pressure-chain.svg)

Figure 1. The eight steps every code takes from a speed to a force. Each step is a factor on the force:
speed enters squared, the rest enter once. The codes' choices at each step are in [Table 1](#table-1)
for wind and [Table 2](#table-2) for current.

<!-- generated:chain-wind -->
| Code | Wind speed basis | Height | Air density | Wind coefficient and area | Direction and shielding |
| --- | --- | --- | --- | --- | --- |
| OCIMF MEG4 | 30 s mean at 10 m, held steady (3.2.2, p49-50; 9.3.4.1, p208) | Speed quoted at 10 m; how the coefficient carries height is not established (3.2.2, p49-50) | 1.28 kg/m3 (Appendix A2, p235) | not established | Wind from any direction (3.2.2, p49-50) |
| PIANC WG 153B | Site wind; 30 s to 60 s mean where no other guidance applies (7.3, p7-152) | not established | not established | not established | not established |
| BS 6349-1 | One-minute speed for ships, 0.85 of the 3 s gust (34, p79 of the July 2000 print) | not established | not established | not established | not established |
| UFC 4-159-03 | 30 s mean at 10 m for ships of about 1000 tons and above. The 30 s ratios used on this page are from the 2016 Change 2 (Figure 3-5, p39), not this edition (3-8.1, p36) | Speed at 10 m; Cyw weights hull and superstructure areas by (h/10)^(2/7) at their mid heights (Eq. 4-2, p55) | 1.221 kg/m3 at 20 degC (Table 4-1, p53) | Fyw = q Ay Cyw fyw; Cyw = C x height part, C 0.82 hull dominated, 0.92 typical, 1.02 extensive superstructure; Ay the longitudinal projected area (Eq. 4-1, p54; Eq. 4-2 and Table 4-2, p55) | Shape function fyw(theta), peak 1.003 near 75 to 80 deg. Eq. 4-3 is printed with sin(theta) in both terms; sin(5 theta) in the second term reproduces Figure 4-4 and is used here. A wharf next to the ship may reduce the hull area for wind from land (Eq. 4-3, p55; Figure 4-4, p59; p60) |
| API RP 2SK | One-minute mean (Method 1) or hourly mean plus gust spectrum (Method 2), at 10 m; Method 2 preferred for final permanent moorings unless Method 1 is shown to give the higher mooring loads (3.3, p15) | not established | not established | not established | not established |
| DNV-RP-C205 / DNV-OS-E301 | Global load on a sustained speed, usually the one-minute mean; OS-E301 moorings on the hourly mean plus NPD/ISO spectrum (RP 2.1.1, p14, and 5.1, p47; OS Ch.2 Sec.1 B301 to B304, p23-24) | Speed at the height of each area, U(T, z); Froya profile offshore (5.1 and 5.2.1, p47; 2.3.2.12, p16-17) | 1.226 kg/m3, dry air at 15 degC (5.2.1, p47; Table F-1, p123) | F = C q S sin(alpha): shape coefficient by body (blocks Table 5-5, cylinders via Figure 6-6, frames Table 5-4); for ships the RP points to Isherwood (1972) (5.3.1, p47; 5.4.1 to 5.4.7, p48-50) | sin(alpha) on the angle to the member axis; shielding factor for frames behind frames (5.3.1 and 5.3.3, p47-48; Table 5-1, p48) |
| ISO 19901-1 | Hourly mean at 10 m; 3 s for a member, 5 s or 15 s for a structure. With waves and current, one hour where dynamic response is negligible and one minute where it is moderate; a gust spectrum is not automatic (7.2, p18; A.7.2, p37) | Conversion at 10 m (Eq. A.3 and A.4); the height dependence of Eq. A.2 is not transcribed, so this page restricts ISO to 10 m (A.3 and A.4, p38) | not established | not established | not established |
| API RP 2A-WSD | Hourly mean at 10 m; 3 s for a member, 5 s or 15 s for the structure (2.3.2.b, p19) | Same profile form as API 2INT-MET 4.1.1 (2.3.2.b.1, p19) | 0.0023668 slug/ft3 (1.2198 kg/m3) (2.3.2.c, p20) | Shape coefficient Cs on the projected area: 1.5 beams and building sides, 0.5 cylinders, 1.0 overall projected area (2.3.2.e, p20) | not established |
<!-- /generated:chain-wind -->

Table 1. How each code builds a wind force from a pressure. Paraphrase with clause and page; open your
own copy for the wording.

<!-- generated:chain-current -->
| Code | Current speed basis | Water density | Current coefficient and area |
| --- | --- | --- | --- |
| OCIMF MEG4 | not established | not established | not established |
| PIANC WG 153B | not established | not established | not established |
| BS 6349-1 | not established | not established | not established |
| UFC 4-159-03 | One current velocity, no profile or averaging period stated; method for moderate currents up to 1.5 m/s in wide channels or harbours (Eq. 4-9, p68; p71-73) | 1026 kg/m3 salt, 999.0 fresh, at 15 degC (Table 4-1, p53) | Fyc = q LwL T Cyc sin(theta); Cyc = C0 + (C1 - C0)(T/d)^K, C0 = 0.22 sqrt(chi), C1 = 3.2, K = 2 for most ships (K = 3 and 5 from few tests on particular hulls) (Eq. 4-9 to 4-13, p68-71; p71-73) |
| API RP 2SK | not established | not established | not established |
| DNV-RP-C205 / DNV-OS-E301 | A record of ten minutes or longer suffices for mean circulation, large-eddy and tidal current; shorter windows can be needed for dynamic response; tidal profile a power law, typically 1/7; wind-driven part linear or slab to 50 m (4.1.7.2, p45; 4.1.4.1 to 4.1.4.3, p44-45) | 1025.9 kg/m3 sea water, 999.1 fresh, at 15 degC (Table F-1, p123) | Slender members: drag term of Morison's equation, CD from roughness; a ship hull in current is not covered in the clauses read (6.2.1, p52; 6.7.1.5, p56) |
| ISO 19901-1 | not established | not established | not established |
| API RP 2A-WSD | not established | not established | not established |
<!-- /generated:chain-current -->

Table 2. How each code builds a current force from a pressure.

<!-- generated:chain-evidence -->
| Code | Edition | How it is known | Fields established |
| --- | --- | --- | ---: |
| OCIMF MEG4 | 4th edition, 2018 | from the mooring method records or confirmed register entries | 4 of 8 |
| PIANC WG 153B | 2022 | from the mooring method records or confirmed register entries | 1 of 8 |
| BS 6349-1 | 2000 | from the mooring method records or confirmed register entries | 1 of 8 |
| UFC 4-159-03 | 12 March 2020 PDF (superseded by the Digital UFC of 12/04/2026, whose methods moved to UFS 4-159-03) | read in the public copy, 22 December 2026 | 8 of 8 |
| API RP 2SK | 3rd edition, October 2005 | from the mooring method records or confirmed register entries | 1 of 8 |
| DNV-RP-C205 / DNV-OS-E301 | October 2010 | read in the public copy, 22 December 2026 | 8 of 8 |
| ISO 19901-1 | 2005 | from the mooring method records or confirmed register entries | 2 of 8 |
| API RP 2A-WSD | 21st edition with supplements | from the mooring method records or confirmed register entries | 4 of 8 |
<!-- /generated:chain-evidence -->

Table 3. Edition behind each record and how many of its eight fields (Tables 1 and 2) are established.

- The UFC records come from the 12 March 2020 PDF, which is public. The Digital UFC of 12/04/2026
  moved the force methods to UFS 4-159-03, which was not public on 21 December 2026. Whether the
  methods changed is not established.
- DNV-RP-C205 is read in its public October 2010 edition. The current edition sits behind a sign-in.

## Steps 1 to 4: speed, density and pressure

Pressure follows the square of the speed, so a 10 % error in speed is a 21 % error in force. Figure 2
puts air and water on the same pressure scale.

![Pressure of air and water](figures/pressure-air-water.svg)

Figure 2. Dynamic pressure against speed for air at 1.225 kg/m3 and sea water at 1026 kg/m3
(UFC Table 4-1, p53). The water panel marks two points: the 1.00 m/s example current of Table 10
(513 Pa), and the 1.07 m/s current with the pressure of the marked wind (584 Pa). Numbers: [Table 4](#table-4) for wind and [Table 10](#table-10) for current.

<!-- generated:pressure -->
| Code | Period | Speed at 10 m (m/s) | Air density (kg/m3) | Density from | q at 10 m (Pa) | q at 1.225 kg/m3 (Pa) | Speed basis |
| --- | --- | ---: | ---: | --- | ---: | ---: | --- |
| OCIMF MEG4 | 30 s | 30.867 | 1.28 | MEG4 App. A2, p235 | 609.8 | 583.6 | 3.2.2, p49-50 |
| PIANC WG 153B, 30 s | 30 s | 30.867 | 1.225 | PIANC density not read here; 1.225 assumed | 583.6 | 583.6 | 7.3, p7-152 |
| PIANC WG 153B, 60 s | 1 min | 29.992 | 1.225 | PIANC density not read here; 1.225 assumed | 550.9 | 550.9 | 7.3, p7-152 |
| BS 6349-1 | 1 min | 28.707 | 1.225 | BS 42.2, p92 gives a range for 0 to 30 degC; 1.225 assumed | 504.8 | 504.8 | 34, p79 |
| UFC 2016 C2 ratio, non hurricane | 30 s | 32.965 | 1.221 | UFC 2020 Table 4-1, p53 | 663.4 | 665.6 | UFC 2016 Change 2 Figure 3-5, p39 |
| UFC 2016 C2 ratio, hurricane | 30 s | 35.160 | 1.221 | UFC 2020 Table 4-1, p53 | 754.7 | 757.2 | UFC 2016 Change 2 Figure 3-5, p39 |
| API RP 2SK Method 1 | 1 min | 29.992 | 1.225 | 2SK density not read here; 1.225 assumed | 550.9 | 550.9 | 3.3, p15 |
| DNV-RP-C205, 1 min | 1 min | 29.992 | 1.226 | DNV-RP-C205 5.2.1, p47 | 551.4 | 550.9 | 2.1.1, p14 |
| 1 h mean: 2SK M2, OS-E301, ISO | 1 h | 24.823 | 1.226 | DNV-RP-C205 1.226, taken for OS-E301; assumed for 2SK and ISO | 377.7 | 377.4 | 2SK 3.3, p15; E301 Ch.2 Sec.1 B304, p24; ISO 7.2, p18 |
<!-- /generated:pressure -->

Table 4. Wind pressure at 10 m for each code, from the same storm. Speed on the code's own period (from
[Mooring wind basis](mooring-wind-basis.md), Table 2). The density column names its source; "assumed"
marks a value that the clauses read here do not give. The last column of numbers uses 1.225 kg/m3 for
every code.

- **The UFC rows are a mixed-edition sensitivity.** Their 30 s speeds use the V3600/V30 ratios of the
  2016 Change 2 (Figure 3-5, p39) with the 2020 density (Table 4-1, p53) and, in Table 9, the 2020 drag.
  The 2020 PDF states the 30 s basis in 3-8.1 (p36) and plots Vt/V3600 on p37, with the hurricane curve
  below the non-hurricane curve at 30 s, the opposite order. A 2020 basis for these rows is not
  established; the 2020 curve has not been transcribed.

![Wind pressure by code](figures/pressure-by-code.svg)

Figure 3. Steps 1 to 4: wind pressure at 10 m by code. The bar colour gives the averaging period, as on
the mooring wind basis page. Numbers: [Table 4](#table-4). An asterisk marks the four rows where this
comparison assumes 1.225 kg/m3 (PIANC 30 s and 60 s, BS 6349-1, API RP 2SK Method 1). The PIANC and
API RP 2SK density clauses were not read here. BS 6349-1 gives a temperature-dependent air density range for ship wind forces from 0 to
30 degC (42.2, p92 of the July 2000 print), not one value; 1.225 kg/m3 is ISA sea-level air at 15 degC,
a temperature inside that span. A † marks
the hourly row: 1.226 kg/m3 comes from DNV-RP-C205 (5.2.1, p47) and is taken for OS-E301 (no separate
OS-E301 density clause was read here); it is an assumption for API RP 2SK Method 2 and ISO 19901-1. Unmarked rows use the density given by the code's clause read here.

- The averaging period sets the speed. The density then moves the pressure by up to 4.9 %: MEG4's
  1.28 kg/m3 (Appendix A2, p235) against API RP 2A-WSD's 1.2198 kg/m3 (2.3.2.c, p20). MEG4's density
  raises its pressure from 583.6 Pa to 609.8 Pa.
- BS 6349-1 is the lowest steady basis: its one-minute speed is 0.85 of the 3 s gust (34, p79 of the
  July 2000 print).
- The hourly mean is the base of API RP 2SK Method 2 (3.3, p15) and DNV-OS-E301 (Ch.2 Sec.1 B304,
  p24), which add a gust spectrum to it. ISO 19901-1 takes the hourly mean with waves and current where
  dynamic response is negligible and the one-minute mean where it is moderate (A.7.2, p37); a spectrum
  is not automatic. The hourly pressure is not comparable with a steady gust on its own (see
  [Mooring wind basis](mooring-wind-basis.md), Tables 9 and 10).

## Step 2: height

A wind speed is quoted at 10 m. The ship's hull sits lower and its superstructure higher.

![Pressure against height](figures/pressure-height.svg)

Figure 4. Pressure ratio q(z)/q(10 m) against height for the three height treatments, with the
generic ship's area centroids. Numbers: [Table 5](#table-5).

<!-- generated:height -->
| Height treatment | Area-weighted q(z) / q(10 m) | Source |
| --- | ---: | --- |
| Flat: speed and pressure taken at 10 m | 1.000 | MEG4, PIANC, BS 6349-1 as quoted |
| UFC Eq. 4-2: (h/10)^(2/7) at mid heights | 0.903 | UFC 4-159-03, p55 |
| Froya profile, 30 s | 0.937 | DNV-RP-C205 2.3.2.12, p16-17 |
| Froya profile, 1 h | 0.907 | DNV-RP-C205 2.3.2.12, p16-17 |
<!-- /generated:height -->

Table 5. Area-weighted height factor on the pressure at 10 m for the generic laden ship.

- On this ship the height step is between 0.90 and 0.94 for every treatment that has one: most of the
  windage is the hull, below 10 m. A taller ship, or one in ballast, moves this step.
- UFC builds the profile into its coefficient (Eq. 4-2, p55). The offshore codes apply the speed at the
  height of each area (DNV-RP-C205 5.2.1, p47). The two should not be applied together: a UFC Cyw with a
  speed already raised to the superstructure height counts the height twice.

## Step 5: coefficient

<!-- generated:coefficients -->
| System | Model | Coefficient | Height or condition | Area (m2) | Source |
| --- | --- | ---: | --- | ---: | --- |
| Ship | UFC Eq. 4-2 | 0.920 | UFC (h/10)^(2/7) | 2900 | UFC 2020 Eq. 4-2 and Table 4-2, p55 |
| Ship | API RP 2A overall | 1.000 | Froya U(T, z) | 2900 | API RP 2A-WSD 2.3.2.e, p20 |
| Ship | DNV block (bound) | 1.200 | Froya U(T, z) | 2900 | DNV-RP-C205 Table 5-5, p50 |
| Barge | UFC Eq. 4-2 | 0.820 | UFC (h/10)^(2/7) | 270 | UFC 2020 Eq. 4-2 and Table 4-2, p55 |
| Barge | API RP 2A overall | 1.000 | Froya U(T, z) | 270 | API RP 2A-WSD 2.3.2.e, p20 |
| Barge | DNV block (bound) | 1.133 | Froya U(T, z) | 270 | DNV-RP-C205 Table 5-5, p50 |
| Dolphin | API RP 2A cylinder | 0.500 | Froya U(T, z) | 10.8 | API RP 2A-WSD 2.3.2.e, p20 |
| Dolphin | DNV cylinder | 0.524 | Froya U(T, z) | 10.8 | DNV-RP-C205 5.4.1 and 5.4.3, p48; 6.7.1.5, p56; Table 6-2, p57 |
| Ship | UFC Cyc, current | 2.282 | T/d 0.80, chi 8.75 | 2760 | UFC 2020 Eq. 4-9 to 4-13, p68-71 |
| Dolphin | DNV CD, current | 0.650 to 0.894 | painted to highly corroded steel (k 3 mm) | 21.6 | DNV-RP-C205 6.7.1.5, p56; Table 6-1, p56 |
<!-- /generated:coefficients -->

Table 6. Pressure coefficients used on this page, by system. Wind coefficients act on the pressure
at 10 m, after the height factor of the model.

![Wind coefficient models](figures/pressure-coefficients.svg)

Figure 5. Wind coefficient times the height factor on the same system. The pale part is what the low
height of the area takes off the coefficient. Numbers: [Table 6](#table-6).

![Current coefficient against draft over depth](figures/pressure-current-cyc.svg)

Figure 6. UFC transverse current coefficient against draft over water depth, for the generic ship's hull
form. The coefficient grows as the keel nears the seabed, because the water can no longer pass under
the hull. Numbers: [Table 6](#table-6) and [Table 10](#table-10).

- For a ship in wind, DNV-RP-C205 gives no coefficient of its own and points to Isherwood (1972)
  (5.4.6, p49). The DNV block value of Table 5-5 (p50) is for a body standing on a surface. It is used
  here as an upper reference, not as a ship coefficient.
- UFC states its own coefficient as 0.92 plus or minus 0.1 for a typical ship (p55). That band alone is
  a factor of 1.24 on the force.
- For a pile, DNV and API agree within 5 %: 0.524 against 0.500. Surface roughness moves the current drag
  of the same pile by a factor of 1.38: painted steel (0.650) against highly corroded steel with k = 3 mm
  (0.894, DNV-RP-C205 Table 6-1 and 6.7.1.5, p56). Marine growth (5 to 50 mm in Table 6-1) also enlarges
  the diameter and is not modelled here.

## Worked generic case

Three systems at a berth and one offshore. None of them is a real structure.

<!-- generated:inputs -->
| System | Geometry | Wind area | Water depth |
| --- | --- | --- | --- |
| Ship | LwL 230 m, B 32.2 m, T 12 m laden and 7 m ballast, Cb 0.8, Cm 0.98 | hull 2300 m2 laden, superstructure 600 m2 to 30 m | 15 m |
| Barge | 90 m x 27 m, depth 6 m, draft 3 m, no deck cargo | 270 m2 side above water | 6 m |
| Dolphin | one tubular pile, D 1.8 m | 6 m above water | 12 m |
<!-- /generated:inputs -->

Table 7. Inputs of the generic systems. The ship's wind geometry is the moored-ship benchmark of
[Benchmark structures](benchmark-structures.md).

<!-- generated:summary -->
| System | Load | Speed | q (Pa) | Height x coefficient (or profile x coefficient) | Area (m2) | Force (kN) | Basis |
| --- | --- | --- | ---: | ---: | ---: | ---: | --- |
| Ship at berth | Wind | 30.87 m/s, 30 s, 10 m | 609.8 | 0.831 | 2900 | 1468.7 | OCIMF MEG4 pressure, UFC Eq. 4-2 |
| Barge | Wind | 30.87 m/s, 30 s, 10 m | 609.8 | 0.477 | 270 | 78.5 | OCIMF MEG4 pressure, UFC Eq. 4-2 |
| Dolphin | Wind | 30.87 m/s, 30 s, 10 m | 609.8 | 0.426 | 10.8 | 2.8 | OCIMF MEG4 pressure, DNV cylinder |
| Ship, offshore mooring (mean) | Wind | 24.82 m/s, 1 h, 10 m | 377.7 | 1.088 | 2900 | 1191.8 | 1 h mean: 2SK M2, OS-E301, ISO pressure, DNV block (bound) |
| Ship at berth | Current | 1.00 m/s | 513.0 | 2.282 | 2760 | 3231.4 | UFC Eq. 4-9, laden, T/d 0.80 |
| Barge | Current | 1.00 m/s | 513.0 | 1.101 | 270 | 152.5 | UFC Eq. 4-9, T/d 0.50 |
| Dolphin | Current | 1.00 m/s | 513.0 | 0.696 | 21.6 | 7.7 | DNV cylinder, highly corroded |
<!-- /generated:summary -->

Table 8. One line per system and load, through the whole chain. Wind uses the MEG4 pressure with a coefficient
model whose clause was read; offshore uses the hourly mean, to which the spectrum codes add the gusts.

<!-- generated:matrix -->
| Pressure basis | q at 10 m (Pa) | UFC Eq. 4-2 (kN) | API RP 2A overall (kN) | DNV block (bound) (kN) |
| --- | ---: | ---: | ---: | ---: |
| OCIMF MEG4 | 609.8 | 1468.7 | 1656.6 | 1987.9 |
| PIANC WG 153B, 30 s | 583.6 | 1405.6 | 1585.4 | 1902.5 |
| PIANC WG 153B, 60 s | 550.9 | 1327.1 | 1490.9 | 1789.1 |
| BS 6349-1 | 504.8 | 1215.9 | 1367.4 | 1640.9 |
| UFC 2016 C2 ratio, non hurricane | 663.4 | 1598.0 | 1799.5 | 2159.4 |
| UFC 2016 C2 ratio, hurricane | 754.7 | 1817.9 | 2043.7 | 2452.5 |
| API RP 2SK Method 1 | 550.9 | 1327.1 | 1490.9 | 1789.1 |
| DNV-RP-C205, 1 min | 551.4 | 1328.1 | 1492.1 | 1790.5 |
| 1 h mean: 2SK M2, OS-E301, ISO | 377.7 | 909.8 | 993.2 | 1191.8 |
<!-- /generated:matrix -->

Table 9. Beam wind force on the generic laden ship, every pressure basis with every coefficient model.

![Ship wind force matrix](figures/pressure-ship-matrix.svg)

Figure 7. Steps 6 to 8: beam wind force on the generic ship. Each row is a pressure basis (Table 4), each
colour a coefficient model (Table 6). A code is matched to its own model only where that model is
established: UFC with UFC Eq. 4-2, DNV with the block value as an upper reference. Numbers:
[Table 9](#table-9).

<!-- generated:current -->
| System | Case | q (Pa) | Profile factor | Coefficient | Area (m2) | Force (kN) | Source | Range and assumptions |
| --- | --- | ---: | ---: | ---: | ---: | ---: | --- | --- |
| Ship at berth | UFC Eq. 4-9, laden, T/d 0.80 | 513.0 | 1.000 | 2.282 | 2760 | 3231.4 | UFC 2020 Eq. 4-9 to 4-13, p68-71 | within UFC moderate range for wide channels, V <= 1.5 m/s |
| Ship at berth | UFC deep water C0, laden | 513.0 | 1.000 | 0.651 | 2760 | 921.4 | UFC 2020 Eq. 4-11, p71 | within UFC moderate range for wide channels, V <= 1.5 m/s |
| Ship at berth | UFC Eq. 4-9, ballast, T/d 0.47 | 513.0 | 1.000 | 1.206 | 1610 | 996.0 | UFC 2020 Eq. 4-9 to 4-13, p68-71 | within UFC moderate range for wide channels, V <= 1.5 m/s |
| Ship at berth | UFC deep water C0, ballast | 513.0 | 1.000 | 0.651 | 1610 | 537.5 | UFC 2020 Eq. 4-11, p71 | within UFC moderate range for wide channels, V <= 1.5 m/s |
| Barge | UFC Eq. 4-9, T/d 0.50 | 513.0 | 1.000 | 1.101 | 270 | 152.5 | UFC 2020 Eq. 4-9 to 4-13, p68-71 | within UFC moderate range for wide channels, V <= 1.5 m/s |
| Dolphin | DNV cylinder, painted | 513.0 | 0.778 | 0.650 | 21.6 | 5.6 | DNV-RP-C205 6.2.1, p52; 6.7.1.5, p56; Table 6-1, p56 | Re > 1e6 assumed, not checked; kappa 1 |
| Dolphin | DNV cylinder, highly corroded | 513.0 | 0.778 | 0.894 | 21.6 | 7.7 | DNV-RP-C205 6.2.1, p52; 6.7.1.5, p56; Table 6-1, p56 | Re > 1e6 assumed, not checked; kappa 1 |
| Dolphin | DNV highly corroded, seabed end only (kappa 0.847) | 513.0 | 0.778 | 0.757 | 21.6 | 6.5 | DNV-RP-C205 6.7.1.5, p56; 6.8 and Table 6-2 row B, p57 | sensitivity: Re > 1e6 assumed; l/d doubled |
<!-- /generated:current -->

Table 10. Current force at 1.0 m/s, beam on. UFC Eq. 4-9 takes one speed with no profile. The dolphin rows
take 1.0 m/s at the surface and integrate the 1/7 power profile over the pile.

- Every row uses one water density, the UFC salt water value of 1026 kg/m3 (Table 4-1, p53).
  DNV-RP-C205 Table F-1 (p123) gives 1025.9 kg/m3, which changes no force here by more than 0.01 %.
- The UFC rows are inside the method's range of moderate currents in wide channels, up to and including
  1.5 m/s (p72-73). UFC advises consultation at 1.5 m/s or more and in restricted channels.
  `current_rows` flags and warns at 1.5 m/s or more in the last column, and refuses a negative speed:
  the load goes with the speed squared, so the direction is given by the angle, not the sign.
- The dolphin drag is the DNV-RP-C205 6.7.1.5 law for Reynolds numbers above 1e6 and large KC; the
  Reynolds number is not checked here. The submerged pile runs from the seabed through the free surface,
  so it has no free end in the water and the finite-length factor is 1 (6.8, Table 6-2). The wind model
  makes the matching assumption, with one end blocked at the water. If only the seabed blocked the end
  flow, l/d doubles to 13.3 and Table 6-2 row B gives 0.847 (last row).

- On the laden ship at T/d 0.80, 1 m/s of current gives 3231 kN, more than twice the 1469 kN of the MEG4
  wind with the UFC coefficient. In deep water the same current gives 921 kN.
- The barge has a small windage and a deep draft for its size: current exceeds wind on it as well.
- On the dolphin, wind and current are both a few kN. Wave drag is usually larger there; see below.

## What dominates the spread

<!-- generated:spread-wind -->
| Step | Max / min force | As a change | Between |
| --- | ---: | ---: | --- |
| Averaging period and gust ratio (steady codes) | 1.500 | +50.0 % | speed only: BS 6349-1 one minute to UFC 2016 C2 Figure 3-5 hurricane 30 s |
| Averaging, hourly mean to the largest steady | 2.006 | +100.6 % | speed only: 1 h mean, no fluctuating load, to UFC 2016 C2 hurricane 30 s |
| Area: laden or ballast windage | 1.397 | +39.7 % | project input, not a code choice |
| Coefficient model | 1.304 | +30.4 % | UFC Eq. 4-2, API RP 2A 1.0, DNV block |
| Height treatment | 1.108 | +10.8 % | flat 10 m, UFC 1/7 power, Froya profile |
| Air density | 1.049 | +4.9 % | API 1.2198 to MEG4 1.28 |
| Direction, beam sector | 1.048 | +4.8 % | UFC Eq. 4-3 (sin 5 theta), max / min over 60 to 120 deg |
<!-- /generated:spread-wind -->

Table 11. Wind on the generic laden ship: the largest over the smallest force when one step is changed and
the others are held. The two averaging rows vary the speed alone; their UFC end uses the 2016 Change 2
ratios (Table 4). The direction row is the largest over the smallest UFC shape factor from 60 to 120 deg.

<!-- generated:spread-current -->
| Step | Max / min force | As a change | Between |
| --- | ---: | ---: | --- |
| Coefficient: underkeel clearance (deep water to T/d) | 3.507 | +250.7 % | UFC C0 to Cyc at T/d 0.80 |
| Area: laden or ballast draft | 1.714 | +71.4 % | project input, not a code choice |
| Coefficient: exponent K | 1.536 | +53.6 % | K = 2 most ships; 3 and 5 from few hull tests (sensitivity at fixed T/d) |
| Speed profile over the draft | 1.177 | +17.7 % | surface speed against the mean square of a 1/7 power profile |
| Water density | 1.027 | +2.7 % | fresh 999 to salt 1026 |
<!-- /generated:spread-current -->

Table 12. Current on the generic laden ship, same form. The K row is a sensitivity at the laden T/d;
K = 3 and 5 come from few tests on particular hulls (UFC p71-73).

![What moves the force](figures/pressure-spread.svg)

Figure 8. Each step's max/min ratio on a log scale, wind above and current below. Numbers:
[Table 11](#table-11) and [Table 12](#table-12).

- **Wind: get the averaging period right first.** It is the largest code choice. It is also where a speed
  quoted without its period does the most harm ([Mooring wind basis](mooring-wind-basis.md), Table 7).
- **Wind: then the coefficient and the loading condition.** The coefficient model and the windage area
  are of the same size, 1.30 and 1.40. Run the ballast condition: the larger windage is a project input
  that no code choice can recover.
- **Current: the underkeel clearance is the load.** Measure or state the water depth and draft. The
  method's limits matter as much: UFC's coefficient is for moderate currents up to 1.5 m/s in wide
  channels or harbours (p71-73).
- **Density is a small step for both** (5 % in air, 3 % in water). Brackish water sits between the two
  water values.
- The steps multiply. The largest wind case on this ship, UFC 2016 C2 hurricane pressure with the DNV block, is
  2.02 times the smallest steady case, BS 6349-1 with UFC Eq. 4-2 (Table 9).

## Wave drag is the same pressure

The drag part of Morison's equation is the same form: f = 0.5 rho CD D |u| u per unit length, with u the
water particle velocity from waves and current together (DNV-RP-C205 6.2.1, p52). The drag
coefficient of a cylinder depends on roughness (6.7.1.5, p56) and, in waves, on the Keulegan-Carpenter
number (6.7.2, p56). The inertia part has no pressure form of this kind. Wave kinematics are outside this page.

## Checks against published examples

<!-- generated:ufc-check -->
| Quantity | Printed | This module | Difference |
| --- | ---: | ---: | ---: |
| chi (Figure 4-11) | 14.89 | 14.890 | +0.00 % |
| C0 (Figure 4-11) | 0.8489 | 0.8489 | +0.00 % |
| Fyc at T/d 0.096, d 45.7 m (kN, Table 4-6) | 547 | 548.5 | +0.27 % |
| Fyc at T/d 0.288, d 15.2 m (kN, Table 4-6) | 658 | 657.7 | -0.05 % |
| Fyc at T/d 0.576, d 7.6 m (kN, Table 4-6) | 1028 | 1026.3 | -0.17 % |
| Fyc at T/d 0.72, d 6.1 m (kN, Table 4-6) | 1303 | 1302.7 | -0.02 % |
| Fyc at T/d 0.96, d 4.6 m (kN, Table 4-6) | 1899 | 1899.9 | +0.05 % |
| Cyw / C, destroyer (p59-60) | 0.940 | 0.940 | -0.03 % |
| fyw at 5 deg (Figure 4-4) | 0.069 | 0.069 | +0.72 % |
| fyw at 30 deg (Figure 4-4) | 0.500 | 0.500 | -0.00 % |
| fyw at 45 deg (Figure 4-4) | 0.782 | 0.782 | -0.06 % |
| fyw at 60 deg (Figure 4-4) | 0.957 | 0.957 | +0.02 % |
| fyw at 75 deg (Figure 4-4) | 1.003 | 1.003 | +0.01 % |
| fyw at 90 deg (Figure 4-4) | 1.000 | 1.000 | +0.00 % |
<!-- /generated:ufc-check -->

Table 13. UFC 4-159-03 (12 March 2020) worked examples, recomputed. The current method reproduces
Table 4-6 (p73) within 0.3 %, and the wind height part and shape function reproduce p59-60 and Figure 4-4.

- **Equation 4-3 as printed does not match Figure 4-4.** The 2020 PDF prints sin(theta) in both terms
  of Eq. 4-3 (p55), which reduces to sin(theta) and gives 0.707 at 45 deg against the figure's 0.782.
  This module uses sin(5 theta) in the second term, which reproduces the six Figure 4-4 points above.

## API and NPD gust spectra, side by side

**On the same 25 m/s one-hour mean at 10 m and the same five seeds, the API spectrum (alpha 0.025) gives
the larger short gust and the NPD spectrum the larger sustained wind.** Each column below is a complete
analysis on its own: the spectrum, one hour of wind from seeds 0 to 4, the largest 3 s, 30 s, 1 min
and 10 min means, and the gust factors G (largest mean over the one-hour mean) beside the code's own
gust formula. API RP 2SK (2005) Appendix B states both spectra. It recommends NPD and allows the
API upper bound (alpha 0.01) for responses with natural periods above 500 s (B.1, p59). The
hourly-mean codes of Table 1 (API RP 2SK Method 2, DNV-OS-E301, ISO 19901-1) add one of these
spectra to the mean; the steady codes do not use a spectrum.

At 10 m the two spectra are (one-sided, (m/s)^2/Hz, f in Hz, U0 the one-hour mean at 10 m):

```
API (B.14 to B.16):  S(f) = sigma^2 / fp / (1 + 1.5 f/fp)^(5/3)
                     sigma = I U0,  I = 0.15 (10/20)^(-0.125) = 0.164,  fp = alpha U0 / 10,  0.01 <= alpha <= 0.1
NPD (B.5, B.6):      S(f) = 320 (U0/10)^2 / (1 + f~^0.468)^(5/(3 x 0.468)),  f~ = 172 f (U0/10)^(-0.75)
```

<!-- generated:gust-basis -->
| Quantity | API | NPD |
| --- | --- | --- |
| Spectrum, API RP 2SK (2005) | B.3.2, Eq. B.14 to B.16, p60-61 | B.2.2, Eq. B.5 and B.6, p59 |
| Gust formula, API RP 2SK (2005) | B.3.1, Eq. B.11 to B.13, p60 (t up to 60 s) | B.2.1, Eq. B.1 to B.4, p59 (t below 1 h) |
| Parameters | U0 and alpha; alpha = 0.025, the average of measured spectra (B.16) | U0 only |
| One-hour mean at 10 m (m/s) | 25.000 | 25.000 |
| Records | seeds 0 to 4, 3600 s at 0.5 s | seeds 0 to 4, 3600 s at 0.5 s |
| Standard deviation in the record (m/s) | 3.838 | 3.392 |
| Turbulence intensity in the record | 0.154 | 0.136 |
| Share of the variance at periods above 500 s | 3.4 % | 13.0 % |
<!-- /generated:gust-basis -->

Table 14. The two analyses: sources, inputs and what each record carries. The records run from
1/3600 Hz to just below 1 Hz, so the API record misses the energy of its spectrum above 1 Hz and
its intensity is below the 0.164 of B.13.

![API and NPD gust spectra](figures/gust-spectra.svg)

Figure 9. The two spectra on the same axes, API left and NPD right. Numbers at the surge periods:
[Table 16](#table-16).

![One hour of wind from each spectrum](figures/gust-records.svg)

Figure 10. Seed 0 of each spectrum. The two records share their random phases; only the amplitudes differ.

<!-- generated:gust-maxima -->
| Mean over | API: average max (m/s) | API: largest (m/s) | API: G average | API: G largest | API: G formula | NPD: average max (m/s) | NPD: largest (m/s) | NPD: G average | NPD: G largest | NPD: G formula |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 3 s | 36.110 | 37.548 | 1.444 | 1.502 | 1.491 | 34.770 | 35.557 | 1.391 | 1.422 | 1.362 |
| 30 s | 30.395 | 30.912 | 1.216 | 1.236 | 1.265 | 31.306 | 32.305 | 1.252 | 1.292 | 1.244 |
| 1 min | 28.985 | 29.913 | 1.159 | 1.197 | 1.197 | 30.061 | 31.707 | 1.202 | 1.268 | 1.209 |
| 10 min | 25.967 | 26.185 | 1.039 | 1.047 | none (t above 60 s) | 26.637 | 27.020 | 1.065 | 1.081 | 1.091 |
| Instant, 0.5 s sample | 38.901 | 40.741 | 1.556 | 1.630 | none | 36.964 | 37.979 | 1.479 | 1.519 | none |
<!-- /generated:gust-maxima -->

Table 15. Largest t-second means in one hour, five seeds. Average max: the average of the five seed
maxima; largest: the largest of them; G: that speed over 25 m/s. G formula: API B.11 to B.13 (t up to
60 s, gives no 10 min value), NPD B.1 to B.4. The instant row is the largest 0.5 s sample, which
depends on the sampling.

![Gust factors by period](figures/gust-factors.svg)

Figure 11. Gust factor by averaging period, API left and NPD right: the five seeds, their average and
the code's formula. Numbers: [Table 15](#table-15).

<!-- generated:gust-surge -->
| Surge period (s) | API alpha 0.01 | API alpha 0.025 | API alpha 0.1 | NPD | NPD / API 0.025 | NPD / API 0.01 |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 60 | 211 | 153 | 57 | 123 | 0.81 | 0.59 |
| 120 | 340 | 197 | 62 | 220 | 1.12 | 0.65 |
| 300 | 494 | 235 | 65 | 412 | 1.75 | 0.83 |
| 600 | 571 | 251 | 66 | 597 | 2.38 | 1.05 |
| 1000 | 607 | 257 | 66 | 748 | 2.91 | 1.23 |
<!-- /generated:gust-surge -->

Table 16. Spectral density at 10 m, (m/s)^2/Hz, at generic surge periods, for the API spectrum at the
three alpha values of B.16 and for NPD.

<!-- generated:gust-why -->
**Why they differ.** The two spectra hold similar total energy (standard deviation 3.84 m/s API, 3.39 m/s NPD) but put it at different periods. The API spectrum is flat below its peak frequency fp = alpha U/z and keeps 3.4 % of its variance at periods above 500 s; NPD keeps rising towards long periods and holds 13.0 %. So API gives the larger short gust (3 s gust factor 1.444 against 1.391) and NPD the larger sustained wind (10 min gust factor 1.065 against 1.039). A moored ship with a surge period of minutes does not follow a 3 s gust; its slow surge is a lightly damped oscillator whose response variance grows with the wind spectrum at its natural period, and the wind force spectrum follows the speed spectrum through the square of the speed. At a 120 s surge period NPD has 1.12 times the API (alpha 0.025) density; at 600 s, 2.38 times. For a ship with a long surge period the NPD spectrum therefore drives the larger slow motion and line tension, unless the API upper bound (alpha 0.01) is taken, which API RP 2SK B.1 (p59) allows above 500 s: there NPD is 1.05 times it at 600 s.
<!-- /generated:gust-why -->

- Five seeds show the scatter but establish no extreme: the 3 s maxima of API span 34.967 to 37.548 m/s.
  A design value needs more records or an extreme-value fit, and the response of a particular moored
  ship is not established on this page; no ship's damping or stiffness is modelled.
- The NPD spectrum is stated for periods of 2 s to 600 s (ISO 19901-1 A.7.4, p38-39) and is
  uncertain beyond (API RP 2SK B.1, p59). The 1000 s row of Table 16 lies outside that range.

## Not established, and what to read next

- **Wind and current coefficients of MEG4, PIANC WG 153B, BS 6349-1, API RP 2SK and ISO 19901-1.** The
  clauses were not read for this page; open the held copies at their force sections and record each as a
  register entry with clause and page.
- **Current speed basis of every code except DNV-RP-C205.** UFC states no averaging period or profile for
  its current speed.
- **A 2020 basis for the UFC 30 s ratios.** Tables 4, 9 and 11 use the 2016 Change 2 ratios; the 2020
  curve (p37) has not been transcribed.
- **Air density of PIANC WG 153B, API RP 2SK and ISO 19901-1, and the BS 6349-1 value for a site.** BS
  6349-1 42.2 (p92) gives a range over 0 to 30 degC; this page takes 1.225 kg/m3 rather than a value for
  a stated site temperature. Also open: an independent check of
  the PIANC 7.3 clause (p7-152). The BS 6349-1 held-copy locator p100 does not match the July 2000 print
  (p79); its pagination or amendment is not established.
- **MEG4 water density.** A held-copy reading reports a salt-water value printed beside the 1.28 kg/m3 air
  density (Appendix A2, p235). No public copy was available to check it, so Table 2 reads not established
  until that reading is recorded as a register entry and checked independently.
- **The current edition of UFC 4-159-03.** The force methods moved to UFS 4-159-03, which is not public.
- **Shielding by a wharf or a second ship.** UFC allows a reduced hull area for wind from land (p60); it is
  not quantified here.
- **Yaw moment and longitudinal force.** This page treats the beam force only.

## Continual improvement

- Each new coefficient read from a held copy becomes a register entry and a column in Table 6. The spread
  study then updates itself.
- A project that uses this page should run its own geometry through `pressure_chain` with laden and ballast
  windage, and its measured water depth.
- Next steps: add the longitudinal and yaw terms, and a wharf-shielding case.

## Method and regeneration

Code: `digitalmodel.wind.pressure_chain` (the chain, the systems and the spread study) and
`digitalmodel.wind.pressure_report` (tables, figures, HTML edition). Run
`python -m digitalmodel.wind.pressure_report --write` to regenerate this page. Code values are in
`src/digitalmodel/wind/data/wind_basis_register.yml`, and the per-code records are in
`src/digitalmodel/wind/data/pressure_chain_codes.yml`. Tests are in `tests/wind/test_wind_pressure_chain.py`.
The gust spectra section uses `digitalmodel.wind.gust_spectra` and `digitalmodel.wind.gust_spectra_figures`,
tested in `tests/wind/test_wind_gust_spectra.py`.

- Wind speeds come from the Froya conversion of the mooring wind basis page, at 10 m.
- The Froya height factor is the area-weighted (U(T, z)/U(T, 10))^2 at each part's centroid, using the
  DNV-RP-C205 2.3.2.12 coefficients (p16-17). The UFC height factor is the bracket of Eq. 4-2 divided by
  its area.
- The current profile factor is the mean of (v/v_surface)^2 over the wetted depth, with the 1/7 power law
  of DNV-RP-C205 4.1.4.1 (p44).
- Each spread step is the ratio of the largest to the smallest force with only that step changed.
- Member current loads by profile and code are in `digitalmodel.current_loads`, which uses the same DNV drag
  data. Its register lists the sea-water density as 1025.0 kg/m3, still to verify. DNV-RP-C205 Table F-1 (p123)
  gives 1025.9 kg/m3 at 15 degC. That entry is left unchanged here.
