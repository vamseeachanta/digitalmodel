# Berth stiffness and natural periods for different ropes

**On a generic Supramax-size bulk carrier, HMPE lines of the strength of 80 t PP/PET lines give about 8.5 times the surge, sway and yaw stiffness without a tail, and 3.6 to 4.0 times with an 11 m tail, and shorten the natural periods by a factor of about 2.9 without a tail and 1.9 to 2.0 with one.** This page shows how to see that before a time-domain run.

The calculation is `digitalmodel.subsea.mooring_analysis.berth_stiffness`. It builds on `line_strength.py` (design breaking load), `berth_pretension.py` (pretension per line) and the rope catalogue `src/digitalmodel/data/marine_engineering/aqwa/rope.csv`. Tests: `tests/subsea/mooring_analysis/test_berth_stiffness.py` and `test_berth_stiffness_example.py`.

## Method

1. **One line.** k = EA / L0, the tangent of T = EA (L − L0) / L0 at the pretension, where L0 is the unstretched length. EA is the catalogue modulus times area, one secant value per rope (the secant at the maker's load point, 10 % of the strength the maker's elongation refers to; see the catalogue note), and is tension over strain on the unstretched length (as in `berth_static`). Given the fairlead-to-bitt length L at pretension T0 (`pretension_kn=`), L0 = L / (1 + T0/EA) and k = (EA + T0) / L: 2 to 2.5 % above EA / L for the PP/PET ropes here at 7 % MBL, 0.3 % for HMPE. A main line and a tail in series give 1/k = L1/(EA1 + T0) + L2/(EA2 + T0). With no pretension the lengths are unstretched lengths and k = EA / L. EA does not change with load, so the pretension changes k only through L0.
2. **Estimates are flagged.** Where the maker gives no stretch at 10 % of the reference strength, the result carries `ea_is_estimate = True` with a note: a fibre-based estimate from another rope (for example Hyper XII takes the AmSteel-Blue elongation) or a catalogue value that is not established (the Survitec PP/PET ropes). A Samson size whose minimum strength on the maker page differs from the catalogue MBL, or that the page does not list, is flagged too, because its average break strength is then scaled from the MBL. So are the series with an `estimate_reason` in `rope_stretch.csv`: Marlow 12 Strand Nylon (and Atlas, which borrows it), because Marlow does not state whether its break load is the minimum or the average, and Turbo-75, whose rows take the data of the current Turbo-RC. `load_rope(..., modulus_gpa=)` replaces the modulus and flags it the same way. Every catalogue row has status `estimate`; the flag marks the rows whose EA does not come from the series' own stretch data.
3. **The berth.** Each line is straight and weightless, from fairlead to bitt. For a small ship motion d of the fairlead, the force on the ship changes by −[k u uᵀ + (T/L)(I − u uᵀ)] d. u is the unit vector from fairlead to bitt, which includes the elevation angle, and T is the pretension. The second term is the geometric stiffness of the pretension. For yaw, each line adds r·F₀ (r is the fairlead position from the yaw reference, F₀ = T u) because the pretension turns with the fairlead. With no pretension and flat lines in a symmetric layout, sway stiffness is the sum of k cos² of the plan angles from the sway axis. The tests check the matrix against a numerical derivative of the nonlinear line forces.
4. **Fenders.** A fender is a one-sided spring in sway at a position along the berth, frictionless on the ship's straight side. It adds stiffness only when it is in contact (compression above zero at the design position): kf in sway, kf a in sway-yaw and kf a² in yaw (a is the fender position from the yaw reference). Because there is no friction the reaction is normal to the ship's side, as in `berth_static`, so the preload R0 also adds −R0 to surge-yaw, both ways, and R0 b to yaw (b is the ship side y from the yaw reference: a yawed side pushes its ends into the fender). `berth_stiffness(..., ship_side_y_m=)` gives b and is required when an engaged fender carries a preload. A fender with a non-linear curve takes its tangent stiffness and `reaction_kn=`. The matrix is symmetric. Fender friction is not modelled. The tests check the matrix against offsets from `berth_static` for small loads to 1 part in 10⁵, and on the berth worked example to 1 part in 10⁶.
5. **Periods.** T = 2π√(M/K) for each motion, with mass and added mass given by the caller. The function also returns the three periods of the coupled 3 × 3 system. A motion with no restoring stiffness has an infinite period.

Heave, roll, pitch, line weight and sag and friction at the fairlead are not modelled. Units: m, kN, tonne (1 t = 1 kN s²/m), s. Axes: x along the berth, y toward the berth, z up.

## Worked example

A made-up bulk carrier of about 58,000 t dwt at a breasting-dolphin berth. The code is `examples/mooring/berth_stiffness_ropes.py`. All inputs are generic.

| Input | Value | Basis |
|---|---|---|
| Side area above water at ballast draft | 2,900 m² | assumed |
| Ship design MBL | 640 kN (65.3 t) | 0.1 A₁ + 350, IMO MSC.1/Circ.1175/Rev.2, annex, appendix A, 3.2.1 |
| Lines | 6 pairs: head, forward breast, forward spring, aft spring, aft breast, stern; 39 to 55 m long | assumed layout, in the script |
| Pretension | 7 % of the rope MBL in every pair | the balance on 5 to 8 % lands on 7 % for this layout; 5 to 10 % assumed for PIANC MarCom WG 153B (2022), p. 7-166 |
| Tail | 11 m PP/PET, the weakest catalogue rope of at least 1.25 times the HMPE MBL | OCIMF MEG4 (2018), figure 1.3, pp. 8 and 9: tail 125 to 130 % |
| Displacement | 70,000 t | assumed, loaded |
| Added mass | surge 10 %, sway 80 %, yaw 50 % of the ship value | assumed, replace with values for the draft and depth |
| Yaw radius of gyration | 47.5 m (0.25 of 190 m) | assumed |
| Fenders | two, at x = ±30 m, 2,000 kN/m each | assumed |

Table 1. Inputs of the worked example.

The catalogue has no PP/PET rope of exactly 65 t or 80 t, so the nearest breaking load is used for each. HMPE lines carry the tail; the PP/PET lines have none. The last row shows the HMPE line without a tail, to show what the tail does.

| Option | Rope | Tail | MBL (t) | Surge (kN/m) | Sway (kN/m) | Yaw (MN m/rad) | T surge (s) | T sway (s) | T yaw (s) |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|
| PP/PET 65 t | nuflex 56 mm | none | 63.2 | 209 | 293 | 1,891 | 120.5 | 130.3 | 70.3 |
| PP/PET 80 t | megaflex 60 mm | none | 81.1 | 246 | 343 | 2,217 | 111.2 | 120.4 | 65.0 |
| HMPE 80 t with tail | hyper_xii 34 mm | megaflex 72 mm | 83.9 | 982 | 1,263 | 8,039 | 55.6 | 62.8 | 34.1 |
| HMPE 80 t, no tail | hyper_xii 34 mm | none | 83.9 | 2,059 | 2,920 | 18,805 | 38.4 | 41.3 | 22.3 |

Table 2. Stiffness and natural periods of the lines alone. HMPE rows use an estimated EA: the Hyper XII sheet gives no stretch, so the EA is a fibre-based estimate from the AmSteel-Blue elastic elongation (0.46 % at 10 % of average break strength, average/minimum 1.11043, EA = 24.1 MBL); braid, coating and fibre grade differ between the makers. The PP/PET 65 t sway period is 130.35 s to four figures (130.3488 s), which rounds to 130.3 s; the earlier 130.4 s was a rounding slip, as the PP/PET EA has not changed. The PP/PET EA (nuflex, megaflex) is the catalogue value; the maker gives no stretch at 10 % of the breaking load, so it is flagged as an estimate too.

With the two fenders in contact (net pull toward the berth 592 kN, 0.15 m compression), sway and yaw change as follows. Surge is unchanged; the fender preload couples surge with yaw.

| Option | Sway (kN/m) | T sway (s) | T yaw (s) |
|---|---:|---:|---:|
| PP/PET 65 t | 4,293 | 34.0 | 41.2 |
| PP/PET 80 t | 4,343 | 33.8 | 40.1 |
| HMPE 80 t with tail | 5,263 | 30.7 | 28.3 |
| HMPE 80 t, no tail | 6,920 | 26.8 | 20.4 |

Table 3. The same options with fenders in contact.

### What changes

Going from 65 t to 80 t PP/PET raises line stiffness by 17 % (surge 209 to 246 kN/m) and shortens the periods by 7 to 8 %, because the thicker rope has more area. Changing to HMPE of the same strength with an 11 m tail raises surge stiffness 4.0 times (246 to 982 kN/m) and halves the surge period (111.2 to 55.6 s). The tail carries about half of the elongation: the same HMPE lines without it are 2.1 times stiffer again, so the tail length and tail rope are as important as the main rope. With the fenders in contact, sway is dominated by the fenders and the HMPE lines with a tail move the sway period by about 3 s; surge and yaw have no fender spring, so they show the full effect. The result is a screening comparison. The catalogue EA is one secant value, real ropes stiffen with load and age, and every EA in this example is an estimate (table 2), so a rope test or the maker's load-extension curve is needed before the periods are used in a design; this is `not established` here.

## Catalogue note

`rope.csv` gives one EA per rope: the secant at the maker's load point, EA = 0.10 Fref / e10, where e10 is the maker's elastic elongation at 10 % of the reference strength Fref. `rope_stretch.csv` holds, for each series, e10 with its source, the reference strength (`reference_strength`) and a basis: `maker` (the series' own data), `surrogate` (a fibre-based estimate: no stretch is published, so the value of a named rope of the same fibre is used; the constructions differ) or `not_established` (the catalogue value is kept and flagged).

Samson states elastic elongation at percentages of the **average** break strength, not of the minimum, which is the catalogue MBL: its warning insert, Components of Stretch (samsonrope.com/docs/default-source/default-document-library/warning-insert.pdf), cycles the samples at each stated percentage of average break strength. For every Samson row Fref is therefore the average break strength of that size from the maker page, in `rope_average_break.csv`: 120 of the 142 rows take it directly, because the page's minimum strength equals the catalogue MBL; the other 22 rows (the page's minimum differs from the catalogue MBL, or the page does not list the size) take the MBL times the page's average-to-minimum ratio and are flagged `ea_is_estimate`. The ratio is 1.10 to 1.18, so Samson EA is 10 to 18 % above a conversion that uses the MBL. Marlow states elongation at percentages of the break load. Its datasheet has a separate minimum breaking strength table but does not state whether that break load is the minimum or the average; the catalogue MBL is assumed, and an average basis would raise the Marlow EA by the average-to-minimum ratio. Turbo-75 takes the e10 and average strengths of the current Samson Turbo-RC page (code 861). The catalogue rows equal that page's size and minimum strength at every size it lists, but their mass per 100 m differs from its standard MEG4 mainline table at five sizes, and no Samson source found states that Turbo-RC is the Turbo-75 product (Table 5). `load_rope` flags every rope that is not `maker`, every scaled Samson row, and every row of a series with an `estimate_reason` (marlow_12, atlas, turbo_75) as `ea_is_estimate`, and the note names the reason. The flags change no EA value.

| Series | Fibre | EA / MBL | e10 (%) | Reference strength | Basis |
|---|---|---:|---:|---|---|
| amsteel_blue | HMPE | 24.1 to 24.2 | 0.46 | average break | maker (48 mm scaled) |
| hyper_xii | HMPE | 24.1 | 0.46 | average break | surrogate: fibre-based estimate from AmSteel-Blue (Bexco braid) |
| turbo_75 | HMPE | 36.8 to 37.1 | 0.30 | average break | maker data of Samson Turbo-RC, flagged estimate: product identity not confirmed (Table 5) |
| force_8 | HMPE | 15.8 to 15.9 | 0.70 | average break | maker |
| proton_8 | HMPE/PET | 20.2 to 20.4 | 0.58 | average break | maker (24, 30 and 44 mm scaled) |
| quantum_12 | HMPE/PET | 17.0 to 17.1 | 0.65 | average break | maker |
| q12_defender | HMPE/PET/PA | 17.0 to 17.1 | 0.65 | average break | maker |
| quantum_8 | HMPE/PET | 11.4 to 11.5 | 0.97 | average break | maker (96 to 152 mm scaled) |
| rp12_ultra_blue | polyolefin | 8.9 to 9.0 | 1.31 | average break | maker (every size scaled: the page's minimum differs from the catalogue MBL) |
| ultra_blue_8 | polyolefin | 6.5 | 1.70 | average break | maker (68 mm scaled) |
| rp12_ssr1200 | polyolefin/PET | 7.6 to 7.7 | 1.46 | average break | maker |
| ssr1200_8 | polyolefin/PET | 7.6 | 1.46 | average break | surrogate: fibre-based estimate from RP-12 SSR-1200 (eight-strand against 12-strand round plait) |
| marlow_12 | polyamide | 1.59 | 6.30 | break load (taken as MBL) | maker, flagged estimate: minimum or average break load not stated |
| atlas | polyamide | 1.59 | 6.30 | break load | surrogate: fibre-based estimate from Marlow 12 Strand Nylon (six-strand cross-laid against 12-strand braid) |
| nuflex | PP/PET | 3.0 to 3.2 | n/a | n/a | not established |
| megaflex | PP/PET | 2.7 to 2.9 | n/a | n/a | not established |
| nutech_plus | PP | 3.5 | n/a | n/a | not established |
| double_braid | polyolefin/PET | 3.6 to 5.0 | n/a | n/a | not established |

Table 4. EA over catalogue MBL by series. Sources: Samson Rope product pages (elastic elongation at 10 % of break strength; average and minimum strength per size), Turbo-75 from the Samson Turbo-RC page (code 861), whose sizes and minimum strengths equal every catalogue row it lists but whose masses differ at five sizes; Marlow Ropes 12 Strand Nylon datasheet MA-DA-009 issue 2, p. 2 (bedded-in rope); Survitec Mooring Ropes brochure pp. 4-9; Katradis Synthetic Ropes catalogue (2024) p. 35. Full references are in `rope_stretch.csv` and `rope_average_break.csv`.

| Diameter (mm) | Catalogue turbo_75 mass (kg/100 m) | Turbo-RC standard MEG4 mainline table (kg/100 m) | Turbo-RC linear density table (kg/100 m) |
|---:|---:|---:|---:|
| 40 | 99.7 | 102 | 100 |
| 48 | 147 | 150 | 147 |
| 60 | 208 | 232 | 229 |
| 64 | 232 | 247 | not listed |
| 72 | 321 | 293 | not listed |

Table 5. Turbo-75 catalogue mass against the Samson Turbo-RC page (samsonrope.com/tug/turbo-rc, read 21 December 2026) at the five sizes where they differ. Size and minimum strength agree at every listed size; 52 mm is not listed and is scaled. The masses show that the catalogue rows come from another table or version, so the Turbo-RC average strengths are applied to Turbo-75 as an estimate.

Until December 2026 the catalogue carried material moduli of unstated origin (polyamide 0.150 GPa, PET 1.35 GPa, polyolefin 0.62 GPa, HMPE/PET 1.39 GPa, HMPE 55 GPa). They gave polyamide an EA of 0.4 to 0.5 MBL, a strain of 20.5 to 26.6 % at 10 % of the breaking load against 6.30 % in the Marlow sheet and 20.5 % to break; HMPE/PET ropes 6.2 to 16.4 times and polyolefin ropes 2.7 to 4.3 times softer than the Samson figures; and HMPE ropes 1.3 to 3.3 times stiffer. The table above replaces them. Nuflex is the one check on the remaining PP/PET values: Survitec gives elongation at 25 %, 50 % and 100 % MBL but not at 10 %: 11.5 % (new) and 6.5 % (used) at 25 % MBL, a secant EA of 2.17 to 3.85 MBL at that load, and the catalogue's 3.0 to 3.2 lies inside it. The double braid value lies below the 5.6 to 6.7 MBL secant at break from Katradis's 15 to 18 % elongation at break. `tests/hydrodynamics/diffraction/test_rope_ea_basis.py` pins each series' range.
