# Berth stiffness and natural periods for different ropes

**On a generic Supramax-size bulk carrier, HMPE lines of the strength of 80 t PP/PET lines give about 16 times the surge, sway and yaw stiffness without a tail, and 4 to 5 times with an 11 m tail, and shorten the natural periods by a factor of 2 to 4.** This page shows how to see that before a time-domain run.

The calculation is `digitalmodel.subsea.mooring_analysis.berth_stiffness`. It builds on `line_strength.py` (design breaking load), `berth_pretension.py` (pretension per line) and the rope catalogue `src/digitalmodel/data/marine_engineering/aqwa/rope.csv`. Tests: `tests/subsea/mooring_analysis/test_berth_stiffness.py` and `test_berth_stiffness_example.py`.

## Method

1. **One line.** k = EA / L0, the tangent of T = EA (L − L0) / L0 at the pretension, where L0 is the unstretched length. EA is the catalogue modulus times area, one secant value per rope, and is tension over strain on the unstretched length (as in `berth_static`). Given the fairlead-to-bitt length L at pretension T0 (`pretension_kn=`), L0 = L / (1 + T0/EA) and k = (EA + T0) / L: 2 to 2.5 % above EA / L for the PP/PET ropes here at 7 % MBL, 0.15 % for HMPE. A main line and a tail in series give 1/k = L1/(EA1 + T0) + L2/(EA2 + T0). With no pretension the lengths are unstretched lengths and k = EA / L. EA does not change with load, so the pretension changes k only through L0.
2. **Estimates are flagged.** The Hyper XII sheet gives no stretch. The catalogue carries the 55 GPa modulus that it uses for the other HMPE series, and the result carries `ea_is_estimate = True` with a note. `load_rope(..., modulus_gpa=)` replaces the modulus and flags it the same way. Every catalogue row has status `estimate`; the flag marks the rows that have no stretch data at all.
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
| Pretension | 7 % of the rope MBL in every pair | the balance on 5 to 8 % lands on 7 % for this layout; PIANC MarCom WG 153B (2022), p. 7-166 gives 5 to 10 % |
| Tail | 11 m PP/PET, the weakest catalogue rope of at least 1.25 times the HMPE MBL | OCIMF MEG4 (2018), figure 1.3, pp. 8 and 9: tail 125 to 130 % |
| Displacement | 70,000 t | assumed, loaded |
| Added mass | surge 10 %, sway 80 %, yaw 50 % of the ship value | assumed, replace with values for the draft and depth |
| Yaw radius of gyration | 47.5 m (0.25 of 190 m) | assumed |
| Fenders | two, at x = ±30 m, 2,000 kN/m each | assumed |

Table 1. Inputs of the worked example.

The catalogue has no PP/PET rope of exactly 65 t or 80 t, so the nearest breaking load is used for each. HMPE lines carry the tail; the PP/PET lines have none. The last row shows the HMPE line without a tail, to show what the tail does.

| Option | Rope | Tail | MBL (t) | Surge (kN/m) | Sway (kN/m) | Yaw (MN m/rad) | T surge (s) | T sway (s) | T yaw (s) |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|
| PP/PET 65 t | nuflex 56 mm | none | 63.2 | 209 | 293 | 1,891 | 120.5 | 130.4 | 70.3 |
| PP/PET 80 t | megaflex 60 mm | none | 81.1 | 246 | 343 | 2,217 | 111.2 | 120.4 | 65.0 |
| HMPE 80 t with tail | hyper_xii 34 mm | megaflex 72 mm | 83.9 | 1,193 | 1,492 | 9,464 | 50.5 | 57.7 | 31.4 |
| HMPE 80 t, no tail | hyper_xii 34 mm | none | 83.9 | 3,903 | 5,539 | 35,669 | 27.9 | 30.0 | 16.2 |

Table 2. Stiffness and natural periods of the lines alone. HMPE rows use an estimated EA (55 GPa assumed, the Hyper XII sheet gives no stretch).

With the two fenders in contact (net pull toward the berth 592 kN, 0.15 m compression), sway and yaw change as follows. Surge is unchanged; the fender preload couples surge with yaw.

| Option | Sway (kN/m) | T sway (s) | T yaw (s) |
|---|---:|---:|---:|
| PP/PET 65 t | 4,293 | 34.0 | 41.2 |
| PP/PET 80 t | 4,343 | 33.8 | 40.1 |
| HMPE 80 t with tail | 5,492 | 30.1 | 26.8 |
| HMPE 80 t, no tail | 9,539 | 22.8 | 15.4 |

Table 3. The same options with fenders in contact.

### What changes

Going from 65 t to 80 t PP/PET raises line stiffness by 17 % (surge 209 to 246 kN/m) and shortens the periods by 7 to 8 %, because the thicker rope has more area. Changing to HMPE of the same strength with an 11 m tail raises surge stiffness 4.9 times (246 to 1,193 kN/m) and halves the surge period (111.2 to 50.5 s). The tail carries most of the elongation: the same HMPE lines without it are 3.3 times stiffer again, so the tail length and tail rope are as important as the main rope. With the fenders in contact, sway is dominated by the fenders and the HMPE lines with a tail move the sway period by about 4 s; surge and yaw have no fender spring, so they show the full effect. The result is a screening comparison. The catalogue EA is one secant value, real ropes stiffen with load and age, and the HMPE EA is an estimate, so a rope test or the maker's load-extension curve is needed before the periods are used in a design; this is `not established` here.

## Catalogue note

The polyamide (`pa`) rows of `rope.csv` give EA of 0.4 to 0.5 times the breaking load (for example atlas 72 mm: EA 441 kN, MBL 1,059 kN), which is far softer than the PP/PET rows. They were not used here and should be checked against the maker's data before use.
