# Berth mooring: one worked example through every berth module

**A generic Supramax-size bulk carrier (about 58,000 t deadweight) moored port side to two breasting dolphins and two spudded barges holds a 1523 kN off-berth wind with every line inside the OCIMF MEG4 (2018) example limits, in PP/PET and in HMPE 80 t lines.** The highest line utilisation of all four cases is 0.818 (forward breast, HMPE 80 t + tail, ballast at high water) against 50 % of line MBL; in PP/PET it is 0.785 (forward breast, laden at low water); the steepest line is the aft breast at 24.66 degrees against the 25 degree guideline. HMPE moves the ship less than half as far (sway 1.61 m against 3.91 m) for a peak tension 4 % higher (320.9 kN against 307.5 kN).

The script is `examples/mooring/berth_worked_example.py`. It prints the key numbers and, with `--write`, writes the calculation report [berth-worked-example.html](berth-worked-example.html): one summary page with an empty sign-off block, then the full working in an appendix, in the layout of the `code_sensitivity` report. Every number on this page comes from that script; `tests/subsea/mooring_analysis/test_berth_worked_example.py` checks the key ones, most by hand.

Every input is made up and generic. Values from a standard carry their clause and page; values marked ILLUSTRATIVE in the script are assumptions of the example.

## Berth and line plan

| Item | Value | Source |
|---|---|---|
| Ship | 190 m, half beam 16.15 m, depth 18.0 m, chock openings 0.7 m above deck | generic |
| Drafts | ballast 6.0 m with 0.5 deg trim by the stern; laden 12.5 m | generic |
| Water levels | 0.0, 1.0 and 2.0 m above chart datum | generic |
| Side area at ballast | 2900 m², ship design MBL 640.0 kN | IMO MSC.1/Circ.1175/Rev.2, annex, appendix A, 3.2.1 |
| Lines | 3 head, 2 forward breast, 2 + 2 springs, 2 aft breast, 3 stern, all 80 t (784.5 kN) | generic |
| Breasting dolphins | at ±32 m, hooks 5.5 m above datum, fender faces on the ship's side line | generic |
| Barges | two, 2.5 m draft, bitts 4.5 m above keel, two spuds each | generic |
| Ropes | `megaflex 60 mm` PP/PET (795.3 kN); `force_8 36 mm` HMPE (784.5 kN) with an 11 m `nuflex 72 mm` tail at least 1.25 × stronger | `rope.csv`; tail factor OCIMF MEG4 (2018), figure 1.3, pp. 8-9 |
| Pretension | balanced inside 5 to 10 % of MBL, target 7.5 % | PIANC MarCom WG 153B (2022), chapter 7, p. 7-166 |
| Load | 60 kn beam wind off the berth, lateral coefficient 0.9 on 2900 m²: 1523 kN; 100 kN along the berth | wind speed OCIMF MEG4 (2018), section 2; coefficient and current ILLUSTRATIVE |
| Limits | 50 % of line MBL, brake 60 % of ship design MBL (384 kN), 25 deg vertical angle | `berth_limits.MEG4_EXAMPLE_LIMITS` (paraphrased; check the book first) |

Table 1. Inputs.

The IMO rule (3.3.1) asks for 6.4 head, stern and breast lines; the plan has 10 plus 4 springs.

## What each module does here

1. **`line_strength`**: ship design MBL 0.1 × 2900 + 350 = 640.0 kN, and 6.407 head, stern and breast lines.
2. **`berth_geometry`**: every line from its chock at 3 water levels × 2 drafts. Lines to the floating barges change with the ship's draft only; lines to the dolphins also steepen with the tide. The steepest line is the aft breast at ballast, 24.66 degrees.
3. **`hull_contact`**: no line touches the deck-edge outline. Led from the forward breast chock instead, the forward spring would run 25.28 m inside the bow shoulder, so it is led from the parallel body.
4. **`chock_schematic`**: the angle construction of the aft breast, drop 9.93 m over 21.63 m of plan length, beside the same line from a roller fairlead.
5. **`berth_pretension`**: the balance holds the ship in place with a pull toward the berth of 330.3 kN at ballast (high water). The target of 7.5 % is not reachable for the springs: the forward springs go to 10 % and the aft springs to 5 % of MBL, the ends of the range.
6. **`berth_static`**: with the fenders preloaded to that pull, the wind pushes the ship off both fenders. PP/PET: sway −3.91 m, surge +1.17 m. HMPE: sway −1.61 m, surge +0.54 m. The lines and fenders hand the full external load to the berth (100 kN along, −1523 kN across).
7. **`berth_limits`**: line, brake and angle utilisation per line (table 2).
8. **`spud_pile`**: the forward barge's lines put 510 to 558 kN on each spud; with 5 m to fixity (ILLUSTRATIVE) the 1.2 m × 40.000 mm spud moves 0.35 to 0.48 m at the guide. The spud stress (228 to 307 MPa) is compared with no allowable: acceptance is not established.
9. **`berth_stiffness`**: surge stiffness 372 kN/m in PP/PET and 1202 kN/m in HMPE with tail; surge natural period 59.2 s against 32.9 s (illustrative mass). Both modules use the same line and fender model: the line's tangent stiffness at its pretension, EA/L0 = (EA + T0)/L (the catalogue EA is tension over strain on the unstretched length), and a frictionless fender whose reaction is normal to the ship's side, so its preload couples surge and yaw both ways (−R0) and adds R0 times the side offset to yaw. A test checks that ±1 kN loads in the static solver move the ship by the inverse of the stiffness matrix within 1 part in a million.

## Results

| Rope | Case | Highest line utilisation | Highest brake utilisation | Steepest line (deg) | Sway / surge (m) | Status |
|---|---|---:|---:|---:|---:|---|
| PP/PET 80 t | ballast, high water | 0.784 (forward breast) | 0.801 | 24.66 (aft breast) | −3.91 / +1.17 | pass |
| PP/PET 80 t | laden, low water | 0.785 (forward breast) | 0.802 | 10.97 (aft breast) | −3.45 / +1.17 | pass |
| HMPE 80 t + tail | ballast, high water | 0.818 (forward breast) | 0.836 | 24.66 (aft breast) | −1.61 / +0.54 | pass |
| HMPE 80 t + tail | laden, low water | 0.810 (forward breast) | 0.827 | 10.97 (aft breast) | −1.44 / +0.54 | pass |

Table 2. Utilisation is demand over limit: line tension over 0.50 × 784.5 kN, and over the 384 kN brake holding load. Negative sway is away from the berth.

The brake utilisation is higher than the line utilisation because the brake is set on the ship design MBL (640 kN), which is lower than the 80 t line. The brake still renders before the line parts: 384 kN is 0.49 of the line MBL.

## Limits of the example

- Static and screening only. Line weight and sag, dynamics, passing ships and fender friction are not modelled.
- The barges move on their spuds (table A6 of the report); that movement is not fed back into the line lengths.
- The MEG4 limits are paraphrased in `berth_limits`. The clause for the line limit by material is not confirmed from the book.
- The wind coefficient is illustrative. For a project take it from OCIMF MEG4 (2018), appendix A, for the ship type and loading.

See also [berth pretension](berth-pretension.md), [static berth solver](berth-static.md), [berth stiffness](berth-stiffness.md), [spud pile stiffness](spud-pile-stiffness.md) and [chock and fairlead](chock-and-fairlead.md).
