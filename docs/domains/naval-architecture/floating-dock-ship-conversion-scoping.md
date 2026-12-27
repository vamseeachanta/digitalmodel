# Ship conversion in a floating dock: scoping note (#5868)

**The lowest dock-plus-ship stability during a floating-dock lift occurs while the waterline lies between the pontoon deck and the ship's keel. In that band only the wing walls cut the waterplane, and the ship's weight sits high on the blocks.** `naval_architecture.floating_dock_screen` now computes that stage and every other stage of a lift from box geometry. In the synthetic example below, the walls-only band governs, with a fluid GM of 9.947 m. With the ship's waterplane included one stage earlier, GM is 16.773 m. No acceptance limit is established: the governing minimum GM comes from the dock's class rules or operating manual and is a caller input.

## What a conversion needs, and what the repository holds

| Step | Screen | Existing module | Gap |
|---|---|---|---|
| 1. Dock lift and submergence | Dock-plus-ship GM and freeboard at each ballast step | `naval_architecture/floating_dock_screen.py` (new, transverse, box geometry) | Trim and longitudinal lift, keel-block load distribution, hull form outside the parallel midbody |
| 1. Dock lift and submergence | Critical instant: keel-block upthrust, virtual loss of GM, dock GM at the critical draught | `naval_architecture/docking_critical_instant.py` (new; see [docking-critical-instant.md](docking-critical-instant.md)); `naval_architecture/keel_block_load.py` (P along the keel: rigid hull on equally stiff blocks, trapezoidal or partial-contact triangular, with uniform strips for `floating_dock_bending`) | Hull flexibility on the blocks, block crushing, allowable block pressure, KM from ship tables |
| 2. Section float-out and float-in | Block reaction and GM of a section on the blocks, lift-off draught | `naval_architecture/docking_critical_instant.py` (`section_on_blocks`, box section) | Hull form of the section, trimmed landing of a non-box section |
| 1. Dock lift and submergence | Dock longitudinal bending (hog and sag) | `naval_architecture/floating_dock_bending.py` (new: box dock, uniform load blocks, trapezoidal buoyancy, still-water moment) | Section modulus and allowable moment from a floating-dock rule; no such rule is in the repository |
| 2. Section float-out and float-in | Barge stability with the block on deck, ballast sequence | `naval_architecture/stability.py`, `trim_ballast.py`, `ballast_transfer_screen.py` | Load-out and float-off margins as a sequence |
| 2. Section float-out and float-in | Towing and weather window | `tug/towline.py`, `tug/bollard_pull.py`, `tug/jackup_wet_tow.py` (`weather_window`) | none for a screening level |
| 3. Joining | Draught, trim and heel match of the two floating parts | `naval_architecture/joining_alignment.py` (new, rigid bodies in calm water) | Hull deflection of either part, sway and surge offset, a published yard tolerance |
| 3. Joining | Longitudinal strength of the lengthened hull | `naval_architecture/lengthened_hull.py` (`midbody_section_check`: section moduli of the new midbody section from its elements, UR S11 wave moment at the lengthened L, deck and keel yield check against 175/k) | UR S7 minimum section modulus, shear strength and buckling of the new section; still-water moments of the lengthened hull are caller inputs |

Table 1. Conversion steps against existing modules.

## Method of the new screen

Each stage is one dock draft with the ship on the blocks. The dock is a box pontoon with two box wing walls. The ship's lower body is a box of its parallel midbody. The system floats as one rigid body. The ballast at a stage is the displacement of every submerged box less the dock lightship and the full ship mass. The block reaction is the ship mass less the ship's own displaced mass. A negative block reaction means the ship floats off the blocks, so the stage is marked infeasible. Fluid GM is KB + BM − KG − FSM/Δ. BM is the waterplane second moment over the displaced volume. The waterplane is the full pontoon, the walls only, or the walls plus the ship. The caller supplies the ballast KG and the slack-tank free-surface moment for each stage from the dock's tank plan.

Comparator class: `closed-form`. `tests/naval_architecture/test_floating_dock_screen.py` works each value by hand from box volumes, centroids, b³/12 and the parallel-axis term. It also checks that dock, ship and ballast weigh what the boxes displace.

## Worked example (synthetic, generic inputs)

The dock is 200 m × 40 m, with a 4 m pontoon and 4 m wing walls 16 m high. Its lightship is 8,000 t at KG 7.0 m. The ship's 150 m × 28 m midbody, 12,000 t at KG 9.0 m above the keel, sits on 1.5 m blocks. From 8 m draft, eight slack pontoon tanks (25 m × 8 m) carry free surface. Run `python examples/naval_architecture/floating_dock_lift.py`.

| Draft (m) | Waterplane | Ballast (t) | Block reaction (t) | KB (m) | BM (m) | KG (m) | FSC (m) | GM fluid (m) |
|---|---|---|---|---|---|---|---|---|
| 9.0 | walls and ship | 36067 | −3067 | 4.069 | 14.533 | 5.389 | 0.000 | 13.213, ship floats off the blocks |
| 8.0 | walls and ship | 30122 | 1238 | 3.543 | 16.256 | 5.791 | 0.175 | 13.835 |
| 7.0 | walls and ship | 24177 | 5543 | 3.011 | 18.444 | 6.191 | 0.198 | 15.066 |
| 6.0 | walls and ship | 18232 | 9848 | 2.468 | 21.312 | 6.779 | 0.229 | 16.773 |
| 5.5 | walls only | 15260 | 12000 | 2.192 | 15.132 | 7.129 | 0.248 | 9.947 |
| 5.0 | walls only | 14440 | 12000 | 2.119 | 15.492 | 7.181 | 0.254 | 10.176 |
| 4.5 | walls only | 13620 | 12000 | 2.055 | 15.870 | 7.246 | 0.260 | 10.418 |
| 3.5 | pontoon | 8700 | 12000 | 1.750 | 38.095 | 8.196 | 0.305 | 31.345 |

Table 2. Stages of the synthetic lift; the 5.5 m stage governs.

The example uses invented generic dimensions, not a published case. A comparison against a published floating-dock lift or lengthening case is not established, because no such case with its tank plan has been identified in a public source.

## Next step

Before a module decision, the screen needs two things: a published dock lift with stated dimensions and stage GM values, and the GM criterion of a named floating-dock rule set with its edition and clause. For step 1 longitudinal, `floating_dock_bending.dock_still_water_bending` returns the largest still-water hogging and sagging moments; the allowable moment is a caller input. For step 3, `joining_alignment.screen_joint_alignment` returns the keel step at the centreline and both bilges and the face opening from the trim mismatch; the alignment tolerance is a caller input, because no yard or class tolerance is established in a public source here.
