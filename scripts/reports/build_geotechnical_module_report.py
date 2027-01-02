# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the geotechnical module report: pile capacity, resistance components, CPT readers and CPT corrections (#7103)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/geotechnical"
OUT = "docs/reports/modules/geotechnical"
MODULES = ("pile_capacity", "piles", "pile_resistance", "gef_cpt", "ags4_cpt", "cpt", "pile_drivability",
           "pipeline_scour", "monopile_scour_lateral")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the alpha-method axial pile capacity API "
        "(pile_capacity): code review, hand-calculated single-layer and "
        "three-layer capacities and an Su/sigma_v' sweep. alpha_method_capacity "
        "accepted a negative or NaN diameter (D = -1 m gave -1868.012 kN) and "
        "alpha_method_capacity_multilayer accepted a negative, zero or NaN "
        "layer thickness (a -10 m layer subtracted its friction); both are now "
        "refused."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds the piles module: API inventory of the clay, sand (Table 1) and "
        "tip kernels, a hand-calculated clay over medium dense over dense sand "
        "profile with an unplugged open-ended tip, a closed-tip variant and a "
        "dense-sand sigma_v' sweep that shows where the limiting friction and "
        "bearing govern. tip_resistance accepted a negative or non-finite "
        "diameter (D = -1 m gave +78.540 kN), a negative bearing (q = -100 kPa "
        "gave -78.540 kN) and a NaN shaft friction (the plugged value was "
        "returned silently); all are now refused."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Adds the pile_resistance module: API inventory of the sand lateral, "
        "shaft friction, rigid-pile and axial component kernels, each worked by "
        "hand on synthetic caller coefficients. Every public entry point raised "
        "OverflowError instead of ValueError for an integer too large for a "
        "float (10**400) (F11); rigid_pile_response raised AttributeError for "
        "plain (depth, force) tuples (F12); finite inputs near 1e308 returned "
        "inf or NaN results silently (F13). All three are now refused with "
        "ValueError."
    ),
}, {
    "revision": "D", "date": "2026-12-25",
    "change": (
        "Adds the CPT file readers gef_cpt and ags4_cpt: API inventory and a "
        "hand check of the unit conversion, void handling and area-ratio source "
        "of each on a synthetic two-row sounding. cpt_from_gef_columns read a "
        "boolean cell as 1 (True gave 1 MPa of cone resistance) and raised "
        "TypeError for a text cell (F16); it read area_ratio=True as 1.0 (F17); "
        "both readers raised OverflowError for an integer too large for a float "
        "(F18). All are now refused with the reader's own error."
    ),
}, {
    "revision": "E", "date": "2026-12-25",
    "change": (
        "Adds the cpt module: API inventory of its 21 public names and a hand "
        "check of correct_cpt (qt, qn, Rf and Bq) on a synthetic three-row "
        "sounding in kPa, with a row without u2 that stays NOT_EVALUATED. F20 "
        "is recorded as fixed by #7519: an infinite u2 now reads 'u2 must be "
        "finite', not 'must be finite and >= None'. normalise_cpt, the "
        "drainage screen, undrained_strength, sand_state and to_database_rows "
        "are inventoried but not worked by hand."
    ),
}, {
    "revision": "F", "date": "2026-12-25",
    "change": (
        "Adds a hand check of normalise_cpt on the revision E rows: Qtn, Fr "
        "and Ic by R09 eqs. 2 and 5-7 with the 1990 fixed exponent n = 1 and the "
        "2009 iterated exponent, whose fixed point is confirmed by bisection "
        "in the test. The 5 m row lies just above the Ic = 2.60 zone "
        "boundary by both methods (2.602 with n = 1, 2.641 with n = 0.876). No "
        "defect was found in normalise_cpt by these checks; the drainage "
        "screen, undrained_strength, sand_state and to_database_rows are "
        "still inventoried only."
    ),
}, {
    "revision": "G", "date": "2026-12-25",
    "change": (
        "Adds hand checks of undrained_strength (Su = qn / Nkt, G22 p. 41) on the "
        "revision E rows and of sand_state (Dr = sqrt(Qtn / 350), G22 p. 49; "
        "phi' = 17.6 + 11 log10(Qtn), G22 p. 53) on the revision F rows and one "
        "synthetic clean-sand point. Fix F22: a NaN Ic compared False with the "
        "Ic < 1.6 gate, so sand_state returned Dr = 0.535 as EVALUATED for an "
        "unknown Ic; a non-finite Ic is now refused with ValueError."
    ),
}, {
    "revision": "H", "date": "2026-12-25",
    "change": (
        "Adds hand checks of the drainage screen (V = v d / c against caller bands, "
        "with the missing-u2, missing-bands and basis-mismatch outcomes) on the "
        "revision E rows, of correct_partial_drainage (no corrected value without a "
        "published backbone fit) and of to_database_rows (30 rows per point, values "
        "and NOT_EVALUATED markers, YAML round trip through load_database). The "
        "checks found no defect."
    ),
}, {
    "revision": "I", "date": "2026-12-25",
    "change": (
        "Adds pile_drivability (Smith one-dimensional hammer-pile-soil model): API "
        "inventory, a hand check of the uniform-rod discretisation (half end masses, "
        "EA/dx springs), the time-step and settling bounds, a free rod in rigid "
        "translation and the momentum and energy ledger of a ram striking a free pile. "
        "Fix F23: a boolean was read as 1 (uniform_pile(True, ...) built a 1 m pile, "
        "Hammer(True, ...) a 1 kg ram, True an initial velocity of 1 m/s). Fix F24: an "
        "integer too large for a float raised OverflowError and a text value TypeError. "
        "All are now refused with ValueError. Peak driving stress and blow count are "
        "not compared with a published wave-equation result."
    ),
}, {
    "revision": "J", "date": "2026-12-25",
    "change": (
        "Adds pipeline_scour (equilibrium scour below a pipe on sand, Larsen, Fuhrman "
        "and Sumer 2016): API inventory, the published worked example of pages 29 to "
        "31 (D 0.3 m, Uc 0.43 m/s, Um 0.86 m/s, T 10 s; printed F 0.80 and Se 0.14 m), "
        "current alone (Se = 0.6 D) and waves alone (the fit reduces to "
        "S/D = 0.1003 KC^0.5). Open finding F25: the wave factor F jumps at the branch "
        "edges m = 0.4 and m = 0.7 of the source fit. The checks found no code defect."
    ),
}, {
    "revision": "K", "date": "2026-12-25",
    "change": (
        "Adds monopile_scour_lateral (API sand p-y chain with scour, benchmark Shen et al. "
        "2023) and the post-scour stress of scour.post_scour_vertical_stress_kpa: API "
        "inventory, the Reese, Cox and Koop (1974) coefficients at phi 30 with k0 = 0 "
        "by hand (C1 = 3 sqrt(3) tan 15, C2 = 8/3, C3 = 80/3) and at the Shen inputs, "
        "the general-scour equivalent depths of the Shen D = 3 m pile, and the local-scour "
        "Boussinesq stress against its far-field point-deficit limit at 200 m. Fix F26: "
        "reese_sand_coefficients read a boolean as a number (True as 1 degree or k0 1) "
        "and raised TypeError for text; both are now ValueError. The p-y solve against "
        "the published response is not compared here."
    ),
}, {
    "revision": "L", "date": "2026-12-25",
    "change": (
        "Adds the scour.py screens critical_sediment_motion (critical Shields stress and "
        "shear velocity, USACE HEC-RAS v6.4.1 eq. 132), critical_current_velocity "
        "(FHWA-RD-03-052 ch. 5 eq. 3) and pipeline_scour_depth (KC, current ratio and "
        "the steady-current motion status; the depth stays NOT_EVALUATED) on a synthetic "
        "0.5 m pipe in 50 m, all by hand. Fix F27: the shared scour.py checks read a "
        "boolean as a number (True as a 1 m pipe or a 1 m grain) and raised TypeError "
        "for text; both are now ValueError."
    ),
}, {
    "revision": "M", "date": "2026-12-25",
    "change": (
        "Adds scour.monopile_scour_depth_hec18 (FHWA-HIF-12-003, 2012, Eqs. 7.2 and 7.3 "
        "with K1 = K2 = 1 and Table 7.3 K3) worked by hand on two synthetic piers, one "
        "below and one at the Eq. 7.2 cap, with the no-flow and section 7.4 wide-pier "
        "branches. Fix F28: the shared scour.py checks raised OverflowError for an "
        "integer too large for a float, and the HEC-18 screen raised TypeError for a "
        "boolean or text input; all are now ValueError."
    ),
}, {
    "revision": "N", "date": "2026-12-25",
    "change": (
        "Adds the legacy scour.monopile_scour_depth (steady-current motion status from "
        "FHWA-RD-03-052 ch. 5 eq. 3; the nonzero depth stays NOT_EVALUATED) and "
        "scour.rock_armour_thickness (stability number against a supplied limit and the "
        "nominal layer thickness) worked by hand on a synthetic 5 m pile in 30 m and a "
        "0.3 m rock grading. Fix F29: a missing-input reason of the scour.py screens ran "
        "into the next sentence without a full stop."
    ),
}, {
    "revision": "O", "date": "2026-12-25",
    "change": (
        "Adds py_curves.soft_clay_py (Matlock 1970 soft-clay p-y backbone: pu, y50, the "
        "transition depth zr, the static and cyclic curves) and degradation_factor worked "
        "by hand on a synthetic 1.0 m pile at 5 m in Su 20 kPa clay. Fix F30: a "
        "degradation argument that is not a CyclicDegradation raised AttributeError; it "
        "is now refused with ValueError."
    ),
}, {
    "revision": "P", "date": "2026-12-25",
    "change": (
        "Adds py_curves.clay_tz, clay_qz and clay_tz_kraft (the 1981 load-transfer "
        "equation as held in the module) worked by hand on synthetic 0.8 m pile tables, "
        "with the degraded t-z curve. Fix F31: the axial curves ignored a falsy "
        "degradation argument (0, False) and raised AttributeError for any other "
        "non-CyclicDegradation; both are now ValueError. Fix F32: an integer too large "
        "for a float raised OverflowError in every py_curves input check; it is now "
        "ValueError. Fix F33: clay_tz_kraft raised TypeError when load_ratios was not a "
        "sequence; it is now ValueError."
    ),
}, {
    "revision": "Q", "date": "2026-12-25",
    "change": (
        "Adds py_curves.assemble_py_family worked by hand on a synthetic two-layer soft "
        "clay at 2, 5, 10 and 15 m (integrated effective stress, interface in the deeper "
        "layer, the 9 su D cap at 10 m). Fix F34: a layers, depths_m or displacements_m "
        "argument that is not a sequence raised TypeError, and a layer that is not a "
        "ClayLayer raised AttributeError; both are now ValueError."
    ),
}, {
    "revision": "R", "date": "2026-12-25",
    "change": (
        "Adds liquefaction (Seed-Idriss simplified, as held in the module after Youd "
        "et al. 2001) worked by hand on a synthetic three-layer profile at a_max 0.25 g "
        "and Mw 7.0: rd, CSR, CRR7.5, MSF and the factor of safety per layer. Fix F35: "
        "the public checks read a boolean as a number, returned NaN or 0.0 for a NaN or "
        "positive infinite magnitude or sigma_v', NaN for NaN N and CRR 2.0 for positive infinite N, "
        "raised OverflowError for an integer "
        "too large for a float and TypeError or KeyError for text or a malformed layer "
        "list, and gave fail for a NaN required factor; each is now ValueError. F36 "
        "(open): the MSF constant 174 differs from 10^2.24 = 173.780 by 0.13 %."
    ),
}, {
    "revision": "S", "date": "2026-12-25",
    "change": (
        "Adds gravity_anchor_sliding worked by hand on a synthetic 200 t deadweight "
        "anchor with a 500 kN line at 10 deg: submerged weight, line components, drained "
        "base friction and front-face resistance at phi' 30 deg, undrained sliding and "
        "bearing at su 10 kPa. Fix F37: every public check read a boolean (Python or "
        "NumPy) as a number and raised OverflowError for an integer too large for a "
        "float, and submerged_weight, line_load_components and factor_of_safety checked "
        "nothing (a NaN mass or tension gave NaN, a NaN or negative load gave a NaN or "
        "negative factor of safety); each is now ValueError."
    ),
}, {
    "revision": "T", "date": "2026-12-25",
    "change": (
        "Works the assumed NAVFAC SP-2209-OCN Eq. 7-2 drag anchor power "
        "law for a 10 kip stevpris_mk3 in the soft and hard groups, and the two uplift "
        "mechanisms of a synthetic 5 m by 10 m suction caisson at su 10 kPa (wall "
        "pull-out governs). Fix F38: drag_anchor_capacity read a boolean (Python or NumPy) "
        "as a 1 kN anchor, suction_anchor_capacity accepted a NumPy bool and "
        "check_anchor_fos any boolean; each raised OverflowError for an integer too large "
        "for a float, suction_anchor_capacity raised OverflowError for a 1e200 m diameter, "
        "check_anchor_fos returned an infinite ratio for finite inputs, and a soil or "
        "anchor type that is not text raised TypeError; each is now ValueError."
    ),
}, {
    "revision": "U", "date": "2026-12-25",
    "change": (
        "Adds tabulated_py worked by hand: synthetic ratios scaled by y_ref 0.05 m and "
        "p_ref 200 kN/m, interpolated at 0.1 m (122 kN/m), reflected at -0.1 m and held at "
        "the 120 kN/m tail. Fix F39: a number or None in place of a ratio array raised "
        "TypeError. Fix F40: a scaled knot that underflowed gave an all-zero curve or a "
        "'not increasing' message; each is now ValueError."
    ),
}, {
    "revision": "V", "date": "2026-12-25",
    "change": (
        "Adds tabulated_py_curves worked by hand: a synthetic softening force table "
        "interpolated at 0.03 m (4,000 N) and 0.125 m (5,500 N), converted to 2,000 Pa on "
        "a 1 m by 2 m area, two pressure curves interpolated to 6 m (3,400 and 2,800 Pa) "
        "and mirrored into an odd spring table with sensitivity 0.25 (8,500 and 7,000 N). "
        "Fix F41: a number or None in place of a curve array raised TypeError. Fix F42: "
        "a curve or geometry of the wrong class raised AttributeError or TypeError; each "
        "is now ValueError."
    ),
}, {
    "revision": "W", "date": "2026-12-26",
    "change": (
        "Adds lateral_soil_springs worked by hand on synthetic soil points: a static clay "
        "curve at 5 m (pu 150 kPa, 150 and 300 kN at y/yc 1 and 8), a cyclic clay curve "
        "(z/XR 0.75; 150, 216, 189, 162 and 162 kN at y/yc 1, 3, 9, 15 and 20) and a "
        "static sand curve at 1 m (A pu 143 kN/m; 257.4 kN at the 0.9 target fraction). "
        "Fix F43: a number or None in place of a knot sequence, or a list of SpringPoint, "
        "raised TypeError or AttributeError. Fix F44: a soil point of the wrong class raised "
        "AttributeError. Fix F45: an integer too large for a float raised OverflowError; "
        "each is now ValueError."
    ),
}, {
    "revision": "X", "date": "2026-12-26",
    "change": (
        "Adds the rest of lateral_soil_response worked by hand: sand_coefficients_one on "
        "synthetic cubic fits at 20, 30 and 40 deg (C3 22, 46 and 90), "
        "linear_property_at_depth inside a 1,000 to 3,000 Pa layer (2,000 Pa at 5 m) and "
        "extrapolated to 12 m (3,400 Pa), and the chain to sand pu (gamma' 9,400 N/m3 at "
        "2 m, pu 131,600 N/m). Fix F46: None, a list or an integer too large for a float as "
        "a layer value raised TypeError or OverflowError. Fix F47: a fit of the wrong class "
        "raised AttributeError. Fix F48: a falling layer extrapolated below zero returned a "
        "negative property; each is now ValueError."
    ),
}, {
    "revision": "Y", "date": "2026-12-26",
    "change": (
        "Adds slope_profile (validate_profile, the SI preflight before the optional xslope "
        "solver) on the synthetic two-layer profile of the preflight example: canonical "
        "names, defaults and layer thicknesses of 12, 12, 2 and 2 m at the ground vertices "
        "and 8 m below, by hand. Fix F49: an integer too large for a float raised "
        "OverflowError. Fix F50: layers or circles of None, or a layer or circle that is "
        "not a mapping, raised TypeError or AttributeError; each is now ValueError. Fix "
        "F51: a NumPy integer was refused while a NumPy float was accepted; both are now "
        "read as numbers and a NumPy boolean is still refused."
    ),
}, {
    "revision": "Z", "date": "2026-12-26",
    "change": (
        "Fix F3: alpha_method_capacity_multilayer raised Python's unpacking error for a "
        "layer tuple of the wrong length; it now raises ValueError naming the layer. Fix "
        "F8: axial_capacity raised a bare KeyError for a layer without su_kpa (clay), "
        "sigma_v_kpa, thickness_m or type, and TypeError for a layer that is not a "
        "mapping; each is now ValueError naming the 1-based layer. No computed value "
        "changes."
    ),
}, {
    "revision": "AA", "date": "2026-12-26",
    "change": (
        "Fix F5: the alpha-method result reported alpha and unit friction of the tip "
        "layer only. PileCapacityResult now carries layers, one LayerFriction per layer "
        "(thickness, Su, sigma_v', alpha, f and shaft friction), from both the single- "
        "and multi-layer calls; the layer shaft frictions sum to the total. No computed "
        "value changes."
    ),
}, {
    "revision": "AB", "date": "2026-12-27",
    "change": (
        "Adds the spudcan reference pressures worked by hand: clay_resistance_kpa "
        "(Hu et al. 2015 Eq. 5 at zero sand thickness, 6.34 su + 0.56 k D = 135.2 kPa "
        "for su 20 kPa, k 1.5 kPa/m, D 10 m) and sand_resistance_kpa (circular-plate "
        "expression, 1611.365 kPa for D 10 m, d 5 m, gamma' 10 kN/m3, phi 30 deg). "
        "Fix F52: the spudcan number check raised OverflowError for an integer too "
        "large for a float; it now raises ValueError."
    ),
}, {
    "revision": "AC", "date": "2026-12-27",
    "change": (
        "Adds mudmat_bearing_capacity and size_mudmat worked by hand: an undrained "
        "4 x 6 m base with H 60 kN and M 250 kN m (B' 3 m, ic 0.908248, q_ult "
        "51.368 kPa, V capacity 924.629 kN), a drained base at 1 m embedment with "
        "phi' 30 deg (q_ult 395.402 kPa) and a three-width sizing grid at factor 2 "
        "that selects B 4 m. No defect found; no computed value changes."
    ),
}, {
    "revision": "AD", "date": "2026-12-27",
    "change": (
        "Adds gravity_base worked by hand: the revision AC 4 x 6 m undrained base gives "
        "the same capacity 924.629 kN through check_gravity_base (bearing ratio 1.849 "
        "fails factor 2; sliding 3, overturning 4), a 6 m circle at e 0.6 m gives "
        "A' 21.123 m2 and 1263.389 kN, and a width grid selects B 5 m. One open finding: "
        "a load at or beyond the edge with no horizontal load returns a sliding ratio of "
        "0 and a failed sliding check, while the docstring calls a ratio without a load "
        "infinite (F53). No computed value changes."
    ),
}, {
    "revision": "AE", "date": "2026-12-27",
    "change": (
        "Marks the Table 4ah hard group (sand or very stiff to hard clay) and its "
        "source as assumed. Anchor checks reject complex inputs. "
        "Spring reflection preserves the sign for unsigned force inputs and layer "
        "interpolation preserves zero at endpoints and at the worked zero crossing."
    ),
}, {
    "revision": "AF", "date": "2026-12-30",
    "change": (
        "piles (#9586): skin_friction_clay gives the capped alpha = 1.0 for a "
        "subnormal Su (it raised ZeroDivisionError when Su/sigma_v' underflowed) "
        "and keeps the upper-branch alpha when the ratio overflows. axial_capacity "
        "refuses a Decimal or an int beyond the float range in a layer value or "
        "sand parameter with a ValueError naming the layer (huge values raised "
        "OverflowError). Results for finite float inputs are unchanged."
    ),
}, {
    "revision": "AG", "date": "2026-12-30",
    "change": (
        "F3 now requires an ordered sequence or a 1-D array of thickness, Su and "
        "effective vertical stress. This prevents a dict's keys or a set's iteration "
        "order from supplying soil values. F8 now names the 1-based layer when "
        "sand_parameters is empty, incomplete or not a mapping (a bare TypeError "
        "before); a missing set was already named in AF. Computed capacities are "
        "unchanged."
    ),
}, {
    "revision": "AH", "date": "2026-12-31",
    "change": (
        "F36 fixed (#9689): magnitude_scaling_factor uses 10^2.24 = 173.780 from Youd "
        "et al. (2001) Eq. 24, as given in the Caltrans Geotechnical Manual, "
        "Liquefaction Evaluation (January 2020), Appendix B, in place of 174. MSF at Mw 7.0 "
        "falls from 1.194258 to 1.192749 and the three worked factors of safety fall "
        "by 0.126 % (0.784572 to 0.783580, 1.484916 to 1.483039, 14.684467 to "
        "14.665907). The screening statuses are unchanged. The magnitude power "
        "and MSF must fit in positive finite floats. assess_liquefaction now "
        "accepts finite Decimal inputs in the same domains as floats. A NumPy "
        "timedelta64 magnitude or other numeric field supplied as a time interval "
        "raises ValueError."
    ),
}, {
    "revision": "AI", "date": "2027-01-02",
    "change": (
        "Adds the spudcan Hu et al. (2015) sand-over-clay peak, the underlying-clay "
        "branch and punch_through_screen worked by hand on the paper's Case history 1 "
        "inputs (D 18 m, Hs 4 m, su0 30 kPa, k 1 kPa/m, ID 0.35, 0.50 and 0.65). Each "
        "peak satisfies an independent transcription of Eqs. 4-12; Eqs. 13-14 give "
        "413.893 kPa at the interface. The peaks, 101.312 to 106.213 MN, lie 7.0 % and "
        "6.7 % below the printed range of 108.9 to 113.9 MN; the cause is not "
        "established (F54, open). No computed value changes."
    ),
}, {
    "revision": "AJ", "date": "2027-01-02",
    "change": (
        "Adds the spudcan layered envelope (LayeredProfile, penetration_curve) worked "
        "by hand on a synthetic stiff clay crust (su 60 kPa, 0-3 m) over soft clay "
        "(su 20 kPa, 3-20 m) under a 10 m flat spudcan. Weak-layer Eq. 6 punching gives "
        "180.8 - 10 z kPa in the crust and 150.8 + 7 (z - 3) kPa below; the peak is "
        "14 200.0 kN at the mudline, the loss 2 356.2 kN (16.6 %) and the recovery "
        "depth 3 + 30/7 = 7.286 m. A 15 000 kN preload is flagged and rests at 8.741 m. "
        "No computed value changes."
    ),
}, {
    "revision": "AK", "date": "2027-01-02",
    "change": (
        "One combined geotechnical change replaces #6087, #6171, #6690, #6704, "
        "#6904, #7931, #8270, #8577, #9131, #9200, #9431 and #9652. "
        "Liquefaction screening rejects durations, uses the original depth and "
        "blow count to select each equation before rounding, and excludes clean "
        "sand with corrected blow count at least 30 from triggering. The scour "
        "comparison samples both sides of the rounding tolerance at current "
        "ratios 0.4 and 0.7. The CPT pages and the seven sand flags are "
        "corrected. Computed pile capacities of the report are unchanged."
    ),
}]
SOURCES = [f"{PACKAGE}/__init__.py", f"{PACKAGE}/pile_capacity.py", f"{PACKAGE}/piles.py",
    f"{PACKAGE}/pile_resistance.py", f"{PACKAGE}/gef_cpt.py", f"{PACKAGE}/ags4_cpt.py", f"{PACKAGE}/cpt.py",
    f"{PACKAGE}/pile_drivability.py",
    "tests/geotechnical/test_pile_drivability_inputs_7103.py",
    "tests/geotechnical/test_pile_drivability.py",
    f"{PACKAGE}/pipeline_scour.py",
    "tests/geotechnical/test_pipeline_scour.py",
    f"{PACKAGE}/monopile_scour_lateral.py",
    f"{PACKAGE}/scour.py",
    "tests/geotechnical/test_monopile_scour_lateral.py",
    "tests/geotechnical/test_monopile_scour_lateral_inputs_7103.py",
    "tests/geotechnical/test_scour_inputs_7103.py",
    "tests/geotechnical/test_sediment_motion.py",
    "tests/geotechnical/test_scour_hec18_inputs_7103.py",
    "tests/geotechnical/test_scour_hec18.py",
    "tests/geotechnical/test_scour_legacy_inputs_7103.py",
    f"{PACKAGE}/py_curves.py",
    "tests/geotechnical/test_py_curves_inputs_7103.py",
    "tests/geotechnical/test_py_curves_axial_inputs_7103.py",
    "tests/geotechnical/test_py_family_inputs_7103.py",
    f"{PACKAGE}/liquefaction.py",
    "src/digitalmodel/common/limits.py",
    "tests/geotechnical/test_liquefaction_inputs_7103.py",
    "tests/geotechnical/test_liquefaction_msf_9689.py",
    f"{PACKAGE}/gravity_anchor_sliding.py",
    "tests/geotechnical/test_gravity_anchor_sliding.py",
    "tests/geotechnical/test_gravity_anchor_sliding_inputs_7103.py",
    f"{PACKAGE}/anchors.py",
    "tests/geotechnical/test_anchors_inputs_7103.py",
    f"{PACKAGE}/spudcan.py",
    "tests/geotechnical/test_spudcan_inputs_7103.py",
    f"{PACKAGE}/mudmat.py",
    f"{PACKAGE}/mudmat_sizing.py",
    f"{PACKAGE}/gravity_base.py",
    "tests/geotechnical/test_gravity_base.py",
    "tests/geotechnical/test_mudmat_sizing.py",
    f"{PACKAGE}/tabulated_py.py",
    "tests/geotechnical/test_tabulated_py_inputs_7103.py",
    f"{PACKAGE}/tabulated_py_curves.py",
    "tests/geotechnical/test_tabulated_py_curves_inputs_7103.py",
    f"{PACKAGE}/lateral_soil_springs.py",
    f"{PACKAGE}/lateral_soil_response.py",
    "tests/geotechnical/test_lateral_soil_springs_inputs_7103.py",
    "tests/geotechnical/test_lateral_soil_response_inputs_7103.py",
    f"{PACKAGE}/slope_profile.py",
    "tests/geotechnical/test_slope_profile_inputs_7103.py",
    "scripts/reports/build_geotechnical_module_report.py",
    "tests/reporting/test_geotechnical_module_report.py",
    "tests/geotechnical/test_pile_capacity_inputs_7103.py",
    "tests/geotechnical/test_pile_layer_errors_7103.py",
    "tests/geotechnical/test_piles_inputs_7103.py",
    "tests/geotechnical/test_pile_resistance_7103.py",
    "tests/geotechnical/test_cpt_readers_7103.py",
    "tests/geotechnical/test_cpt_correct_7103.py",
    "tests/geotechnical/test_cpt_normalise_7103.py",
    "tests/geotechnical/test_sand_state_ic_7103.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "monopile_scour_lateral.reese_sand_coefficients": ("phi' [deg], 0 to 90 exclusive; k0 [-], 0 or more.", "(C1, C2, C3) from the wedge and flow equations of Reese, Cox and Koop (1974), OTC 2080; ValueError for a boolean, text or non-finite value (F26)."),
    "monopile_scour_lateral.MonopileScourCase": ("D [m]; embedded length [m]; head above the seabed [m]; EI [kN m²]; γ' [kN/m³]; phi' [deg]; k0 [-]; subgrade modulus [kN/m³]; scour depth [m]; optional hole top width [m]; mesh [m].", "Frozen case; length and the depth of the soil surface below the head [m]."),
    "monopile_scour_lateral.SHEN_D3": ("-", "The D = 3 m case of Shen et al. (2023), Tables 2 to 4: L 24 m, head 3 m, γ' 10.4 kN/m³, phi' 39 deg, k0 0.4; the subgrade modulus is the republished Reese value, not given by Shen et al."),
    "monopile_scour_lateral.equivalent_depths": ("MonopileScourCase.", "(depth below head [m], σ'v / γ' [m]) at each mesh node in soil, σ'v from scour.post_scour_vertical_stress_kpa."),
    "monopile_scour_lateral.build_curves": ("MonopileScourCase.", "Mesh depths [m] and one API sand p-y Curve [kN/m] per node; zero above the soil."),
    "monopile_scour_lateral.HeadLoadResult": ("-", "Head force [kN], head and soil-top displacement [m], rotations [rad], shear extremes [kN] and their depth [m], peak moment [kN m]."),
    "monopile_scour_lateral.solve_head_load": ("MonopileScourCase; head force [kN].", "HeadLoadResult from py_curves.solve_lateral_pile; RuntimeError when no static solution converges."),
    "monopile_scour_lateral.response_at_head_displacements": ("MonopileScourCase; increasing head displacements [m]; tolerance [m].", "HeadLoadResult per target from a bracketed force search."),
    "monopile_scour_lateral.ScourStiffnessRow": ("-", "S/D [-], scour depth [m], head displacement [m], secant stiffness [kN/m] and its ratio to the unscoured value."),
    "monopile_scour_lateral.head_stiffness_vs_scour": ("Unscoured MonopileScourCase; increasing S/D values; head force [kN]; optional top width / scour depth.", "ScourStiffnessRow per S/D; ValueError for a scoured base case or scour reaching the toe."),
    "pipeline_scour.CURRENT_MEAN_RATIO": ("-", "0.6, the current-only S/D of equation 4 (page 7)."),
    "pipeline_scour.CURRENT_STD_RATIO": ("-", "0.2, the standard deviation of the current-only S/D (equation 4, page 7)."),
    "pipeline_scour.KC_CHECKED_RANGE": ("-", "(5.6, 51.0), the KC range over which the source checked the combined-flow fit (Table 1, page 14)."),
    "pipeline_scour.PipelineScourDepth": ("-", "Mean equilibrium scour depth and its one-standard-deviation scatter [m], KC [-], current ratio m [-], wave factor F [-], and whether KC lies in the range the source checked."),
    "pipeline_scour.wave_factor": ("KC [-]; current ratio m = Uc / (Uc + Um) [-], 0 to 1.", "F, the scour depth over its current-only value (equations 14 to 16); 1 for m above 0.7; ValueError for KC 0 with waves, m above 1, a boolean or a non-finite value."),
    "pipeline_scour.pipeline_equilibrium_scour": ("D [m]; Uc [m/s]; optional Um [m/s] and wave period [s], the period required with waves.", "PipelineScourDepth: Se = 0.6 D F and 0.2 D F (equations 4 and 13); zero without flow."),
    "pile_drivability.LumpedPile": ("Masses [kg] (N+1), spring stiffnesses [N/m], areas [m²] and lengths [m] (N each), head to toe.", "Frozen mesh; node depths, a time-step resolution bound 0.1 √(m/k) [s] and a settling dwell [s]; ValueError for a mismatched or nonphysical mesh, a boolean, text or overflowing value (F23, F24)."),
    "pile_drivability.uniform_pile": ("L [m]; A [m²]; E [Pa]; ρ [kg/m³]; N segments (integer).", "LumpedPile: masses ρ A dx with halves at the ends, springs E A / dx, dx = L / N."),
    "pile_drivability.Hammer": ("Ram mass [kg]; delivered energy [J]; cushion stiffness [N/m].", "Validated ram; impact speed √(2 E / m) at the start of simulate."),
    "pile_drivability.SoilResistance": ("R_u [N]; quake [m], required when R_u > 0; Smith damping [s/m].", "Validated Smith soil element; stiffness R_u / quake [N/m]; no default quake."),
    "pile_drivability.EnergyBalance": ("-", "Kinetic, pile, cushion and soil elastic energy, plastic and damping work and the residual [J] at one time."),
    "pile_drivability.BlowResult": ("-", "Time, displacement, velocity, segment stress [Pa], ram and cushion histories, energy ledger, stress envelopes, plastic set, settled flag, permanent set [m] and blows/m or None, Smith set estimate."),
    "pile_drivability.simulate": ("LumpedPile; time step and duration [s]; optional Hammer, shaft SoilResistance per segment, toe SoilResistance, initial displacement [m] and velocity [m/s] per node, settling speed [m/s].", "BlowResult for one blow; ValueError when the step exceeds the resolution bound or an input is invalid; RuntimeError when a nonlinear step does not converge."),
    "pile_capacity.LayerFriction": ("-", "One layer: thickness [m], Su, sigma_v' [kPa], alpha, unit friction [kPa], shaft friction [kN]."),
    "pile_capacity.PileCapacityResult": ("-", "Total, shaft and tip capacity [kN], alpha and unit friction [kPa] of the tip layer, standard, tip basis and the per-layer LayerFriction list."),
    "pile_capacity.alpha_method_capacity": ("D [m]; L [m]; Su [kPa]; sigma_v' [kPa]; Nc; wall [m] or tip condition.", "PileCapacityResult for one uniform clay layer."),
    "pile_capacity.alpha_method_capacity_multilayer": ("D [m]; layers (thickness [m], Su [kPa], sigma_v' [kPa]) top to bottom; Nc; wall [m] or tip condition.", "PileCapacityResult; shaft summed over layers, tip from the last layer."),
    "piles.STANDARD": ("-", "Standard label carried by every result: API RP 2GEO."),
    "piles.DEFAULT_NC": ("-", "Clay end-bearing factor Nc = 9.0."),
    "piles.validate_pile_inputs": ("D [m]; L [m]; Su [kPa]; sigma_v' [kPa], each optional.", "None; raises ValueError outside the project's typical screening ranges (not code limits)."),
    "piles.SkinFrictionClayResult": ("-", "Unit friction [kPa] and alpha of one clay layer."),
    "piles.SandDesignParameters": ("beta; f_lim [kPa]; Nq; q_lim [kPa]; source text.", "Validated sand parameters; all four positive and finite, source required."),
    "piles.SAND_TABLE_SOURCE": ("-", "Citation text of the sand table."),
    "piles.SAND_TABLE_1": ("-", "(density, soil) to beta, f_lim [kPa], Nq, q_lim [kPa] for six sand and sand-silt classes."),
    "piles.sand_design_parameters": ("Relative density class; soil (sand or sand-silt).", "SandDesignParameters from Table 1; loose sand and silt refused."),
    "piles.SkinFrictionSandResult": ("-", "Unit friction [kPa], beta and whether the limit governs."),
    "piles.EndBearingResult": ("-", "Unit end bearing [kPa] and whether the limit governs."),
    "piles.AxialCapacityResult": ("-", "Total, shaft and tip capacity [kN], tip basis and sand parameter sources."),
    "piles.skin_friction_clay": ("Su [kPa]; sigma_v' [kPa]; validate flag.", "SkinFrictionClayResult, f = alpha Su."),
    "piles.skin_friction_sand": ("sigma_v' [kPa]; SandDesignParameters.", "SkinFrictionSandResult, f = min(beta sigma_v', f_lim)."),
    "piles.end_bearing_clay": ("Su at the tip [kPa]; Nc.", "EndBearingResult, q = Nc Su."),
    "piles.end_bearing_sand": ("sigma_v' at the tip [kPa]; SandDesignParameters.", "EndBearingResult, q = min(Nq sigma_v', q_lim)."),
    "piles.TIP_CONDITIONS": ("-", "Accepted stated tip conditions: closed, plugged, open_lower_bound."),
    "piles.tip_resistance": ("q [kPa]; D [m]; shaft friction [kN]; wall [m] or tip condition.", "Tip resistance [kN] and its basis (plugged, unplugged or stated)."),
    "pile_resistance.SandPoint": ("z [m]; D [m]; sigma' [kPa]; caller C1, C2, C3 [-].", "Validated sand state; all finite and nonnegative, D positive."),
    "pile_resistance.SandLateralResistance": ("-", "Shallow, deep and ultimate (lesser) sand resistance [kN/m]."),
    "pile_resistance.sand_lateral_resistance": ("SandPoint.", "SandLateralResistance, p = min((C1 z + C2 D) sigma', C3 D sigma')."),
    "pile_resistance.FrictionCurve": ("(strength, friction) knots [kPa] from the origin.", "Validated curve; friction not above strength, both non-decreasing."),
    "pile_resistance.cohesive_friction_from_curve": ("Strength [kPa]; FrictionCurve.", "Unit friction [kPa] by linear interpolation, flat beyond the last knot."),
    "pile_resistance.capped_sand_friction": ("sigma' [kPa]; delta [deg]; K [-]; limit [kPa].", "Unit friction [kPa], min(K sigma' tan delta, limit)."),
    "pile_resistance.ResistanceNode": ("z [m]; integrated nodal force [kN].", "Validated node; both finite and nonnegative."),
    "pile_resistance.RigidPileResponse": ("-", "Capacity H [kN], moment recurrences [kN m], reversal flags, cumulative force, centroid, shear, static and legacy moments, residuals."),
    "pile_resistance.rigid_pile_response": ("ResistanceNode tuple; top, load and pivot depth [m].", "RigidPileResponse for the explicit pivot; no pivot search, not an equilibrium solver."),
    "pile_resistance.PileSection": ("D [m]; wall [m]; bulkhead area [m2]; extra internal perimeter [m].", "Validated tube section; bulkhead smaller than the inner disk."),
    "pile_resistance.AxialInputs": ("Outer friction [kN]; full and annulus bearing [kPa]; pile and plug weight [kN].", "Validated axial inputs; all finite and nonnegative."),
    "pile_resistance.AxialComponents": ("-", "Internal friction, full, annulus and open bearing, compression, uplift, installation [kN], suction [kPa], legacy open bearing [kN]."),
    "pile_resistance.axial_components": ("PileSection; AxialInputs.", "AxialComponents; no plugging switch is inferred."),
    "gef_cpt.PYGEF_VERSION_TESTED": ("-", "pygef version the reader was tested with: 0.14.2."),
    "gef_cpt.DEPTH": ("-", "pygef column name of the depth: penetrationLength [m]."),
    "gef_cpt.QC": ("-", "pygef column name of the cone resistance: coneResistance."),
    "gef_cpt.FS": ("-", "pygef column name of the sleeve friction: localFriction."),
    "gef_cpt.U2": ("-", "pygef column name of the pore pressure behind the cone: porePressureU2."),
    "gef_cpt.REQUIRED": ("-", "Columns every sounding must hold: depth, qc and fs."),
    "gef_cpt.PRESSURE_TO_PA": ("-", "Accepted pressure units and their factor to Pa (MPa, kPa, Pa); SI definitions."),
    "gef_cpt.GEFCPTError": ("-", "ValueError raised when the columns cannot be read without guessing."),
    "gef_cpt.GEFCPTRead": ("-", "CPTData, the source of its area ratio (file or caller) and the dropped void rows."),
    "gef_cpt.cpt_from_gef_columns": ("Columns by pygef name; unit per column (m; Pa, kPa or MPa); void values; file and caller area ratio [-].", "GEFCPTRead; rows with a void depth, qc or fs dropped, a void u2 kept as None, pressures in Pa."),
    "gef_cpt.read_gef_cpt": ("GEF or BRO XML path; area ratio [-] if the file holds none.", "GEFCPTRead from pygef (optional), without pygef's void interpolation."),
    "ags4_cpt.PRESSURE_TO_PA": ("-", "Accepted AGS4 pressure units and their factor to Pa (MN/m2, MPa, kN/m2, kPa, N/m2, Pa); SI definitions."),
    "ags4_cpt.REQUIRED": ("-", "SCPT headings every row must fill: SCPT_DPTH, SCPT_RES, SCPT_FRES."),
    "ags4_cpt.PORE": ("-", "SCPT heading of the pore pressure behind the cone: SCPT_PWP2."),
    "ags4_cpt.AGS4CPTError": ("-", "ValueError raised when the tables cannot be read without guessing."),
    "ags4_cpt.TEST_KEY": ("-", "Test key shared by SCPG and SCPT: SCPG_TESN."),
    "ags4_cpt.RATIO_UNITS": ("-", "Accepted UNIT entry of SCPG_CAR: blank (dimensionless fraction)."),
    "ags4_cpt.cpt_from_ags4_tables": ("SCPG and SCPT tables (HEADING, UNIT and DATA rows); LOCA_ID; SCPG_TESN when several; area ratio [-] if SCPG_CAR is blank.", "CPTData in Pa from the UNIT row; a blank required cell refused, a blank u2 kept as None."),
    "ags4_cpt.read_ags4_cpt": ("AGS4 path; arguments of cpt_from_ags4_tables.", "CPTData from python-ags4 (optional), repeated headings refused."),
    "cpt.EVALUATED": ("-", "Status of a result whose inputs were all available: EVALUATED."),
    "cpt.NOT_EVALUATED": ("-", "Status of a result left unavailable, with its reason: NOT_EVALUATED."),
    "cpt.GUIDE_SOURCE": ("-", "Citation text of the CPT guide (seventh edition, 2022) used by the correlations."),
    "cpt.CPTData": ("Depth [m]; qc, fs, u2 in one stated unit (Pa, kPa or MPa); area ratio a [-], 0 to 1.", "Validated sounding in Pa; depths strictly increasing; a missing u2 kept as None."),
    "cpt.CorrectedCPT": ("-", "One row: measured values, stresses [Pa], qt, qn [Pa], Rf [%], Bq [-], status and reason."),
    "cpt.correct_cpt": ("CPTData; total stress sigma_v and equilibrium pore pressure u0 per row [Pa].", "CorrectedCPT rows: qt = qc + u2 (1 - a), qn = qt - sigma_v, Rf = 100 fs / qt, Bq = (u2 - u0) / qn."),
    "cpt.ic_zone": ("Ic [-].", "Approximate soil behaviour band of Ic (boundaries 1.31, 2.05, 2.60, 2.95, 3.60)."),
    "cpt.NormalisedCPT": ("-", "Qtn, Fr [%], Ic, stress exponent n, zone, iterations, method and status of one row."),
    "cpt.normalise_cpt": ("CorrectedCPT rows; method (2009 iterative n or 1990 fixed n = 1); reference pressure [Pa]; iteration controls.", "NormalisedCPT rows; no convergence gives NOT_EVALUATED."),
    "cpt.DrainageBands": ("Drained maximum and undrained minimum of V; cv or ch basis; citation and locator.", "Validated caller bands; no default numbers."),
    "cpt.DrainageAssessment": ("-", "Normalised velocity V, regime, status, reason and the calibration used."),
    "cpt.assess_drainage": ("CorrectedCPT; rate [m/s]; cone diameter [m]; consolidation coefficient [m2/s] and basis; DrainageBands.", "DrainageAssessment with V = v d / c; no regime without caller bands."),
    "cpt.DrainageCorrection": ("-", "Measured resistance [Pa] and an unavailable corrected resistance, with the reason."),
    "cpt.correct_partial_drainage": ("Resistance [Pa]; DrainageAssessment.", "DrainageCorrection, always NOT_EVALUATED: the published fit is not held."),
    "cpt.Estimate": ("-", "Value, unit, status, reason and method of one correlation estimate."),
    "cpt.undrained_strength": ("CorrectedCPT; Nkt [-] from the caller; explicit undrained flag.", "Estimate of Su = qn / Nkt [Pa]; no default Nkt."),
    "cpt.SandConditions": ("Booleans: clean, quartz, uncemented, unaged, rounded, drained, medium_compressibility.", "All seven must be true for the clean-sand correlations to apply."),
    "cpt.SandState": ("-", "Relative density and peak friction angle estimates."),
    "cpt.sand_state": ("NormalisedCPT; SandConditions.", "SandState: Dr = sqrt(Qtn / 350), phi' = 17.6 + 11 log10(Qtn); out-of-bound results unavailable, not clipped."),
    "cpt.ProfileProvenance": ("Row prefix; soil unit; site or region; Source; locator; licence and confidence codes.", "Provenance for a database export; makes no reuse decision."),
    "cpt.to_database_rows": ("NormalisedCPT and DrainageAssessment rows; ProfileProvenance; optional strengths and sand states.", "ParameterRow tuple in the database schema; missing quantities as NOT_EVALUATED."),
    "piles.axial_capacity": ("D [m]; L [m]; clay and sand layer dicts top to bottom; wall [m] or tip condition.", "AxialCapacityResult; shaft summed over layers, tip from the last layer."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "single": {"D": 1.0, "L": 20.0, "Su": 50.0, "sigma_v": 100.0},
    "layers": [[10.0, 30.0, 60.0], [15.0, 60.0, 150.0], [5.0, 100.0, 80.0]],
    "wall_m": 0.025,
    "psi_sweep": [0.25, 0.5, 1.0, 2.0, 4.0],
    "sweep_sigma_v": 100.0,
    "mixed": [
        {"type": "clay", "thickness_m": 10.0, "su_kpa": 30.0, "sigma_v_kpa": 40.0},
        {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 120.0, "relative_density": "medium dense"},
        {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 280.0, "relative_density": "dense"},
    ],
    "sand_sweep_sigma_v": [50.0, 100.0, 200.0, 250.0, 300.0],
    # Revision C: caller coefficients for pile_resistance, synthetic [H], not code values.
    "sand_point": {"depth_m": 5.0, "diameter_m": 2.0, "effective_stress_kpa": 50.0,
                   "c1_ratio": 3.0, "c2_ratio": 2.0, "c3_ratio": 40.0},
    "capped": {"sigma_v_kpa": [100.0, 200.0], "delta_deg": 30.0, "k": 0.8, "limit_kpa": 50.0},
    "curve_kpa": [[0.0, 0.0], [50.0, 25.0], [100.0, 40.0]],
    "curve_strength_kpa": 75.0,
    "rigid_nodes": [[0.0, 5.0], [2.0, 10.0], [4.0, 10.0], [6.0, 10.0]],
    "rigid_depths_m": {"top_depth_m": 0.0, "load_depth_m": 1.0, "pivot_depth_m": 4.0},
    "section": {"diameter_m": 2.0, "wall_thickness_m": 0.05, "bulkhead_area_m2": 0.0,
                "internal_extra_perimeter_m": 0.0},
    "axial": {"outer_friction_kn": 5000.0, "full_base_bearing_kpa": 2000.0,
              "annulus_bearing_kpa": 3000.0, "pile_submerged_weight_kn": 500.0,
              "plug_weight_kn": 1000.0},
    # Revision D: a synthetic two-row sounding per reader [H]; the third GEF row has a void qc.
    "gef_columns": {"penetrationLength": [1.0, 2.0, 3.0], "coneResistance": [1.5, 3.0, -999.0],
                    "localFriction": [0.02, 0.045, 0.05], "porePressureU2": [0.1, -999.0, 0.2]},
    "gef_units": {"penetrationLength": "m", "coneResistance": "MPa", "localFriction": "MPa",
                  "porePressureU2": "MPa"},
    "gef_voids": {"coneResistance": -999.0, "porePressureU2": -999.0},
    "gef_area_ratio": 0.8,
    "ags4_scpt_unit": ["", "", "m", "MN/m2", "kN/m2", "kN/m2"],
    "ags4_scpt_rows": [["CPT01", "1", "1.00", "2.50", "30", "50"],
                       ["CPT01", "1", "2.00", "3.00", "40", "65"]],
    "ags4_scpg_car": "0.80",
    # Revision E: a synthetic three-row sounding in kPa for correct_cpt [H]; row 3 has no u2.
    "cpt_sounding": {"depth_m": [5.0, 10.0, 15.0], "qc": [1000.0, 2000.0, 3000.0],
                     "fs": [20.0, 30.0, 40.0], "u2": [200.0, 300.0, None],
                     "area_ratio": 0.8, "pressure_unit": "kPa"},
    "cpt_total_stress_pa": [90e3, 180e3, 270e3],
    "cpt_pore_pressure_pa": [50e3, 100e3, 150e3],
    # Revision G: caller cone factor and one synthetic clean-sand point.
    "cpt_nkt": 15.0,
    "cpt_clean_sand_point": {"qtn": 100.0, "ic": 1.5},
    # Revision I: a synthetic steel rod and ram for pile_drivability [H]; not a project pile or hammer.
    "drivability": {
        "pile": {"length_m": 10.0, "area_m2": 0.01, "youngs_modulus_pa": 2.0e11,
                 "density_kg_m3": 7850.0, "segments": 4},
        "free_rod": {"velocity_m_s": 1.0, "time_step_s": 2.0e-5, "duration_s": 1.0e-3},
        "hammer": {"mass_kg": 2000.0, "energy_j": 1.0e4, "cushion_stiffness_n_m": 1.0e9,
                   "time_step_s": 2.0e-5, "duration_s": 2.0e-3},
    },
    # Revision L: synthetic scour.py screen inputs; not a site or a published case.
    "scour_screen": {
        "motion": {"sediment_d50_m": 0.0002, "sediment_density_kg_m3": 2650.0,
                   "water_density_kg_m3": 1025.0, "critical_shields_parameter": 0.047,
                   "gravity_ms2": 9.81},
        "pipeline": {"pipe_od_m": 0.5, "current_velocity_ms": 0.3, "wave_orbital_velocity_ms": 0.6,
                     "sediment_d50_mm": 0.2, "burial_ratio": 0.0, "wave_period_s": 8.0,
                     "water_depth_m": 50.0, "critical_shields_parameter": 0.047},
    },
    # Revision M: synthetic HEC-18 piers; not a site or a published case.
    "hec18": {
        "uncapped": {"pile_diameter_m": 2.0, "current_velocity_ms": 1.5, "water_depth_m": 10.0,
                     "bed_condition": "clear_water"},
        "capped": {"pile_diameter_m": 1.0, "current_velocity_ms": 5.0, "water_depth_m": 10.0,
                   "bed_condition": "clear_water"},
    },
    # Revision U: synthetic normalized p-y ordinates; not a soil table or a published case.
    "tabulated_py": {
        "reference_displacement_m": 0.05, "reference_resistance_kn_m": 200.0,
        "displacement_ratios": [0.0, 1.0, 3.0, 8.0, 15.0],
        "resistance_ratios": [0.0, 0.5, 0.72, 1.0, 0.6],
        "evaluate_at_m": [0.0, 0.025, 0.1, -0.1, 0.5, 1.0, -1.0],
    },
    # Revision Y: the synthetic profile of docs/examples/slope-profile-preflight.md;
    # not a site, a measurement or a design recommendation.
    # Revision AB: synthetic spudcan reference inputs; not a site or a published case.
    "spudcan": {
        "su_kpa": 20.0, "gradient_kpa_m": 1.5, "diameter_m": 10.0,
        "sand_depth_m": 5.0, "sand_gamma_kn_m3": 10.0, "sand_phi_deg": 30.0,
    },
    # Revision AI: Hu et al. (2015) Case history 1 inputs (Table 1, Figure 2(a), text);
    # Q, the bearing area and the cone angle are not printed (engine defaults, pi D^2 / 4).
    "spudcan_hu": {
        "profile": {"diameter_m": 18.0, "area_m2": math.pi * 18.0**2 / 4.0,
                    "sand_thickness_m": 4.0, "interface_su_kpa": 30.0,
                    "clay_gradient_kpa_m": 1.0, "sand_submerged_weight_kn_m3": 8.5,
                    "clay_submerged_weight_kn_m3": 7.1, "relative_density": 0.5,
                    "critical_state_friction_deg": 31.0, "log_crushing_strength_kpa": 10.0,
                    "base_cone_angle_deg": 13.0},
        "relative_densities": [0.35, 0.5, 0.65],
        "preload_kn": 112200.0,
    },
    # Revision AJ: synthetic stiff clay crust over soft clay; not a site or a published case.
    "spudcan_layered": {
        "layers": [
            {"kind": "clay", "top_m": 0.0, "bottom_m": 3.0, "submerged_weight_kn_m3": 8.0,
             "su_kpa": 60.0},
            {"kind": "clay", "top_m": 3.0, "bottom_m": 20.0, "submerged_weight_kn_m3": 7.0,
             "su_kpa": 20.0},
        ],
        "diameter_m": 10.0, "tip_to_bearing_m": 0.0,
        "depths_m": [0.0, 1.0, 2.0, 3.0, 5.0, 10.0],
        "preloads_kn": [12000.0, 15000.0],
    },
    # Revision AC: synthetic mudmat inputs; not a site, a structure or a published case.
    "mudmat": {
        "undrained": {"width_b_m": 4.0, "length_l_m": 6.0, "embedment_depth_m": 0.0,
                      "condition": "undrained", "submerged_unit_weight_kn_m3": 6.0,
                      "vertical_load_kn": 500.0, "moment_knm": 250.0,
                      "undrained_shear_strength_kpa": 10.0, "horizontal_load_kn": 60.0},
        "drained": {"width_b_m": 4.0, "length_l_m": 6.0, "embedment_depth_m": 1.0,
                    "condition": "drained", "submerged_unit_weight_kn_m3": 8.0,
                    "vertical_load_kn": 800.0, "friction_angle_deg": 30.0},
        "sizing": {"width_candidates_m": [2.0, 3.0, 4.0], "aspect_ratio": 1.5,
                   "vertical_load_kn": 500.0, "horizontal_load_kn": 60.0,
                   "undrained_shear_strength_kpa": 10.0, "submerged_unit_weight_kn_m3": 6.0,
                   "factor_of_safety": 2.0},
    },
    # Revision AD: synthetic gravity-base inputs; the rectangle repeats revision AC.
    "gravity_base": {
        "soil": {"condition": "undrained", "submerged_unit_weight_kn_m3": 6.0,
                 "undrained_strength_kpa": 10.0},
        "factors": {"bearing": 2.0, "sliding": 1.5, "overturning": 1.5},
        "rectangle": {"base": {"width_m": 4.0, "length_m": 6.0},
                      "loads": {"vertical_kn": 500.0, "horizontal_kn": 60.0, "moment_knm": 250.0}},
        "circle": {"base": {"width_m": 6.0},
                   "loads": {"vertical_kn": 500.0, "moment_knm": 300.0}},
        "outside": {"base": {"width_m": 4.0, "length_m": 6.0},
                    "loads": {"vertical_kn": 100.0, "moment_knm": 200.0}},
        "sizing_widths_m": [4.0, 5.0, 6.0],
    },
    "slope_profile": {
        "units": "SI",
        "ground_surface_m": [[0, 10], [10, 10], [20, 0], [40, 0]],
        "bottom_elevation_m": -10,
        "water_unit_weight_kn_m3": 9.81,
        "water_table_m": [[0, -1], [40, -1]],
        "layers": [
            {"gamma_kn_m3": 18, "saturated_unit_weight_kn_m3": 20, "Su_kpa": 5,
             "su_gradient_kpa_per_m": 1.5, "reference_elevation_m": 10},
            {"top_boundary_m": [[0, -2], [40, -2]], "unit_weight_kn_m3": 20,
             "saturated_unit_weight_kn_m3": 21, "c_kpa": 2, "phi_deg": 30},
        ],
        "circles": [{"x_m": 10, "y_m": 15, "radius_m": 20}],
    },
    # Revision X: synthetic cubic coefficients and layer values; not a fit of a published
    # figure, a soil table or a site.
    "lateral_soil_response": {
        "fit": {"c1_coefficients_per_deg_power": [1.0, 0.0, 0.0, 0.0],
                "c2_coefficients_per_deg_power": [2.0, 0.1, 0.0, 0.0],
                "c3_coefficients_per_deg_power": [10.0, 0.0, 0.01, 0.001],
                "minimum_angle_deg": 20.0, "maximum_angle_deg": 40.0},
        "friction_angles_deg": [20.0, 30.0, 40.0],
        "layer": {"start_depth_m": 0.0, "end_depth_m": 10.0, "start_value_si": 1000.0,
                  "end_value_si": 3000.0},
        "inside_depths_m": [0.0, 5.0, 10.0], "extrapolated_depth_m": 12.0,
        "gamma_layer": {"start_depth_m": 0.0, "end_depth_m": 10.0, "start_value_si": 9000.0,
                        "end_value_si": 11000.0},
        "sand": {"depth_m": 2.0, "diameter_m": 1.0, "friction_angle_deg": 30.0,
                 "subgrade_modulus_n_per_m3": 1.0e7},
    },
    # Revision W: synthetic clay and sand points and caller knots; not a site or a published case.
    "lateral_soil_springs": {
        "clay": {"depth_m": 5.0, "diameter_m": 1.0, "effective_unit_weight_n_per_m3": 8000.0,
                 "undrained_strength_pa": 20000.0, "strain_at_half_strength_one": 0.01,
                 "empirical_j_one": 0.5},
        "sand": {"depth_m": 1.0, "diameter_m": 1.0, "effective_unit_weight_n_per_m3": 10000.0,
                 "c1_one": 3.0, "c2_one": 3.5, "c3_one": 60.0, "subgrade_modulus_n_per_m3": 1.0e7},
        "tributary_length_m": 2.0,
        "clay_static": {"ratios": [1.0, 8.0], "tail_displacement_m": 0.5, "tail_factor_one": 1.0},
        "clay_cyclic": {"ratios": [1.0, 3.0, 9.0, 15.0, 20.0], "tail_displacement_m": 1.0,
                        "tail_factor_one": 1.0},
        "sand_curve": {"fractions": [0.5, 1.0], "target_resistance_fraction_one": 0.9,
                       "tail_displacement_m": 0.05, "tail_factor_one": 1.0},
    },
    # Revision V: synthetic force and pressure tables; not a soil table or a published case.
    "tabulated_py_curves": {
        "force_curve": {"depth_m": 5.0, "displacement_m": [0.0, 0.01, 0.05, 0.2],
                        "force_n": [0.0, 2000.0, 6000.0, 5000.0]},
        "evaluate_at_m": [0.0, 0.01, 0.03, 0.125, 0.2],
        "diameter_m": 1.0, "tributary_length_m": 2.0,
        "line_resistance_n_per_m": 1500.0, "integration_length_m": 2.0,
        "force_to_round_n": 4001.0, "quantum_n": 500.0,
        "pressure_curves": [
            {"depth_m": 5.0, "displacement_m": [0.0, 0.05, 0.2], "pressure_pa": [0.0, 3000.0, 2500.0]},
            {"depth_m": 10.0, "displacement_m": [0.0, 0.05, 0.2], "pressure_pa": [0.0, 5000.0, 4000.0]},
        ],
        "depth_m": 6.0, "sensitivity_ratio": 0.25,
    },
    # Revision T: NAVFAC drag anchor of 10 kips; synthetic caisson, not a site or a published case.
    "anchors": {
        "drag_weight_kips": 10.0, "drag_anchor_type": "stevpris_mk3",
        "diameter_m": 5.0, "length_m": 10.0, "su_kpa": 10.0, "alpha": 0.65, "nc": 9.0,
        "wall_thickness_m": 0.04, "demand_kn": 1000.0, "required_fos": 1.5,
    },
    # Revision S: synthetic deadweight anchor; not a site or a published case.
    "gravity_anchor": {
        "mass_t": 200.0, "volume_m3": 50.0, "water_density_t_m3": 1.025, "gravity_m_s2": 9.80665,
        "line_tension_kn": 500.0, "line_angle_deg": 10.0,
        "phi_deg": 30.0, "gamma_eff_kn_m3": 9.0, "front_depth_m": 1.0, "width_m": 5.0,
        "su_kpa": 10.0, "effective_area_m2": 25.0, "bearing_factor": 5.14, "correction_factor": 1.0,
    },
    # Revision R: synthetic three-layer profile; not a site or a published case.
    "liquefaction": {
        "pga_g": 0.25, "magnitude": 7.0, "required_factor_of_safety": 1.2,
        "layers": [
            {"depth_m": 6.0, "sigma_v_kpa": 110.0, "sigma_v_eff_kpa": 70.0, "N1_60cs": 15.0},
            {"depth_m": 12.0, "sigma_v_kpa": 220.0, "sigma_v_eff_kpa": 130.0, "N1_60cs": 25.0},
            {"depth_m": 25.0, "sigma_v_kpa": 460.0, "sigma_v_eff_kpa": 250.0, "N1_60cs": 32.0},
        ],
    },
    # Revision Q: synthetic two-layer soft clay; not a site or a published case.
    "py_family": {
        "layers": [
            {"top_m": 0.0, "bottom_m": 5.0, "su_kpa": 20.0, "effective_unit_weight_kn_m3": 6.0,
             "eps50": 0.02, "j": 0.5, "source_row_ids": ["synthetic-upper"]},
            {"top_m": 5.0, "bottom_m": 15.0, "su_kpa": 40.0, "effective_unit_weight_kn_m3": 8.0,
             "eps50": 0.01, "j": 0.5, "source_row_ids": ["synthetic-lower"]},
        ],
        "depths_m": [2.0, 5.0, 10.0, 15.0], "diameter_m": 1.0,
        "displacements_m": [0.0, 0.025, 0.05, 1.0],
    },
    # Revision P: synthetic t-z and Q-z tables; not API RP 2GEO values, a site or a published case.
    "axial_curves": {
        "clay_tz": {"ultimate_kpa": 50.0, "diameter_m": 0.8,
                    "normalized_points": [[0.0, 0.0], [0.005, 0.5], [0.01, 1.0]],
                    "residual_ratio": 0.8, "residual_displacement_ratio": 0.02},
        "clay_qz": {"ultimate_kpa": 900.0, "diameter_m": 0.8,
                    "normalized_points": [[0.0, 0.0], [0.02, 0.5], [0.1, 1.0]]},
        "clay_tz_kraft": {"ultimate_kpa": 50.0, "diameter_m": 0.8, "shear_modulus_kpa": 5000.0,
                          "load_ratios": [0.0, 0.5, 1.0], "influence_radius_ratio": 10.0,
                          "curve_factor": 0.9, "residual_ratio": 0.8, "residual_slip_m": 0.01},
        "cycles": 100.0, "strength_exponent": 0.1, "stiffness_exponent": 0.2,
    },
    # Revision O: synthetic soft-clay p-y case; not a site or a published case.
    "soft_clay_py": {
        "su_kpa": 20.0, "effective_unit_weight_kn_m3": 6.0, "eps50": 0.02, "j": 0.5,
        "diameter_m": 1.0, "depth_m": 5.0,
        "displacements_m": [0.0, 0.01, 0.05, 0.15, 0.4, 0.75, 1.0],
        "cycles": 100.0, "strength_exponent": 0.1, "stiffness_exponent": 0.2,
    },
    # Revision N: synthetic legacy monopile and rock armour screens; not a site or a published case.
    "legacy_scour": {
        "monopile": {"pile_diameter_m": 5.0, "water_depth_m": 30.0, "sediment_d50_mm": 0.2,
                     "critical_shields_parameter": 0.047, "current_above_ms": 1.0,
                     "current_below_ms": 0.5},
        "rock": {"current_velocity_ms": 1.5, "rock_density_kg_m3": 2650.0,
                 "water_density_kg_m3": 1025.0, "rock_d50_m": 0.3, "gravity_ms2": 9.81,
                 "limit_pass": 1.0, "limit_fail": 0.5, "layer_count": 2},
    },
    # Revision K: the Shen et al. (2023) D = 3 m case, general scour 1.5 D and a
    # local hole 6 m wide (Table 4, Fig. 5b); phi 30 with k0 = 0 is a hand case.
    "monopile_scour": {
        "hand_phi_deg": 30.0, "scour_depth_m": 4.5, "top_width_m": 6.0,
        "general_depth_m": 2.5, "far_field_depth_m": 200.0,
        "far_field_refined_steps": [5000, 360],
    },
    # Revision J: the published pipeline_scour example (pages 29 to 31) and synthetic
    # current-only and waves-only cases on the same 0.3 m pipe.
    "pipeline_scour": {
        "diameter_m": 0.3,
        "published_example": {"current_velocity_ms": 0.43, "wave_velocity_ms": 0.86, "wave_period_s": 10.0},
        "current_only": {"current_velocity_ms": 0.5},
        "waves_only": {"current_velocity_ms": 0.0, "wave_velocity_ms": 0.75, "wave_period_s": 10.0},
        "branch_kc": 28.5,
    },
    # Revision H: synthetic drainage inputs and bands; not a published calibration.
    "cpt_drainage": {
        "rate_m_s": 0.02, "diameter_m": 0.0357, "basis": "vertical",
        # 5 m row at three coefficients, then the 10 m row and the 15 m row (no u2).
        "cases": [[0, 1e-6], [0, 1e-4], [1, 1e-2], [2, 1e-6]],
        "bands": {"drained_max": 0.3, "undrained_min": 30.0, "consolidation_basis": "vertical",
                  "citation": "synthetic report bands", "locator": "not a published calibration"},
    },
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def _refusal(call):
    try:
        call()
    except (TypeError, ValueError) as exc:
        return f"{type(exc).__name__}: {exc}"
    return "accepted"


def spudcan_case(i):
    """Revision AB: spudcan clay and sand reference pressures by hand; F52."""
    from digitalmodel.geotechnical import spudcan as sc

    s = i["spudcan"]
    phi = math.radians(s["sand_phi_deg"])
    nq = math.exp(math.pi * math.tan(phi)) * math.tan(math.pi / 4 + phi / 2) ** 2
    ngamma = 1.5 * (nq - 1.0) * math.tan(phi)
    refusals = {
        "clay su 10**400": _refusal(lambda: sc.clay_resistance_kpa(10**400, 0.0, 10.0)),
        "clay diameter 10**400": _refusal(lambda: sc.clay_resistance_kpa(20.0, 0.0, 10**400)),
        "sand unit weight 10**400": _refusal(
            lambda: sc.sand_resistance_kpa(10.0, 5.0, 10**400, 30.0)),
        "clay su True": _refusal(lambda: sc.clay_resistance_kpa(True, 0.0, 10.0)),
        "sand depth 11 m on D 10 m": _refusal(lambda: sc.sand_resistance_kpa(10.0, 11.0, 10.0, 30.0)),
    }
    return {
        "inputs": s,
        "clay_kpa": sc.clay_resistance_kpa(s["su_kpa"], s["gradient_kpa_m"], s["diameter_m"]),
        "uniform_clay_kpa": sc.clay_resistance_kpa(s["su_kpa"], 0.0, s["diameter_m"]),
        "sand_nq": nq, "sand_ngamma": ngamma,
        "sand_kpa": sc.sand_resistance_kpa(s["diameter_m"], s["sand_depth_m"],
                                           s["sand_gamma_kn_m3"], s["sand_phi_deg"]),
        "refusals": refusals,
    }


def spudcan_hu_case(i):
    """Revision AI: Hu (2015) peak, clay branch and punch-through screen; F54."""
    from digitalmodel.geotechnical import spudcan as sc

    h = i["spudcan_hu"]
    cases = []
    for density in h["relative_densities"]:
        profile = sc.SandOverClay(**{**h["profile"], "relative_density": density})
        cases.append({
            "relative_density": density,
            "peak_kpa": sc.hu_peak_resistance_kpa(profile),
            "interface_kpa": sc.hu_clay_resistance_kpa(profile, profile.sand_thickness_m),
            "screen": vars(sc.punch_through_screen(profile, h["preload_kn"])),
        })
    return {
        "inputs": h,
        "cases": cases,
        "published": {"peak_range_mn": [108.9, 113.9], "preload_mn": 112.2,
                      "punch_through_distance_m_at_id_050": 6.55},
    }


def spudcan_layered_case(i):
    """Revision AJ: layered envelope, stiff clay over soft clay, by hand."""
    from dataclasses import asdict

    from digitalmodel.geotechnical import spudcan as sc

    h = i["spudcan_layered"]
    profile = sc.LayeredProfile(tuple(sc.SoilLayer(**layer) for layer in h["layers"]))
    spudcan = sc.Spudcan(h["diameter_m"], h["tip_to_bearing_m"])
    curve = sc.penetration_curve(profile, spudcan, list(h["depths_m"]))
    preloads = {}
    for load in h["preloads_kn"]:
        loaded = sc.penetration_curve(profile, spudcan, list(h["depths_m"]), preload_kn=load)
        preloads[f"{load:.0f}"] = {
            "punch_through_flag": loaded.punch_through_flag,
            "preload_support_depth_m": loaded.preload_support_depth_m,
        }
    return {
        "inputs": h,
        "points": [asdict(p) for p in curve.points],
        "events": [asdict(e) for e in curve.events],
        "preloads": preloads,
    }


def mudmat_case(i):
    """Revision AC: mudmat bearing (undrained and drained) and the sizing grid by hand."""
    from dataclasses import asdict

    from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
    from digitalmodel.geotechnical.mudmat_sizing import size_mudmat

    m = i["mudmat"]
    und = vars(mudmat_bearing_capacity(**m["undrained"]))
    dr = vars(mudmat_bearing_capacity(**m["drained"]))
    sizing = size_mudmat(**m["sizing"])
    base = m["undrained"]
    refusals = {
        "width 10**400": _refusal(lambda: mudmat_bearing_capacity(
            **{**base, "width_b_m": 10**400, "length_l_m": 10**401})),
        "moment beyond the base (e = 2 m on B 4 m)": _refusal(lambda: mudmat_bearing_capacity(
            **{**base, "moment_knm": 1000.0})),
        "B > L": _refusal(lambda: mudmat_bearing_capacity(
            **{**base, "width_b_m": 7.0})),
        "su True": _refusal(lambda: mudmat_bearing_capacity(
            **{**base, "undrained_shear_strength_kpa": True})),
        "sizing widths not increasing": _refusal(lambda: size_mudmat(
            **{**m["sizing"], "width_candidates_m": [3.0, 2.0]})),
        "sizing aspect ratio 0.5": _refusal(lambda: size_mudmat(
            **{**m["sizing"], "aspect_ratio": 0.5})),
    }
    return {
        "inputs": m,
        "undrained": und,
        "drained": dr,
        "sizing": {
            "evaluations": [asdict(row) for row in sizing.evaluations],
            "status": sizing.status,
            "selected_width_m": None if sizing.selected is None else sizing.selected.width_b_m,
        },
        "refusals": refusals,
    }


def _gravity_row(result):
    """Result fields with the base flattened; an infinite ratio is stored as None."""
    row = {k: v for k, v in vars(result).items() if k not in ("base", "notes")}
    row = {k: None if isinstance(v, float) and math.isinf(v) else v for k, v in row.items()}
    return {**row, "width_m": result.base.width_m, "length_m": result.base.length_m,
            "notes": list(result.notes), "passes": result.passes}


def gravity_base_case(i):
    """Revision AD: check_gravity_base, circular_effective_area and size_gravity_base."""
    from digitalmodel.geotechnical import gravity_base as gb

    g = i["gravity_base"]
    soil, factors = gb.BaseSoil(**g["soil"]), gb.SafetyFactors(**g["factors"])

    def check(name):
        case = g[name]
        return _gravity_row(gb.check_gravity_base(
            gb.GravityBase(**case["base"]), gb.BaseLoads(**case["loads"]), soil, factors))

    rect = g["rectangle"]
    selected, rows = gb.size_gravity_base(
        gb.GravityBase(**rect["base"]), g["sizing_widths_m"], gb.BaseLoads(**rect["loads"]),
        soil, factors)
    return {
        "inputs": g,
        "rectangle": check("rectangle"),
        "circle": check("circle"),
        "outside": check("outside"),
        "sizing": {
            "rows": [_gravity_row(row) for row in rows],
            "selected_width_m": None if selected is None else selected.base.width_m,
            "embedment_refusal": _refusal(lambda: gb.size_gravity_base(
                gb.GravityBase(4.0, 6.0, embedment_m=3.0), [2.0, 4.0],
                gb.BaseLoads(**rect["loads"]), soil, factors)),
        },
    }


def _with_layers(result):
    """Result fields as a dict, with the LayerFriction records as dicts (F5)."""
    return {**vars(result), "layers": [vars(layer) for layer in result.layers]}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.geotechnical import pile_capacity as pc

    i = INPUTS
    s = i["single"]
    single = pc.alpha_method_capacity(s["D"], s["L"], s["Su"], s["sigma_v"], tip_condition="closed")
    layers = [tuple(x) for x in i["layers"]]
    multi = pc.alpha_method_capacity_multilayer(s["D"], layers, tip_condition="closed")
    walled = pc.alpha_method_capacity(s["D"], s["L"], s["Su"], s["sigma_v"], wall_thickness_m=i["wall_m"])
    per_layer = []
    for t, su, sv in layers:
        r = pc.alpha_method_capacity(s["D"], t, su, sv, tip_condition="closed")
        per_layer.append({"thickness_m": t, "su_kpa": su, "sigma_v_kpa": sv, "alpha": r.alpha,
                          "unit_friction_kpa": r.unit_skin_friction_kpa, "shaft_kn": r.skin_friction_kn})
    sweep = []
    for psi in i["psi_sweep"]:
        r = pc.alpha_method_capacity(s["D"], s["L"], psi * i["sweep_sigma_v"], i["sweep_sigma_v"],
                                     tip_condition="closed")
        sweep.append({"psi": psi, "alpha": r.alpha, "unit_friction_kpa": r.unit_skin_friction_kpa,
                      "shaft_kn": r.skin_friction_kn, "total_kn": r.total_capacity_kn})
    from digitalmodel.geotechnical import piles

    mixed = piles.axial_capacity(s["D"], 30.0, i["mixed"], wall_thickness_m=i["wall_m"])
    mixed_closed = piles.axial_capacity(s["D"], 30.0, i["mixed"], tip_condition="closed")
    mixed_layers = []
    for layer in i["mixed"]:
        if layer["type"] == "clay":
            r = piles.skin_friction_clay(layer["su_kpa"], layer["sigma_v_kpa"])
            f, coeff, limited = r.unit_friction_kpa, r.alpha, False
        else:
            par = piles.sand_design_parameters(layer["relative_density"])
            r = piles.skin_friction_sand(layer["sigma_v_kpa"], par)
            f, coeff, limited = r.unit_friction_kpa, r.beta, r.limited
        mixed_layers.append({"type": layer["type"], "thickness_m": layer["thickness_m"],
                             "sigma_v_kpa": layer["sigma_v_kpa"], "coefficient": coeff,
                             "unit_friction_kpa": f, "limited": limited,
                             "shaft_kn": f * math.pi * s["D"] * layer["thickness_m"]})
    dense = piles.sand_design_parameters("dense")
    sand_sweep = []
    for sv in i["sand_sweep_sigma_v"]:
        fr = piles.skin_friction_sand(sv, dense)
        q = piles.end_bearing_sand(sv, dense)
        sand_sweep.append({"sigma_v_kpa": sv, "unit_friction_kpa": fr.unit_friction_kpa,
                           "friction_limited": fr.limited, "unit_bearing_kpa": q.unit_bearing_kpa,
                           "bearing_limited": q.limited})
    from digitalmodel.geotechnical import pile_resistance as pr

    lateral = pr.sand_lateral_resistance(pr.SandPoint(**i["sand_point"]))
    cp = i["capped"]
    capped = [pr.capped_sand_friction(sv, cp["delta_deg"], cp["k"], cp["limit_kpa"])
              for sv in cp["sigma_v_kpa"]]
    curve = pr.FrictionCurve(tuple(tuple(k) for k in i["curve_kpa"]))
    nodes = tuple(pr.ResistanceNode(z, f) for z, f in i["rigid_nodes"])
    rigid = pr.rigid_pile_response(nodes, **i["rigid_depths_m"])
    axial = pr.axial_components(pr.PileSection(**i["section"]), pr.AxialInputs(**i["axial"]))
    resistance = {
        "sand_lateral": vars(lateral), "capped_friction_kpa": capped,
        "curve_friction_kpa": pr.cohesive_friction_from_curve(i["curve_strength_kpa"], curve),
        "rigid": {k: list(v) if isinstance(v, tuple) else v for k, v in vars(rigid).items()},
        "axial": vars(axial),
        "f11_huge_integer": _refusal(lambda: pr.ResistanceNode(1.0, 10**400)),
        "f12_plain_tuples": _refusal(lambda: pr.rigid_pile_response(
            ((0.0, 1.0), (1.0, 1.0)), top_depth_m=0.0, load_depth_m=-1.0, pivot_depth_m=1.0)),
        "f13_overflow": _refusal(lambda: pr.sand_lateral_resistance(
            pr.SandPoint(1e308, 1.0, 1e308, 1.0, 1.0, 1.0))),
    }
    readers = cpt_readers(i)
    return {
        "inputs": i,
        "cpt_readers": readers,
        "cpt_correct": cpt_correct(i),
        "cpt_normalise": cpt_normalise(i),
        "cpt_strength": cpt_strength(i),
        "cpt_drainage": cpt_drainage(i),
        "drivability": drivability(i),
        "pipeline_scour": pipeline_scour(i),
        "monopile_scour": monopile_scour(i),
        "scour_screen": scour_screen(i),
        "hec18": hec18(i),
        "legacy_scour": legacy_scour(i),
        "soft_clay_py": soft_clay_py(i),
        "axial_curves": axial_curves(i),
        "py_family": py_family(i),
        "liquefaction": liquefaction_case(i),
        "gravity_anchor": gravity_anchor_case(i),
        "anchors": anchors_case(i),
        "tabulated_py": tabulated_py_case(i),
        "tabulated_py_curves": tabulated_py_curves_case(i),
        "lateral_soil_springs": lateral_soil_springs_case(i),
        "lateral_soil_response": lateral_soil_response_case(i),
        "slope_profile": slope_profile_case(i),
        "spudcan": spudcan_case(i),
        "mudmat": mudmat_case(i),
        "gravity_base": gravity_base_case(i),
        "spudcan_hu": spudcan_hu_case(i),
        "spudcan_layered": spudcan_layered_case(i),
        "pile_resistance": resistance,
        "piles": {
            "mixed": vars(mixed), "mixed_closed": vars(mixed_closed), "per_layer": mixed_layers,
            "dense_parameters": vars(dense),
            "f7_negative_diameter": _refusal(lambda: piles.tip_resistance(
                100.0, -1.0, 50.0, tip_condition="closed")),
            "f7_negative_bearing": _refusal(lambda: piles.tip_resistance(
                -100.0, 1.0, 50.0, wall_thickness_m=0.02)),
            "f7_nan_shaft": _refusal(lambda: piles.tip_resistance(
                100.0, 1.0, float("nan"), wall_thickness_m=0.02)),
            "f8_clay_without_su": _refusal(lambda: piles.axial_capacity(
                1.0, 20.0, [{"type": "clay", "thickness_m": 10.0, "su_kpa": 50.0,
                             "sigma_v_kpa": 100.0},
                            {"type": "clay", "thickness_m": 10.0, "sigma_v_kpa": 100.0}],
                tip_condition="closed")),
            "f8_sand_without_parameters": _refusal(lambda: piles.axial_capacity(
                1.0, 10.0, [{"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 100.0}],
                tip_condition="closed")),
            "f8_empty_sand_parameters": _refusal(lambda: piles.axial_capacity(
                1.0, 10.0, [{"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 100.0,
                             "sand_parameters": {}}], tip_condition="closed")),
        },
        "sand_sweep": sand_sweep,
        "worked": {
            "single": _with_layers(single), "multilayer": _with_layers(multi), "walled": _with_layers(walled),
            "per_layer": per_layer,
            "f1_negative_diameter": _refusal(lambda: pc.alpha_method_capacity(
                -1.0, 20.0, 50.0, 100.0, tip_condition="closed")),
            "f2_negative_layer": _refusal(lambda: pc.alpha_method_capacity_multilayer(
                1.0, [(20.0, 50.0, 100.0), (-10.0, 80.0, 200.0)], tip_condition="closed")),
            "f3_long_tuple": _refusal(lambda: pc.alpha_method_capacity_multilayer(
                1.0, [(20.0, 50.0, 100.0), (10.0, 80.0, 200.0, 1.0)], tip_condition="closed")),
            "f3_dict_layer": _refusal(lambda: pc.alpha_method_capacity_multilayer(
                1.0, [{10.0: None, 50.0: None, 100.0: None}], tip_condition="closed")),
        },
        "psi_sweep": sweep,
    }


def _sounding(cpt):
    return {"depth_m": list(cpt.depth_m), "qc_pa": list(cpt.qc_pa), "fs_pa": list(cpt.fs_pa),
            "u2_pa": list(cpt.u2_pa), "area_ratio": cpt.area_ratio}


def _ags4_tables(i, res=None):
    """SCPG and SCPT tables laid out as python-ags4 returns them (HEADING column)."""
    import pandas as pd

    def frame(headings, units, rows):
        records = [["UNIT", *units]] + [["DATA", *r] for r in rows]
        return pd.DataFrame(records, columns=["HEADING", *headings])

    rows = [list(r) for r in i["ags4_scpt_rows"]]
    if res is not None:
        rows[0][3] = res
    return {
        "SCPG": frame(["LOCA_ID", "SCPG_TESN", "SCPG_CAR"], ["", "", ""],
                      [["CPT01", "1", i["ags4_scpg_car"]]]),
        "SCPT": frame(["LOCA_ID", "SCPG_TESN", "SCPT_DPTH", "SCPT_RES", "SCPT_FRES", "SCPT_PWP2"],
                      i["ags4_scpt_unit"], rows),
    }


def cpt_readers(i):
    """Revision D: both CPT readers on the synthetic soundings, and the refusals."""
    from digitalmodel.geotechnical import ags4_cpt, gef_cpt

    cols, units = i["gef_columns"], i["gef_units"]
    gef = gef_cpt.cpt_from_gef_columns(cols, units=units, voids=i["gef_voids"],
                                       area_ratio=i["gef_area_ratio"])
    two = {k: v[:2] for k, v in cols.items()}
    ags = ags4_cpt.cpt_from_ags4_tables(_ags4_tables(i), loca_id="CPT01")
    return {
        "gef": {**_sounding(gef.cpt), "area_ratio_source": gef.area_ratio_source,
                "dropped_void_rows": list(gef.dropped_void_rows)},
        "ags4": _sounding(ags),
        "f16_boolean_cell": _refusal(lambda: gef_cpt.cpt_from_gef_columns(
            {**two, "coneResistance": [True, 3.0]}, units=units, area_ratio=0.8)),
        "f16_text_cell": _refusal(lambda: gef_cpt.cpt_from_gef_columns(
            {**two, "coneResistance": ["1.5", 3.0]}, units=units, area_ratio=0.8)),
        "f17_boolean_ratio": _refusal(lambda: gef_cpt.cpt_from_gef_columns(
            two, units=units, area_ratio=True)),
        "f18_gef_huge_integer": _refusal(lambda: gef_cpt.cpt_from_gef_columns(
            {**two, "coneResistance": [10**400, 3.0]}, units=units, area_ratio=0.8)),
        "f18_ags4_huge_integer": _refusal(lambda: ags4_cpt.cpt_from_ags4_tables(
            _ags4_tables(i, res=10**400), loca_id="CPT01")),
    }


def cpt_correct(i):
    """Revision E: correct_cpt on the synthetic sounding, and the F20 refusal."""
    from digitalmodel.geotechnical import cpt

    sd = i["cpt_sounding"]
    data = cpt.CPTData(sd["depth_m"], sd["qc"], sd["fs"], area_ratio=sd["area_ratio"],
                       pressure_unit=sd["pressure_unit"], u2=sd["u2"])
    rows = cpt.correct_cpt(data, total_stress_pa=i["cpt_total_stress_pa"],
                           equilibrium_pore_pressure_pa=i["cpt_pore_pressure_pa"])
    return {
        "rows": [vars(r) for r in rows],
        "f20_infinite_u2": _refusal(lambda: cpt.CPTData(
            [1.0], [1.0], [0.01], area_ratio=0.8, pressure_unit="MPa", u2=[math.inf])),
    }


def drivability(i):
    """Revision I: discretisation, free-rod translation and the impact ledger."""
    from digitalmodel.geotechnical import pile_drivability as pd

    d = i["drivability"]
    p, fr, h = d["pile"], d["free_rod"], d["hammer"]
    pile = pd.uniform_pile(p["length_m"], p["area_m2"], p["youngs_modulus_pa"],
                           p["density_kg_m3"], p["segments"])
    nodes = len(pile.masses_kg)
    free = pd.simulate(pile, time_step_s=fr["time_step_s"], duration_s=fr["duration_s"],
                       initial_velocity_m_s=[fr["velocity_m_s"]] * nodes)
    hammer = pd.Hammer(h["mass_kg"], h["energy_j"], h["cushion_stiffness_n_m"])
    blow = pd.simulate(pile, time_step_s=h["time_step_s"], duration_s=h["duration_s"], hammer=hammer)
    end_momentum = math.fsum([h["mass_kg"] * blow.hammer_velocity_m_s[-1]] + [
        m * v for m, v in zip(pile.masses_kg, blow.velocity_m_s[-1])])
    refusals = {
        "pile length True (F23)": _refusal(lambda: pd.uniform_pile(
            True, p["area_m2"], p["youngs_modulus_pa"], p["density_kg_m3"], p["segments"])),
        "hammer mass True (F23)": _refusal(lambda: pd.Hammer(True, h["energy_j"], h["cushion_stiffness_n_m"])),
        "pile length 10**400 (F24)": _refusal(lambda: pd.uniform_pile(
            10**400, p["area_m2"], p["youngs_modulus_pa"], p["density_kg_m3"], p["segments"])),
        "pile length '10' (F24)": _refusal(lambda: pd.uniform_pile(
            "10", p["area_m2"], p["youngs_modulus_pa"], p["density_kg_m3"], p["segments"])),
    }
    return {
        "inputs": d,
        "pile": {"masses_kg": list(pile.masses_kg), "stiffnesses_n_m": list(pile.stiffnesses_n_m),
                 "recommended_time_step_s": pile.recommended_time_step_s,
                 "settling_window_s": pile.settling_window_s},
        "free_rod": {"final_displacement_m": list(free.displacement_m[-1]),
                     "max_abs_stress_pa": max(abs(x) for row in free.stress_pa for x in row),
                     "kinetic_j": free.energy[-1].kinetic_j,
                     "max_abs_residual_j": max(abs(e.residual_j) for e in free.energy)},
        "impact": {"ram_velocity_m_s": blow.hammer_velocity_m_s[0],
                   "initial_energy_j": blow.initial_energy_j,
                   "momentum_end_kg_m_s": end_momentum,
                   "max_abs_residual_j": max(abs(e.residual_j) for e in blow.energy),
                   "peak_cushion_force_n": max(blow.cushion_force_n),
                   "max_compressive_stress_pa": list(blow.max_compressive_stress_pa),
                   "settled": blow.settled, "permanent_set_m": blow.permanent_set_m},
        "refusals": refusals,
    }


def pipeline_scour(i):
    """Revision J: the published example, current alone, waves alone and the branch edges."""
    from digitalmodel.geotechnical import pipeline_scour as ps

    d = i["pipeline_scour"]
    dia = d["diameter_m"]

    def case(kwargs):
        return vars(ps.pipeline_equilibrium_scour(pipe_diameter_m=dia, **kwargs))

    kc = d["branch_kc"]
    return {
        "inputs": d,
        "published_example": case(d["published_example"]),
        "current_only": case(d["current_only"]),
        "waves_only": case(d["waves_only"]),
        "branch_edges": {
            "m_0.4_lower": ps.wave_factor(kc, 0.4),
            "m_0.4_upper": ps.wave_factor(kc, 0.4 + 4 * math.ulp(0.4)),
            "m_0.7": ps.wave_factor(kc, 0.7),
            "m_0.7_above": ps.wave_factor(kc, 0.7 + 4 * math.ulp(0.7)),
        },
        "refusals": {
            "waves without a period": _refusal(lambda: ps.pipeline_equilibrium_scour(
                pipe_diameter_m=dia, current_velocity_ms=0.1, wave_velocity_ms=0.5)),
            "current ratio 1.1": _refusal(lambda: ps.wave_factor(kc, 1.1)),
            "diameter True": _refusal(lambda: ps.pipeline_equilibrium_scour(
                pipe_diameter_m=True, current_velocity_ms=0.5)),
        },
    }


def monopile_scour(i):
    """Revision K: Reese coefficients, general-scour equivalent depths and post-scour stress."""
    import dataclasses

    from digitalmodel.geotechnical import monopile_scour_lateral as msl
    from digitalmodel.geotechnical.scour import post_scour_vertical_stress_kpa

    d = i["monopile_scour"]
    base = msl.SHEN_D3
    scoured = dataclasses.replace(base, scour_depth_m=d["scour_depth_m"])
    eq, eq0 = dict(msl.equivalent_depths(scoured)), dict(msl.equivalent_depths(base))
    local = {"effective_unit_weight_kn_m3": base.effective_unit_weight_kn_m3,
             "scour_depth_m": d["scour_depth_m"], "pile_diameter_m": base.diameter_m,
             "top_width_m": d["top_width_m"]}
    n_r, n_a = d["far_field_refined_steps"]
    far = d["far_field_depth_m"]
    return {
        "inputs": d,
        "reese_k0_zero_phi30": list(msl.reese_sand_coefficients(d["hand_phi_deg"], 0.0)),
        "reese_shen": list(msl.reese_sand_coefficients(base.friction_angle_deg, base.k0)),
        "general_scour": {
            "soil_top_m": scoured.soil_top_m,
            "equivalent_depth_at_10m": eq[10.0],
            "unscoured_equivalent_depth_at_10m": eq0[10.0],
            "soil_nodes": len(eq), "unscoured_soil_nodes": len(eq0),
        },
        "post_scour_stress": {
            "general_2.5m_kpa": post_scour_vertical_stress_kpa(
                depth_below_scour_base_m=d["general_depth_m"],
                **{**local, "top_width_m": None}),
            "local_at_base_kpa": post_scour_vertical_stress_kpa(depth_below_scour_base_m=0.0, **local),
            "far_field_default_kpa": post_scour_vertical_stress_kpa(depth_below_scour_base_m=far, **local),
            "far_field_refined_kpa": post_scour_vertical_stress_kpa(
                depth_below_scour_base_m=far, radial_steps=n_r, angular_steps=n_a, **local),
        },
        "refusals": {
            "friction angle True (F26)": _refusal(lambda: msl.reese_sand_coefficients(True, 0.4)),
            "friction angle '39' (F26)": _refusal(lambda: msl.reese_sand_coefficients("39", 0.4)),
            "friction angle 90": _refusal(lambda: msl.reese_sand_coefficients(90.0, 0.4)),
            "scoured base case": _refusal(lambda: msl.head_stiffness_vs_scour(
                scoured, [0.0, 1.0], head_force_kn=1000.0)),
        },
    }


def scour_screen(i):
    """Revision L: critical_sediment_motion and pipeline_scour_depth by hand; F27 refusals."""
    from digitalmodel.geotechnical import scour

    d = i["scour_screen"]
    pipe = d["pipeline"]
    return {
        "inputs": d,
        "motion": vars(scour.critical_sediment_motion(**d["motion"])),
        "pipeline": vars(scour.pipeline_scour_depth(**pipe)),
        "no_flow": vars(scour.pipeline_scour_depth(
            pipe["pipe_od_m"], 0.0, 0.0, pipe["sediment_d50_mm"])),
        "refusals": {
            "pipe diameter True (F27)": _refusal(lambda: scour.pipeline_scour_depth(**{**pipe, "pipe_od_m": True})),
            "burial ratio True (F27)": _refusal(lambda: scour.pipeline_scour_depth(**{**pipe, "burial_ratio": True})),
            "grain size True (F27)": _refusal(lambda: scour.critical_sediment_motion(
                **{**d["motion"], "sediment_d50_m": True})),
            "grain size '0.2' (F27)": _refusal(lambda: scour.pipeline_scour_depth(
                **{**pipe, "sediment_d50_mm": "0.2"})),
            "sediment lighter than water": _refusal(lambda: scour.critical_sediment_motion(
                **{**d["motion"], "sediment_density_kg_m3": 1000.0})),
        },
    }


def hec18(i):
    """Revision M: monopile_scour_depth_hec18 by hand; F28 refusals."""
    from digitalmodel.geotechnical import scour

    d = i["hec18"]
    base = d["uncapped"]

    def run(case):
        r = vars(scour.monopile_scour_depth_hec18(**case))
        r.pop("citations")
        return r

    return {
        "inputs": d,
        "uncapped": run(base),
        "capped": run(d["capped"]),
        "no_flow": run({**base, "current_velocity_ms": 0.0}),
        "wide_pier": _refusal(lambda: scour.monopile_scour_depth_hec18(**{**base, "water_depth_m": 1.5})),
        "refusals": {
            "pile diameter 10**400 (F28)": _refusal(lambda: scour.monopile_scour_depth_hec18(
                **{**base, "pile_diameter_m": 10**400})),
            "pile diameter True (F28)": _refusal(lambda: scour.monopile_scour_depth_hec18(
                **{**base, "pile_diameter_m": True})),
            "water depth '10' (F28)": _refusal(lambda: scour.monopile_scour_depth_hec18(
                **{**base, "water_depth_m": "10"})),
            "grain size 10**400 (F28)": _refusal(lambda: scour.critical_current_velocity(
                sediment_d50_mm=10**400, water_depth_m=10.0, critical_shields_parameter=0.047)),
            "medium dunes without K3": _refusal(lambda: scour.monopile_scour_depth_hec18(
                **{**base, "bed_condition": "medium_dunes"})),
        },
    }


def legacy_scour(i):
    """Revision N: legacy monopile_scour_depth and rock_armour_thickness by hand; F29."""
    from digitalmodel.geotechnical import scour

    d = i["legacy_scour"]
    m, a = d["monopile"], d["rock"]
    pile = {k: m[k] for k in ("pile_diameter_m", "water_depth_m", "sediment_d50_mm",
                               "critical_shields_parameter")}
    rock = {k: a[k] for k in ("rock_density_kg_m3", "water_density_kg_m3", "rock_d50_m")}

    def armour(**kw):
        return vars(scour.rock_armour_thickness(a["current_velocity_ms"], **rock, **kw))

    full = {"gravity_ms2": a["gravity_ms2"], "layer_count": a["layer_count"]}
    return {
        "inputs": d,
        "monopile": {
            "above": vars(scour.monopile_scour_depth(current_velocity_ms=m["current_above_ms"], **pile)),
            "below": vars(scour.monopile_scour_depth(current_velocity_ms=m["current_below_ms"], **pile)),
            "no_flow": vars(scour.monopile_scour_depth(m["pile_diameter_m"], 0.0, m["water_depth_m"])),
        },
        "rock": {
            "pass": armour(stability_limit=a["limit_pass"], **full),
            "fail": armour(stability_limit=a["limit_fail"], **full),
            "missing": armour(),
        },
        "refusals": {
            "layer count 2.5": _refusal(lambda: armour(layer_count=2.5)),
            "layer count True": _refusal(lambda: armour(layer_count=True)),
            "rock density at the water density": _refusal(lambda: scour.rock_armour_thickness(
                a["current_velocity_ms"], 1025.0, 1025.0, a["rock_d50_m"])),
            "stability limit NaN": _refusal(lambda: armour(stability_limit=float("nan"), **full)),
            "pile diameter -5 m": _refusal(lambda: scour.monopile_scour_depth(
                -5.0, 1.0, m["water_depth_m"])),
        },
    }


def gravity_anchor_case(i):
    """Revision S: gravity_anchor_sliding by hand on a synthetic deadweight anchor; F37."""
    import numpy as np

    from digitalmodel.geotechnical import gravity_anchor_sliding as ga

    s = i["gravity_anchor"]
    w = ga.submerged_weight(s["mass_t"], s["volume_m3"], s["water_density_t_m3"], s["gravity_m_s2"])
    h, v = ga.line_load_components(s["line_tension_kn"], s["line_angle_deg"])
    kp = ga.passive_earth_coefficient(s["phi_deg"])
    krd = ga.drained_reaction_factor(s["phi_deg"])
    hf = ga.base_friction_resistance(w, v, s["phi_deg"])
    hs = ga.drained_front_resistance(krd, s["gamma_eff_kn_m3"], s["front_depth_m"], s["width_m"])
    hu = ga.undrained_sliding_resistance(s["su_kpa"], s["effective_area_m2"])
    qu = ga.undrained_bearing_capacity(s["su_kpa"], s["bearing_factor"], s["correction_factor"],
                                       s["effective_area_m2"])
    refusals = {
        "phi_deg True": _refusal(lambda: ga.passive_earth_coefficient(True)),
        "undrained_shear_strength True": _refusal(lambda: ga.undrained_sliding_resistance(True, 25.0)),
        "submerged_weight_on_base numpy True": _refusal(lambda: ga.base_friction_resistance(np.bool_(True), 0.0, 30.0)),
        "undrained_shear_strength 10**400": _refusal(lambda: ga.undrained_sliding_resistance(10**400, 25.0)),
        "mass NaN": _refusal(lambda: ga.submerged_weight(float("nan"), 50.0, 1.025)),
        "tension NaN": _refusal(lambda: ga.line_load_components(float("nan"), 10.0)),
        "load NaN": _refusal(lambda: ga.factor_of_safety(250.0, float("nan"))),
        "load -1": _refusal(lambda: ga.factor_of_safety(250.0, -1.0)),
    }
    return {
        "inputs": s, "submerged_weight_kn": w, "horizontal_kn": h, "uplift_kn": v,
        "passive_coefficient": kp, "reaction_factor": krd, "base_friction_kn": hf,
        "front_resistance_kn": hs, "drained_factor_of_safety": ga.factor_of_safety(hf + hs, h),
        "undrained_sliding_kn": hu, "undrained_factor_of_safety": ga.factor_of_safety(hu, h),
        "undrained_bearing_kn": qu, "refusals": refusals,
    }


def anchors_case(i):
    """Revision T: anchors by hand (NAVFAC drag power law, synthetic caisson); F38."""
    import numpy as np

    from digitalmodel.geotechnical import anchors as an

    s = i["anchors"]
    weight_kn = s["drag_weight_kips"] * an.KN_PER_KIP
    drag = {soil: vars(an.drag_anchor_capacity(weight_kn, soil, s["drag_anchor_type"]))
            for soil in ("soft_clay", "stiff_clay")}
    suction = an.suction_anchor_capacity(s["diameter_m"], s["length_m"], s["su_kpa"], s["alpha"],
                                         s["nc"], s["wall_thickness_m"])
    fos = an.check_anchor_fos(suction.total_capacity_kn, s["demand_kn"], s["required_fos"])
    refusals = {
        "drag anchor weight True": _refusal(lambda: an.drag_anchor_capacity(True, "soft_clay", "boss")),
        "drag anchor weight numpy True": _refusal(
            lambda: an.drag_anchor_capacity(np.bool_(True), "soft_clay", "boss")),
        "drag anchor weight 10**400": _refusal(lambda: an.drag_anchor_capacity(10**400, "soft_clay", "boss")),
        "drag soil type ['soft_clay']": _refusal(lambda: an.drag_anchor_capacity(10.0, ["soft_clay"], "boss")),
        "caisson su numpy True": _refusal(lambda: an.suction_anchor_capacity(5.0, 10.0, np.bool_(True))),
        "caisson diameter 10**400": _refusal(lambda: an.suction_anchor_capacity(10**400, 10.0, 10.0)),
        "caisson diameter 1e200": _refusal(lambda: an.suction_anchor_capacity(1e200, 10.0, 10.0)),
        "fos capacity True": _refusal(lambda: an.check_anchor_fos(True, 1.0, 1.0)),
        "fos demand 10**400": _refusal(lambda: an.check_anchor_fos(1.0, 10**400, 1.0)),
        "fos 1e308 / 1e-300": _refusal(lambda: an.check_anchor_fos(1e308, 1e-300, 1.0)),
    }
    return {"inputs": s, "drag": drag, "suction": vars(suction), "fos": vars(fos),
            "refusals": refusals}


def tabulated_py_case(i):
    """Revision U: tabulated_py by hand on synthetic ratios; F39 and F40."""
    from digitalmodel.geotechnical import tabulated_py as tp

    s = i["tabulated_py"]

    def inputs(**kw):
        a = {k: s[k] for k in ("reference_displacement_m", "reference_resistance_kn_m",
                               "displacement_ratios", "resistance_ratios")}
        a.update(kw)
        return tp.TabulatedPYInputs(**a)

    curve = tp.tabulated_py_curve(inputs())
    refusals = {
        "displacement_ratios 5.0": _refusal(lambda: inputs(displacement_ratios=5.0)),
        "resistance_ratios None": _refusal(lambda: inputs(resistance_ratios=None)),
        "reference_displacement_m True": _refusal(lambda: inputs(reference_displacement_m=True)),
        "reference_resistance_kn_m 10**400": _refusal(lambda: inputs(reference_resistance_kn_m=10**400)),
        "resistance 1e-10 x 1e-320 (underflow)": _refusal(lambda: inputs(
            reference_resistance_kn_m=1e-10, resistance_ratios=[0.0, 1e-320, 1e-320, 1e-320, 1e-320])),
        "displacement 1e-10 x 1e-320 (underflow)": _refusal(lambda: inputs(
            reference_displacement_m=1e-10, displacement_ratios=[0.0, 1e-320, 2e-320, 3e-320, 4e-320])),
        "resistance 1e200 x 1e200 (overflow)": _refusal(lambda: inputs(
            reference_resistance_kn_m=1e200, resistance_ratios=[0.0, 1e200, 1e200, 1e200, 1e200])),
        "resistance_ratios not from the origin": _refusal(lambda: inputs(
            resistance_ratios=[0.1, 0.5, 0.72, 1.0, 0.6])),
    }
    return {
        "inputs": s,
        "displacements_m": list(curve.displacements_m),
        "resistances_kn_m": list(curve.resistances),
        "evaluations": [{"displacement_m": y, "resistance_kn_m": curve.resistance_at(y)}
                        for y in s["evaluate_at_m"]],
        "refusals": refusals,
    }


def tabulated_py_curves_case(i):
    """Revision V: tabulated_py_curves by hand on synthetic tables; F41 and F42."""
    from digitalmodel.geotechnical import tabulated_py_curves as tc

    s = i["tabulated_py_curves"]
    f = s["force_curve"]
    force = tc.ForceCurve(f["depth_m"], f["displacement_m"], f["force_n"])
    geometry = tc.SpringGeometry(s["diameter_m"], s["tributary_length_m"])
    curves = tuple(tc.PressureCurve(c["depth_m"], c["displacement_m"], c["pressure_pa"])
                   for c in s["pressure_curves"])
    mid = tc.interpolate_depth(curves, s["depth_m"])
    springs = tc.symmetric_spring_points(mid, geometry, sensitivity_ratio=s["sensitivity_ratio"])
    at_003 = tc.interpolate_force(force, 0.03)
    refusals = {
        "ForceCurve displacement_m 5.0": _refusal(lambda: tc.ForceCurve(5.0, 5.0, (0.0, 1.0))),
        "ForceCurve force_n None": _refusal(lambda: tc.ForceCurve(5.0, (0.0, 0.1), None)),
        "PressureCurve pressure_pa 1": _refusal(lambda: tc.PressureCurve(5.0, (0.0, 0.1), 1)),
        "interpolate_force on a PressureCurve": _refusal(lambda: tc.interpolate_force(curves[0], 0.03)),
        "interpolate_depth with a number in the curves": _refusal(
            lambda: tc.interpolate_depth((curves[0], 5), 6.0)),
        "interpolate_depth curves None": _refusal(lambda: tc.interpolate_depth(None, 6.0)),
        "symmetric_spring_points geometry (1, 2)": _refusal(
            lambda: tc.symmetric_spring_points(mid, (1.0, 2.0))),
        "pressure_from_force geometry None": _refusal(lambda: tc.pressure_from_force(4000.0, None)),
        "force_curve depth True": _refusal(lambda: tc.ForceCurve(True, (0.0, 0.1), (0.0, 1.0))),
        "interpolate_force at 0.3 m (outside the table)": _refusal(lambda: tc.interpolate_force(force, 0.3)),
        "symmetric spring without a (0, 0) origin": _refusal(lambda: tc.symmetric_spring_points(
            tc.PressureCurve(6.0, (0.01, 0.05), (10.0, 20.0)), geometry)),
    }
    return {
        "inputs": s,
        "force_evaluations": [{"displacement_m": y, "force_n": float(tc.interpolate_force(force, y))}
                              for y in s["evaluate_at_m"]],
        "pressure_from_force_pa": float(tc.pressure_from_force(at_003, geometry)),
        "force_from_pressure_n": float(tc.force_from_pressure(2000.0, geometry)),
        "force_from_line_resistance_n": float(tc.force_from_line_resistance(
            s["line_resistance_n_per_m"], s["integration_length_m"])),
        "rounded_force_n": float(tc.round_force_up(s["force_to_round_n"], s["quantum_n"])),
        "depth_pressure_pa": [float(p) for p in mid.pressure_pa],
        "springs": [{"displacement_m": float(p.displacement_m), "force_n": float(p.force_n)}
                    for p in springs],
        "refusals": refusals,
    }


def lateral_soil_springs_case(i):
    """Revision W: lateral_soil_springs by hand on synthetic points; F43 to F45."""
    from digitalmodel.geotechnical import lateral_soil_response as lr
    from digitalmodel.geotechnical import lateral_soil_springs as ls

    s = i["lateral_soil_springs"]
    clay = lr.ClayPoint(**s["clay"])
    sand = lr.SandPoint(**s["sand"])
    h = s["tributary_length_m"]

    def clay_curve(case, cyclic):
        return ls.clay_spring_curve(
            clay, positive_displacement_ratios_one=tuple(case["ratios"]), cyclic=cyclic,
            tributary_length_m=h, tail_displacement_m=case["tail_displacement_m"],
            tail_factor_one=case["tail_factor_one"])

    sc = s["sand_curve"]
    sand_curve = ls.sand_spring_curve(
        sand, displacement_fractions_one=tuple(sc["fractions"]),
        target_resistance_fraction_one=sc["target_resistance_fraction_one"], cyclic=False,
        tributary_length_m=h, tail_displacement_m=sc["tail_displacement_m"],
        tail_factor_one=sc["tail_factor_one"])
    knot = (ls.SpringPoint(0.01, 100.0),)
    clay_kw = {"positive_displacement_ratios_one": (1.0, 8.0), "cyclic": False,
               "tributary_length_m": h, "tail_displacement_m": 0.5, "tail_factor_one": 1.0}
    sand_kw = {"displacement_fractions_one": (0.5, 1.0), "target_resistance_fraction_one": 0.9,
               "cyclic": False, "tributary_length_m": h, "tail_displacement_m": 0.05,
               "tail_factor_one": 1.0}
    refusals = {
        "symmetric_spring_points positive_points None": _refusal(
            lambda: ls.symmetric_spring_points(None, tail_displacement_m=1.0, tail_factor_one=1.0)),
        "symmetric_spring_points with (y, F) tuples": _refusal(
            lambda: ls.symmetric_spring_points(((0.01, 100.0),), tail_displacement_m=1.0,
                                               tail_factor_one=1.0)),
        "clay ratios 2.0": _refusal(lambda: ls.clay_spring_curve(
            clay, **dict(clay_kw, positive_displacement_ratios_one=2.0))),
        "sand fractions None": _refusal(lambda: ls.sand_spring_curve(
            sand, **dict(sand_kw, displacement_fractions_one=None))),
        "clay_spring_curve on a SandPoint": _refusal(lambda: ls.clay_spring_curve(sand, **clay_kw)),
        "sand_spring_curve on a ClayPoint": _refusal(lambda: ls.sand_spring_curve(clay, **sand_kw)),
        "SpringPoint displacement 10**400": _refusal(lambda: ls.SpringPoint(10 ** 400, 1.0)),
        "tail displacement 10**400": _refusal(lambda: ls.symmetric_spring_points(
            knot, tail_displacement_m=10 ** 400, tail_factor_one=1.0)),
        "static clay ratio 9 (beyond y/yc 8)": _refusal(lambda: ls.clay_spring_curve(
            clay, **dict(clay_kw, positive_displacement_ratios_one=(1.0, 9.0)))),
        "tail at the last knot": _refusal(lambda: ls.symmetric_spring_points(
            knot, tail_displacement_m=0.01, tail_factor_one=1.0)),
        "sand target fraction 1.0": _refusal(lambda: ls.sand_spring_curve(
            sand, **dict(sand_kw, target_resistance_fraction_one=1.0))),
    }

    def rows(curve):
        return [{"displacement_m": float(p.displacement_m), "force_n": float(p.force_n)}
                for p in curve]

    return {
        "inputs": s,
        "clay_ultimate_pressure_pa": float(lr.clay_ultimate_pressure_pa(clay)),
        "clay_transition_depth_m": float(lr.clay_transition_depth_m(clay)),
        "fraction_at_ratio_27": float(ls.clay_resistance_fraction_one(27.0)),
        "clay_static": rows(clay_curve(s["clay_static"], False)),
        "clay_cyclic": rows(clay_curve(s["clay_cyclic"], True)),
        "sand_static": rows(sand_curve),
        "refusals": refusals,
    }


def lateral_soil_response_case(i):
    """Revision X: SandCoefficientFit, sand_coefficients_one, linear_property_at_depth; F46 to F48."""
    from digitalmodel.geotechnical import lateral_soil_response as lr

    s = i["lateral_soil_response"]
    f = s["fit"]
    fit = lr.SandCoefficientFit(
        tuple(f["c1_coefficients_per_deg_power"]), tuple(f["c2_coefficients_per_deg_power"]),
        tuple(f["c3_coefficients_per_deg_power"]), f["minimum_angle_deg"], f["maximum_angle_deg"])
    coefficients = []
    for phi in s["friction_angles_deg"]:
        c1, c2, c3 = lr.sand_coefficients_one(phi, fit)
        coefficients.append({"friction_angle_deg": phi, "c1_one": c1, "c2_one": c2, "c3_one": c3})
    layer = s["layer"]
    interpolations = [
        {"depth_m": z, "value_si": lr.linear_property_at_depth(z, **layer, allow_extrapolation=False)}
        for z in s["inside_depths_m"]]
    z = s["extrapolated_depth_m"]
    interpolations.append(
        {"depth_m": z, "value_si": lr.linear_property_at_depth(z, **layer, allow_extrapolation=True)})
    falling = dict(layer, start_value_si=layer["end_value_si"], end_value_si=layer["start_value_si"])
    sd = s["sand"]
    gamma = lr.linear_property_at_depth(sd["depth_m"], **s["gamma_layer"], allow_extrapolation=False)
    c1, c2, c3 = lr.sand_coefficients_one(sd["friction_angle_deg"], fit)
    point = lr.SandPoint(sd["depth_m"], sd["diameter_m"], gamma, c1, c2, c3,
                         sd["subgrade_modulus_n_per_m3"])
    refusals = {
        "layer start value None": _refusal(lambda: lr.linear_property_at_depth(
            5.0, **dict(layer, start_value_si=None), allow_extrapolation=False)),
        "layer end value [3000.0]": _refusal(lambda: lr.linear_property_at_depth(
            5.0, **dict(layer, end_value_si=[3000.0]), allow_extrapolation=False)),
        "layer end value 10**400": _refusal(lambda: lr.linear_property_at_depth(
            5.0, **dict(layer, end_value_si=10 ** 400), allow_extrapolation=False)),
        "depth 12 m without extrapolation": _refusal(lambda: lr.linear_property_at_depth(
            12.0, **layer, allow_extrapolation=False)),
        "falling layer extrapolated to 19 m": _refusal(lambda: lr.linear_property_at_depth(
            19.0, **falling, allow_extrapolation=True)),
        "sand_coefficients_one with fit None": _refusal(lambda: lr.sand_coefficients_one(30.0, None)),
        "sand_coefficients_one with a coefficient tuple": _refusal(
            lambda: lr.sand_coefficients_one(30.0, (1.0, 0.0, 0.0, 0.0))),
        "friction angle 45 deg (outside 20 to 40)": _refusal(
            lambda: lr.sand_coefficients_one(45.0, fit)),
        "fit coefficients as a list": _refusal(lambda: lr.SandCoefficientFit(
            list(f["c1_coefficients_per_deg_power"]), tuple(f["c2_coefficients_per_deg_power"]),
            tuple(f["c3_coefficients_per_deg_power"]), 20.0, 40.0)),
        "fit angle domain 40 to 20 deg": _refusal(lambda: lr.SandCoefficientFit(
            tuple(f["c1_coefficients_per_deg_power"]), tuple(f["c2_coefficients_per_deg_power"]),
            tuple(f["c3_coefficients_per_deg_power"]), 40.0, 20.0)),
    }
    return {
        "inputs": s,
        "coefficients": coefficients,
        "interpolations": interpolations,
        "falling_at_15_m": lr.linear_property_at_depth(15.0, **falling, allow_extrapolation=True),
        "gamma_at_2_m": gamma,
        "sand_ultimate_n_per_m": lr.sand_ultimate_resistance_n_per_m(point),
        "refusals": refusals,
    }


def slope_profile_case(i):
    """Revision Y: validate_profile on the synthetic preflight profile; F49 to F51."""
    import copy

    import numpy as np

    from digitalmodel.geotechnical.slope_profile import validate_profile

    s = i["slope_profile"]
    out = validate_profile(s)
    ground = out["ground_surface_m"]
    lower_top = out["layers"][1]["top_boundary_m"][0][1]  # a level boundary

    def changed(**updates):
        data = copy.deepcopy(s)
        data.update(updates)
        return data

    first = s["layers"][0]
    refusals = {
        "bottom_elevation_m 10**400": _refusal(lambda: validate_profile(changed(bottom_elevation_m=10**400))),
        "radius_m 10**400": _refusal(lambda: validate_profile(
            changed(circles=[{"x_m": 10, "y_m": 15, "radius_m": 10**400}]))),
        "layers None": _refusal(lambda: validate_profile(changed(layers=None))),
        "second layer 5": _refusal(lambda: validate_profile(changed(layers=[first, 5]))),
        "second layer ['unit_weight_kn_m3']": _refusal(lambda: validate_profile(
            changed(layers=[first, ["unit_weight_kn_m3"]]))),
        "circles None": _refusal(lambda: validate_profile(changed(circles=None))),
        "circle ['x_m', 'y_m', 'radius_m']": _refusal(lambda: validate_profile(
            changed(circles=[["x_m", "y_m", "radius_m"]]))),
        "bottom_elevation_m numpy.bool_(True)": _refusal(lambda: validate_profile(
            changed(bottom_elevation_m=np.bool_(True)))),
    }
    return {
        "inputs": s, "layers": out["layers"], "seismic_coefficient": out["seismic_coefficient"],
        "upper_thickness_at_vertices_m": [y - lower_top for _, y in ground],
        "lower_thickness_m": lower_top - out["bottom_elevation_m"],
        "numpy_int_bottom_m": validate_profile(changed(bottom_elevation_m=np.int64(-10)))["bottom_elevation_m"],
        "refusals": refusals,
    }


def liquefaction_case(i):
    """Revision R: liquefaction by hand on three synthetic layers; F35."""
    from digitalmodel.geotechnical import liquefaction as lq

    s = i["liquefaction"]
    r = lq.assess_liquefaction(s["pga_g"], s["magnitude"], s["layers"],
                               required_factor_of_safety=s["required_factor_of_safety"])
    layer = s["layers"][0]
    refusals = {
        "magnitude True": _refusal(lambda: lq.magnitude_scaling_factor(True)),
        "magnitude NaN": _refusal(lambda: lq.magnitude_scaling_factor(float("nan"))),
        "N1_60cs 10**400": _refusal(lambda: lq.cyclic_resistance_ratio_75(10**400)),
        "sigma_v_eff_kpa inf": _refusal(lambda: lq.cyclic_stress_ratio(0.25, 110.0, float("inf"), 0.9541)),
        "depth_m '6'": _refusal(lambda: lq.stress_reduction_factor("6")),
        "required_factor_of_safety NaN": _refusal(lambda: lq.assess_liquefaction(
            0.25, 7.0, [layer], required_factor_of_safety=float("nan"))),
        "layers {'a': 1}": _refusal(lambda: lq.assess_liquefaction(0.25, 7.0, {"a": 1})),
        "layer without sigma_v_kpa": _refusal(lambda: lq.assess_liquefaction(0.25, 7.0, [{"depth_m": 6.0}])),
    }
    return {
        "inputs": s, "msf": r.msf, "standard": r.standard,
        "layers": [vars(x) for x in r.layers],
        "governing_depth_m": r.governing_depth_m,
        "governing_factor_of_safety": r.governing_factor_of_safety,
        "screening_status": r.screening_status,
        "rd_edges": {str(z): lq.stress_reduction_factor(z) for z in (9.15, 23.0, 30.0)},
        "refusals": refusals,
    }


def py_family(i):
    """Revision Q: py_curves.assemble_py_family by hand on two clay layers; F34."""
    from digitalmodel.geotechnical import py_curves as pc

    s = i["py_family"]
    layers = [pc.ClayLayer(x["top_m"], x["bottom_m"],
                           pc.SoftClay(x["su_kpa"], x["effective_unit_weight_kn_m3"], x["eps50"], x["j"]),
                           tuple(x["source_row_ids"])) for x in s["layers"]]

    def family(**kw):
        a = dict(layers=layers, depths_m=s["depths_m"], diameter_m=s["diameter_m"],
                 displacements_m=s["displacements_m"])
        a.update(kw)
        return pc.assemble_py_family(**a)

    f = family()
    refusals = {
        "layers None": _refusal(lambda: family(layers=None)),
        "layers a single ClayLayer": _refusal(lambda: family(layers=layers[0])),
        "layers ['layer']": _refusal(lambda: family(layers=["layer"])),
        "depths_m 5.0": _refusal(lambda: family(depths_m=5.0)),
        "displacements_m 0.05": _refusal(lambda: family(displacements_m=0.05)),
    }
    return {
        "inputs": s,
        "depths_m": list(f.depths_m),
        "layer_indices": list(f.layer_indices),
        "source_row_ids": [list(r) for r in f.source_row_ids],
        "resistances_kn_m": [list(r) for r in f.resistance_arrays],
        "refusals": refusals,
    }


def axial_curves(i):
    """Revision P: py_curves.clay_tz, clay_qz and clay_tz_kraft by hand; F31 to F33."""
    from digitalmodel.geotechnical import py_curves as pc

    s = i["axial_curves"]
    deg = pc.CyclicDegradation(s["cycles"], s["strength_exponent"], s["stiffness_exponent"])

    def tz(**kw):
        a = dict(s["clay_tz"], normalized_points=[tuple(v) for v in s["clay_tz"]["normalized_points"]])
        a.update(kw)
        return pc.clay_tz(**a)

    def qz(**kw):
        a = dict(s["clay_qz"], normalized_points=[tuple(v) for v in s["clay_qz"]["normalized_points"]])
        a.update(kw)
        return pc.clay_qz(**a)

    def kraft(**kw):
        a = dict(s["clay_tz_kraft"])
        a.update(kw)
        return pc.clay_tz_kraft(**a)

    def flat(c):
        return {"displacements_m": list(c.displacements_m), "resistances_kpa": list(c.resistances)}

    q = qz()
    refusals = {}
    for name, call in (("clay_tz", tz), ("clay_qz", qz), ("clay_tz_kraft", kraft)):
        refusals[f"{name} degradation 0"] = _refusal(lambda c=call: c(degradation=0))
        refusals[f"{name} degradation 'x'"] = _refusal(lambda c=call: c(degradation="x"))
        refusals[f"{name} ultimate_kpa 10**400"] = _refusal(lambda c=call: c(ultimate_kpa=10**400))
    refusals["clay_tz_kraft load_ratios 5"] = _refusal(lambda: kraft(load_ratios=5))
    return {
        "inputs": s,
        "clay_tz": flat(tz()),
        "clay_tz_degraded": flat(tz(degradation=deg)),
        "clay_qz": dict(flat(q), resistance_at_negative_kpa=q.resistance_at(-0.01)),
        "clay_tz_kraft": flat(kraft()),
        "refusals": refusals,
    }


def soft_clay_py(i):
    """Revision O: py_curves.soft_clay_py and degradation_factor by hand; F30."""
    from digitalmodel.geotechnical import py_curves as pc

    s = i["soft_clay_py"]
    soil = pc.SoftClay(s["su_kpa"], s["effective_unit_weight_kn_m3"], s["eps50"], s["j"])

    def run(**kw):
        return pc.soft_clay_py(soil, depth_m=s["depth_m"], diameter_m=s["diameter_m"],
                               displacements_m=s["displacements_m"], **kw)

    def flat(r):
        return {"ultimate_kn_m": r.ultimate_kn_m, "y50_m": r.y50_m,
                "transition_depth_m": r.transition_depth_m,
                "resistances_kn_m": list(r.curve.resistances)}

    deg = pc.CyclicDegradation(s["cycles"], s["strength_exponent"], s["stiffness_exponent"])
    degraded = flat(run(degradation=deg))
    degraded["strength_factor"] = deg.strength_factor
    degraded["stiffness_factor"] = deg.stiffness_factor
    return {
        "inputs": s,
        "static": flat(run()),
        "cyclic": flat(run(cyclic=True)),
        "degraded": degraded,
        "refusals": {
            "degradation 'x'": _refusal(lambda: run(degradation="x")),
            "degradation 0.5": _refusal(lambda: run(degradation=0.5)),
            "cycles 0.5": _refusal(lambda: pc.degradation_factor(0.5, 0.1)),
            "eps50 0": _refusal(lambda: pc.SoftClay(20.0, 6.0, 0.0, 0.5)),
            "cyclic 1": _refusal(lambda: run(cyclic=1)),
        },
    }


def cpt_drainage(i):
    """Revision H: assess_drainage, correct_partial_drainage and to_database_rows."""
    import dataclasses
    import tempfile
    from pathlib import Path as _Path
    from digitalmodel.geotechnical import cpt
    from digitalmodel.geotechnical.database import Source, load_database

    sd, dg = i["cpt_sounding"], i["cpt_drainage"]
    data = cpt.CPTData(sd["depth_m"], sd["qc"], sd["fs"], area_ratio=sd["area_ratio"],
                       pressure_unit=sd["pressure_unit"], u2=sd["u2"])
    rows = cpt.correct_cpt(data, total_stress_pa=i["cpt_total_stress_pa"],
                           equilibrium_pore_pressure_pa=i["cpt_pore_pressure_pa"])
    bands = cpt.DrainageBands(**dg["bands"])

    def assess(row, coefficient, **changes):
        options = dict(penetration_rate_m_s=dg["rate_m_s"], cone_diameter_m=dg["diameter_m"],
                       consolidation_coefficient_m2_s=coefficient,
                       consolidation_basis=dg["basis"], bands=bands)
        options.update(changes)
        return cpt.assess_drainage(row, **options)

    def out(a):
        return {"normalised_velocity": a.normalised_velocity, "regime": a.regime,
                "status": a.status, "reason": a.reason}

    cases = []
    for index, coefficient in dg["cases"]:
        a = assess(rows[index], coefficient)
        cases.append({"depth_m": rows[index].depth_m, "u2_present": rows[index].u2_pa is not None,
                      "consolidation_coefficient_m2_s": coefficient, **out(a)})
    correction = cpt.correct_partial_drainage(rows[0].qn_pa, assess(rows[0], 1e-4))

    # Export: one drainage check per observation (5 m at 1e-6, 10 m at 1e-2, 15 m without u2).
    checks = [assess(r, c) for r, c in zip(rows, (1e-6, 1e-2, 1e-6))]
    points = cpt.normalise_cpt(rows, method="2009")
    strengths = [cpt.undrained_strength(r, nkt=i["cpt_nkt"], undrained=True) for r in rows]
    conditions = cpt.SandConditions(True, True, True, True, True, True, True)
    sand = [cpt.sand_state(p, conditions=conditions) for p in points]
    provenance = cpt.ProfileProvenance(
        row_prefix="report-cpt", soil_unit="synthetic unit", site_or_region="synthetic",
        source=Source("synthetic", "Synthetic sounding of this report", "report input",
                      "synthetic inputs", "yes", "read"),
        locator="revision E three-row sounding", licence="BY", confidence_grade="C")
    exported = cpt.to_database_rows(points, drainage=checks, provenance=provenance,
                                    strengths=strengths, sand_states=sand)

    def value(depth_index, key):
        return next(r.value_or_range for r in exported
                    if r.row_id == f"report-cpt:{depth_index}:{key}")

    payload = dict(meta={"basis": "synthetic"}, sources=[dataclasses.asdict(provenance.source)],
                   parameters=[{k: v for k, v in dataclasses.asdict(r).items() if k != "source"}
                               for r in exported], gaps=[], excluded=[])
    with tempfile.TemporaryDirectory() as folder:
        path = _Path(folder) / "profile.yaml"
        # JSON is valid YAML, so the database loader reads it without a YAML writer.
        path.write_text(json.dumps(payload), encoding="utf-8")
        db = load_database(path)
    return {
        "cases": cases,
        "without_bands": out(assess(rows[0], 1e-6, bands=None)),
        "basis_mismatch": out(assess(rows[0], 1e-6, consolidation_basis="horizontal")),
        "correction": vars(correction),
        "export": {
            "row_count": len(exported), "distinct_row_ids": len({r.row_id for r in exported}),
            "qt_row0": value(0, "qt"), "su_row0": value(0, "su"), "u2_row2": value(2, "u2"),
            "regime_rows": [value(k, "regime") for k in range(3)],
            "not_evaluated_rows": sum(r.value_or_range == "NOT_EVALUATED" for r in exported),
            "round_trip_equal": all(db.rows[r.row_id] == r for r in exported),
        },
    }


def cpt_strength(i):
    """Revision G: undrained_strength and sand_state on the revision E and F rows."""
    import dataclasses
    import math
    from digitalmodel.geotechnical import cpt

    sd = i["cpt_sounding"]
    data = cpt.CPTData(sd["depth_m"], sd["qc"], sd["fs"], area_ratio=sd["area_ratio"],
                       pressure_unit=sd["pressure_unit"], u2=sd["u2"])
    rows = cpt.correct_cpt(data, total_stress_pa=i["cpt_total_stress_pa"],
                           equilibrium_pore_pressure_pa=i["cpt_pore_pressure_pa"])
    nkt = i["cpt_nkt"]
    su = [{"depth_m": r.depth_m, **vars(cpt.undrained_strength(r, nkt=nkt, undrained=True))}
          for r in rows]
    su_not_confirmed = vars(cpt.undrained_strength(rows[0], nkt=nkt, undrained=False))
    conditions = cpt.SandConditions(True, True, True, True, True, True, True)

    def state(point):
        st = cpt.sand_state(point, conditions=conditions)
        return {"relative_density": vars(st.relative_density),
                "friction_angle": vars(st.friction_angle)}

    norm = cpt.normalise_cpt(rows, method="2009")
    sand = [{"depth_m": p.corrected.depth_m, "qtn": p.qtn, "ic": p.ic, **state(p)} for p in norm]
    pt = i["cpt_clean_sand_point"]
    clean = state(dataclasses.replace(norm[0], qtn=pt["qtn"], ic=pt["ic"]))
    not_clean = cpt.sand_state(norm[0], conditions=dataclasses.replace(conditions, clean=False))
    return {
        "nkt": nkt, "undrained": su, "undrained_not_confirmed": su_not_confirmed,
        "sand_rows": sand, "clean_point": {**pt, **clean},
        "not_clean_reason": not_clean.relative_density.reason,
        "f22_nan_ic": _refusal(lambda: cpt.sand_state(
            dataclasses.replace(norm[0], qtn=pt["qtn"], ic=math.nan), conditions=conditions)),
    }


def cpt_normalise(i):
    """Revision F: normalise_cpt on the revision E rows, both methods."""
    from digitalmodel.geotechnical import cpt

    sd = i["cpt_sounding"]
    data = cpt.CPTData(sd["depth_m"], sd["qc"], sd["fs"], area_ratio=sd["area_ratio"],
                       pressure_unit=sd["pressure_unit"], u2=sd["u2"])
    rows = cpt.correct_cpt(data, total_stress_pa=i["cpt_total_stress_pa"],
                           equilibrium_pore_pressure_pa=i["cpt_pore_pressure_pa"])

    def out(r):
        d = {k: v for k, v in vars(r).items() if k != "corrected"}
        d["depth_m"] = r.corrected.depth_m
        return d

    return {
        "1990": [out(r) for r in cpt.normalise_cpt(rows, method="1990")],
        "2009": [out(r) for r in cpt.normalise_cpt(rows, method="2009")],
        "budget_one": out(cpt.normalise_cpt(rows[:1], max_iterations=1)[0]),
    }


def public_names():
    """Module-level public names of each module, read from the source."""
    names = []
    for m in MODULES:
        tree = ast.parse((ROOT / PACKAGE / f"{m}.py").read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, ast.Assign):
                found = [t.id for t in node.targets if isinstance(t, ast.Name)]
            elif isinstance(node, ast.AnnAssign) and isinstance(node.target, ast.Name):
                found = [node.target.id]
            else:
                found = []
            names += [f"{m}.{n}" for n in found if not n.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the package's module-level public names."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the package source")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    w = data["worked"]
    s, m, wl = w["single"], w["multilayer"], w["walled"]
    pl = data["piles"]
    mx, mc, dp = pl["mixed"], pl["mixed_closed"], pl["dense_parameters"]
    yes = {True: "yes", False: "no"}
    pr = data["pile_resistance"]
    lat, rg, ax = pr["sand_lateral"], pr["rigid"], pr["axial"]
    rd = data["cpt_readers"]
    gef, ags = rd["gef"], rd["ags4"]
    gq, aq = gef["qc_pa"], ags["qc_pa"]
    cc = data["cpt_correct"]
    cr = cc["rows"]
    nc = data["cpt_normalise"]
    cs_ = data["cpt_strength"]
    dh = data["cpt_drainage"]
    dv = data["drivability"]
    dvp, dvf, dvi = dv["pile"], dv["free_rod"], dv["impact"]
    drive_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{esc(v)}</td></tr>" for k, v in (
            ("Node masses [kg]", ", ".join(f"{x:.3f}" for x in dvp["masses_kg"])),
            ("Spring stiffness [N/m]", f"{dvp['stiffnesses_n_m'][0]:.6g} (each of 4)"),
            ("Time-step bound [s]", f"{dvp['recommended_time_step_s']:.6e}"),
            ("Settling dwell [s]", f"{dvp['settling_window_s']:.6e}"),
            ("Free rod: toe displacement at 1 ms [m]", f"{dvf['final_displacement_m'][-1]:.9f}"),
            ("Free rod: largest |stress| [Pa]", f"{dvf['max_abs_stress_pa']:g}"),
            ("Free rod: kinetic energy [J]", f"{dvf['kinetic_j']:.3f}"),
            ("Impact: ram speed [m/s]", f"{dvi['ram_velocity_m_s']:.6f}"),
            ("Impact: momentum at 2 ms [kg m/s]", f"{dvi['momentum_end_kg_m_s']:.6f}"),
            ("Impact: largest |energy residual| [J]", f"{dvi['max_abs_residual_j']:.3e}"),
            ("Impact: peak cushion force [N]", f"{dvi['peak_cushion_force_n']:.6e}"),
            ("Impact: peak compressive stress, head segment [MPa]", f"{dvi['max_compressive_stress_pa'][0] / 1e6:.3f}"),
            ("Impact: settled", "no (no soil, so no permanent set)" if not dvi["settled"] else "yes")))
    drive_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in dv["refusals"].items())
    sc = data["pipeline_scour"]
    sce, scc, scw, scb = sc["published_example"], sc["current_only"], sc["waves_only"], sc["branch_edges"]
    scour_rows = "".join(
        f"<tr><td>{esc(name)}</td><td>{r['current_ratio']:.6f}</td><td>{r['keulegan_carpenter']:.6f}</td>"
        f"<td>{r['wave_factor']:.6f}</td><td>{r['scour_depth_m']:.6f}</td><td>{r['standard_deviation_m']:.6f}</td>"
        f"<td>{'yes' if r['in_checked_range'] else 'no'}</td></tr>"
        for name, r in (("Published example (pages 29 to 31)", sce), ("Current alone, Uc 0.5 m/s", scc),
                        ("Waves alone, Um 0.75 m/s, T 10 s", scw)))
    scour_edge_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{v:.6f}</td></tr>" for k, v in (
            ("m = 0.4, lower branch (equation 15)", scb["m_0.4_lower"]),
            ("m just above 0.4, upper branch (equation 16)", scb["m_0.4_upper"]),
            ("m = 0.7, upper branch", scb["m_0.7"]),
            ("m just above 0.7 (F = 1)", scb["m_0.7_above"])))
    scour_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in sc["refusals"].items())
    mo = data["monopile_scour"]
    mog, mos = mo["general_scour"], mo["post_scour_stress"]
    far_dq = 46.8 * (2.0 * math.pi * 10.5 + math.pi * 1.5 ** 2)
    far_limit = 10.4 * 200.0 + 46.8 - 3.0 * far_dq / (2.0 * math.pi * 200.0 ** 2)
    mono_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{v:.6f}</td></tr>" for k, v in (
            ("C1, phi 30, k0 0", mo["reese_k0_zero_phi30"][0]),
            ("C2, phi 30, k0 0", mo["reese_k0_zero_phi30"][1]),
            ("C3, phi 30, k0 0", mo["reese_k0_zero_phi30"][2]),
            ("C1, phi 39, k0 0.4 (Shen inputs)", mo["reese_shen"][0]),
            ("C2, phi 39, k0 0.4", mo["reese_shen"][1]),
            ("C3, phi 39, k0 0.4", mo["reese_shen"][2]),
            ("Soil surface below head, general scour 4.5 m [m]", mog["soil_top_m"]),
            ("Equivalent depth at 10 m below head, scoured [m]", mog["equivalent_depth_at_10m"]),
            ("Equivalent depth at 10 m below head, unscoured [m]", mog["unscoured_equivalent_depth_at_10m"]),
            ("σ'v 2.5 m below the base, general scour [kPa]", mos["general_2.5m_kpa"]),
            ("σ'v at the base, local hole [kPa]", mos["local_at_base_kpa"]),
            ("σ'v 200 m below the base, local hole, default quadrature [kPa]", mos["far_field_default_kpa"]),
            ("σ'v 200 m below the base, local hole, 5000 x 360 steps [kPa]", mos["far_field_refined_kpa"]),
            ("Far-field point-deficit limit, 200 m [kPa]", far_limit)))
    mono_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in mo["refusals"].items())
    ss = data["scour_screen"]
    ssm, ssp, ssi = ss["motion"], ss["pipeline"], ss["inputs"]
    screen_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{v}</td></tr>" for k, v in (
            ("Critical shear stress τcr [Pa]", f"{ssm['critical_shear_stress_pa']:.6f}"),
            ("Critical shear velocity u*cr [m/s]", f"{ssm['critical_shear_velocity_ms']:.6f}"),
            ("Critical mean current Ucrit, h 50 m [m/s]", f"{ssp['critical_velocity_ms']:.6f}"),
            ("Keulegan-Carpenter number KC [-]", f"{ssp['keulegan_carpenter']:.6f}"),
            ("Current ratio Uc / (Uc + Uw) [-]", f"{ssp['current_wave_ratio']:.6f}"),
            ("Sediment motion status (steady current only)", ssp["sediment_motion_status"]),
            ("Scour depth below the pipe", f"{ssp['status']} (no qualified depth model)"),
            ("Scour depth without flow [m]", f"{ss['no_flow']['scour_depth_m']:.3f} ({ss['no_flow']['status']})")))
    screen_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in ss["refusals"].items())
    hc = data["hec18"]
    hu, hk = hc["uncapped"], hc["capped"]
    hec_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{v}</td></tr>" for k, v in (
            ("Fr1, D 2 m, V1 1.5 m/s, y1 10 m [-]", f"{hu['froude_number']:.6f}"),
            ("ys/a, D 2 m [-]", f"{hu['scour_to_diameter_ratio']:.6f}"),
            ("ys, D 2 m [m]", f"{hu['scour_depth_m']:.6f}"),
            ("Fr1, D 1 m, V1 5 m/s, y1 10 m [-]", f"{hk['froude_number']:.6f}"),
            ("Uncapped ys, D 1 m [m]", f"{hk['uncapped_scour_depth_m']:.6f}"),
            ("ys/a after the Eq. 7.2 cap, D 1 m [-]", f"{hk['scour_to_diameter_ratio']:.3f}"),
            ("ys without flow [m]", f"{hc['no_flow']['scour_depth_m']:.3f}")))
    hec_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in (
            *hc["refusals"].items(), ("y1 1.5 m on a 2 m pier (section 7.4)", hc["wide_pier"])))
    ls_ = data["legacy_scour"]
    lm, lr = ls_["monopile"], ls_["rock"]
    legacy_rows = "".join(
        f"<tr><td>{k}</td><td>{esc(v)}</td></tr>" for k, v in (
            ("U<sub>crit</sub>, h 30 m, d<sub>50</sub> 0.2 mm, &theta;<sub>cr</sub> 0.047 [m/s]",
             f"{lm['above']['critical_velocity_ms']:.6f}"),
            ("Motion status at 1.0 m/s", lm["above"]["sediment_motion_status"]),
            ("Motion status at 0.5 m/s", lm["below"]["sediment_motion_status"]),
            ("Scour depth with flow [m]", f"none ({lm['above']['status']})"),
            ("Scour depth without flow [m]", f"{lm['no_flow']['scour_depth_m']:.3f} ({lm['no_flow']['status']})"),
            ("N<sub>s</sub>, U 1.5 m/s, d<sub>50</sub> 0.3 m [-]", f"{lr['pass']['stability_number']:.6f}"),
            ("Status against a supplied limit of 1.0", lr["pass"]["stability_status"]),
            ("Status against a supplied limit of 0.5", lr["fail"]["stability_status"]),
            ("Nominal thickness, 2 layers [m]", f"{lr['pass']['thickness_m']:.3f}")))
    legacy_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in ls_["refusals"].items())
    sc = data["soft_clay_py"]
    sci = sc["inputs"]
    scy_rows = "".join(
        f"<tr><td>{y:g}</td><td>{y / sc['static']['y50_m']:g}</td><td>{ps:.3f}</td><td>{pcy:.3f}</td></tr>"
        for y, ps, pcy in zip(sci["displacements_m"], sc["static"]["resistances_kn_m"],
                              sc["cyclic"]["resistances_kn_m"]))
    axc = data["axial_curves"]
    axci = axc["inputs"]
    axc_rows = "".join(
        f"<tr><td>{esc(label)}</td><td>{', '.join(f'{z:.6f}' for z in c['displacements_m'])}</td>"
        f"<td>{', '.join(f'{t:.3f}' for t in c['resistances_kpa'])}</td></tr>"
        for label, c in (("clay_tz", axc["clay_tz"]), ("clay_tz degraded", axc["clay_tz_degraded"]),
                         ("clay_qz", axc["clay_qz"]), ("clay_tz_kraft", axc["clay_tz_kraft"])))
    axc_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in axc["refusals"].items())
    axck = axc["clay_tz_kraft"]["displacements_m"]
    pyf = data["py_family"]
    pyf_rows = "".join(
        f"<tr><td>{z:g}</td><td>{k}</td><td>{', '.join(f'{p:.3f}' for p in r)}</td></tr>"
        for z, k, r in zip(pyf["depths_m"], pyf["layer_indices"], pyf["resistances_kn_m"]))
    pyf_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in pyf["refusals"].items())
    pyf_y = ", ".join(f"{y:g}" for y in pyf["inputs"]["displacements_m"])
    lqd = data["liquefaction"]
    lq_rows = "".join(
        f"<tr><td>{x['depth_m']:.1f}</td><td>{x['rd']:.4f}</td><td>{x['csr']:.6f}</td>"
        f"<td>{x['crr75']:.6f}</td><td>{x['factor_of_safety']:.6f}</td><td>{yes[x['liquefies']]}</td></tr>"
        for x in lqd["layers"])
    lq_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in lqd["refusals"].items())
    gad = data["gravity_anchor"]
    ga_rows = "".join(
        f"<tr><td>{label}</td><td>{gad[key]:.3f}</td></tr>" for label, key in (
            ("Submerged weight W' [kN]", "submerged_weight_kn"),
            ("Line horizontal part H [kN]", "horizontal_kn"),
            ("Line uplift V [kN]", "uplift_kn"),
            ("Drained base friction H<sub>f</sub> [kN]", "base_friction_kn"),
            ("Drained front-face resistance H<sub>s</sub> [kN]", "front_resistance_kn"),
            ("Drained (H<sub>f</sub> + H<sub>s</sub>) / H [-]", "drained_factor_of_safety"),
            ("Undrained sliding H<sub>u</sub> [kN]", "undrained_sliding_kn"),
            ("Undrained H<sub>u</sub> / H [-]", "undrained_factor_of_safety"),
            ("Undrained bearing Q<sub>u</sub> [kN]", "undrained_bearing_kn")))
    ga_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in gad["refusals"].items())
    and_ = data["anchors"]
    spc = data["spudcan"]
    spc_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in spc["refusals"].items())
    mmd = data["mudmat"]
    mmu, mmdr = mmd["undrained"], mmd["drained"]
    mm_rows = "".join(
        f"<tr><td>{r['width_b_m']:g}</td><td>{r['length_l_m']:g}</td><td>{r['q_ult_kpa']:.3f}</td>"
        f"<td>{r['vertical_capacity_kn']:.3f}</td><td>{r['allowable_vertical_kn']:.3f}</td>"
        f"<td>{r['allowable_sliding_kn']:.3f}</td><td>{'pass' if r['bearing_pass'] else 'fail'}</td>"
        f"<td>{'pass' if r['sliding_pass'] else 'fail'}</td></tr>" for r in mmd["sizing"]["evaluations"])
    lyd = data["spudcan_layered"]
    ly_event = lyd["events"][0]
    ly_heavy = lyd["preloads"]["15000"]
    ly_rows = "".join(
        f"<tr><td>{p['depth_m']:.3f}</td><td>{p['pressure_kpa']:.3f}</td>"
        f"<td>{p['load_kn']:.1f}</td><td><code>{p['branch']}</code></td></tr>"
        for p in lyd["points"])
    hud = data["spudcan_hu"]
    hu_mid, hu_dense = hud["cases"][1], hud["cases"][2]
    hu_rows = "".join(
        f"<tr><td>{r['relative_density']:.2f}</td><td>{r['peak_kpa']:.3f}</td>"
        f"<td>{r['screen']['peak_load_kn'] / 1000:.3f}</td><td>{r['interface_kpa']:.3f}</td>"
        f"<td>{r['screen']['interface_load_kn'] / 1000:.3f}</td>"
        f"<td>{'yes' if r['screen']['capacity_drop'] else 'no'}</td>"
        f"<td>{r['screen']['peak_recovery_depth_m']:.3f}</td>"
        f"<td>{r['screen']['preload_equilibrium_depth_m']:.3f}</td></tr>" for r in hud["cases"])
    gbd = data["gravity_base"]
    gbr, gbc, gbo = gbd["rectangle"], gbd["circle"], gbd["outside"]
    gb_rows = "".join(
        f"<tr><td>{r['width_m']:g}</td><td>{r['length_m']:g}</td><td>{r['bearing_capacity_kn']:.3f}</td>"
        f"<td>{r['bearing_ratio']:.3f}</td><td>{r['sliding_ratio']:.3f}</td>"
        f"<td>{r['overturning_ratio']:.3f}</td><td>{'pass' if r['passes'] else 'fail'}</td></tr>"
        for r in gbd["sizing"]["rows"])
    mm_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in mmd["refusals"].items())
    and_sc = and_["suction"]
    an_rows = "".join(
        f"<tr><td>{label}</td><td>{value:.3f}</td></tr>" for label, value in (
            ("Drag H, stevpris_mk3 10 kips, soft clay [kN]", and_["drag"]["soft_clay"]["holding_capacity_kn"]),
            ("Drag H / W, soft clay [-]", and_["drag"]["soft_clay"]["efficiency"]),
            ("Drag H, stevpris_mk3 10 kips, hard group (API key stiff_clay) [kN]", and_["drag"]["stiff_clay"]["holding_capacity_kn"]),
            ("Drag H / W, hard group (API key stiff_clay) [-]", and_["drag"]["stiff_clay"]["efficiency"]),
            ("Caisson plug uplift [kN]", and_sc["plug_uplift_capacity_kn"]),
            ("Caisson wall pull-out [kN]", and_sc["wall_pullout_capacity_kn"]),
            ("Caisson governing capacity [kN]", and_sc["total_capacity_kn"]),
            ("Capacity / demand at 1,000 kN [-]", and_["fos"]["actual_fos"])))
    tpd = data["tabulated_py"]
    tp_rows = "".join(
        f"<tr><td>{y:.3f}</td><td>{p:.3f}</td></tr>"
        for y, p in zip(tpd["displacements_m"], tpd["resistances_kn_m"]))
    tp_eval_rows = "".join(
        f"<tr><td>{r['displacement_m']:g}</td><td>{r['resistance_kn_m']:.6f}</td></tr>"
        for r in tpd["evaluations"])
    tp_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in tpd["refusals"].items())
    tcd = data["tabulated_py_curves"]
    tc_force_rows = "".join(
        f"<tr><td>{r['displacement_m']:g}</td><td>{r['force_n']:.3f}</td></tr>"
        for r in tcd["force_evaluations"])
    tc_spring_rows = "".join(
        f"<tr><td>{p['displacement_m']:g}</td><td>{p['force_n']:.3f}</td></tr>" for p in tcd["springs"])
    tc_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in tcd["refusals"].items())
    lsd = data["lateral_soil_springs"]

    def ls_rows(curve):
        return "".join(f"<tr><td>{p['displacement_m']:.6f}</td><td>{p['force_n']:.3f}</td></tr>"
                       for p in curve if p["displacement_m"] >= 0)

    ls_static_rows, ls_cyclic_rows, ls_sand_rows = (
        ls_rows(lsd["clay_static"]), ls_rows(lsd["clay_cyclic"]), ls_rows(lsd["sand_static"]))
    ls_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in lsd["refusals"].items())
    lxd = data["lateral_soil_response"]
    spd = data["slope_profile"]
    sp_layer_rows = "".join(
        f"<tr><td>{n}</td><td>{x['unit_weight_kn_m3']:.3f}</td><td>{x['saturated_unit_weight_kn_m3']:.3f}</td>"
        f"<td>{esc(', '.join(k for k in ('su_kpa', 'c_kpa', 'phi_deg') if k in x))}</td>"
        f"<td>{x.get('su_kpa', x.get('c_kpa')):.3f}</td></tr>" for n, x in enumerate(spd["layers"], 1))
    sp_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in spd["refusals"].items())
    lx_coefficient_rows = "".join(
        f"<tr><td>{r['friction_angle_deg']:g}</td><td>{r['c1_one']:.6f}</td>"
        f"<td>{r['c2_one']:.6f}</td><td>{r['c3_one']:.6f}</td></tr>" for r in lxd["coefficients"])
    lx_layer_rows = "".join(
        f"<tr><td>{r['depth_m']:g}</td><td>{r['value_si']:.3f}</td></tr>"
        for r in lxd["interpolations"])
    lx_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in lxd["refusals"].items())
    an_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in and_["refusals"].items())
    scy_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in sc["refusals"].items())
    dx = dh["export"]
    drain_rows = "".join(
        f"<tr><td>{r['depth_m']:g}</td><td>{r['consolidation_coefficient_m2_s']:g}</td>"
        f"<td>{'-' if r['normalised_velocity'] is None else format(r['normalised_velocity'], '.4f')}</td>"
        f"<td>{esc(r['regime'])}</td><td>{esc(r['status'])}</td><td>{esc(r['reason']) or '-'}</td></tr>"
        for r in dh["cases"])
    export_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(str(v))}</code></td></tr>" for k, v in (
            ("Rows exported (3 points)", dx["row_count"]), ("Distinct row ids", dx["distinct_row_ids"]),
            ("qt at 5 m [Pa]", dx["qt_row0"]), ("Su at 5 m [Pa]", dx["su_row0"]),
            ("u2 at 15 m", dx["u2_row2"]), ("Drainage regime by point", ", ".join(dx["regime_rows"])),
            ("Rows marked NOT_EVALUATED", dx["not_evaluated_rows"]),
            ("Rows equal after the load_database round trip", dx["round_trip_equal"])))
    su_rows = "".join(
        f"<tr><td>{r['depth_m']:.1f}</td><td>{'' if r['value'] is None else format(r['value'] / 1e3, '.3f')}</td>"
        f"<td>{esc(r['status'])}</td><td>{esc(r['reason'])}</td></tr>" for r in cs_["undrained"])
    sand_rows = "".join(
        f"<tr><td>{r['depth_m']:.1f}</td><td>{'' if r['qtn'] is None else format(r['qtn'], '.3f')}</td>"
        f"<td>{'' if r['ic'] is None else format(r['ic'], '.3f')}</td>"
        f"<td>{esc(r['relative_density']['status'])}</td>"
        f"<td>{'' if r['friction_angle']['value'] is None else format(r['friction_angle']['value'], '.3f')}</td>"
        f"<td>{esc(r['relative_density']['reason'] or r['friction_angle']['reason'])}</td></tr>" for r in cs_["sand_rows"])
    cp = cs_["clean_point"]

    def opt(value, fmt):
        return "unavailable" if value is None else format(value, fmt)

    norm_rows = "".join(
        f"<tr><td>{a['depth_m']:.1f}</td><td>{esc(m)}</td><td>{opt(a['stress_exponent'], '.6f')}</td>"
        f"<td>{opt(a['qtn'], '.6f')}</td><td>{opt(a['fr_percent'], '.6f')}</td><td>{opt(a['ic'], '.6f')}</td>"
        f"<td>{esc(a['zone'] or 'unavailable')}</td><td>{esc(a['status'])}</td></tr>"
        for k in range(3) for m, a in (("1990", nc["1990"][k]), ("2009", nc["2009"][k])))
    cpt_rows = "".join(
        f"<tr><td>{r['depth_m']:.1f}</td><td>{r['qc_pa']:,.0f}</td><td>{opt(r['u2_pa'], ',.0f').replace('unavailable', 'missing')}</td>"
        f"<td>{opt(r['qt_pa'], ',.0f')}</td><td>{opt(r['qn_pa'], ',.0f')}</td>"
        f"<td>{opt(r['rf_percent'], '.6f')}</td><td>{opt(r['bq'], '.6f')}</td><td>{esc(r['status'])}</td></tr>"
        for r in cr)

    def u2(value):
        return "missing" if value is None else f"{value:,.0f}"

    reader_rows = "".join(
        f"<tr><td>{esc(name)}</td><td>{z:.2f}</td><td>{q:,.0f}</td><td>{f:,.0f}</td><td>{u2(p)}</td></tr>"
        for name, sounding in (("GEF", gef), ("AGS4", ags))
        for z, q, f, p in zip(sounding["depth_m"], sounding["qc_pa"], sounding["fs_pa"], sounding["u2_pa"]))
    rigid_rows = "".join(
        f"<tr><td>{z:.1f}</td><td>{f:.1f}</td><td>{fm:.1f}</td><td>{rm:.1f}</td><td>{fl}</td>"
        f"<td>{sh:.1f}</td><td>{bm:.1f}</td></tr>" for (z, f), fm, rm, fl, sh, bm in zip(
            data["inputs"]["rigid_nodes"], rg["forward_moment_kn_m"], rg["reverse_moment_kn_m"],
            rg["reversal_flags"], rg["shear_kn"], rg["bending_moment_kn_m"]))
    axial_rows = "".join(
        f"<tr><td>{esc(label)}</td><td>{esc(formula)}</td><td>{ax[key]:,.3f}</td></tr>" for key, label, formula in (
            ("internal_friction_kn", "Internal friction [kN]", "5,000 x 1.9 / 2.0"),
            ("full_base_bearing_kn", "Full-base bearing [kN]", "2,000 x pi x 1.0^2"),
            ("annulus_bearing_kn", "Annulus bearing [kN]", "3,000 x pi (1.0^2 - 0.95^2)"),
            ("open_end_bearing_kn", "Open-end bearing [kN]", "min(4,750 + 918.916, 6,283.185)"),
            ("closed_compression_kn", "Closed compression [kN]", "5,000 + 6,283.185 - 500"),
            ("open_compression_kn", "Open compression [kN]", "5,000 + 5,668.916 - 500"),
            ("uplift_kn", "Uplift [kN]", "5,000 + 500 + min(1,000, 4,750)"),
            ("installation_resistance_kn", "Installation resistance [kN]", "5,000 + 4,750 + 918.916"),
            ("suction_differential_kpa", "Suction differential [kPa]", "(10,668.916 - 500) / (pi 0.95^2)"),
        ))
    mixed_rows = "".join(
        f"<tr><td>{k}</td><td>{esc(p['type'])}</td><td>{p['thickness_m']:.1f}</td><td>{p['sigma_v_kpa']:.0f}</td>"
        f"<td>{p['coefficient']:.5f}</td><td>{p['unit_friction_kpa']:.3f}</td><td>{yes[p['limited']]}</td>"
        f"<td>{p['shaft_kn']:.3f}</td></tr>" for k, p in enumerate(pl["per_layer"], start=1))
    sand_rows = "".join(
        f"<tr><td>{p['sigma_v_kpa']:.0f}</td><td>{p['unit_friction_kpa']:.1f}</td><td>{yes[p['friction_limited']]}</td>"
        f"<td>{p['unit_bearing_kpa']:.0f}</td><td>{yes[p['bearing_limited']]}</td></tr>" for p in data["sand_sweep"])
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    layer_rows = "".join(
        f"<tr><td>{k}</td><td>{p['thickness_m']:.1f}</td><td>{p['su_kpa']:.0f}</td><td>{p['sigma_v_kpa']:.0f}</td>"
        f"<td>{p['su_kpa'] / p['sigma_v_kpa']:.3f}</td><td>{p['alpha']:.5f}</td><td>{p['unit_friction_kpa']:.3f}</td>"
        f"<td>{p['shaft_kn']:.3f}</td></tr>" for k, p in enumerate(w["per_layer"], start=1))
    sweep_rows = "".join(
        f"<tr><td>{p['psi']:.2f}</td><td>{p['alpha']:.5f}</td><td>{p['unit_friction_kpa']:.3f}</td>"
        f"<td>{p['shaft_kn']:.1f}</td><td>{p['total_kn']:.1f}</td></tr>" for p in data["psi_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Geotechnical module report: pile capacity, resistance components and CPT readers</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Geotechnical module report: pile capacity, resistance components and CPT readers</h1>
<p>Shaft friction by the alpha method in clay and the beta method with limiting values in sand, tip bearing and their sum; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic 1.0 m closed-ended pile, 20 m in uniform clay with S<sub>u</sub> 50 kPa and &sigma;'<sub>v</sub> 100 kPa, the axial compression capacity is {s['total_capacity_kn']:.3f} kN: shaft {s['skin_friction_kn']:.3f} kN at &alpha; {s['alpha']:.5f}, tip {s['end_bearing_kn']:.3f} kN [H]. The same pile through three synthetic layers (30 m) has {m['total_capacity_kn']:.3f} kN [H]. These are unfactored capacities; no factor of safety or resistance factor is applied, and no design is accepted here. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found two defects, now fixed. <code>alpha_method_capacity</code> did not check the diameter: D = -1 m returned a capacity of -1,868.012 kN and NaN returned NaN. <code>alpha_method_capacity_multilayer</code> did not check layer thickness: a -10 m layer subtracted its friction from the shaft, and a NaN layer made the whole result NaN. Both are now refused. Four further findings are recorded in section 8.</p>
<p>Revision B adds <code>piles</code>. A synthetic 1.0 m open-ended pile with a 0.025 m wall, 30 m through clay over medium dense sand over dense sand, has an axial compression capacity of {mx['total_capacity_kn']:.3f} kN: shaft {mx['skin_friction_kn']:.3f} kN and an {esc(mx['tip_condition'])} tip of {mx['end_bearing_kn']:.3f} kN [H]. The dense-sand friction and bearing are both at their Table 1 limits. Closed-ended, the same pile has {mc['total_capacity_kn']:.3f} kN. <code>tip_resistance</code> accepted a negative diameter (D = -1 m gave +78.540 kN, because the square hides the sign), a negative unit bearing (-100 kPa gave -78.540 kN) and a NaN shaft friction (the plugged value was returned silently); these are now refused (F7).</p>
<p>Revision C adds <code>pile_resistance</code>, the rigid-pile lateral and axial component kernels. With synthetic caller coefficients, the sand lateral resistance at z = 5 m is {lat['ultimate_kn_m']:.3f} kN/m (the shallow form governs), the explicit-pivot rigid pile with a load at 1 m and a pivot at 4 m has H = {rg['capacity_kn']:.3f} kN, and a 2.0 m tube with a 0.05 m wall has a closed compression of {ax['closed_compression_kn']:,.3f} kN and an open compression of {ax['open_compression_kn']:,.3f} kN [H]. Three input defects are fixed: an integer too large for a float raised <code>OverflowError</code> (F11), plain tuples in place of nodes raised <code>AttributeError</code> (F12) and finite inputs near 10<sup>308</sup> returned inf silently (F13). Each is now a <code>ValueError</code>.</p>
<p>Revision D adds the CPT file readers <code>gef_cpt</code> and <code>ags4_cpt</code>. A synthetic GEF sounding in MPa gives q<sub>c</sub> {gq[0]:,.0f} and {gq[1]:,.0f} Pa, drops the third row, which has a void q<sub>c</sub> (row index {gef['dropped_void_rows'][0]}) and keeps a void u<sub>2</sub> as missing, not zero. A synthetic AGS4 sounding with a MN/m2 and kN/m2 UNIT row gives q<sub>c</sub> {aq[0]:,.0f} Pa and takes its area ratio {ags['area_ratio']:.2f} from SCPG_CAR [H]. Three input defects are fixed: <code>cpt_from_gef_columns</code> read a boolean cell as 1 and raised <code>TypeError</code> for a text cell (F16), it read <code>area_ratio=True</code> as 1.0 (F17), and both readers raised <code>OverflowError</code> for an integer too large for a float (F18). Each is now the reader's own error, a <code>ValueError</code>.</p>
<p>Revision E adds the CPT interpretation module <code>cpt</code>. On a synthetic sounding in kPa with a = 0.8, <code>correct_cpt</code> gives q<sub>t</sub> {cr[0]['qt_pa']:,.0f} Pa, q<sub>n</sub> {cr[0]['qn_pa']:,.0f} Pa, R<sub>f</sub> {cr[0]['rf_percent']:.6f} % and B<sub>q</sub> {cr[0]['bq']:.6f} at 5 m, equal to the hand values of section 5 to 1e-12 [H, T]. The 15 m row has no u<sub>2</sub>; its corrected values stay unavailable and the row is {esc(cr[2]['status'])}. F20 is fixed: an infinite u<sub>2</sub> now reads <code>{esc(cc['f20_infinite_u2'])}</code>. The other <code>cpt</code> functions are inventoried in Table 3 but not worked by hand.</p>
<p>Revision F works <code>normalise_cpt</code> by hand on the same rows. At 5 m (q<sub>n</sub> 950 kPa, f<sub>s</sub> 20 kPa, &sigma;'<sub>v</sub> 40 kPa) the 1990 method (n = 1) gives Q<sub>tn</sub> {nc['1990'][0]['qtn']:.3f}, F<sub>r</sub> {nc['1990'][0]['fr_percent']:.3f} % and I<sub>c</sub> {nc['1990'][0]['ic']:.3f}; the 2009 method converges to n = {nc['2009'][0]['stress_exponent']:.3f}, Q<sub>tn</sub> {nc['2009'][0]['qtn']:.3f} and I<sub>c</sub> {nc['2009'][0]['ic']:.3f} [H, T]. Both I<sub>c</sub> values lie just above the 2.60 boundary, so the zone is 4 by either method; a decrease of 0.002 in I<sub>c</sub> would move the 1990 result to zone 5. No defect was found in <code>normalise_cpt</code> by these checks.</p>
<p>Revision G works <code>undrained_strength</code> and <code>sand_state</code>. With a caller cone factor N<sub>kt</sub> = 15, the 5 m and 10 m rows give S<sub>u</sub> = {cs_['undrained'][0]['value'] / 1e3:.3f} and {cs_['undrained'][1]['value'] / 1e3:.3f} kPa, and the 15 m row, without q<sub>n</sub>, stays unavailable [H, S]. Both normalised rows have I<sub>c</sub> above 1.6, so D<sub>r</sub> is NOT_EVALUATED, while &phi;' = {cs_['sand_rows'][0]['friction_angle']['value']:.3f}&deg; at 5 m is returned once the caller asserts all seven sand conditions. A synthetic clean-sand point with Q<sub>tn</sub> 100 and I<sub>c</sub> 1.5 gives D<sub>r</sub> = {cp['relative_density']['value']:.6f} and &phi;' = {cp['friction_angle']['value']:.3f}&deg; [H]. The review found and fixed one defect. F22: a NaN I<sub>c</sub> compared False with the I<sub>c</sub> &ge; 1.6 gate, so <code>sand_state</code> returned D<sub>r</sub> = 0.535 as EVALUATED for an unknown I<sub>c</sub>; it now raises ValueError [S, T].</p>
<p>Revision H works the drainage screen and the database export of <code>cpt</code>. With synthetic inputs v = 0.02 m/s, d = 0.0357 m and caller bands V &le; 0.3 drained and V &ge; 30 undrained (not a published calibration), the 5 m row gives V = {dh['cases'][0]['normalised_velocity']:.3f} (undrained) at c = 10<sup>-6</sup> m&sup2;/s and {dh['cases'][1]['normalised_velocity']:.3f} (partially drained) at 10<sup>-4</sup> m&sup2;/s; the 10 m row gives {dh['cases'][2]['normalised_velocity']:.4f} (drained) at 10<sup>-2</sup> m&sup2;/s; the 15 m row, without u<sub>2</sub>, stays NOT_EVALUATED [H, S]. <code>to_database_rows</code> writes {dx['row_count']} rows for the three points, each read back unchanged by <code>load_database</code>. The checks found no defect.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds about 40 modules: CPT interpretation, soil profiles, axial and lateral pile capacity, p-y curves, pile drivability, scour, slope stability, spudcan penetration, mudmats, gravity bases, anchors and liquefaction [S]. This report covers <code>pile_capacity</code>, the alpha-method axial capacity API, with one worked example, a three-layer case and an S<sub>u</sub>/&sigma;'<sub>v</sub> sweep (revision A), and the kernels in <code>piles</code> for clay, sand and mixed profiles with a three-layer worked example and a dense-sand &sigma;'<sub>v</sub> sweep (revision B), and the rigid-pile resistance components in <code>pile_resistance</code> (revision C). The other modules are not covered by this revision and are listed as follow-up work on issue #7103.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The method and the default N<sub>c</sub> carry the sources the module docstrings name [S]; the API RP 2GEO clause numbers have not been checked against a held edition here.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Pile diameter; embedded length</td><td>1.0; 20</td><td>m</td><td>[H]</td></tr>
<tr><td>S<sub>u</sub>; &sigma;'<sub>v</sub> (single layer)</td><td>50; 100</td><td>kPa</td><td>[H]</td></tr>
<tr><td>Layers (thickness, S<sub>u</sub>, &sigma;'<sub>v</sub>)</td><td>(10, 30, 60); (15, 60, 150); (5, 100, 80)</td><td>m, kPa, kPa</td><td>[H]</td></tr>
<tr><td>Wall thickness at the tip (open-ended case)</td><td>0.025</td><td>m</td><td>[H]</td></tr>
<tr><td>&alpha; = 0.5 &psi;<sup>-0.5</sup> (&psi; &le; 1), 0.5 &psi;<sup>-0.25</sup> (&psi; &gt; 1), &alpha; &le; 1.0</td><td>-</td><td>-</td><td>[S] API RP 2GEO Sec. 8.1.3, as the module docstring states</td></tr>
<tr><td>End bearing factor N<sub>c</sub></td><td>9.0</td><td>-</td><td>[S] API RP 2A-WSD 21st ed. (2000) with Supplement 3 (2007), Eq. 6.4.2-3, recorded in <code>citations/edition_evidence.yaml</code>, as the module docstring states</td></tr>
<tr><td>Mixed profile (type, thickness, &sigma;'<sub>v</sub>)</td><td>clay 10 m, S<sub>u</sub> 30 kPa, 40 kPa; medium dense sand 10 m, 120 kPa; dense sand 10 m, 280 kPa</td><td>m, kPa</td><td>[H]</td></tr>
<tr><td>Medium dense sand: &beta;; f<sub>lim</sub></td><td>0.37; 81</td><td>-; kPa</td><td>[S] API RP 2GEO (2011) Sec. 8.1.4, Table 1, as <code>piles.SAND_TABLE_1</code> states</td></tr>
<tr><td>Dense sand: &beta;; f<sub>lim</sub>; N<sub>q</sub>; q<sub>lim</sub></td><td>{dp['beta']:.2f}; {dp['limiting_friction_kpa']:.0f}; {dp['nq']:.0f}; {dp['limiting_bearing_kpa']:,.0f}</td><td>-; kPa; -; kPa</td><td>[S] API RP 2GEO (2011) Sec. 8.1.4, Table 1, as <code>piles.SAND_TABLE_1</code> states</td></tr>
<tr><td>Sand lateral point (z, D, &sigma;', C1, C2, C3)</td><td>5.0, 2.0, 50, 3, 2, 40</td><td>m, m, kPa, -, -, -</td><td>[H] caller coefficients, not code values</td></tr>
<tr><td>Capped sand friction (&sigma;', &delta;, K, limit)</td><td>100 and 200, 30, 0.8, 50</td><td>kPa, deg, -, kPa</td><td>[H] caller values, not code values</td></tr>
<tr><td>Cohesive friction knots (strength, friction)</td><td>(0, 0); (50, 25); (100, 40); queried at 75</td><td>kPa</td><td>[H]</td></tr>
<tr><td>Rigid-pile nodes (z, F); load depth; pivot depth</td><td>(0, 5); (2, 10); (4, 10); (6, 10); 1.0; 4.0</td><td>m, kN; m; m</td><td>[H]</td></tr>
<tr><td>Tube section (D, wall, bulkhead area, extra perimeter)</td><td>2.0, 0.05, 0, 0</td><td>m, m, m&sup2;, m</td><td>[H]</td></tr>
<tr><td>Axial inputs (outer friction, full and annulus bearing, pile and plug weight)</td><td>5,000; 2,000; 3,000; 500; 1,000</td><td>kN; kPa; kPa; kN; kN</td><td>[H]</td></tr>
<tr><td>GEF sounding (depth; q<sub>c</sub>; f<sub>s</sub>; u<sub>2</sub>), void -999</td><td>(1, 2, 3); (1.5, 3.0, -999); (0.02, 0.045, 0.05); (0.1, -999, 0.2); area ratio 0.8 given by the caller</td><td>m; MPa</td><td>[H]</td></tr>
<tr><td>AGS4 sounding CPT01, test 1 (SCPT_DPTH; SCPT_RES; SCPT_FRES; SCPT_PWP2; SCPG_CAR)</td><td>(1.00, 2.00); (2.50, 3.00); (30, 40); (50, 65); 0.80</td><td>m; MN/m2; kN/m2; kN/m2; -</td><td>[H]</td></tr>
<tr><td>Pressure unit factors to Pa (MN/m2 and MPa 10<sup>6</sup>, kN/m2 and kPa 10<sup>3</sup>)</td><td>-</td><td>-</td><td>SI definitions, as <code>PRESSURE_TO_PA</code> states</td></tr>
<tr><td>Open-ended tip: lesser of plugged and unplugged</td><td>-</td><td>-</td><td>[S] API RP 2GEO Sec. 8.1.2, as <code>piles.tip_resistance</code> states</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<p>Revision G inputs: N<sub>kt</sub> 15 [H], a caller value inside the typical 10 to 18 range that G22 p. 41 gives for information only, as the module docstring cites it; the clean-sand point Q<sub>tn</sub> 100 and I<sub>c</sub> 1.5 [H]; the D<sub>r</sub> constant 350 and the &phi;' constants 17.6 and 11 [S], G22 pp. 49 and 53 as the module docstring cites them. The guide was not re-opened for this report.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>&psi; = S<sub>u</sub> / &sigma;'<sub>v</sub>; &alpha; as in Table 2; f = &alpha; S<sub>u</sub>; shaft Q<sub>f</sub> = &pi; D &Sigma; f<sub>i</sub> t<sub>i</sub>; tip Q<sub>p</sub> = N<sub>c</sub> S<sub>u,tip</sub> &pi; D&sup2; / 4 for a closed or plugged tip. An open-ended pile with a stated wall takes the lesser of Q<sub>p</sub> and the unplugged value Q<sub>p</sub> (1 - r&sup2;) + Q<sub>f</sub> r, r = 1 - 2 t<sub>w</sub> / D. Q = Q<sub>f</sub> + Q<sub>p</sub> [S]. In sand (<code>piles</code>), f = min(&beta; &sigma;'<sub>v</sub>, f<sub>lim</sub>) and q = min(N<sub>q</sub> &sigma;'<sub>v</sub>, q<sub>lim</sub>) with the Table 1 values; <code>axial_capacity</code> sums the shaft over clay and sand layers and takes the tip from the last layer through <code>tip_resistance</code> [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>pile_capacity</code>, <code>piles</code>, <code>pile_resistance</code>, <code>gef_cpt</code>, <code>ags4_cpt</code>, <code>cpt</code>, <code>pile_drivability</code>, <code>pipeline_scour</code> and <code>monopile_scour_lateral</code>.</p>
<p><b>Pile drivability (revision I).</b> <code>pile_drivability</code> is a Smith lumped-mass model of one hammer blow, with FHWA GEC 12, Volume II, Section 12.3 named as its physical basis in the module docstring; that document was not re-opened for this report. <code>uniform_pile</code> divides a rod of length L into N springs of stiffness E A / dx, dx = L / N, joining N + 1 masses ρ A dx with half masses at the head and toe. The ram starts at √(2 E<sub>h</sub> / m<sub>h</sub>) on an elastic cushion that carries compression only. Each shaft segment and the toe carry an elastic-plastic Smith element (stiffness R<sub>u</sub> / quake, damping J) with no default quake. The time step must not exceed 0.1 √(m / k) over the pile springs, the cushion and each soil element. Each step solves the midpoint momentum balance by Newton iteration, and the energy ledger (kinetic, elastic, plastic and damping work) is evaluated separately from the motion, so its residual measures the scheme [S].</p>
<h2 id="s5">5. Worked example</h2>
<p>Single layer: &psi; = 50 / 100 = 0.5; &alpha; = 0.5 &times; 0.5<sup>-0.5</sup> = 0.5 &times; 1.414214 = {s['alpha']:.5f}; f = 0.707107 &times; 50 = {s['unit_skin_friction_kpa']:.3f} kPa. Shaft &pi; &times; 1.0 &times; 20 &times; 35.355 = {s['skin_friction_kn']:.3f} kN; tip 9 &times; 50 &times; &pi; / 4 = {s['end_bearing_kn']:.3f} kN; Q = {s['total_capacity_kn']:.3f} kN [H].</p>
<p>Open-ended with a 0.025 m wall: r = 0.95; unplugged 353.429 &times; (1 - 0.9025) + 2,221.441 &times; 0.95 = 2,144.829 kN, which exceeds the plugged 353.429 kN, so the tip is {esc(wl['tip_condition'])} and Q = {wl['total_capacity_kn']:.3f} kN [H].</p>
<table><thead><tr><th>Layer</th><th>Thickness [m]</th><th>S<sub>u</sub> [kPa]</th><th>&sigma;'<sub>v</sub> [kPa]</th><th>&psi; [-]</th><th>&alpha; [-]</th><th>f [kPa]</th><th>Shaft [kN]</th></tr></thead><tbody>{layer_rows}</tbody></table>
<p class="caption">Table 4. Shaft friction by layer from the public API (D = 1.0 m).</p>
<p>Three layers: shaft {m['skin_friction_kn']:.3f} kN, the sum of Table 4; tip 9 &times; 100 &times; &pi; / 4 = {m['end_bearing_kn']:.3f} kN from the last layer; Q = {m['total_capacity_kn']:.3f} kN [H].</p>
<h3>Mixed clay and sand profile (revision B)</h3>
<p>Clay: &psi; = 30 / 40 = 0.75; &alpha; = 0.5 &times; 0.75<sup>-0.5</sup> = 0.57735; f = 17.321 kPa. Medium dense sand: f = 0.37 &times; 120 = 44.400 kPa, below 81 kPa. Dense sand: 0.46 &times; 280 = 128.800 kPa exceeds 96 kPa, so f = 96 kPa [H].</p>
<table><thead><tr><th>Layer</th><th>Type</th><th>Thickness [m]</th><th>&sigma;'<sub>v</sub> [kPa]</th><th>&alpha; or &beta; [-]</th><th>f [kPa]</th><th>Limit governs</th><th>Shaft [kN]</th></tr></thead><tbody>{mixed_rows}</tbody></table>
<p class="caption">Table 4a. Shaft friction by layer of the mixed profile (D = 1.0 m).</p>
<p>Tip in dense sand: 40 &times; 280 = 11,200 kPa exceeds 10,000 kPa, so q = 10,000 kPa and the plugged tip is 10,000 &times; &pi; / 4 = {mc['end_bearing_kn']:.3f} kN. With the 0.025 m wall, r = 0.95 and the unplugged tip is 7,853.982 &times; 0.0975 + {mx['skin_friction_kn']:,.3f} &times; 0.95 = {mx['end_bearing_kn']:,.3f} kN, less than plugged, so the tip is {esc(mx['tip_condition'])} and Q = {mx['total_capacity_kn']:,.3f} kN [H].</p>
<h3>Rigid-pile resistance components (revision C)</h3>
<p>Sand lateral: shallow (3 &times; 5 + 2 &times; 2) &times; 50 = {lat['shallow_kn_m']:.3f} kN/m; deep 40 &times; 2 &times; 50 = {lat['deep_kn_m']:.3f} kN/m; p<sub>u</sub> = {lat['ultimate_kn_m']:.3f} kN/m. Capped friction: 0.8 &times; tan 30&deg; &times; 100 = {pr['capped_friction_kpa'][0]:.3f} kPa, below the 50 kPa limit; at 200 kPa, 92.376 kPa is capped to {pr['capped_friction_kpa'][1]:.3f} kPa. Curve friction at 75 kPa: 25 + (40 - 25) &times; 25 / 50 = {pr['curve_friction_kpa']:.3f} kPa [H].</p>
<p>Rigid pile: H = (5 &times; 4 + 10 &times; 2 + 10 &times; 0 + 10 &times; 2) / (4 - 1) = {rg['capacity_kn']:.3f} kN. The forward moments sum F (z - 1); the reverse sum from the toe flags the 6 m node as reversed. The signed forces sum to 15 kN, so the force residual is 15 - 20 = {rg['force_residual_kn']:.3f} kN and the moment residual is 5(-1) + 10(1) + 10(3) - 10(5) = {rg['moment_residual_kn_m']:.3f} kN m [H]. With a supplied pivot that is not the balanced one, the static moment at the toe is {rg['bending_moment_kn_m'][-1]:.3f} kN m, not zero.</p>
<table><thead><tr><th>z [m]</th><th>F [kN]</th><th>Forward M [kN m]</th><th>Reverse M [kN m]</th><th>Reversed</th><th>Shear [kN]</th><th>Static M [kN m]</th></tr></thead><tbody>{rigid_rows}</tbody></table>
<p class="caption">Table 4b. Explicit-pivot rigid-pile recurrence from the public API.</p>
<table><thead><tr><th>Component</th><th>Hand arithmetic</th><th>Value</th></tr></thead><tbody>{axial_rows}</tbody></table>
<p class="caption">Table 4c. Axial components of the 2.0 m tube with a 0.05 m wall (inner diameter 1.9 m).</p>
<h3>CPT file readers (revision D)</h3>
<p>GEF: q<sub>c</sub> 1.5 MPa &times; 10<sup>6</sup> = {gq[0]:,.0f} Pa; f<sub>s</sub> 0.045 MPa = {gef['fs_pa'][1]:,.0f} Pa; u<sub>2</sub> 0.1 MPa = {gef['u2_pa'][0]:,.0f} Pa. The third row (index 2, depth 3 m) has the void q<sub>c</sub> -999 and is dropped; the void u<sub>2</sub> at 2 m is kept as missing, so the corrected resistance there stays unavailable. The area ratio source is &quot;{esc(gef['area_ratio_source'])}&quot;, because the columns carry no cone surface quotient. AGS4: SCPT_RES 2.50 MN/m2 &times; 10<sup>6</sup> = {aq[0]:,.0f} Pa; SCPT_FRES 30 kN/m2 &times; 10<sup>3</sup> = {ags['fs_pa'][0]:,.0f} Pa; SCPG_CAR 0.80 from the parent SCPG record [H].</p>
<table><thead><tr><th>Reader</th><th>Depth [m]</th><th>q<sub>c</sub> [Pa]</th><th>f<sub>s</sub> [Pa]</th><th>u<sub>2</sub> [Pa]</th></tr></thead><tbody>{reader_rows}</tbody></table>
<p class="caption">Table 4d. Soundings read by <code>cpt_from_gef_columns</code> and <code>cpt_from_ags4_tables</code>.</p>
<h3>CPT corrections (revision E)</h3>
<p>The module applies q<sub>t</sub> = q<sub>c</sub> + u<sub>2</sub> (1 - a), q<sub>n</sub> = q<sub>t</sub> - &sigma;<sub>v</sub>, R<sub>f</sub> = 100 f<sub>s</sub> / q<sub>t</sub> and B<sub>q</sub> = (u<sub>2</sub> - u<sub>0</sub>) / q<sub>n</sub>, citing the CPT guide (seventh edition, 2022), qt on p. 23, Rf on p. 27 and qn and Bq on p. 31 [S]. At 5 m: q<sub>t</sub> = 1,000 + 200 &times; 0.2 = 1,040 kPa; q<sub>n</sub> = 1,040 - 90 = 950 kPa; R<sub>f</sub> = 100 &times; 20 / 1,040 = 1.923077 %; B<sub>q</sub> = (200 - 50) / 950 = 0.157895. At 10 m: q<sub>t</sub> = 2,000 + 300 &times; 0.2 = 2,060 kPa; q<sub>n</sub> = 2,060 - 180 = 1,880 kPa; R<sub>f</sub> = 100 &times; 30 / 2,060 = 1.456311 %; B<sub>q</sub> = (300 - 100) / 1,880 = 0.106383 [H]. &sigma;<sub>v</sub> and u<sub>0</sub> are synthetic inputs; the module estimates neither.</p>
<table><thead><tr><th>Depth [m]</th><th>q<sub>c</sub> [Pa]</th><th>u<sub>2</sub> [Pa]</th><th>q<sub>t</sub> [Pa]</th><th>q<sub>n</sub> [Pa]</th><th>R<sub>f</sub> [%]</th><th>B<sub>q</sub> [-]</th><th>Status</th></tr></thead><tbody>{cpt_rows}</tbody></table>
<p class="caption">Table 4e. <code>correct_cpt</code> on the synthetic sounding (&sigma;<sub>v</sub> 90, 180 and 270 kPa; u<sub>0</sub> 50, 100 and 150 kPa).</p>
<h3>CPT normalisation (revision F)</h3>
<p>The module applies R09 Eq. 2 for F<sub>r</sub> and Eqs. 5-7 for I<sub>c</sub>, Q<sub>tn</sub> and n respectively. Q<sub>tn</sub> = (q<sub>n</sub> / p<sub>a</sub>) (p<sub>a</sub> / &sigma;'<sub>v</sub>)<sup>n</sup>, F<sub>r</sub> = 100 f<sub>s</sub> / q<sub>n</sub>, I<sub>c</sub> = sqrt((3.47 - log Q<sub>tn</sub>)&sup2; + (log F<sub>r</sub> + 1.22)&sup2;) and n = 0.381 I<sub>c</sub> + 0.05 &sigma;'<sub>v</sub> / p<sub>a</sub> - 0.15 &le; 1, with p<sub>a</sub> = 100 kPa (G22 fig. 22 p. 29) [S]. At 5 m with n = 1: Q = 950 / 40 = 23.750; F<sub>r</sub> = 100 &times; 20 / 950 = 2.105 %; I<sub>c</sub> = sqrt((3.47 - 1.37566)&sup2; + (0.32331 + 1.22)&sup2;) = sqrt(4.38626 + 2.38181) = 2.602. With the 2009 exponent: Q<sub>tn</sub> = 9.5 &times; 2.5<sup>0.876343</sup> = 21.206; I<sub>c</sub> = sqrt(2.14354&sup2; + 1.54331&sup2;) = 2.641; and 0.381 &times; 2.641321 + 0.05 &times; 0.4 - 0.15 = 0.876343, the exponent used, so n is the fixed point [H]. The test finds that fixed point by bisection, independently of the module's iteration, and agrees to 1e-9.</p>
<table><thead><tr><th>Depth [m]</th><th>Method</th><th>n [-]</th><th>Q<sub>tn</sub> [-]</th><th>F<sub>r</sub> [%]</th><th>I<sub>c</sub> [-]</th><th>Zone</th><th>Status</th></tr></thead><tbody>{norm_rows}</tbody></table>
<p class="caption">Table 4f. <code>normalise_cpt</code> on the revision E rows; the 15 m row has no u<sub>2</sub> and stays unavailable.</p>
<h3>Undrained strength and sand state (revision G)</h3>
<p>S<sub>u</sub> = q<sub>n</sub> / N<sub>kt</sub>, evaluated only with <code>undrained=True</code>: 950 / 15 = {cs_['undrained'][0]['value'] / 1e3:.3f} kPa at 5 m and 1,880 / 15 = {cs_['undrained'][1]['value'] / 1e3:.3f} kPa at 10 m. With <code>undrained=False</code> the 5 m row returns {esc(cs_['undrained_not_confirmed']['status'])} ({esc(cs_['undrained_not_confirmed']['reason'])}) [H, S].</p>
<table><thead><tr><th>Depth [m]</th><th>S<sub>u</sub> [kPa]</th><th>Status</th><th>Reason</th></tr></thead><tbody>{su_rows}</tbody></table>
<p class="caption">Table 4g. <code>undrained_strength</code> on the revision E rows with N<sub>kt</sub> 15.</p>
<p>D<sub>r</sub> = sqrt(Q<sub>tn</sub> / 350) for I<sub>c</sub> &lt; 1.6 and &phi;' = 17.6 + 11 log<sub>10</sub> Q<sub>tn</sub>, with all seven sand conditions asserted by the caller. At 5 m: &phi;' = 17.6 + 11 log<sub>10</sub> {cs_['sand_rows'][0]['qtn']:.3f} = {cs_['sand_rows'][0]['friction_angle']['value']:.3f}&deg;. Clean-sand point: sqrt(100 / 350) = {cp['relative_density']['value']:.6f}; 17.6 + 11 &times; 2 = {cp['friction_angle']['value']:.3f}&deg;. With <code>clean=False</code> both estimates are unavailable ({esc(cs_['not_clean_reason'])}) [H, S].</p>
<table><thead><tr><th>Depth [m]</th><th>Q<sub>tn</sub> [-]</th><th>I<sub>c</sub> [-]</th><th>D<sub>r</sub> status</th><th>&phi;' [deg]</th><th>Reason</th></tr></thead><tbody>{sand_rows}</tbody></table>
<p class="caption">Table 4h. <code>sand_state</code> on the revision F rows (2009 method); the conditions are asserted for the check, not established for this soil.</p>
<h3>Drainage screen and database export (revision H)</h3>
<p>V = v d / c: 0.02 &times; 0.0357 / 10<sup>-6</sup> = 714.000, at or above 30, undrained; 0.02 &times; 0.0357 / 10<sup>-4</sup> = 7.140, between 0.3 and 30, partially drained; 0.02 &times; 0.0357 / 10<sup>-2</sup> = 0.0714, at or below 0.3, drained [H]. Without bands the 5 m row keeps V = {dh['without_bands']['normalised_velocity']:.3f} and returns {esc(dh['without_bands']['status'])} ({esc(dh['without_bands']['reason'])}); with a horizontal basis against vertical bands it returns {esc(dh['basis_mismatch']['status'])} ({esc(dh['basis_mismatch']['reason'])}). <code>correct_partial_drainage</code> keeps the measured q<sub>n</sub> {dh['correction']['measured_resistance_pa'] / 1e3:.3f} kPa and returns no corrected value ({esc(dh['correction']['reason'])}) [S]. The bands, the coefficients and the rate are synthetic; they establish the arithmetic and the status rules only, not the drainage of any soil.</p>
<table><thead><tr><th>Depth [m]</th><th>c [m&sup2;/s]</th><th>V [-]</th><th>Regime</th><th>Status</th><th>Reason</th></tr></thead><tbody>{drain_rows}</tbody></table>
<p class="caption">Table 4i. <code>assess_drainage</code> on the revision E rows with the synthetic bands.</p>
<p>Per point the export holds 5 measured inputs, 3 stresses, 4 corrected values, 6 normalisation values, 8 drainage values, the drainage-corrected resistance (always NOT_EVALUATED), S<sub>u</sub>, D<sub>r</sub> and &phi;': 30 rows, so 90 for the three points. q<sub>t</sub> at 5 m is 1,000 + 200 (1 - 0.8) = 1,040 kPa; S<sub>u</sub> is the revision G value [H, S].</p>
<table><thead><tr><th>Export check</th><th>Value from the API</th></tr></thead><tbody>{export_rows}</tbody></table>
<p class="caption">Table 4j. <code>to_database_rows</code> on the three points with the revision H drainage checks and the revision G estimates.</p>
<h3>Pile drivability (revision I)</h3>
<p>Synthetic steel rod: L 10 m, A 0.01 m², E 2.0 × 10<sup>11</sup> Pa, ρ 7850 kg/m³, N 4. dx = 10 / 4 = 2.5 m; mass 7850 × 0.01 × 2.5 = 196.25 kg, so the nodes carry 98.125, 196.25, 196.25, 196.25 and 98.125 kg (785 kg in all); k = 2.0 × 10<sup>11</sup> × 0.01 / 2.5 = 8.0 × 10<sup>8</sup> N/m. The time-step bound is 0.1 √(98.125 / 8.0 × 10<sup>8</sup>) = {dvp['recommended_time_step_s']:.6e} s; the settling dwell is 2 Σ √((m<sub>i</sub> + m<sub>i+1</sub>) / k) = 2 (2 √(294.375 / 8.0 × 10<sup>8</sup>) + 2 √(392.5 / 8.0 × 10<sup>8</sup>)) = {dvp['settling_window_s']:.6e} s [H].</p>
<p>Free rod at 1 m/s at every node for 1 ms at 2 × 10<sup>-5</sup> s steps, no hammer and no soil: the springs stay unstretched, so every node moves 1 × 10<sup>-3</sup> m, every stress is 0 and the kinetic energy is 0.5 × 785 × 1² = {dvf['kinetic_j']:.3f} J. Ram on the free pile: m<sub>h</sub> 2000 kg, E<sub>h</sub> 10 kJ, cushion 1.0 × 10<sup>9</sup> N/m, 2 ms at 2 × 10<sup>-5</sup> s. The ram speed is √(2 × 10 000 / 2000) = √10 = {dvi['ram_velocity_m_s']:.6f} m/s and the initial energy is 10 000 J. With no soil, no external force acts, so the momentum stays 2000 × √10 = {2000 * math.sqrt(10):.6f} kg m/s; the API gives {dvi['momentum_end_kg_m_s']:.6f} kg m/s, and the largest ledger residual is {dvi['max_abs_residual_j']:.3e} J, at most 10<sup>-9</sup> of the input energy [H, S]. The peak cushion force and head stress in Table 4k come from the API and are not compared with a published wave-equation result.</p>
<table><thead><tr><th>Check</th><th>Value from the API</th></tr></thead><tbody>{drive_rows}</tbody></table>
<p class="caption">Table 4k. <code>uniform_pile</code> and <code>simulate</code> on the synthetic rod.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{drive_refusal_rows}</tbody></table>
<p class="caption">Table 4l. <code>pile_drivability</code> refusals (F23 and F24).</p>
<h3>Pipeline scour (revision J)</h3>
<p><code>pipeline_scour</code> gives the equilibrium scour depth below a pipe resting on sand, with flow at right angles to it, from the laboratory fits restated by Larsen, Fuhrman and Sumer (2016), J. Waterway, Port, Coastal, Ocean Eng. 142(5), public author version: S<sub>e</sub> = 0.6 D F with one standard deviation 0.2 D F (equations 4 and 13), m = U<sub>c</sub> / (U<sub>c</sub> + U<sub>m</sub>), KC = U<sub>m</sub> T / D, and F = 5/3 KC<sup>a</sup> exp(2.3 b) (equations 14 to 16; F = 1 for m above 0.7) [S].</p>
<p>Published example, D 0.3 m, U<sub>c</sub> 0.43 m/s, U<sub>m</sub> 0.86 m/s, T 10 s: m = 0.43 / 1.29 = 1/3 and KC = 0.86 &times; 10 / 0.3 = 28.667. With m &le; 0.4, a = 0.557 - 0.912 (1/3 - 0.25)&sup2; = 0.550667 and b = -1.14 + 2.24 (1/3 - 0.25)&sup2; = -1.124444, so F = {sce['wave_factor']:.6f} and S<sub>e</sub> = 0.6 &times; 0.3 &times; F = {sce['scour_depth_m']:.6f} m &plusmn; {sce['standard_deviation_m']:.6f} m. The source prints F 0.80, S<sub>e</sub>/D 0.48 &plusmn; 0.16 and S<sub>e</sub> 0.14 &plusmn; 0.05 m from unrounded velocities (m 0.34, KC 28.5); the API agrees with the printed values to their two figures [H, S]. Current alone (U<sub>c</sub> 0.5 m/s): m = 1, F = 1 and S<sub>e</sub> = 0.6 &times; 0.3 = 0.180 m &plusmn; 0.060 m. Waves alone (U<sub>m</sub> 0.75 m/s, T 10 s): KC = 25, a = 0.557 - 0.912 / 16 = 0.5 and b = -1.14 + 2.24 / 16 = -1, so S/D = 0.6 &times; 5/3 &times; KC<sup>0.5</sup> e<sup>-2.3</sup> = 0.100259 &radic;25 = {scw['scour_depth_m'] / 0.3:.6f}, the square-root form of the waves-only fit [H].</p>
<table><thead><tr><th>Case</th><th>m [-]</th><th>KC [-]</th><th>F [-]</th><th>S<sub>e</sub> [m]</th><th>Std. dev. [m]</th><th>KC in checked range</th></tr></thead><tbody>{scour_rows}</tbody></table>
<p class="caption">Table 4m. <code>pipeline_equilibrium_scour</code> on the 0.3 m pipe.</p>
<table><thead><tr><th>Wave factor at KC 28.5</th><th>F [-]</th></tr></thead><tbody>{scour_edge_rows}</tbody></table>
<p class="caption">Table 4n. <code>wave_factor</code> at the branch edges of the source fit (F25).</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{scour_refusal_rows}</tbody></table>
<p class="caption">Table 4o. <code>pipeline_scour</code> refusals.</p>
<h3>Monopile lateral response with scour (revision K)</h3>
<p><code>monopile_scour_lateral</code> builds API sand p-y springs from the wedge and flow coefficients of Reese, Cox and Koop (1974), OTC 2080, removes the springs above the scour base and replaces depth in each backbone by the equivalent depth &sigma;'<sub>v</sub> / &gamma;'. &sigma;'<sub>v</sub> comes from <code>scour.post_scour_vertical_stress_kpa</code>: &gamma;' z' for general scour, and for a conical local hole &gamma;' z' plus the Boussinesq stress of the soil left above the base, q(r) = &gamma;' S<sub>d</sub> min((r - D/2) / S<sub>w</sub>, 1) [S]. The benchmark is the D = 3 m case of Shen et al. (2023), J. Mar. Sci. Eng. 11(1), 183, CC BY 4.0 [S].</p>
<p>Coefficients at &phi;' 30&deg; with k<sub>0</sub> = 0: &alpha; = 15&deg;, &beta; = 60&deg;, &beta; - &phi;' = 30&deg; and K<sub>a</sub> = tan&sup2; 30&deg; = 1/3, so C<sub>1</sub> = tan&sup2; 60&deg; tan 15&deg; / tan 30&deg; = 3 &radic;3 tan 15&deg; = {mo['reese_k0_zero_phi30'][0]:.6f}, C<sub>2</sub> = tan 60&deg; / tan 30&deg; - 1/3 = 3 - 1/3 = {mo['reese_k0_zero_phi30'][1]:.6f} and C<sub>3</sub> = (1/3)(tan<sup>8</sup> 60&deg; - 1) = 80/3 = {mo['reese_k0_zero_phi30'][2]:.6f} [H]. The Shen inputs (&phi;' 39&deg;, k<sub>0</sub> 0.4) are checked against an independent transcription of the same equations; agreement with the API RP 2A chart is not established [H, S]. General scour of 1.5 D = 4.5 m on the Shen pile moves the soil surface from 3.0 m to {mog['soil_top_m']:.1f} m below the head, so the node 10 m below the head has an equivalent depth of 10.0 - 7.5 = {mog['equivalent_depth_at_10m']:.6f} m (7.0 m unscoured), and &sigma;'<sub>v</sub> 2.5 m below the base is 10.4 &times; 2.5 = {mos['general_2.5m_kpa']:.3f} kPa [H].</p>
<p>Local hole, S<sub>d</sub> 4.5 m and S<sub>w</sub> 6 m: the stress is zero at the base, where the surcharge is zero at the pile face. Far below the hole the removed load acts as a point deficit: the ramp misses &int;<sub>0</sub><sup>6</sup> (1 - s/6) 2&pi; (1.5 + s) ds = 2&pi; &times; 10.5 m&sup2; and the pile disc &pi; &times; 1.5&sup2; m&sup2;, so &Delta;Q = 46.8 &times; 73.04 = {far_dq:.1f} kN, and at z' = 200 m &sigma;'<sub>v</sub> &asymp; 10.4 &times; 200 + 46.8 - 3 &Delta;Q / (2&pi; z'&sup2;) = {far_limit:.4f} kPa. The quadrature at 5000 &times; 360 steps gives {mos['far_field_refined_kpa']:.4f} kPa. The default 200 &times; 180 steps give {mos['far_field_default_kpa']:.4f} kPa: the deficit falls inside the first radial cell at that depth. The error is 0.002 % of &sigma;'<sub>v</sub>, and under 0.3 % at the 0.5 m to 19.5 m depths that the Shen pile uses (checked against 4000 &times; 720 steps while this revision was prepared) [H].</p>
<table><thead><tr><th>Quantity</th><th>Value</th></tr></thead><tbody>{mono_rows}</tbody></table>
<p class="caption">Table 4p. <code>reese_sand_coefficients</code>, <code>equivalent_depths</code> and <code>post_scour_vertical_stress_kpa</code> on the hand and Shen cases.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{mono_refusal_rows}</tbody></table>
<p class="caption">Table 4q. <code>monopile_scour_lateral</code> refusals (F26).</p>
<h3>Sediment motion and the pipeline scour screen (revision L)</h3>
<p><code>scour.critical_sediment_motion</code> turns a critical Shields parameter supplied by the caller into &tau;<sub>cr</sub> = &theta;<sub>cr</sub> (&rho;<sub>s</sub> - &rho;<sub>w</sub>) g d<sub>50</sub> and u<sub>*cr</sub> = &radic;(&tau;<sub>cr</sub> / &rho;<sub>w</sub>) (USACE HEC-RAS 2D Sediment Technical Reference Manual v6.4.1, 2023, section 2.14.1 equation 132 and section 2.13.1). <code>scour.critical_current_velocity</code> gives the mean incipient-transport current U<sub>crit</sub> = 31.08 &radic;&theta;<sub>cr</sub> h<sup>1/6</sup> d<sub>50</sub><sup>1/3</sup> (FHWA-RD-03-052, 2005, chapter 5, equation 3, SI). <code>scour.pipeline_scour_depth</code> reports KC = U<sub>w</sub> T / D, the current ratio and whether the steady current reaches U<sub>crit</sub>; it leaves every nonzero scour depth NOT_EVALUATED, because the module holds no qualified pipeline depth model (<code>pipeline_scour</code>, revision J, is the depth model) [S].</p>
<p>Synthetic inputs: d<sub>50</sub> 0.2 mm, &rho;<sub>s</sub> 2,650 kg/m&sup3;, &rho;<sub>w</sub> 1,025 kg/m&sup3;, &theta;<sub>cr</sub> 0.047 and g 9.81 m/s&sup2;, so &tau;<sub>cr</sub> = 0.047 &times; 1,625 &times; 9.81 &times; 0.0002 = {ssm['critical_shear_stress_pa']:.6f} Pa and u<sub>*cr</sub> = &radic;({ssm['critical_shear_stress_pa']:.6f} / 1,025) = {ssm['critical_shear_velocity_ms']:.6f} m/s. On a {ssi['pipeline']['pipe_od_m']:.1f} m pipe in 50 m with U<sub>c</sub> 0.3 m/s, U<sub>w</sub> 0.6 m/s and T 8 s: KC = 0.6 &times; 8 / 0.5 = {ssp['keulegan_carpenter']:.6f}, the current ratio is 0.3 / 0.9 = {ssp['current_wave_ratio']:.6f} and U<sub>crit</sub> = 31.08 &times; &radic;0.047 &times; 50<sup>1/6</sup> &times; 0.0002<sup>1/3</sup> = {ssp['critical_velocity_ms']:.6f} m/s, so the status is {esc(ssp['sediment_motion_status'])} against the 0.3 m/s current [H]. The FHWA relation comes from riverine bridge data; its use at 50 m in the sea is outside that data domain and is not established. &theta;<sub>cr</sub> 0.047 is a report input, not a qualified value for any sediment.</p>
<table><thead><tr><th>Quantity</th><th>Value</th></tr></thead><tbody>{screen_rows}</tbody></table>
<p class="caption">Table 4r. <code>critical_sediment_motion</code>, <code>critical_current_velocity</code> and <code>pipeline_scour_depth</code> on the synthetic inputs.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{screen_refusal_rows}</tbody></table>
<p class="caption">Table 4s. <code>scour.py</code> refusals (F27).</p>
<h3>HEC-18 pier scour screen (revision M)</h3>
<p><code>scour.monopile_scour_depth_hec18</code> applies FHWA-HIF-12-003 (HEC-18, 5th edition, April 2012), section 7.2, Eq. 7.3 with K<sub>1</sub> = K<sub>2</sub> = 1 for a circular pier without skew: y<sub>s</sub>/a = 2 K<sub>3</sub> (y<sub>1</sub>/a)<sup>0.35</sup> Fr<sub>1</sub><sup>0.43</sup>, Fr<sub>1</sub> = V<sub>1</sub> / &radic;(9.81 y<sub>1</sub>), capped by Eq. 7.2 at 2.4 for Fr<sub>1</sub> &le; 0.8 and 3.0 above. K<sub>3</sub> is 1.1 for clear water (Table 7.3) [S]. HEC-18 is a riverine bridge-pier method; for a marine monopile under waves and tide the value is a screen only, and its use there is not established.</p>
<p>Synthetic inputs, clear water: a 2 m pier in 10 m of flow at 1.5 m/s gives Fr<sub>1</sub> = 1.5 / &radic;98.1 = {hu['froude_number']:.6f}, y<sub>s</sub>/a = 2 &times; 1.1 &times; 5<sup>0.35</sup> &times; {hu['froude_number']:.6f}<sup>0.43</sup> = {hu['scour_to_diameter_ratio']:.6f} and y<sub>s</sub> = {hu['scour_depth_m']:.6f} m, below the cap. A 1 m pier at 5 m/s gives Fr<sub>1</sub> = {hk['froude_number']:.6f} and an uncapped y<sub>s</sub> of {hk['uncapped_scour_depth_m']:.6f} m, so the Eq. 7.2 cap of 2.4 governs and y<sub>s</sub> = {hk['scour_depth_m']:.3f} m [H]. Without flow the screen returns 0 m. With y<sub>1</sub>/a below 0.8 in subcritical flow the screen refuses, because the section 7.4 wide-pier correction needs the bed grain size.</p>
<table><thead><tr><th>Quantity</th><th>Value</th></tr></thead><tbody>{hec_rows}</tbody></table>
<p class="caption">Table 4t. <code>monopile_scour_depth_hec18</code> on the synthetic piers.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{hec_refusal_rows}</tbody></table>
<p class="caption">Table 4u. HEC-18 screen and shared-check refusals (F28).</p>
<h3>Legacy monopile scour and rock armour screens (revision N)</h3>
<p><code>scour.monopile_scour_depth</code> reports only the steady approach-current motion status. Its threshold is FHWA-RD-03-052 (2005), chapter 5, eq. 3 (SI): U<sub>crit</sub> = 31.08 &radic;&theta;<sub>cr</sub> h<sup>1/6</sup> d<sub>50</sub><sup>1/3</sup> [S]. For a synthetic 5 m pile in 30 m with d<sub>50</sub> 0.2 mm and a caller-supplied &theta;<sub>cr</sub> of 0.047, U<sub>crit</sub> = 31.08 &times; &radic;0.047 &times; 30<sup>1/6</sup> &times; 0.0002<sup>1/3</sup> = {lm['above']['critical_velocity_ms']:.6f} m/s, so 1.0 m/s is at or above the threshold and 0.5 m/s below it [H]. The nonzero scour depth is NOT_EVALUATED in both cases, because the module holds no qualified monopile depth model; being below the threshold does not exclude clear-water local scour. Without flow the depth is 0 m. The pile diameter is checked but does not enter the threshold.</p>
<p><code>scour.rock_armour_thickness</code> forms the stability number N<sub>s</sub> = U / &radic;(g d<sub>50</sub> (&rho;<sub>r</sub>/&rho;<sub>w</sub> - 1)) and compares it with a limit the caller supplies; no limit or calibration is held. For U 1.5 m/s, d<sub>50</sub> 0.3 m, &rho;<sub>r</sub> 2650 kg/m<sup>3</sup>, &rho;<sub>w</sub> 1025 kg/m<sup>3</sup> and g 9.81 m/s<sup>2</sup>, N<sub>s</sub> = 1.5 / &radic;(9.81 &times; 0.3 &times; 1.585366) = {lr['pass']['stability_number']:.6f} [H]. It is within a supplied limit of 1.0 (PASS) and above one of 0.5 (FAIL). The nominal thickness is the layer count times d<sub>50</sub>, 2 &times; 0.3 = {lr['pass']['thickness_m']:.3f} m, not a minimum design thickness. The overall status stays NOT_EVALUATED: filter, grading, placement, waves and edge scour are outside the calculation. Without g, a limit and a layer count the function names the three missing inputs.</p>
<table><thead><tr><th>Quantity</th><th>Value</th></tr></thead><tbody>{legacy_rows}</tbody></table>
<p class="caption">Table 4v. <code>monopile_scour_depth</code> and <code>rock_armour_thickness</code> on the synthetic inputs.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{legacy_refusal_rows}</tbody></table>
<p class="caption">Table 4w. Legacy scour screen refusals.</p>
<h3>Soft-clay p-y backbone (revision O)</h3>
<p><code>py_curves.soft_clay_py</code> builds the Matlock (OTC 1204, 1970) soft-clay p-y backbone at caller displacements; the module docstring records the constants as checked against API RP 2A-WSD, 21st edition, 6.8.2 and 6.8.3 [S]. For a synthetic 1.0 m pile at 5 m in clay with S<sub>u</sub> 20 kPa, &gamma;' 6 kN/m<sup>3</sup>, &epsilon;<sub>50</sub> 0.02 and J 0.5: &sigma;'<sub>v</sub> = 30 kPa; p<sub>u</sub> = min((3 &times; 20 + 30) &times; 1.0 + 0.5 &times; 20 &times; 5, 9 &times; 20 &times; 1.0) = min(140, 180) = {sc['static']['ultimate_kn_m']:.3f} kN/m; y<sub>50</sub> = 2.5 &times; 0.02 &times; 1.0 = {sc['static']['y50_m']:.3f} m; z<sub>r</sub> = 6 &times; 1.0 / (6 &times; 1.0 / 20 + 0.5) = {sc['static']['transition_depth_m']:.3f} m [H]. The static curve is p = 0.5 p<sub>u</sub> (y/y<sub>50</sub>)<sup>1/3</sup> up to p<sub>u</sub> at 8 y<sub>50</sub>. The cyclic curve is capped at 0.72 p<sub>u</sub> to 3 y<sub>50</sub> and falls linearly to 0.72 p<sub>u</sub> z/z<sub>r</sub> = {sc['cyclic']['resistances_kn_m'][-1]:.3f} kN/m at 15 y<sub>50</sub>, because the 5 m depth is above z<sub>r</sub> [H]. With N 100 and a strength exponent 0.1, <code>degradation_factor</code> gives 100<sup>-0.1</sup> = {sc['degraded']['strength_factor']:.6f}; p<sub>u</sub> becomes {sc['degraded']['ultimate_kn_m']:.3f} kN/m and y<sub>50</sub>, scaled by (p<sub>u,N</sub>/p<sub>u,1</sub>) over the stiffness factor 100<sup>-0.2</sup>, becomes {sc['degraded']['y50_m']:.6f} m [H]. The exponents are caller inputs; no calibration is held. The other <code>py_curves</code> functions (<code>clay_tz</code>, <code>clay_qz</code>, <code>clay_tz_kraft</code>, <code>assemble_py_family</code>, <code>solve_lateral_pile</code>) are inventoried, not worked, in this revision.</p>
<table><thead><tr><th>y [m]</th><th>y/y<sub>50</sub> [-]</th><th>p static [kN/m]</th><th>p cyclic [kN/m]</th></tr></thead><tbody>{scy_rows}</tbody></table>
<p class="caption">Table 4x. <code>soft_clay_py</code> on the synthetic soft-clay case, static and cyclic.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{scy_refusal_rows}</tbody></table>
<p class="caption">Table 4y. Soft-clay p-y refusals (F30).</p>
<h3>Axial t-z and Q-z backbones (revision P)</h3>
<p><code>py_curves.clay_tz</code> and <code>clay_qz</code> scale a caller table of (z/D, t/t<sub>ult</sub>) or (z/D, q/q<sub>ult</sub>) pairs by the diameter and the ultimate stress; the module embeds no API RP 2GEO table, and table conformance is NOT_EVALUATED [S]. The tables here are synthetic. For D = {axci['clay_tz']['diameter_m']:g} m and t<sub>ult</sub> = {axci['clay_tz']['ultimate_kpa']:g} kPa, the pairs (0.005, 0.5) and (0.01, 1) and the residual 0.8 t<sub>ult</sub> at z/D 0.02 give z = 0.004, 0.008 and 0.016 m at t = 25, 50 and 40 kPa [H]. The t-z curve is odd-symmetric; the Q-z curve carries compression only, so q = {axc['clay_qz']['resistance_at_negative_kpa']:g} kPa at z = &minus;0.01 m, and q<sub>ult</sub> = 900 kPa with (0.02, 0.5) and (0.1, 1) gives z = 0.016 and 0.08 m at q = 450 and 900 kPa [H]. <code>clay_tz_kraft</code> evaluates z = t D / (2 G) ln[(R &minus; R<sub>f</sub> t/t<sub>ult</sub>) / (1 &minus; R<sub>f</sub> t/t<sub>ult</sub>)], the expression the module docstring cites from the public OpenPile <code>kraft_modification</code> [S]; that source was not re-opened for this report. With G = 5000 kPa, R = 10 and R<sub>f</sub> = 0.9: z = 0.002 ln(9.55/0.55) = {axck[1]:.6f} m at t/t<sub>ult</sub> 0.5 and z = 0.004 ln 91 = {axck[2]:.6f} m at peak, with the residual 0.8 t<sub>ult</sub> 0.01 m beyond the peak [H]. With N 100 and exponents 0.1 and 0.2, the degraded t-z curve has t &times; 100<sup>-0.1</sup> and z &times; 100<sup>0.1</sup> [H]. R, R<sub>f</sub>, G and the residual are caller inputs; no calibration is held. <code>assemble_py_family</code> and <code>solve_lateral_pile</code> are inventoried, not worked, in this revision.</p>
<table><thead><tr><th>Curve</th><th>z [m]</th><th>t or q [kPa]</th></tr></thead><tbody>{axc_rows}</tbody></table>
<p class="caption">Table 4z. Axial backbones on the synthetic tables.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{axc_refusal_rows}</tbody></table>
<p class="caption">Table 4aa. Axial backbone refusals (F31 to F33).</p>
<h3>p-y family assembly (revision Q)</h3>
<p><code>py_curves.assemble_py_family</code> places each station in its layer (an interface belongs to the deeper layer), integrates &gamma;' through the layers above for &sigma;'<sub>v</sub> and calls <code>soft_clay_py</code> with that stress [S]. The synthetic profile has su 20 kPa, &gamma;' 6 kN/m<sup>3</sup>, &epsilon;<sub>50</sub> 0.02 over 0 to 5 m and su 40 kPa, &gamma;' 8 kN/m<sup>3</sup>, &epsilon;<sub>50</sub> 0.01 over 5 to 15 m, J 0.5 and D 1 m. By hand: at 2 m &sigma;' = 12 kPa and p<sub>u</sub> = min(72 + 20, 180) = 92 kN/m, so p(0.05 m) = 0.5 &times; 92 = 46 kN/m at y<sub>50</sub> = 0.05 m; at 5 m &sigma;' = 30 kPa and p<sub>u</sub> = min(150 + 100, 360) = 250 kN/m; at 10 m &sigma;' = 70 kPa and the 9 su D cap of 360 kN/m governs (390 by the shallow form); at 15 m &sigma;' = 110 kPa and p<sub>u</sub> = 360 kN/m. Layered wedge mechanisms are NOT_EVALUATED, as the module states.</p>
<table><thead><tr><th>z [m]</th><th>Layer</th><th>p [kN/m] at y = {pyf_y} m</th></tr></thead><tbody>{pyf_rows}</tbody></table>
<p class="caption">Table 4ab. Static p-y family on the synthetic two-layer profile.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{pyf_refusal_rows}</tbody></table>
<p class="caption">Table 4ac. Family assembly refusals (F34).</p>
<h3>Liquefaction triggering (revision R)</h3>
<p><code>liquefaction</code> holds the Seed-Idriss simplified procedure with Youd et al. (2001) named as its basis in the module docstring; that paper was not re-opened for this report. The module has five public functions. Its four scalar functions are <code>stress_reduction_factor</code> (r<sub>d</sub> = 1 &minus; 0.00765 z to 9.15 m, 1.174 &minus; 0.0267 z to 23 m, 0.744 &minus; 0.008 z to 30 m, 0.5 beyond), <code>cyclic_stress_ratio</code> (CSR = 0.65 a<sub>max</sub>/g &times; &sigma;<sub>v</sub>/&sigma;'<sub>v</sub> &times; r<sub>d</sub>), <code>cyclic_resistance_ratio_75</code> (CRR<sub>7.5</sub> = 1/(34 &minus; N) + N/135 + 50/(10 N + 45)<sup>2</sup> &minus; 1/200 for N = (N<sub>1</sub>)<sub>60cs</sub> below 30, else the cap 2.0) and <code>magnitude_scaling_factor</code> (MSF = 10<sup>2.24</sup> / M<sub>w</sub><sup>2.56</sup>, Youd et al. (2001) Eq. 24 as given in the Caltrans Geotechnical Manual, Liquefaction Evaluation, January 2020, Appendix B, revision AH). The fifth function, <code>assess_liquefaction</code>, gives FS = CRR<sub>7.5</sub> / CSR &times; MSF &times; K<sub>&sigma;</sub> per layer. Only a susceptible layer is compared: a layer passes when FS meets or exceeds the required factor. A shortfall within the 1e-9 relative tolerance in <code>common/limits.py</code> also counts as equality. This allowance covers rounding only [S].</p>
<p>By hand at a<sub>max</sub> 0.25 g, M<sub>w</sub> 7.0 and a required factor of 1.2: MSF = 10<sup>2.24</sup> / 7<sup>2.56</sup> = {lqd['msf']:.6f}. At 6 m r<sub>d</sub> = 0.9541, CSR = 0.1625 &times; 110/70 &times; 0.9541 = 0.243636 and CRR<sub>7.5</sub> = 1/19 + 1/9 + 50/38025 &minus; 0.005 = 0.160058, so FS = 0.783580 and the layer fails. At 12 m r<sub>d</sub> = 0.8536, CSR = 0.234740, CRR<sub>7.5</sub> = 0.291871 and FS = 1.483039. At 25 m (N 32) the capped FS of 14.665907 is informational. Clean sand with N &ge; 30 is excluded from triggering. The r<sub>d</sub> branches do not meet exactly: at 9.15 m the two forms give 0.9300025 and 0.929695, at 23 m 0.5599 and 0.5600, at 30 m 0.504 and 0.5; the module takes the lower-depth form at each edge ({', '.join(f"{lqd['rd_edges'][z]:.7f}" for z in ('9.15', '23.0', '30.0'))}) [S, H].</p>
<table><thead><tr><th>z [m]</th><th>r<sub>d</sub> [-]</th><th>CSR [-]</th><th>CRR<sub>7.5</sub> [-]</th><th>FS [-]</th><th>Fails the required factor 1.2</th></tr></thead><tbody>{lq_rows}</tbody></table>
<p class="caption">Table 4ad. Liquefaction triggering on the synthetic three-layer profile; screening status {esc(lqd['screening_status'])}, governing layer at {lqd['governing_depth_m']:.1f} m.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{lq_refusal_rows}</tbody></table>
<p class="caption">Table 4ae. Liquefaction refusals (F35).</p>
<h3>Gravity anchor sliding and bearing (revision S)</h3>
<p><code>gravity_anchor_sliding</code> holds one term per function, with API RP 2GEO (2011) Sec. 7.5 and DNV Classification Note 30.4 (1992) Sec. 4 named as its basis in the module docstring; neither document was re-opened for this report [S]. The terms are W' = (m &minus; &rho;<sub>w</sub> V) g; H = T cos &theta; and V = T sin &theta; for a line at &theta; above the horizontal; H<sub>f</sub> = max(0, (W' &minus; V) tan &phi;'); K<sub>p</sub> = tan<sup>2</sup>(45&deg; + &phi;'/2) and K<sub>rd</sub> = K<sub>p</sub> &minus; 1/K<sub>p</sub>; H<sub>s</sub> = &frac12; K<sub>rd</sub> &gamma;' D<sup>2</sup> B on the embedded front face; undrained H<sub>u</sub> = s<sub>u</sub> A' and Q<sub>u</sub> = s<sub>u</sub> N<sub>c</sub> K<sub>c</sub> A', with N<sub>c</sub> and K<sub>c</sub> caller inputs; and the ratio resistance / load [S]. By hand for a synthetic 200 t anchor displacing 50 m<sup>3</sup> in water of 1.025 t/m<sup>3</sup> with g 9.80665 m/s<sup>2</sup>: W' = 148.75 &times; 9.80665 = {gad['submerged_weight_kn']:.3f} kN. A 500 kN line at 10&deg; gives H = {gad['horizontal_kn']:.3f} kN and V = {gad['uplift_kn']:.3f} kN. Drained at &phi;' 30&deg;: H<sub>f</sub> = (W' &minus; V) / &radic;3 = {gad['base_friction_kn']:.3f} kN, K<sub>p</sub> = 3, K<sub>rd</sub> = 8/3 and, for D 1 m, B 5 m and &gamma;' 9 kN/m<sup>3</sup>, H<sub>s</sub> = &frac12; &times; 8/3 &times; 9 &times; 1 &times; 5 = {gad['front_resistance_kn']:.3f} kN, so (H<sub>f</sub> + H<sub>s</sub>) / H = {gad['drained_factor_of_safety']:.3f}. Undrained at s<sub>u</sub> 10 kPa on A' 25 m<sup>2</sup>: H<sub>u</sub> = {gad['undrained_sliding_kn']:.3f} kN, so H<sub>u</sub> / H = {gad['undrained_factor_of_safety']:.3f}; with N<sub>c</sub> 5.14 and K<sub>c</sub> 1.0 as synthetic caller values, Q<sub>u</sub> = {gad['undrained_bearing_kn']:.3f} kN [H]. The ratios are not compared with a required factor of safety: the module holds none, and the code factors are not established here. Combined sliding and bearing, load inclination in the bearing factor and cyclic loading are outside the module [S].</p>
<table><thead><tr><th>Quantity</th><th>Value</th></tr></thead><tbody>{ga_rows}</tbody></table>
<p class="caption">Table 4af. Gravity anchor terms for the synthetic anchor.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{ga_refusal_rows}</tbody></table>
<p class="caption">Table 4ag. Gravity anchor refusals (F37).</p>
<h3>Drag anchors and suction caissons (revision T)</h3>
<p><code>anchors</code> holds three public functions. <code>drag_anchor_capacity</code> uses H = m W<sup>b</sup> with H and W in kips [S]. The attribution to NAVFAC SP-2209-OCN (February 2012) Eq. 7-2 and Table 7.5-1 and both coefficient pairs are assumed pending publisher verification. The hard group (assumed: sand or very stiff to hard clay) has the API key <code>stiff_clay</code> for the clay case. By hand for a 10 kip ({and_['drag']['soft_clay']['anchor_weight_kn']:.3f} kN) stevpris_mk3: soft clay (22.7, 0.92) gives 22.7 &times; 10<sup>0.92</sup> = 188.810 kips = {and_['drag']['soft_clay']['holding_capacity_kn']:.3f} kN. The hard group (24.1, 0.94) gives 24.1 &times; 10<sup>0.94</sup> = 209.902 kips = {and_['drag']['stiff_clay']['holding_capacity_kn']:.3f} kN [H]. The table pairs were not re-read from the handbook for this report; <code>tests/geotechnical/test_anchor_published_checks.py</code> holds the module's own comparison with the handbook figures [T]. <code>suction_anchor_capacity</code> takes the lower of plug uplift &alpha; s<sub>u</sub> &pi; D L + N<sub>c</sub> s<sub>u</sub> &pi;/4 D<sup>2</sup> and wall pull-out &alpha; s<sub>u</sub> &pi; (D + D<sub>i</sub>) L + N<sub>c</sub> s<sub>u</sub> &pi;/4 (D<sup>2</sup> &minus; D<sub>i</sub><sup>2</sup>), D<sub>i</sub> = D &minus; 2t; DNV-RP-E303 is named as its basis and was not re-opened [S]. By hand for a synthetic caisson, D 5 m, L 10 m, t 0.040 m, s<sub>u</sub> 10 kPa, &alpha; 0.65 and N<sub>c</sub> 9 (module defaults): plug uplift {and_sc['plug_uplift_capacity_kn']:.3f} kN and wall pull-out {and_sc['wall_pullout_capacity_kn']:.3f} kN, so wall pull-out governs at {and_sc['total_capacity_kn']:.3f} kN [H]. <code>check_anchor_fos</code> gives {and_sc['total_capacity_kn']:.3f} / 1,000 = {and_['fos']['actual_fos']:.3f} against a synthetic caller ratio of 1.5; that ratio is not a code factor, and the DNV-RP-E301 and DNV-RP-E303 factors are not established here [S].</p>
<table><thead><tr><th>Quantity</th><th>Value</th></tr></thead><tbody>{an_rows}</tbody></table>
<p class="caption">Table 4ah. Drag anchor and suction caisson terms.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{an_refusal_rows}</tbody></table>
<p class="caption">Table 4ai. Anchor refusals (F38).</p>
<h3>Tabulated p-y adapter (revision U)</h3>
<p><code>tabulated_py</code> holds <code>TabulatedPYInputs</code> and <code>tabulated_py_curve</code>. The adapter scales caller ratios into an SI curve, y<sub>i</sub> = y<sub>ref</sub> r<sub>y,i</sub> and p<sub>i</sub> = p<sub>ref</sub> r<sub>p,i</sub>, and returns a <code>py_curves.Curve</code>: linear between knots, odd reflection for negative displacement and a constant tail after the last knot. It selects no table and claims no conformance; the module docstring names API RP 2GEO from a legacy workbook with no clause stated [S]. The ratios here are synthetic. By hand with y<sub>ref</sub> 0.05 m and p<sub>ref</sub> 200 kN/m: the knots are y = 0, 0.05, 0.15, 0.40 and 0.75 m at p = 0, 100, 144, 200 and 120 kN/m. At y = 0.1 m, p = 100 + 44 &times; (0.1 &minus; 0.05) / 0.1 = {tpd['evaluations'][2]['resistance_kn_m']:.3f} kN/m, and &minus;{tpd['evaluations'][2]['resistance_kn_m']:.3f} kN/m at &minus;0.1 m; on the falling branch at 0.5 m, p = 200 &minus; 80 &times; 0.1 / 0.35 = {tpd['evaluations'][4]['resistance_kn_m']:.6f} kN/m; beyond 0.75 m the tail holds {tpd['evaluations'][5]['resistance_kn_m']:.3f} kN/m [H]. The ultimate resistance, the characteristic displacement and the cyclic selection behind any real ratio table are NOT_EVALUATED, as the module states.</p>
<table><thead><tr><th>y [m]</th><th>p [kN/m]</th></tr></thead><tbody>{tp_rows}</tbody></table>
<p class="caption">Table 4aj. Scaled knots of the synthetic tabulated p-y curve.</p>
<table><thead><tr><th>y [m]</th><th>p(y) [kN/m]</th></tr></thead><tbody>{tp_eval_rows}</tbody></table>
<p class="caption">Table 4ak. <code>Curve.resistance_at</code> on the synthetic curve.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{tp_refusal_rows}</tbody></table>
<p class="caption">Table 4al. Tabulated p-y refusals (F39, F40).</p>
<h3>Tabulated p-y curve construction (revision V)</h3>
<p><code>tabulated_py_curves</code> holds <code>ForceCurve</code>, <code>PressureCurve</code>, <code>SpringGeometry</code>, <code>SpringPoint</code>, <code>interpolate_force</code>, <code>interpolate_depth</code>, <code>force_from_pressure</code>, <code>pressure_from_force</code>, <code>force_from_line_resistance</code>, <code>round_force_up</code> and <code>symmetric_spring_points</code>. It builds spring tables from caller force or pressure tables on a pressure basis (Pa); it generates no curve from soil strength and introduces no standard constant, as its docstring states [S]. The tables here are synthetic. By hand on a softening force table at 5 m (0, 2,000, 6,000 and 5,000 N at 0, 0.01, 0.05 and 0.2 m): at 0.03 m, F = 2,000 + 4,000 &times; 0.02 / 0.04 = {tcd['force_evaluations'][2]['force_n']:.3f} N; at 0.125 m on the falling branch, F = 6,000 &minus; 1,000 &times; 0.075 / 0.15 = {tcd['force_evaluations'][3]['force_n']:.3f} N. On a 1 m by 2 m projected area, p = 4,000 / 2 = {tcd['pressure_from_force_pa']:.3f} Pa and back to {tcd['force_from_pressure_n']:.3f} N; 1,500 N/m over 2 m is {tcd['force_from_line_resistance_n']:.3f} N; 4,001 N rounded up to a 500 N quantum is {tcd['rounded_force_n']:.3f} N. Two pressure curves at 5 m and 10 m interpolated to 6 m (weight 1/5) give 3,000 + 2,000 / 5 = {tcd['depth_pressure_pa'][1]:.3f} Pa and 2,500 + 1,500 / 5 = {tcd['depth_pressure_pa'][2]:.3f} Pa; with sensitivity 0.25 the odd spring table is F = p &times; 2 m<sup>2</sup> &times; 1.25 = {tcd['springs'][3]['force_n']:.3f} N at 0.05 m and {tcd['springs'][4]['force_n']:.3f} N at 0.2 m, mirrored for negative displacement [H]. The origin of a real table, the depth spacing, the sensitivity value and the soil law behind any ordinate are NOT_EVALUATED, as the module states.</p>
<table><thead><tr><th>y [m]</th><th>F [N]</th></tr></thead><tbody>{tc_force_rows}</tbody></table>
<p class="caption">Table 4am. <code>interpolate_force</code> on the synthetic softening table at 5 m.</p>
<table><thead><tr><th>y [m]</th><th>F [N]</th></tr></thead><tbody>{tc_spring_rows}</tbody></table>
<p class="caption">Table 4an. <code>symmetric_spring_points</code> at 6 m, D 1 m, L 2 m, s 0.25.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{tc_refusal_rows}</tbody></table>
<p class="caption">Table 4ao. Tabulated p-y curve refusals (F41, F42).</p>
<h3>Lateral soil spring tables (revision W)</h3>
<p><code>lateral_soil_springs</code> holds <code>SpringPoint</code>, <code>clay_resistance_fraction_one</code>, <code>symmetric_spring_points</code>, <code>clay_spring_curve</code> and <code>sand_spring_curve</code>. It samples the soft-clay and API sand backbones of <code>lateral_soil_response</code> at caller knots, multiplies by the tributary length, appends a caller convergence tail and mirrors the table through the origin; the module states that the tail is a numerical extension and that no standard clause is given for it [S]. The soil points here are synthetic. By hand for clay at z 5 m, D 1 m, &gamma;' 8,000 N/m<sup>3</sup>, S<sub>u</sub> 20 kPa, &epsilon;<sub>50</sub> 0.01 and J 0.5: y<sub>c</sub> = 2.5 &times; 0.01 &times; 1 = 0.025 m and p<sub>u</sub> = min(60 + 40 + 50, 180) kPa = {lsd['clay_ultimate_pressure_pa']:.3f} Pa, so p<sub>u</sub> D h = 300 kN on h 2 m. Static knots at y/y<sub>c</sub> 1 and 8 give 0.5 &times; 300 = {lsd['clay_static'][4]['force_n']:.3f} N and 0.5 &times; 8<sup>1/3</sup> &times; 300 = {lsd['clay_static'][5]['force_n']:.3f} N. Cyclic: X<sub>R</sub> = max(6 &times; 1 &times; 20,000 / (8,000 + 0.5 &times; 20,000), 2.5) = {lsd['clay_transition_depth_m']:.6f} m and z/X<sub>R</sub> = 0.75; the fractions at y/y<sub>c</sub> 1, 3, 9, 15 and 20 are 0.5, 0.72 (cap), 0.72 &times; (1 &minus; 0.25 &times; 0.5) = 0.63, 0.72 &times; 0.75 = 0.54 and 0.54, that is 150, 216, 189, 162 and 162 kN. Sand at z 1 m, D 1 m, &gamma;' 10,000 N/m<sup>3</sup>, C<sub>1</sub> 3, C<sub>2</sub> 3.5, C<sub>3</sub> 60 and k 10<sup>7</sup> N/m<sup>3</sup> (caller coefficients, not a fit): p<sub>u</sub> = min(6.5 &times; 10,000, 600,000) = 65,000 N/m, A = 3 &minus; 0.8 = 2.2 and A p<sub>u</sub> = 143,000 N/m. At the 0.9 target fraction y<sub>t</sub> = 143,000 atanh(0.9) / 10<sup>7</sup> and F = 0.9 &times; 143,000 &times; 2 = {lsd['sand_static'][5]['force_n']:.3f} N; at y<sub>t</sub>/2, tanh(atanh(0.9)/2) = 0.9 / (1 + &radic;0.19), so F = {lsd['sand_static'][4]['force_n']:.3f} N [H]. 0.5 &times; 27<sup>1/3</sup> = {lsd['fraction_at_ratio_27']:.6f}. Site strength, &epsilon;<sub>50</sub>, J, C<sub>1</sub> to C<sub>3</sub>, k, the knot choice, the tail and the API edition and clause are NOT_EVALUATED, as the module states.</p>
<table><thead><tr><th>y [m]</th><th>F [N]</th></tr></thead><tbody>{ls_static_rows}</tbody></table>
<p class="caption">Table 4ap. <code>clay_spring_curve</code>, static, z 5 m, h 2 m, tail 0.5 m (positive half).</p>
<table><thead><tr><th>y [m]</th><th>F [N]</th></tr></thead><tbody>{ls_cyclic_rows}</tbody></table>
<p class="caption">Table 4aq. <code>clay_spring_curve</code>, cyclic, z/X<sub>R</sub> 0.75, tail 1 m (positive half).</p>
<table><thead><tr><th>y [m]</th><th>F [N]</th></tr></thead><tbody>{ls_sand_rows}</tbody></table>
<p class="caption">Table 4ar. <code>sand_spring_curve</code>, static, z 1 m, target fraction 0.9, tail 0.05 m (positive half).</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{ls_refusal_rows}</tbody></table>
<p class="caption">Table 4as. Lateral soil spring refusals (F43 to F45).</p>
<h3>Sand coefficient fits and layer properties (revision X)</h3>
<p>The rest of <code>lateral_soil_response</code> is <code>SandCoefficientFit</code>, <code>sand_coefficients_one</code> and <code>linear_property_at_depth</code>. <code>sand_coefficients_one</code> evaluates a<sub>0</sub> + a<sub>1</sub>&phi; + a<sub>2</sub>&phi;<sup>2</sup> + a<sub>3</sub>&phi;<sup>3</sup> for caller cubic fits of C<sub>1</sub>, C<sub>2</sub> and C<sub>3</sub> inside a caller angle domain; the module builds in no coefficients from a reference figure and claims no fit accuracy [S]. The fits here are synthetic: C<sub>1</sub> = 1, C<sub>2</sub> = 2 + 0.1&phi; and C<sub>3</sub> = 10 + 0.01&phi;<sup>2</sup> + 0.001&phi;<sup>3</sup> on 20 to 40&deg;. By hand at 30&deg;: C<sub>2</sub> = 2 + 3 = 5 and C<sub>3</sub> = 10 + 9 + 27 = {lxd['coefficients'][1]['c3_one']:.3f}; at the domain edges C<sub>3</sub> = 10 + 4 + 8 = 22 at 20&deg; and 10 + 16 + 64 = 90 at 40&deg;. <code>linear_property_at_depth</code> returns v<sub>0</sub> + (z &minus; z<sub>0</sub>)(v<sub>1</sub> &minus; v<sub>0</sub>)/(z<sub>1</sub> &minus; z<sub>0</sub>); the module states no standard clause for it [S]. On a synthetic layer of 1,000 Pa at 0 m and 3,000 Pa at 10 m the gradient is 200 Pa/m, so the value is 2,000 Pa at 5 m and, with extrapolation selected, 3,000 + 2 &times; 200 = 3,400 Pa at 12 m. The same layer reversed (3,000 to 1,000 Pa) reaches {lxd['falling_at_15_m']:.3f} Pa at 15 m and is refused beyond it (F48). Chain to the sand backbone at z 2 m and D 1 m: &gamma;' = 9,000 + 2 &times; 200 = {lxd['gamma_at_2_m']:.3f} N/m<sup>3</sup> on a 9,000 to 11,000 N/m<sup>3</sup> layer, C at 30&deg; gives (1 &times; 2 + 5 &times; 1) &times; 9,400 &times; 2 = 131,600 N/m against 46 &times; 1 &times; 9,400 &times; 2 = 864,800 N/m, so p<sub>u</sub> = {lxd['sand_ultimate_n_per_m']:.3f} N/m [H]. The fit coefficients, the angle domain, the layer values and the use of extrapolation are NOT_EVALUATED, as the module states.</p>
<table><thead><tr><th>&phi; [deg]</th><th>C<sub>1</sub> [-]</th><th>C<sub>2</sub> [-]</th><th>C<sub>3</sub> [-]</th></tr></thead><tbody>{lx_coefficient_rows}</tbody></table>
<p class="caption">Table 4at. <code>sand_coefficients_one</code> on the synthetic cubic fits, 20 to 40&deg;.</p>
<table><thead><tr><th>z [m]</th><th>Value [Pa]</th></tr></thead><tbody>{lx_layer_rows}</tbody></table>
<p class="caption">Table 4au. <code>linear_property_at_depth</code>, 1,000 Pa at 0 m to 3,000 Pa at 10 m; 12 m with extrapolation selected.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{lx_refusal_rows}</tbody></table>
<p class="caption">Table 4av. Sand coefficient fit and layer property refusals (F46 to F48).</p>
<h3>Slope profile preflight (revision Y)</h3>
<p><code>slope_profile.validate_profile</code> checks an SI layered profile before the optional xslope solver of <code>slope_stability</code> is imported; it computes no factor of safety and infers no soil property [S]. The worked input is the synthetic two-layer profile of <code>docs/examples/slope-profile-preflight.md</code>: ground vertices (0, 10), (10, 10), (20, 0) and (40, 0) m, a lower layer top at &minus;2 m, the model bottom at &minus;10 m and one starting circle. The validated copy renames the accepted aliases <code>gamma_kn_m3</code> and <code>Su_kpa</code> to <code>unit_weight_kn_m3</code> and <code>su_kpa</code>, and sets the seismic coefficient to {spd['seismic_coefficient']:.3f} when it is not given [S]. By hand, the upper layer is 10 &minus; (&minus;2) = 12 m thick at x 0 and 10 m and 0 &minus; (&minus;2) = 2 m at x 20 and 40 m ({', '.join(f'{t:.3f}' for t in spd['upper_thickness_at_vertices_m'])} m from the validated boundaries), and the lower layer is &minus;2 &minus; (&minus;10) = {spd['lower_thickness_m']:.3f} m thick, so neither boundary crosses the one above it [H]. The xslope solver itself is not installed here and is not run; no factor of safety is reported.</p>
<table><thead><tr><th>Layer</th><th>&gamma; [kN/m&sup3;]</th><th>&gamma;<sub>sat</sub> [kN/m&sup3;]</th><th>Strength fields</th><th>S<sub>u</sub> or c [kPa]</th></tr></thead><tbody>{sp_layer_rows}</tbody></table>
<p class="caption">Table 4aw. Validated layers of the synthetic preflight profile; names as returned by <code>validate_profile</code>.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{sp_refusal_rows}</tbody></table>
<p class="caption">Table 4ax. Slope profile refusals (F49 to F51).</p>
<h3>Spudcan reference pressures (revision AB)</h3>
<p><code>spudcan</code> screens jack-up spudcan penetration from open research: the Hu et al. (2015) sand-over-clay peak and its underlying-clay branch, a layered bottom-up envelope and two homogeneous reference pressures. The module docstring states that the clause references do not qualify the research calculations [S]. This revision works the two reference pressures. <code>clay_resistance_kpa</code> is Hu et al. (2015) Eq. 5 at zero sand thickness, q = 6.34 s<sub>u</sub> + 0.56 k D. For the synthetic s<sub>u</sub> 20 kPa, k 1.5 kPa/m and D 10 m, the hand value is 126.8 + 8.4 = 135.2 kPa (API {spc['clay_kpa']:.3f} kPa), and with k = 0 it is 6.34 &times; 20 = 126.8 kPa (API {spc['uniform_clay_kpa']:.3f} kPa) [H, T]. <code>sand_resistance_kpa</code> is the circular-plate expression q = 0.3 &gamma;' B N<sub>&gamma;</sub> + 1.2 &gamma;' d (1 + 0.1 d/B) N<sub>q</sub> named in its docstring. For D 10 m, d 5 m, &gamma;' 10 kN/m<sup>3</sup> and &phi; 30 deg: N<sub>q</sub> = e<sup>&pi; tan 30</sup> tan<sup>2</sup> 60 = 6.133707 &times; 3 = {spc['sand_nq']:.6f} and N<sub>&gamma;</sub> = 1.5 (N<sub>q</sub> - 1) tan 30 = {spc['sand_ngamma']:.6f}. Then q = 452.094 + 1159.271 = 1611.365 kPa (API {spc['sand_kpa']:.3f} kPa) [H, T]. The peak, the layered envelope and the punch-through screen are not worked in this revision. F52 is fixed: an integer too large for a float raised <code>OverflowError</code> from the number check, and it now raises ValueError (Table 4ay) [T].</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{spc_refusal_rows}</tbody></table>
<p class="caption">Table 4ay. Spudcan refusals (F52 and existing checks).</p>
<h3>Mudmat bearing and sizing (revision AC)</h3>
<p><code>mudmat.mudmat_bearing_capacity</code> evaluates the general bearing-capacity equation with shape, depth, load-inclination and effective-area (Meyerhof) corrections and a base-sliding check; its docstring states the source assumed for each factor (#5989, #8204) [S]. <code>mudmat_sizing.size_mudmat</code> evaluates every supplied width at a fixed aspect ratio, unembedded and undrained, divides both capacities by the supplied factor and selects the smallest width that meets both demands [S]. Undrained case, synthetic 4 &times; 6 m base, s<sub>u</sub> 10 kPa, V 500 kN, H 60 kN and M 250 kN&middot;m about the long axis: e = 250 / 500 = 0.5 m, B' = 4 &minus; 2 &times; 0.5 = 3 m and A' = 18 m<sup>2</sup> (API {mmu['effective_area_m2']:.3f} m<sup>2</sup>); s<sub>c</sub> = 1 + 0.2 &times; 3 / 6 = 1.1 and d<sub>c</sub> = 1 at zero embedment; H / (A' s<sub>u</sub>) = 60 / 180 = 1/3, so i<sub>c</sub> = 0.5 + 0.5 &radic;(2/3) = 0.908248 (API {mmu['inclination_factors']['ic']:.6f}). Then q<sub>ult</sub> = 10 &times; 5.141593 &times; 1.1 &times; 0.908248 = 51.368 kPa (API {mmu['q_ult_kpa']:.3f} kPa), the vertical capacity 51.368 &times; 18 = 924.629 kN (API {mmu['vertical_capacity_kn']:.3f} kN) and the sliding resistance s<sub>u</sub> A' = 180 kN (API {mmu['sliding_capacity_kn']:.3f} kN) [H, T]. Drained case, the same base at 1 m embedment, &gamma;' 8 kN/m<sup>3</sup>, &phi;' 30 deg, c' 0 and V 800 kN with no horizontal load: N<sub>q</sub> = 18.401122 and N<sub>&gamma;</sub> = 15.069814 as in revision AB; s<sub>q</sub> = 1 + (4/6) tan 30 = 1.384900, s<sub>&gamma;</sub> = 1 &minus; 0.4 &times; 4/6 = 0.733333; D/B = 0.25, so d<sub>q</sub> = 1 + 2 tan 30 (1 &minus; sin 30)<sup>2</sup> &times; 0.25 = 1.072169 (API {mmdr['depth_factors']['dq']:.6f}). Then q<sub>ult</sub> = 8 &times; 18.401122 &times; 1.384900 &times; 1.072169 + 0.5 &times; 8 &times; 4 &times; 15.069814 &times; 0.733333 = 218.583 + 176.819 = 395.402 kPa (API {mmdr['q_ult_kpa']:.3f} kPa) and the sliding resistance V tan 30 = 461.880 kN (API {mmdr['sliding_capacity_kn']:.3f} kN) [H, T]. The sizing grid uses the undrained loads without the moment, aspect ratio 1.5 and factor 2 (Table 4az). At B 2 m the horizontal load equals the sliding resistance s<sub>u</sub> A' = 60 kN, so i<sub>c</sub> = 0.5; equality meets the sliding demand in the ultimate check, but the factored resistance of 30 kN does not. B 4 m is the first width that meets both demands: allowable vertical 652.415 kN &ge; 500 kN and allowable sliding 120 kN &ge; 60 kN [H, T]. The factor 2 is a synthetic input, not a code value. No defect was found in this revision; the refusals in Table 4ba are existing checks. <code>gravity_base</code> is not worked in this revision.</p>
<table><thead><tr><th>B [m]</th><th>L [m]</th><th>q<sub>ult</sub> [kPa]</th><th>V<sub>cap</sub> [kN]</th><th>V<sub>cap</sub> / 2 [kN]</th><th>H<sub>cap</sub> / 2 [kN]</th><th>Bearing</th><th>Sliding</th></tr></thead><tbody>{mm_rows}</tbody></table>
<p class="caption">Table 4az. <code>size_mudmat</code> grid for V 500 kN, H 60 kN, s<sub>u</sub> 10 kPa, aspect ratio 1.5 and factor 2 (synthetic); selected width {mmd['sizing']['selected_width_m']:g} m.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{mm_refusal_rows}</tbody></table>
<p class="caption">Table 4ba. Mudmat and sizing refusals (existing checks).</p>
<h3>Gravity base (revision AD)</h3>
<p><code>gravity_base.check_gravity_base</code> takes the moment at the base as M + H h and the eccentricity e = M / V, reduces a rectangle to B' = B &minus; 2e and a circle to the lens A' = 2 [R<sup>2</sup> acos(e/R) &minus; e &radic;(R<sup>2</sup> &minus; e<sup>2</sup>)] with the side ratio (R &minus; e) / &radic;(R<sup>2</sup> &minus; e<sup>2</sup>), and passes the reduced base to <code>mudmat_bearing_capacity</code>; overturning compares V &times; B/2 with M. The caller supplies each factor of safety [S]. The synthetic factors here are 2 (bearing), 1.5 (sliding) and 1.5 (overturning); they are not code values. The 4 &times; 6 m base with the revision AC soil and loads (V 500 kN, H 60 kN, M 250 kN&middot;m) gives e = 0.5 m and the same capacity 924.629 kN (API {gbr['bearing_capacity_kn']:.3f} kN), so no second bearing equation is used. Bearing ratio 924.629 / 500 = 1.849 (API {gbr['bearing_ratio']:.3f}) fails factor 2. Sliding 180 / 60 = 3 (API {gbr['sliding_ratio']:.3f}) and overturning 500 &times; 2 / 250 = 4 (API {gbr['overturning_ratio']:.3f}) pass [H, T]. A 6 m circle under V 500 kN and M 300 kN&middot;m has e = 0.6 m: A' = 2 (9 acos 0.2 &minus; 0.6 &radic;8.64) = 21.123 m<sup>2</sup> (API {gbc['effective_area_m2']:.3f} m<sup>2</sup>), side ratio 2.4 / &radic;8.64 = &radic;(2/3) and L' = &radic;(A' / 0.816497) = 5.086 m (API {gbc['effective_length_m']:.3f} m). With s<sub>c</sub> = 1 + 0.2 &times; 0.816497 and no horizontal load, the capacity is 10 &times; 5.141593 &times; 1.163299 &times; 21.123 = 1263.389 kN (API {gbc['bearing_capacity_kn']:.3f} kN), and overturning is 500 &times; 3 / 300 = 5 (API {gbc['overturning_ratio']:.3f}) [H, T]. The width grid of Table 4bb keeps the aspect ratio 1.5 and the loads. At B 5 m, B' = 4 m, A' = 30 m<sup>2</sup> and i<sub>c</sub> = 0.5 + 0.5 &radic;0.8 give a bearing ratio of 3.234, so B {gbd['sizing']['selected_width_m']:g} m is the smallest passing width [H, T]. An embedment of 3 m with a 2 m candidate width stops the whole grid ("{esc(gbd['sizing']['embedment_refusal'][:80])}") instead of failing that width. A load with e = 200 / 100 = 2 m on the 4 m base reaches the edge and gives overturning ratio {gbo['overturning_ratio']:.3f} with every check failed (F53).</p>
<table><thead><tr><th>B [m]</th><th>L [m]</th><th>Bearing capacity [kN]</th><th>Bearing ratio [-]</th><th>Sliding ratio [-]</th><th>Overturning ratio [-]</th><th>All checks</th></tr></thead><tbody>{gb_rows}</tbody></table>
<p class="caption">Table 4bb. <code>size_gravity_base</code> grid for V 500 kN, H 60 kN, M 250 kN&middot;m, s<sub>u</sub> 10 kPa and factors 2, 1.5 and 1.5 (synthetic).</p>
<h3>Spudcan sand-over-clay peak (revision AI)</h3>
<p><code>spudcan.hu_peak_resistance_kpa</code> solves Hu et al. (2015) Eqs. 4 to 12 for q<sub>peak</sub> by bisection inside 0 &lt; I<sub>R</sub> &lt; 4, with the surcharge q<sub>0</sub> of Eq. 4 taken as 0 (the peak is at 0.12 H<sub>s</sub> below the sand surface). <code>hu_clay_resistance_kpa</code> is Eqs. 13 and 14, and <code>punch_through_screen</code> compares both with a preload [S]. The equations were read from the paper (P. Hu, M.J. Cassidy, D. Wang and S.A. Stanier, Jack-up Conference 2015, PDF pp. 4 and 5, Eqs. 4 to 14); each term of the engine matches its printed form, with the conical-base DF of Eq. 7 [S]. The worked inputs are the paper's Case history 1: D 18 m (Figure 2(a)), H<sub>s</sub> 4 m and H<sub>s</sub>/D 0.22, s<sub>u</sub> = 30 + 1 (d &minus; H<sub>s</sub>) kPa, &gamma;'<sub>s</sub> 8.5 and &gamma;'<sub>c</sub> 7.1 kN/m<sup>3</sup> (Table 1, strata 2 and 3), &phi;<sub>cv</sub> 31&deg; and I<sub>D</sub> 0.35, 0.50 and 0.65 (text, PDF p. 5). The paper does not print Q, the bearing area or the cone angle, so the engine defaults Q = 10 and 13&deg; and the area &pi; D<sup>2</sup> / 4 = 254.469 m<sup>2</sup> are assumed. At I<sub>D</sub> 0.50 the engine returns q<sub>peak</sub> = {hu_mid['peak_kpa']:.3f} kPa. By hand at that pressure, I<sub>R</sub> = 0.5 (10 &minus; ln 407.504) &minus; 1 = 0.994974, &phi;' = 33.637&deg;, &psi; = 3.296&deg;, tan &phi;* = 0.571199 (Eq. 9), DF = 0.642 &times; 0.2222<sup>&minus;0.576</sup> = 1.526812, E* = 29.234911 (Eq. 6), N<sub>c0</sub> = 6.683568 (Eq. 5) and (1 + 1.76 (H<sub>s</sub>/D) tan &psi;)<sup>E*</sup> = 1.917745. Eq. 4 then returns the same pressure, so it is the fixed point, and the residual changes sign 0.1 % either side of it [H, T]. The clay branch at the interface is N<sub>c</sub> = 11 &times; 4/18 + 10.5 = 12.944444 and q<sub>clay</sub> = 12.944444 &times; 30 + 0.9 &times; 4 &times; 7.1 = 413.893 kPa (API {hu_mid['interface_kpa']:.3f} kPa), or 105.323 MN [H, T]. At I<sub>D</sub> 0.65 the peak, {hu_dense['peak_kpa']:.3f} kPa, exceeds it, so the screen reports a capacity drop and recovery at 4 + (417.390 &minus; 413.893) / 12.944444 = 4.270 m (API {hu_dense['screen']['peak_recovery_depth_m']:.3f} m). The field preload of 112.2 MN (440.918 kPa) exceeds every peak and comes to rest at 4 + (440.918 &minus; 413.893) / 12.944444 = 6.088 m on the clay branch (API {hu_dense['screen']['preload_equilibrium_depth_m']:.3f} m) [H, T]. The paper reports peaks of 108.9 to 113.9 MN over the same density range, and a punch-through distance of 6.55 m at I<sub>D</sub> 0.50 (text, PDF p. 6). The engine peaks are 7.0 % and 6.7 % lower, and at I<sub>D</sub> 0.50 the engine finds no drop at all (F54). The comparison is with published method results, not with a field measurement or an independent solver.</p>
<table><thead><tr><th>I<sub>D</sub> [-]</th><th>q<sub>peak</sub> [kPa]</th><th>Q<sub>peak</sub> [MN]</th><th>q<sub>clay</sub>(H<sub>s</sub>) [kPa]</th><th>Q<sub>clay</sub>(H<sub>s</sub>) [MN]</th><th>Capacity drop</th><th>Peak recovery depth [m]</th><th>Preload rest depth [m]</th></tr></thead><tbody>{hu_rows}</tbody></table>
<p class="caption">Table 4bc. Hu et al. (2015) peak, interface clay resistance and punch-through screen on the Case history 1 inputs; preload 112.2 MN. The published peak range is 108.9 to 113.9 MN.</p>
<h3>Spudcan layered envelope (revision AJ)</h3>
<p><code>spudcan.penetration_curve(LayeredProfile, Spudcan, depths)</code> builds the bottom-up envelope of the layered method note: the deepest clay carries general shear q<sub>net</sub> = 6.34 s<sub>u</sub>, and a stronger clay above it punches through with q<sub>net</sub> = min(6.34 s<sub>u</sub>, q<sub>L</sub> + 3 s<sub>u</sub> h / D), the weak-layer paper's Eq. 6 with 4&alpha; = 3 [S]. The synthetic case is a 3 m crust of s<sub>u</sub> 60 kPa (&gamma;' 8 kN/m<sup>3</sup>) over s<sub>u</sub> 20 kPa clay (&gamma;' 7 kN/m<sup>3</sup>) under a 10 m flat spudcan. By hand, q<sub>L</sub> = 6.34 &times; 20 = 126.8 kPa, below the crust's 380.4 kPa, so the crust punches. The gross pressure is 126.8 + 18 (3 &minus; z) + 8 z = 180.8 &minus; 10 z kPa in the crust and 150.8 + 7 (z &minus; 3) kPa below it. The peak, {ly_event['peak']['load_kn']:.1f} kN, is at the mudline. The capacity falls by {ly_event['drop_kn']:.1f} kN ({ly_event['drop_percent']:.1f} %) to the interface and recovers at 3 + 30/7 = {ly_event['recovery_depth_m']:.3f} m. A 15 000 kN preload exceeds the peak and is flagged; it rests at {ly_heavy['preload_support_depth_m']:.3f} m. A 12 000 kN preload is carried at the mudline [S, H].</p>
<table><thead><tr><th>Tip depth [m]</th><th>Gross pressure [kPa]</th><th>Leg reaction [kN]</th><th>Branch</th></tr></thead><tbody>{ly_rows}</tbody></table>
<p class="caption">Table 4bd. Layered envelope of a synthetic 60 kPa clay crust (0 to 3 m) over 20 kPa clay under a 10 m flat spudcan; the grid adds the mechanism transitions the engine finds.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/geotechnical/test_pile_capacity_inputs_7103.py</code> asserts the single-layer capacity by hand, the equality of the one-layer multilayer call and the F1 and F2 refusals; the existing <code>tests/geotechnical/test_pile_capacity_composite.py</code> covers the API further. <code>tests/geotechnical/test_piles_inputs_7103.py</code> asserts the mixed-profile capacity by hand and the F7 refusals. <code>tests/geotechnical/test_pile_resistance_7103.py</code> asserts the revision C hand values and the F11 to F13 refusals; the existing <code>tests/geotechnical/test_pile_resistance_components.py</code> covers the recurrences, legacy fields and input checks further. <code>tests/geotechnical/test_cpt_readers_7103.py</code> asserts the revision D unit conversions by hand and the F16 to F18 refusals; the existing <code>tests/geotechnical/test_gef_cpt.py</code> and <code>tests/geotechnical/test_ags4_cpt.py</code> cover voids, units, test selection and the area-ratio rules further. <code>tests/geotechnical/test_cpt_correct_7103.py</code> asserts the revision E corrections by hand, the missing-u<sub>2</sub> row and the F20 message. <code>tests/geotechnical/test_cpt_normalise_7103.py</code> asserts the revision F normalisation by hand for both methods, the 2009 exponent against an independent bisection, and the unavailable row and iteration budget. <code>tests/reporting/test_geotechnical_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call, rebuilds the report byte for byte and checks the manifest digests [T]. Revision G: <code>tests/geotechnical/test_sand_state_ic_7103.py</code> asserts the clean-sand point by hand, the I<sub>c</sub> = 1.6 bound and the F22 refusal; it failed on the unfixed code (3 failed, 3 passed). The report test repeats S<sub>u</sub>, D<sub>r</sub> and &phi;' from the equations. Revision H: the report test repeats V and the regime of each drainage case from the bands, the row count of the export, q<sub>t</sub> and S<sub>u</sub> at 5 m, and checks the round trip; written before the builder change, it failed on the revision G builder (6 failed, 14 passed). Revision I: <code>tests/geotechnical/test_pile_drivability_inputs_7103.py</code> holds the F23 and F24 tests; they failed on the unfixed code (18 failed, 1 passed). The report test repeats the masses, stiffnesses, bounds, the free-rod translation and the impact momentum from the closed forms; written before the builder change, it failed on the revision H builder (6 failed, 18 passed). The existing <code>tests/geotechnical/test_pile_drivability.py</code> holds the module's own verification cases [T]. Revision J: the report test repeats the published example, current alone, waves alone and the four branch-edge factors from an independent transcription of equations 4 and 13 to 16, and checks the printed F, S<sub>e</sub>/D and S<sub>e</sub>; written before the builder change, it failed on the revision I builder (6 failed, 22 passed). The existing <code>tests/geotechnical/test_pipeline_scour.py</code> holds the module's own cases [T]. Revision K: <code>tests/geotechnical/test_monopile_scour_lateral_inputs_7103.py</code> holds the F26 tests and the &phi;' 30&deg; hand coefficients; they failed on the unfixed code (5 failed, 1 passed). The report test repeats the coefficients, the equivalent depths and the far-field limit; written before the builder change, it failed on the revision J builder (6 failed, 22 passed). The existing <code>tests/geotechnical/test_monopile_scour_lateral.py</code> holds the comparison with Shen et al. [T]. Revision L: <code>tests/geotechnical/test_scour_inputs_7103.py</code> holds the F27 tests and the hand values; they failed on the unfixed code (31 failed, 3 passed). The report test repeats &tau;<sub>cr</sub>, u<sub>*cr</sub>, U<sub>crit</sub>, KC and the current ratio from the equations; written before the builder change, it failed on the revision K builder (6 failed, 30 passed). The existing <code>tests/geotechnical/test_sediment_motion.py</code> holds the module's own cases [T]. Revision M: <code>tests/geotechnical/test_scour_hec18_inputs_7103.py</code> holds the F28 tests and the two hand piers; they failed on the unfixed code (10 failed, 2 passed). The report test repeats Fr<sub>1</sub>, the uncapped and capped ratios and the depths from Eqs. 7.2 and 7.3; written before the builder change, it failed on the revision L builder (6 failed, 34 passed). The existing <code>tests/geotechnical/test_scour_hec18.py</code> holds HEC-18 Example 1 and the Eq. 7.2 transition [T]. Revision N: <code>tests/geotechnical/test_scour_legacy_inputs_7103.py</code> holds the F29 test and the hand values of both legacy screens; it failed on the unfixed code (1 failed, 8 passed). The report test repeats U<sub>crit</sub>, N<sub>s</sub>, the thickness and the statuses from the equations; written before the builder change, it failed on the revision M builder (6 failed, 38 passed) [T]. Revision O: <code>tests/geotechnical/test_py_curves_inputs_7103.py</code> holds the F30 tests and the soft-clay hand values; it failed on the unfixed code (4 failed, 3 passed). The report test repeats p<sub>u</sub>, y<sub>50</sub>, z<sub>r</sub>, both curves and the degraded values from the equations; written before the builder change, it failed on the revision N builder (6 failed, 42 passed) [T]. Revision P: <code>tests/geotechnical/test_py_curves_axial_inputs_7103.py</code> holds the F31 to F33 tests and the axial hand values; it failed on the unfixed code (25 failed, 4 passed). The report test repeats every point of the three curves and the degraded t-z curve from the equations; written before the builder change, it failed on the revision O builder (6 failed, 46 passed) [T]. Revision Q: <code>tests/geotechnical/test_py_family_inputs_7103.py</code> holds the F34 tests and the two-layer hand values; it failed on the unfixed code (9 failed, 2 passed). The report test repeats &sigma;'<sub>v</sub>, p<sub>u</sub>, y<sub>50</sub> and every point of the family from the equations; written before the builder change, it failed on the revision P builder (6 failed, 50 passed) [T]. Revision R: <code>tests/geotechnical/test_liquefaction_inputs_7103.py</code> holds the F35 tests and the three-layer hand values; it failed on the unfixed code (32 failed, 3 passed). The report test repeats r<sub>d</sub>, CSR, CRR<sub>7.5</sub>, MSF and FS of every layer from the equations; it failed on the committed revision Q outputs (4 failed, 56 passed) [T]. Revision S: <code>tests/geotechnical/test_gravity_anchor_sliding_inputs_7103.py</code> holds the F37 tests and the anchor hand values; it failed on the unfixed code (46 failed, 3 passed). The existing <code>tests/geotechnical/test_gravity_anchor_sliding.py</code> now expects a NumPy bool to be refused. The report test repeats every term and both ratios from the equations; it failed on the revision R builder (6 failed, 58 passed) [T]. Revision T: <code>tests/geotechnical/test_anchors_inputs_7103.py</code> holds the F38 tests and the anchor hand values; it failed on the unfixed code (27 failed, 11 passed). The report test repeats the drag capacities, both caisson mechanisms and the ratio from the equations; it failed on the revision S builder (6 failed, 62 passed) [T]. Revision U: <code>tests/geotechnical/test_tabulated_py_inputs_7103.py</code> holds the F39 and F40 tests and the hand values; it failed on the unfixed code (11 failed, 1 passed). The report test repeats every knot and every evaluation from the equations; it failed on the revision T builder (6 failed, 66 passed). The existing <code>tests/geotechnical/test_tabulated_py.py</code> holds the module's own cases [T]. Revision V: <code>tests/geotechnical/test_tabulated_py_curves_inputs_7103.py</code> holds the F41 and F42 tests and the hand values; it failed on the unfixed code (25 failed, 4 passed). The report test repeats every force, the conversions, the depth interpolation and every spring point from the equations; it failed on the revision U builder (6 failed, 70 passed). The existing <code>tests/geotechnical/tabulated_py_curves/</code> holds the module's own exact-arithmetic and validation cases [T]. Revision W: <code>tests/geotechnical/test_lateral_soil_springs_inputs_7103.py</code> holds the F43 to F45 tests and the hand values; it failed on the unfixed code (24 failed, 5 passed). The report test repeats p<sub>u</sub>, X<sub>R</sub>, every knot of the three curves and the tails from the equations; it failed on the revision V builder (6 failed, 74 passed). The existing <code>tests/geotechnical/test_lateral_soil_springs.py</code> holds the module's own cases [T]. Revision X: <code>tests/geotechnical/test_lateral_soil_response_inputs_7103.py</code> holds the F46 to F48 tests and the hand values; it failed on the unfixed code (11 failed, 31 passed). The report test repeats every coefficient, every layer value and the chain to p<sub>u</sub> from the equations; it failed on the revision W builder (6 failed, 78 passed). The existing <code>tests/geotechnical/test_lateral_soil_response.py</code> holds the module's own cases [T]. Revision AC: the report test repeats the undrained and drained mudmat terms and every row of the sizing grid from the equations; written before the builder change, it failed on the revision AB builder (3 failed, 140 deselected). The existing <code>tests/geotechnical/test_mudmat_*.py</code> and <code>test_mudmat_sizing.py</code> hold the modules' own cases [T]. Revisions Z and AG: <code>tests/geotechnical/test_pile_layer_errors_7103.py</code> holds the F3 and F8 tests; the revision AG cases failed on the revision AA code (140 failed, 10 passed) [T]. Revision AH: <code>tests/geotechnical/test_liquefaction_msf_9689.py</code> holds the F36 tests (MSF 1.192749, 0.999639 and 0.966312 at M<sub>w</sub> 7.0, 7.5 and 7.6, and the out-of-range refusals); it failed on the unfixed code (10 failed, 13 passed) [T]. Revision AI: the report test transcribes Hu et al. (2015) Eqs. 4 to 14 independently of the engine and checks the fixed point, the sign change, the clay branch, the screen and the published-range gap; written before the builder change, it failed on the revision AH builder (4 failed, 151 deselected) [T]. The comparator class is hand arithmetic on synthetic inputs, and in revision AI on published inputs; no load test, site data or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>&psi; = S<sub>u</sub>/&sigma;'<sub>v</sub> [-]</th><th>&alpha; [-]</th><th>f [kPa]</th><th>Shaft [kN]</th><th>Q [kN]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Single-layer capacity of the 1.0 m, 20 m pile against &psi; at &sigma;'<sub>v</sub> 100 kPa.</p>
<table><thead><tr><th>&sigma;'<sub>v</sub> [kPa]</th><th>f [kPa]</th><th>f<sub>lim</sub> governs</th><th>q [kPa]</th><th>q<sub>lim</sub> governs</th></tr></thead><tbody>{sand_rows}</tbody></table>
<p class="caption">Table 6. Unit shaft friction and end bearing in dense sand against &sigma;'<sub>v</sub>.</p>
<p>In dense sand the friction limit governs above &sigma;'<sub>v</sub> = 96 / 0.46 = 208.7 kPa and the bearing limit above 10,000 / 40 = 250 kPa (at 250 kPa the two are equal and the limit is not flagged). Below these stresses the unit values rise in proportion to &sigma;'<sub>v</sub>; above them, deeper embedment adds shaft at a constant unit friction and no tip.</p>
<p>At &psi; 0.25 the relation gives &alpha; = 1.0, the cap. The two branches meet at &psi; = 1 with &alpha; = 0.5, so the unit friction is continuous. Above &psi; = 1 the unit friction still rises with S<sub>u</sub>, but more slowly: a fourfold rise in S<sub>u</sub> from 100 to 400 kPa raises f by a factor of 2.83. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>alpha_method_capacity(-1.0, 20, 50, 100, tip_condition="closed")</code> returned -1,868.012 kN. Now: <code>{esc(w['f1_negative_diameter'])}</code> [S, T].</li>
<li><b>F2, fixed.</b> <code>alpha_method_capacity_multilayer</code> with layers (20, 50, 100) and (-10, 80, 200) returned 800.010 kN. Now: <code>{esc(w['f2_negative_layer'])}</code> [S, T].</li>
<li><b>F3, fixed (revision Z).</b> A layer tuple of the wrong length raised Python's unpacking error (<code>too many values to unpack</code>) without naming the layer. Now, for a 4-item second layer: <code>{esc(w['f3_long_tuple'])}</code> [S, T]. Revision AG: a dict or set of three numbers also has three items; the revision Z check read the dict keys (10, 50, 100) as the layer and returned 1,464.150 kN, the value of the tuple (10, 50, 100). Each layer must now be an ordered sequence or a 1-D array of three numbers. <code>digitalmodel.common.validate</code> checks each value. The dict now gives <code>{esc(w['f3_dict_layer'])}</code> [S, T].</li>
<li><b>F4, open.</b> The single-layer form applies one &psi; to the whole length; for clay whose S<sub>u</sub> and &sigma;'<sub>v</sub> rise with depth it is a uniform-soil idealization, and the caller should use the multilayer form [S].</li>
<li><b>F5, fixed (revision AA).</b> The result reported &alpha; and f of the tip layer only. It now carries <code>layers</code>, one <code>LayerFriction</code> per layer; for the synthetic {len(m["layers"])}-layer case the layer shafts are {', '.join(f"{x['skin_friction_kn']:.3f}" for x in m['layers'])} kN (&alpha; {', '.join(f"{x['alpha']:.4f}" for x in m['layers'])}), summing to {m['skin_friction_kn']:.3f} kN. <code>alpha</code> and <code>unit_skin_friction_kpa</code> keep the tip-layer values [S, T].</li>
<li><b>F6, open.</b> The API RP 2GEO clause numbers are stated as the module docstrings give them; they are not checked against a publisher copy here [S].</li>
<li><b>F7, fixed.</b> <code>tip_resistance(100, -1.0, 50, tip_condition="closed")</code> returned +78.540 kN; with q = -100 kPa it returned -78.540 kN; a NaN shaft friction returned the plugged value. Now: <code>{esc(pl['f7_negative_diameter'])}</code>; <code>{esc(pl['f7_negative_bearing'])}</code>; <code>{esc(pl['f7_nan_shaft'])}</code> [S, T].</li>
<li><b>F8, fixed (revision Z).</b> <code>axial_capacity</code> read layer keys directly: a clay layer without <code>su_kpa</code> raised a bare <code>KeyError: 'su_kpa'</code> that did not name the layer. Every layer is now checked first for a mapping with <code>type</code>, <code>thickness_m</code> and <code>sigma_v_kpa</code>, and <code>su_kpa</code> for clay. Now, for a second clay layer without <code>su_kpa</code>: <code>{esc(pl['f8_clay_without_su'])}</code> [S, T]. A sand layer with neither <code>relative_density</code> nor <code>sand_parameters</code> is named since revision AF: <code>{esc(pl['f8_sand_without_parameters'])}</code>. Revision AG: empty, incomplete or non-mapping <code>sand_parameters</code> raised a bare <code>TypeError</code> that did not name the layer; it now raises a <code>ValueError</code> that does: <code>{esc(pl['f8_empty_sand_parameters'])}</code> [S, T].</li>
<li><b>F9, open.</b> The Table 1 sand values are for open-ended pipe piles driven unplugged in siliceous soil; the module applies them to closed-ended piles too and does not apply the higher &beta; the clause permits for full-displacement piles [S].</li>
<li><b>F10, open.</b> The sand Table 1 values are as <code>piles.SAND_TABLE_1</code> records them, with the edition evidence named in its docstring; they are not re-checked against a publisher copy here [S].</li>
<li><b>F11, fixed.</b> Every public entry point of <code>pile_resistance</code> raised <code>OverflowError: int too large to convert to float</code> for an integer input of 10<sup>400</sup>, so a caller that catches <code>ValueError</code> missed it. Now: <code>{esc(pr['f11_huge_integer'])}</code> [S, T].</li>
<li><b>F12, fixed.</b> <code>rigid_pile_response</code> with plain (depth, force) tuples raised <code>AttributeError: 'tuple' object has no attribute 'depth_m'</code>. Now: <code>{esc(pr['f12_plain_tuples'])}</code> [S, T].</li>
<li><b>F13, fixed.</b> Finite inputs near 10<sup>308</sup> overflowed: <code>sand_lateral_resistance</code> returned a shallow resistance of inf, and <code>rigid_pile_response</code> returned inf residuals. Results are now checked. Now: <code>{esc(pr['f13_overflow'])}</code> [S, T].</li>
<li><b>F14, open.</b> <code>rigid_pile_response</code> takes the pivot from the caller and does not search for the balanced one, so its residuals are diagnostics: the worked example leaves -5 kN and -15 kN m unbalanced. The legacy centroid fields can fall outside the pile (-0.333 m at the toe here); they reproduce a source convention and are not static quantities [S].</li>
<li><b>F15, open.</b> The API RP 2A clause for the sand lateral, shaft friction, rigid-pile and axial forms is not stated in the module source; C1, C2, C3, K, &delta;, friction knots and bearing pressures are caller values with no table in the package [S].</li>
<li><b>F16, fixed.</b> <code>cpt_from_gef_columns</code> read a boolean cell as a number: q<sub>c</sub> = True gave 1 MPa. A text cell raised <code>TypeError: can't multiply sequence by non-int of type 'float'</code>. Now: <code>{esc(rd['f16_boolean_cell'])}</code>; <code>{esc(rd['f16_text_cell'])}</code> [S, T].</li>
<li><b>F17, fixed.</b> <code>cpt_from_gef_columns(..., area_ratio=True)</code> used an area ratio of 1.0. Now: <code>{esc(rd['f17_boolean_ratio'])}</code> [S, T].</li>
<li><b>F18, fixed.</b> Both readers raised <code>OverflowError: int too large to convert to float</code> for an integer cell of 10<sup>400</sup>, so a caller that catches the reader's error missed it. Now: <code>{esc(rd['f18_gef_huge_integer'])}</code>; <code>{esc(rd['f18_ags4_huge_integer'])}</code> [S, T].</li>
<li><b>F19, open.</b> Both readers pass an area ratio of 0 to <code>CPTData</code>, which accepts 0 &le; a &le; 1. A lower bound from a cited source is not established here [S].</li>
<li><b>F20, fixed.</b> Fixed by #7519: <code>CPTData</code> reported an infinite u<sub>2</sub> as <code>u2 must be finite and &gt;= None</code>; the refusal was right and the message wrong. Now: <code>{esc(cc['f20_infinite_u2'])}</code> [S, T].</li>
<li><b>F22, fixed (revision G).</b> <code>sand_state</code> read I<sub>c</sub> only in the comparison <code>ic &gt;= 1.6</code>. A NaN compares False, so an EVALUATED <code>NormalisedCPT</code> with Q<sub>tn</sub> 100 and an unknown I<sub>c</sub> returned D<sub>r</sub> = 0.535 as EVALUATED, outside the I<sub>c</sub> &lt; 1.6 condition of the equation. The record is a public dataclass, so a caller can build it directly. Now: <code>{esc(cs_['f22_nan_ic'])}</code> [S, T].</li>
<li><b>Correlation limits.</b> S<sub>u</sub>, D<sub>r</sub> and &phi;' are simplified correlations. The cone factor, the drained or undrained basis and the seven sand conditions are caller assertions; none is established from the CPT here, and no calibration against laboratory or site data is made [S].</li>
<li><b>F23, fixed (revision I).</b> <code>pile_drivability</code> checked inputs with <code>math.isfinite</code> and a sign test only, and both accept a boolean. <code>uniform_pile(True, ...)</code> built a 1 m pile, <code>Hammer(True, ...)</code> a 1 kg ram, <code>SoilResistance(True, ...)</code> 1 N of resistance, and <code>simulate</code> took True as 1 m/s at every node. A boolean is now refused with ValueError (Table 4l) [S, T].</li>
<li><b>F24, fixed (revision I).</b> The same checks raised OverflowError for an integer too large for a float (10**400) and TypeError for a text value, where the module promises ValueError for nonphysical inputs. Both are now ValueError [S, T].</li>
<li><b>F25, open (revision J).</b> The source fit of F has three branches, and <code>wave_factor</code> follows it: at KC 28.5, F steps from {scb['m_0.4_lower']:.6f} to {scb['m_0.4_upper']:.6f} (+{(scb['m_0.4_upper'] / scb['m_0.4_lower'] - 1) * 100:.2f} %) across m = 0.4 and from {scb['m_0.7']:.6f} to 1 (+{(1 / scb['m_0.7'] - 1) * 100:.2f} %) across m = 0.7 (Table 4n). The steps are within the source scatter of 0.2 D F, but a result near either edge depends on the side; whether the source intends a smoothed transition is not established [S].</li>
<li><b>F27, fixed (revision L).</b> The shared checks of <code>scour.py</code> (<code>_positive</code>, <code>_velocity</code>, the burial-ratio and grain-motion checks) used <code>math.isfinite</code> and a sign test, which accept a boolean: <code>pipeline_scour_depth(True, ...)</code> screened a 1 m pipe and <code>critical_sediment_motion</code> took True as a 1 m grain; a text value raised TypeError. The shared checks now raise ValueError for boolean or text values supplied as numeric arguments (Table 4s) [S, T].</li>
<li><b>F28, fixed (revision M).</b> The shared <code>_real</code> check of <code>scour.py</code> accepted an integer too large for a float, so <code>math.isfinite</code> then raised OverflowError (10**400 as a pier diameter, a depth, a speed or a grain size). <code>monopile_scour_depth_hec18</code> also kept its own type check, which raised TypeError for a boolean or text input. All are now refused with ValueError (Table 4u) [S, T].</li>
<li><b>F31, fixed (revision P).</b> <code>clay_tz</code>, <code>clay_qz</code> and <code>clay_tz_kraft</code> passed the degradation argument unchecked to the shared scaling step, which tested its truth value: 0 or False was ignored without notice, and text, a number or a mapping raised AttributeError. Each is now refused with ValueError (Table 4aa) [S, T].</li>
<li><b>F32, fixed (revision P).</b> The shared input checks of <code>py_curves</code> called <code>math.isfinite</code> on an integer too large for a float, which raised OverflowError (10**400 as an ultimate stress or a depth). It is now refused with ValueError [S, T].</li>
<li><b>F33, fixed (revision P).</b> <code>clay_tz_kraft</code> raised TypeError when <code>load_ratios</code> was a number or None; it is now refused with ValueError [S, T].</li>
<li><b>F35, fixed (revision R).</b> The public checks of <code>liquefaction</code> read a boolean as a number (True as M<sub>w</sub> 1 gave MSF 174), returned NaN or 0.0 for a NaN or positive infinite magnitude or &sigma;'<sub>v</sub>, NaN for NaN N and CRR 2.0 for positive infinite N (the N &ge; 30 cap), raised OverflowError for an integer too large for a float, TypeError for text and TypeError or KeyError for a malformed layer list, and <code>assess_liquefaction</code> gave a NaN factor of safety for a NaN &sigma;'<sub>v</sub> and &quot;fail&quot; for a NaN required factor. Each is now refused with ValueError (Table 4ae) [S, T].</li>
<li><b>F37, fixed (revision S).</b> The public checks of <code>gravity_anchor_sliding</code> read a boolean as a number (True as &phi;' 1&deg; gave K<sub>p</sub> 1.036, True as s<sub>u</sub> gave 20 kN on 20 m<sup>2</sup>; a NumPy bool was accepted by an earlier test), raised OverflowError for an integer too large for a float, and <code>submerged_weight</code>, <code>line_load_components</code> and <code>factor_of_safety</code> checked nothing: a NaN mass or tension gave NaN, and a NaN or negative load gave a NaN or negative ratio. Each is now refused with ValueError; text and complex inputs keep the module's TypeError (Table 4ag) [S, T].</li>
<li><b>F38, fixed (revision T).</b> <code>drag_anchor_capacity</code> read a boolean (Python or NumPy) as a 1 kN anchor weight (25.579 kN holding capacity for a stevpris_mk3 in soft clay), <code>suction_anchor_capacity</code> accepted a NumPy bool as a 1 kPa strength and <code>check_anchor_fos</code> any boolean; each raised OverflowError for an integer too large for a float, <code>suction_anchor_capacity</code> raised OverflowError for a 1e200 m diameter, <code>check_anchor_fos</code> returned an infinite ratio for 1e308 over 1e-300, and a soil or anchor type that is not text raised TypeError. Each is now refused with ValueError; text in a numeric argument keeps the module's TypeError (Table 4ai) [S, T].</li>
<li><b>F39, fixed (revision U).</b> <code>TabulatedPYInputs</code> raised TypeError (&quot;object is not iterable&quot;) when <code>displacement_ratios</code> or <code>resistance_ratios</code> was a number or None. It is now refused with ValueError (Table 4al) [S, T].</li>
<li><b>F40, fixed (revision U).</b> <code>TabulatedPYInputs</code> checked the ratios but not their scaled values: nonzero resistance ratios of 1e-320 with p<sub>ref</sub> 1e-10 kN/m gave an all-zero curve without notice, and displacement knots that underflowed to zero were refused as &quot;displacements must be strictly increasing&quot;. A scaled knot that overflows or that underflows to zero is now refused with ValueError naming the cause [S, T].</li>
<li><b>F41, fixed (revision V).</b> <code>ForceCurve</code> and <code>PressureCurve</code> raised TypeError (&quot;object is not iterable&quot;) when <code>displacement_m</code>, <code>force_n</code> or <code>pressure_pa</code> was a number or None. It is now refused with ValueError naming the field (Table 4ao) [S, T].</li>
<li><b>F42, fixed (revision V).</b> <code>interpolate_force</code>, <code>interpolate_depth</code>, <code>force_from_pressure</code>, <code>pressure_from_force</code> and <code>symmetric_spring_points</code> read their curve and geometry arguments without a class check: a <code>PressureCurve</code> passed to <code>interpolate_force</code>, a number among the curves, a tuple or None as geometry raised AttributeError or TypeError. Each is now refused with ValueError (Table 4ao) [S, T].</li>
<li><b>F43, fixed (revision W).</b> <code>symmetric_spring_points</code>, <code>clay_spring_curve</code> and <code>sand_spring_curve</code> raised TypeError (&quot;object is not iterable&quot;) when the knot sequence was a number or None, AttributeError for (y, F) tuples in place of <code>SpringPoint</code>, and TypeError (&quot;can only concatenate list&quot;) for a list of <code>SpringPoint</code>. A list or tuple is now accepted and anything else is refused with ValueError naming the argument (Table 4as) [S, T].</li>
<li><b>F44, fixed (revision W).</b> <code>clay_spring_curve</code> and <code>sand_spring_curve</code> read the soil point without a class check, so text, None, a tuple or the other point class raised AttributeError. Each is now refused with ValueError (Table 4as) [S, T].</li>
<li><b>F45, fixed (revision W).</b> The shared <code>check_values</code> of <code>lateral_soil_response</code> raised OverflowError for an integer too large for a float (10<sup>400</sup> as a displacement, tributary length or tail). It is now refused with ValueError &quot;quantities must be finite&quot;; the change applies to every caller of <code>check_values</code> (Table 4as) [S, T].</li>
<li><b>F46, fixed (revision X).</b> <code>linear_property_at_depth</code> called <code>float()</code> on the layer values before its checks, so None or a list raised TypeError and an integer too large for a float (10<sup>400</sup>) raised OverflowError. The shared <code>check_values</code> now runs first, and each is refused with ValueError (Table 4av) [S, T].</li>
<li><b>F47, fixed (revision X).</b> <code>sand_coefficients_one</code> read the fit without a class check, so None, a coefficient tuple or text raised AttributeError. Each is now refused with ValueError naming <code>SandCoefficientFit</code> (Table 4av) [S, T].</li>
<li><b>F48, fixed (revision X).</b> With extrapolation selected, a falling layer returned a negative property (&minus;800 Pa at 19 m for 3,000 to 1,000 Pa over 0 to 10 m), although both layer values must be at least zero. An extrapolated value below zero is now refused with ValueError; zero is still returned (Tables 4au and 4av) [S, T].</li>
<li><b>F49, fixed (revision Y).</b> The shared number check of <code>slope_profile</code> called <code>math.isfinite</code> on the raw value, so an integer too large for a float (10<sup>400</sup> as the model bottom or a circle radius) raised OverflowError. It is now refused with ValueError [S, T].</li>
<li><b>F50, fixed (revision Y).</b> <code>validate_profile</code> did not check the container types: <code>layers</code> or <code>circles</code> of None raised TypeError, a layer of 5 raised TypeError, a layer given as a list raised AttributeError and a circle given as a list of its key names raised AttributeError. Each is now refused with ValueError (Table 4ax) [S, T].</li>
<li><b>F51, fixed (revision Y).</b> Revision Y accepted NumPy integers such as <code>numpy.int64(-10)</code> for the model bottom ({spd['numpy_int_bottom_m']:.3f} m). The follow-up rejects NumPy durations as well as booleans. The profile now retains the checked floats for circle geometry, saturated unit weight, permeability, seepage element size and prescribed heads so that the workbook can use them [S, T].</li>
<li><b>F53, open (revision AD).</b> When the load reaches or passes the edge of the base, <code>check_gravity_base</code> returns a sliding ratio of 0 and a failed sliding check even with no horizontal load, while its docstring calls a ratio without a load infinite. <code>tests/geotechnical/test_gravity_base.py</code> asserts that every check fails in that case, so the result is kept; overturning fails either way. Whether sliding is reported as not loaded there is a method decision [S].</li>
<li><b>F54, open (revision AI).</b> On the Hu et al. (2015) Case history 1 inputs, <code>hu_peak_resistance_kpa</code> gives 101.312 to 106.213 MN for I<sub>D</sub> 0.35 to 0.65, while the paper prints 108.9 to 113.9 MN, and <code>punch_through_screen</code> finds no capacity drop at I<sub>D</sub> 0.50, where the paper gives a punch-through distance of 6.55 m. The engine matches the printed Eqs. 4 to 14 term by term, and raising Q from 10 to 11 adds only 1.4 % at I<sub>D</sub> 0.35. The cause is not established: the paper does not print Q, the bearing area, the cone angle or its spreadsheet values. No code is changed [S, H].</li>
<li><b>F52, fixed (revision AB).</b> The <code>spudcan</code> number check passed an integer too large for a float to <code>math.isfinite</code>, which raised <code>OverflowError</code>, for example <code>clay_resistance_kpa(10**400, 0, 10)</code>. It now raises ValueError [S, T].</li>
<li><b>F36, fixed (revision AH, #9689).</b> <code>magnitude_scaling_factor</code> used the constant 174 in place of 10<sup>2.24</sup> = 173.780 from Youd et al. (2001) Eq. 24, as given in the Caltrans Geotechnical Manual, Liquefaction Evaluation (January 2020), Appendix B, Step 7 (it prints MSF 0.97 at M<sub>w</sub> 7.6). The module MSF was 0.13 % higher (1.000904 against 0.999639 at M<sub>w</sub> 7.5), which raised FS. The module now uses 10<sup>2.24</sup>; a magnitude whose MSF leaves the float range (M<sub>w</sub> 1e-200 or 1e200) raises ValueError in place of ZeroDivisionError or OverflowError [S, H, T].</li>
<li><b>F34, fixed (revision Q).</b> <code>assemble_py_family</code> raised TypeError when <code>layers</code>, <code>depths_m</code> or <code>displacements_m</code> was a number or None, and AttributeError for a layer that is not a <code>ClayLayer</code>. Each is now refused with ValueError (Table 4ac) [S, T].</li>
<li><b>F30, fixed (revision O).</b> <code>soft_clay_py</code> read <code>degradation.strength_factor</code> without a type check, so a degradation argument that is not a <code>CyclicDegradation</code> (text, a number, a boolean or a mapping) raised AttributeError. It is now refused with ValueError (Table 4y) [S, T].</li>
<li><b>F29, fixed (revision N).</b> When motion inputs were missing, the reason of <code>monopile_scour_depth</code> and <code>pipeline_scour_depth</code> ran the list of missing inputs into the next sentence without a full stop (&quot;Missing motion inputs: sediment_d50_mm, critical_shields_parameter No qualified monopile depth model.&quot;; the revision L pipeline result held the same text). The list now ends with a full stop [S, T].</li>
<li><b>F26, fixed (revision K).</b> <code>reese_sand_coefficients</code> checked its inputs with <code>math.isfinite</code> only, which accepts a boolean: True was read as a friction angle of 1&deg; (C<sub>1</sub> 0.016) or a k<sub>0</sub> of 1, and a text value raised TypeError. Both are now refused with ValueError (Table 4q) [S, T].</li>
<li><b>Monopile scour limits.</b> The p-y solve (<code>solve_head_load</code>, <code>response_at_head_displacements</code>, <code>head_stiffness_vs_scour</code>) is inventoried, not worked: the comparison with the published response of Shen et al. (Figs. 6, 7 and 14) is held by <code>tests/geotechnical/test_monopile_scour_lateral.py</code> and is not repeated here. Stress history after scour, gapping, cyclic loading, base shear and the subgrade modulus, which the source does not give, are not established [S].</li>
<li><b>Scour limits.</b> Laboratory fits, not a design code: a pipe resting on sand, flow normal to the pipe, live-bed conditions assumed (the module does not check sediment mobility; <code>scour.pipeline_scour_depth</code> does), no burial, clay, scour along the pipe or time scale [S].</li>
<li><b>Drivability limits.</b> One blow on a lumped rod. Peak driving stress, blow count and set are not compared here with a published wave-equation or dynamic-monitoring result; resistance to driving is a caller input, not derived from static capacity [S].</li>
<li><b>F21, open.</b> <code>read_gef_cpt</code> and <code>read_ags4_cpt</code> need the optional pygef and python-ags4 packages and are not run here; the reader functions they call are [S].</li>
<li>NOT_EVALUATED: pivot selection and short-rigid-pile applicability (<code>pile_resistance</code> requires the caller to establish both), tension capacity, set-up and cyclic degradation, factors of safety, lateral response loose sand and silt (Table 1 gives no values; CPT-based methods are not covered), CPT interpretation beyond <code>correct_cpt</code>, <code>normalise_cpt</code>, <code>undrained_strength</code>, <code>sand_state</code>, <code>assess_drainage</code>, <code>correct_partial_drainage</code> and <code>to_database_rows</code>, the quantitative partial-drainage correction (no published backbone fit is held), published drainage bands, inclination correction of the GEF depth, and every module outside <code>pile_capacity</code>, <code>piles</code>, <code>pile_resistance</code>, <code>gef_cpt</code>, <code>ags4_cpt</code>, <code>cpt</code>, <code>pile_drivability</code>, <code>pipeline_scour</code> and <code>monopile_scour_lateral</code>, <code>scour</code> and <code>soft_clay_py</code>, <code>degradation_factor</code>, <code>clay_tz</code>, <code>clay_qz</code> and <code>clay_tz_kraft</code> of <code>py_curves</code>, <code>liquefaction</code>, <code>gravity_anchor_sliding</code>, <code>anchors</code>, <code>tabulated_py</code>, <code>tabulated_py_curves</code>, <code>lateral_soil_springs</code> and <code>lateral_soil_response</code> (every public function, revisions W and X); for <code>anchors</code>, the DNV-RP-E301 and DNV-RP-E303 methods and factors, open-top caissons, inclined load and caisson weight; for <code>gravity_anchor_sliding</code>, a required factor of safety, combined sliding and bearing and the inclination factors; for <code>liquefaction</code>, K<sub>&sigma;</sub> other than the caller value, the fines correction to (N<sub>1</sub>)<sub>60cs</sub>, CPT-based CRR and post-triggering strength or settlement.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F8 are fixed in revisions Z and AG and F5 in revision AA. <code>slope_stability</code> should be worked in an environment that holds the optional xslope solver, against a published slope benchmark, before any factor of safety is reported; revision Y covers only its <code>slope_profile</code> preflight. The other modules of the package should each receive a report revision, starting with item 3 of the issue list (<code>py_curves</code> and the lateral modules); item 4, <code>pile_drivability</code>, is covered by revision I, and <code>pipeline_scour</code> of item 8 by revision J, <code>monopile_scour_lateral</code> by revision K and the <code>scour.py</code> sediment-motion and pipeline screens by revision L, the HEC-18 pier screen by revision M and the legacy monopile screen and rock armour by revision N, so every public function of <code>scour</code> is worked; revision O starts item 3 with the soft-clay p-y backbone of <code>py_curves</code> and revision P adds its t-z and Q-z backbones and revision Q the family assembly (the lateral solver of the module and the other lateral modules remain). Revision R works <code>liquefaction</code> of item 9; revision S works <code>gravity_anchor_sliding</code> of item 7 and revision T its <code>anchors</code>, so item 7 is worked; revision U works <code>tabulated_py</code> of item 3, revision V its <code>tabulated_py_curves</code> and revision W <code>lateral_soil_springs</code> and revision X the rest of <code>lateral_soil_response</code> (the lateral solver of <code>py_curves</code> remains); <code>slope_stability</code> and <code>slope_profile</code> remain, and the slope adapter needs the optional xslope 1.0.3 package. A rock armour check should use a stability limit with its published velocity basis; none is held. A scour depth with m near 0.4 or 0.7 should be reported from both sides of the edge (F25). A drivability result should be compared with a published wave-equation case before it is used for hammer selection. A soil classification near an I<sub>c</sub> zone boundary should be reported with both methods, as revision F shows. A pile design should use site S<sub>u</sub> and &sigma;'<sub>v</sub> profiles and the factors of the governing code, not these synthetic values.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and docstrings; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Check both sides of each equation boundary at every supported precision. Test each report table with missing, duplicate and extra rows.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Geotechnical module report: pile capacity, resistance components and CPT readers

The [module report](index.html) reviews `pile_capacity`, `piles` and
`pile_resistance`, the CPT file readers `gef_cpt` and `ags4_cpt`, and the
CPT corrections and stress normalisation of `cpt`, in
`{PACKAGE}`. It works a single-layer and a three-layer clay pile, a clay over
sand profile and the rigid-pile resistance components by hand, checks the
readers' unit conversion on synthetic soundings, and sweeps Su/sigma_v' in
clay and sigma_v' in dense sand. It records fourteen fixed defects (a negative
diameter and a negative layer thickness were accepted; `tip_resistance`
accepted a negative diameter or bearing and a NaN shaft friction;
`pile_resistance` raised OverflowError for a huge integer and AttributeError
for plain tuples, and returned inf for overflowing inputs; the CPT readers
accepted a boolean cell and a boolean area ratio, raised TypeError for a text
cell and OverflowError for a huge integer; an infinite u2 gave a wrong
message; `sand_state` evaluated Dr for a NaN Ic; `pile_drivability` read a
boolean as 1 and raised OverflowError or TypeError for a huge integer or text;
`reese_sand_coefficients` read a boolean as a number) and twelve open findings.
Revision G works `undrained_strength` and `sand_state`. Revision H works the
drainage screen and `to_database_rows`. Revision `I` works `pile_drivability`
(discretisation, free rod, impact momentum and energy ledger) and fixes F23
(a boolean was read as 1) and F24 (OverflowError and TypeError instead of
ValueError). Revision J works `pipeline_scour` against the published example
(F 0.797, Se 0.143 m against the printed 0.80 and 0.14 m) and records F25, the
steps of the source fit at m = 0.4 and 0.7. Revision K works the Reese sand
coefficients, the equivalent depths and the post-scour stress of
`monopile_scour_lateral` (far-field limit at 200 m) and fixes F26. Revision L
works the `scour.py` sediment-motion and pipeline screens by hand and fixes F27.
Revision M works the HEC-18 pier scour screen by hand and fixes F28.
Revision N works the legacy monopile scour and rock armour screens by hand and
fixes F29. Revision O works the soft-clay p-y backbone of `py_curves` by hand
and fixes F30. Revision P works its t-z and Q-z backbones by hand and fixes
F31 to F33. Revision Q works the two-layer p-y family assembly by hand and
fixes F34. Revision R works `liquefaction` on a synthetic three-layer profile
by hand, fixes F35 and records F36 (the MSF constant). Revision S works
`gravity_anchor_sliding` on a synthetic deadweight anchor by hand and fixes F37
(booleans, huge integers and unchecked inputs). Revision T works `anchors` (the
assumed NAVFAC drag power law and a synthetic suction caisson) by hand and fixes F38.
Revision U works the `tabulated_py` adapter by hand and fixes F39 and F40.
Revision V works `tabulated_py_curves` (force and depth interpolation, unit
conversions and the odd spring table) by hand and fixes F41 and F42.
Revision W works `lateral_soil_springs` (static and cyclic clay and static
sand spring tables) by hand and fixes F43 to F45. Revision X works the rest of
`lateral_soil_response` (cubic sand coefficient fits and the layer property
interpolation) by hand and fixes F46 to F48. Revision Y works the
`slope_profile` preflight on the synthetic two-layer profile of the preflight
example by hand and fixes F49 to F51. Revision Z fixes F3 and F8 (layer input
errors now name the layer); no computed value changes. Revision AA fixes F5
(per-layer alpha, unit friction and shaft friction in the result).
Revision AB works the `spudcan` clay and sand reference pressures by hand and
fixes F52 (huge integers raised OverflowError). Revision AC works
`mudmat_bearing_capacity` (undrained with inclination and eccentricity, drained
at 1 m embedment) and the `size_mudmat` grid by hand; no defect is found.
Revision AD works `gravity_base` by hand (rectangle, circle, outside load and the
width grid) and records F53 as open. Revision AE qualifies the hard
group in Table 4ah and corrects complex anchor inputs, unsigned spring
reflection and zero layer values. Revision AF refuses Decimal and
out-of-range pile layer values in `axial_capacity`, naming the layer, and caps alpha for a subnormal
Su (#9586). Revision AG refuses an F3 layer given as a dict or set and
names the F8 layer when `sand_parameters` is empty, incomplete or not a
mapping (a missing set was already named in AF). Computed
capacities are unchanged. Revision AH fixes F36: the MSF uses 10^2.24 from
Youd et al. (2001) Eq. 24 in place of 174 (#9689). Revision AI works the `spudcan`
Hu et al. (2015) peak, clay branch and punch-through screen by hand on the
paper's Case history 1 inputs and records F54 as open: the engine peaks are
about 7 % below the printed range. Revision AJ works the `spudcan` layered
envelope by hand on a synthetic stiff clay crust over soft clay: the peak is
at the mudline and the capacity recovers at 7.286 m. Revision AK checks both
sides of the scour boundaries and excludes clean sand with a corrected
blow count of at least 30 from the liquefaction triggering check.
The other geotechnical modules are not worked yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_geotechnical_module_report.py --output-dir {OUT}
```

The builder uses the standard library, pandas (for the AGS4 tables) and the
public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_geotechnical_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Check each equation boundary at every supported precision and test each
report table with missing, duplicate and extra rows.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
