# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the drilling_riser module report: tension chain, heave, riser travel, sections, joint properties and tool passage, landing string and oilfield tally, integrity screens, operations envelope tension budget (#7102)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/drilling_riser"
OUT = "docs/reports/modules/drilling_riser"
MODULES = ("stackup", "assembly", "heave_response", "motion_clearance", "section", "riser_properties",
           "tool_passage", "landing_string", "oilfield_weight_buildup", "drift_off", "damping",
           "response_correction", "conductor_response", "conductor_capacity", "operability",
           "operability_screening", "integrity", "operations_envelope")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the tension core of drilling_riser (stackup "
        "and assembly): code review, hand-calculated slip-ring and minimum top "
        "tension with one tensioner lost, rig capability check and a mud-weight "
        "sweep. check_rig_capability counted a negative failure count as extra "
        "surviving units (7 of 6 installed) and read PASS; it now refuses a "
        "negative, fractional or non-finite count and a negative or non-finite "
        "demand. tensioner_system_factor truncated 1.5 failed units to 1; it now "
        "refuses a count with a fraction."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds heave_response and motion_clearance: hand-calculated waterplane "
        "stiffness, heave period with risers, wave heave, stroke budget and stop "
        "margin, buoyancy stretch, riser travel at the tensioner on both neutral "
        "bases and a deck-clearance sweep over downward heave. "
        "deck_clearance_with_heave raised OverflowError, not ValueError, for an "
        "integer deck elevation or heave too large for a float; it now refuses "
        "it with ValueError like every other invalid input."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Adds section: hand-calculated area, second and polar moments, shear "
        "modulus and the EA, EI and GJ stiffnesses of a tubular section, and "
        "the imperial input layer. Finite diameters or moduli whose powers or "
        "products exceed the float range raised OverflowError or returned an "
        "infinite stiffness; section now refuses them with ValueError."
    ),
}, {
    "revision": "D", "date": "2026-12-25",
    "change": (
        "Adds riser_properties: joint section properties, totals and mass per "
        "metre, the equivalent buoyancy diameter, the static tension balance "
        "(with net uplift), the soil pressure normalization and the imperial "
        "joint layer, each worked by hand. Finite inputs whose products or "
        "quotients exceed the float range returned inf from four functions; "
        "they now refuse them with ValueError (F9)."
    ),
}, {
    "revision": "E", "date": "2026-12-25",
    "change": (
        "Adds tool_passage: radial clearance, minimum riser ID and connector "
        "spacing, each worked by hand, and a clearance sweep over tool OD. "
        "minimum_riser_id_required and spacing_requirement_m returned inf when "
        "finite inputs summed past the float range; they now refuse it with "
        "ValueError, and all three functions return Python floats (F10). An "
        "oversize tool still returns a negative clearance with no refusal (F11, "
        "open)."
    ),
}, {
    "revision": "F", "date": "2026-12-25",
    "change": (
        "Adds landing_string and oilfield_weight_buildup: the effective and "
        "wall tension ledger, hook load and axial-force stretch of a landing "
        "string in hydrostatic fluid, the Lame bore stress, and the oilfield "
        "tally of steel weight, mud, closed-end buoyancy, buoyancy modules, "
        "top tension and pressure heads, each worked by hand. The oilfield "
        "conversion, tension and pressure helpers returned NaN, inf or a "
        "negative density for non-finite or negative inputs; they now refuse "
        "them with ValueError (F14). F13 (#7553) is recorded as fixed."
    ),
}, {
    "revision": "G", "date": "2026-12-25",
    "change": (
        "Adds drift_off: the environmental force, constant-acceleration time to "
        "the watch circle, lead-time margin and point of disconnect of the generic "
        "drillship, worked by hand. Fix F15: a negative lead-time margin was "
        "reported with status drift_off, because the status tested the time to "
        "limit less the EDS duration and ignored t_now_s; the status now follows "
        "the reported margin. F16 (a sweep that never reaches a limit reports its "
        "end as the watch circle) stays open."
    ),
}, {
    "revision": "H", "date": "2026-12-25",
    "change": (
        "Fix F16: when every offset of the 0 to 20 % sweep was allowable, "
        "watch_circle_limit returned the sweep end as the watch circle and named the "
        "check that governs there, although no limit was reached. It now returns no "
        "governing limit, and drift_off_screen records watch_circle_basis as "
        "sweep_end (a lower bound on the watch circle) instead of limit. The generic "
        "drillship case reaches a limit inside the sweep, so its numbers are unchanged."
    ),
}, {
    "revision": "I", "date": "2026-12-25",
    "change": (
        "Adds damping: Rayleigh coefficients for a 1 % target at 0.05 Hz and 0.5 Hz "
        "and the modal damping they give, worked by hand; the target is returned at "
        "both frequencies and the minimum lies at their geometric mean. Fix F17: "
        "structural_damping_ratio raised KeyError for a material or joint type the "
        "table does not hold; it now raises ValueError naming the choices. Fix F18: "
        "the docstrings gave alpha and beta as dimensionless; they are now [1/s] and "
        "[s]. F19 stays open. The review found neither cited document in a public "
        "index (assumed not public) and did not verify the tabulated ratios."
    ),
}, {
    "revision": "J", "date": "2026-12-25",
    "change": (
        "Adds response_correction: a residual fit on eight synthetic pairs that lie on "
        "a line returns that line, and the corrected, decision and utilisation values "
        "of an upward and a downward correction, a seven-pair fit and an out-of-domain "
        "angle are worked by hand; the decision angle is never below the physics angle. "
        "Fix F20: flexjoint_utilisation took a signed decision angle as given, so -1 deg "
        "gave a utilisation of -0.25; it now uses the magnitude, as the envelope's "
        "max(abs(...)) does. Fix F21: a fj_max_limit_deg override of 0 raised "
        "ZeroDivisionError and a negative, NaN or infinite one was dropped from the "
        "max() without a note; it now raises ValueError."
    ),
}, {
    "revision": "K", "date": "2026-12-25",
    "change": (
        "Adds conductor_response: the Hetenyi beam-on-elastic-foundation moment of a "
        "synthetic conductor (H 100 kN, h_stack 5 m, k 0.4 MN/m2, EI 1 GN.m2, beta "
        "0.1 1/m) is worked by hand; the analytic peak is 703.227 kN.m at 4.636 m and "
        "the 201-node grid maximum reads 0.026 % below it. Fix F22: an extreme k / EI "
        "ratio or H * h_stack product gave NaN or inf moments or ZeroDivisionError; it "
        "now raises ValueError. Fix F23: the docstring said omitting the stand-off "
        "moment understates the peak about 10 times; the factor depends on beta "
        "h_stack and is 2.18 here."
    ),
}, {
    "revision": "L", "date": "2026-12-25",
    "change": (
        "Adds conductor_capacity: a synthetic jetted 0.9144 m conductor, 60 m into clay "
        "with Su 2 kPa at the mudline rising 1.5 kPa/m, is worked by hand: effective "
        "overburden, depth-averaged Su (47 kPa), alpha-method skin friction, the SPE "
        "77357 jetted capacity at 1 and 10 days from a 1,000 kN weight on bit, and the "
        "Matlock shallow and deep pressures. F24 (a huge integer input or an "
        "out-of-range result raised OverflowError or gave inf) and the boolean half "
        "of F25 (a section length of True was read as 1 m) were fixed by #7712. Fix "
        "F25, second half: a -inf section length now raises ValueError. Fix F26: a "
        "negative width or diameter gave negative shaft or torsional resistance; it "
        "now raises ValueError. F27 (below 0.01 day the set-up term is negative, so "
        "the capacity falls below the weight on bit) stays open."
    ),
}, {
    "revision": "M", "date": "2026-12-25",
    "change": (
        "Adds operability: a synthetic 0.8 m/m RAO with a 2.0 m allowable motion gives "
        "an Hs limit of 2.5 m, three of five synthetic sea states (1.0 to 4.0 m) are at "
        "or below it, and 5 % of 1,500 m water depth gives a 75 m watch circle, each "
        "worked by hand. Fix F28: the scatter entries of operability_fraction were not "
        "checked, so a NaN Hs counted as a non-operable sea state and a negative or "
        "boolean Hs as an operable one; each now raises ValueError. Fix F29: finite "
        "inputs whose Hs limit or watch circle left the float range returned inf; they "
        "now raise ValueError. F30 (an empty scatter reads 0.0) and F31 (the amplitude "
        "basis of the allowable motion is not stated) stay open. The operability atlas "
        "is rebuilt as 52cce70ba717 with an identical grid, and the generic campaign "
        "basis takes the new operability.py digest."
    ),
}, {
    "revision": "N", "date": "2026-12-25",
    "change": (
        "Fix F30: operability_fraction gave 0.0 for an empty scatter, which read as "
        "never operable although no sea state was evaluated; an empty list, tuple or "
        "array now raises ValueError, and the two tests that pinned 0.0 now assert "
        "the refusal. The operability atlas is rebuilt for the new operability.py "
        "digest with an identical grid. F31 stays open."
    ),
}, {
    "revision": "O", "date": "2026-12-25",
    "change": (
        "Adds operability_screening: the verdict band uc x (1 -/+ eps) at two "
        "synthetic atlas points, worked by hand (OPERABLE at 0.838, ESCALATE at "
        "1.014 whose band straddles 1.0), and the direct run reproducing an atlas "
        "node. Fix F32: a boolean or string offset or current, and a boolean depth, "
        "tension, length or stroke, were read as numbers and gave a verdict. Fix F33: "
        "the direct run screened a negative current as the same positive speed. Fix "
        "F34: the direct run raised OverflowError or ZeroDivisionError. Each now "
        "raises ValueError; negative and infinite atlas points still escalate."
    ),
}, {
    "revision": "P", "date": "2026-12-26",
    "change": (
        "Adds integrity: effective tension, suspended top tension, elastic collapse "
        "pressure, tensile and combined utilisation and Palmgren-Miner annual damage, "
        "worked by hand on synthetic SI inputs. Records F37 and F38, fixed by #8296 "
        "(booleans read as 1; tensions and moments that overflowed to inf). Fix F39: "
        "an overflowing collapse pressure returned inf. Fix F40: an overflowing "
        "utilisation raised OverflowError. Fix F41: a boolean cycles to failure was "
        "read as 1 cycle, text raised TypeError, a missing key raised KeyError and an "
        "overflowing damage returned inf. Each now raises ValueError."
    ),
}, {
    "revision": "Q", "date": "2026-12-26",
    "change": (
        "Adds operations_envelope: the ABS 2017 Eqs. (3.1) and (3.2) tension budget of a "
        "synthetic foam-joint string and the St U / D shedding frequency, worked by hand. "
        "Records F35 and F36, fixed by #8275 (fractional, boolean and NaN counts, densities "
        "and factors; NaN, infinite and boolean shedding inputs). Fix F42: RiserString "
        "accepted NaN, infinite, boolean and negative inputs, and minimum_tension then "
        "returned NaN for a NaN length, water depth, height or seawater density, inf for an "
        "infinite length, and a finite wrong tension for a boolean length read as 1 m "
        "(4,197.682 kN for lengths True and 1,500 m, a 1,501 m string) or a negative water depth, drill-floor "
        "height or seawater density. A NaN or negative flex-joint stiffness was accepted and "
        "left the tension at 1,721.464 kN; the stiffnesses do not enter the budget. Fix F43: a "
        "tension budget that overflowed returned inf. Each now raises ValueError. F44 and "
        "F45 are open: JointType checks no input; CurrentProfileShape checks matching "
        "lengths, at least two entries and increasing depths, but neither finiteness nor "
        "type."
    ),
}, {
    "revision": "R", "date": "2026-12-26",
    "change": (
        "Fix F44: JointType checked no input, so a wall of half the diameter or more gave a "
        "zero or negative bore, and a NaN, infinite, negative or boolean property reached the "
        "tension budget and the beam model. Fix F45: CurrentProfileShape let a NaN depth "
        "through its increasing-depth test and did not check the ratios. Each now raises "
        "ValueError."
    ),
}, {
    "revision": "S", "date": "2026-12-26",
    "change": (
        "F19 and F31 remain open. The review found neither the test report nor "
        "the design note in a public index (both assumed not public). F19 and "
        "section 9 cite Drilling Riser Structural Damping Test (ISOPE 2012) as "
        "a possible source. It describes a DeepStar test assumed to be the test "
        "the document number cites. No engineering values changed."
    ),
}, {
    "revision": "T", "date": "2026-12-26",
    "change": (
        "Corrects the pre-fix outcomes that revision Q recorded, after replaying the "
        "historical sources. F42: not every invalid input gave NaN; a boolean length gave "
        "a finite tension, an infinite length gave inf and a NaN stiffness left the tension "
        "unchanged. F36: an infinite diameter gave a silent 0.0 Hz, not NaN or inf. F45: "
        "CurrentProfileShape did check lengths and increasing depths at revision Q, but "
        "lacked checks for non-finite values and invalid types: a boolean ratio was used as "
        "a number (ratios 1.0 and False gave 0.0 at 10 m). No engineering values changed."
    ),
}, {
    "revision": "U", "date": "2026-12-27",
    "change": (
        "Fix F3: effective_tension accepted a depth share above 1, so "
        "effective_tension(1000, 800, 1.5) returned -200.0 kN for a point below the "
        "mudline; a share outside 0 to 1 now raises ValueError. Fix F4: "
        "RiserStackupModel.from_records applied int() to a record's count, so a count of "
        "1.5 became one joint; a fractional count now raises TypeError (fractional text "
        "raises ValueError), while a "
        "whole-number float or digit text is read as that integer. The worked example, "
        "half way down, is unchanged."
    ),
}, {
    "revision": "V", "date": "2026-12-27",
    "change": (
        "Fix F11: nothing in tool_passage compared a radial clearance with a criterion, so "
        "a caller had to test the sign of annular_clearance_mm. tool_passage_check(ID, OD, "
        "required) now returns the clearance, the criterion, the margin and a verdict "
        "(passes when the margin is at or above 0). The required clearance has no default; "
        "a 450.0 mm tool in a 480.0 mm bore against 12.7 mm gives a 2.3 mm margin and "
        "passes, and a 490.0 mm tool against 0.0 mm gives -5.0 mm and fails. "
        "annular_clearance_mm is unchanged and documents its sign."
    ),
}, {
    "revision": "W", "date": "2026-12-27",
    "change": "Check the wireline setting against installed capacity, include fluids in effective tension, separate stroke extremes and specify bottom tension for drift.",
}]
SOURCES = [f"{PACKAGE}/__init__.py"] + [f"{PACKAGE}/{m}.py" for m in MODULES] + [
    "scripts/reports/build_drilling_riser_module_report.py",
    "tests/reporting/test_drilling_riser_module_report.py",
    "tests/drilling_riser/test_tension_chain_counts_7102.py",
    "tests/drilling_riser/test_depth_share_and_count_7102.py",
    "tests/drilling_riser/test_tool_passage_check_7102.py",
    "tests/drilling_riser/test_heave_clearance_7102.py",
    "tests/drilling_riser/test_section_report_7102.py",
    "tests/drilling_riser/test_riser_properties_report_7102.py",
    "tests/drilling_riser/test_tool_passage_report_7102.py",
    "tests/drilling_riser/test_oilfield_weight_buildup_report_7102.py",
    "tests/drilling_riser/test_landing_oilfield_report_7102.py",
    "tests/drilling_riser/test_drift_off_margin_7102.py",
    "tests/drilling_riser/test_drift_off_sweep_end_7102.py",
    "tests/drilling_riser/test_damping_report_7102.py",
    "tests/drilling_riser/test_response_correction_report_7102.py",
    "tests/drilling_riser/test_conductor_response_report_7102.py",
    "tests/drilling_riser/test_conductor_capacity_report_7102.py",
    "tests/drilling_riser/test_conductor_capacity_revision_l_7102.py",
    "tests/drilling_riser/test_operability_revision_m_7102.py",
    "tests/drilling_riser/test_operability_screening_revision_o_7102.py",
    "tests/drilling_riser/test_integrity_inputs_7102.py",
    "tests/drilling_riser/test_integrity_revision_p_7102.py",
    "tests/drilling_riser/test_operations_envelope_inputs_7102.py",
    "tests/drilling_riser/test_operations_envelope_revision_q_7102.py",
    "tests/drilling_riser/test_operations_envelope_revision_r_7102.py",
    "src/digitalmodel/residual/model.py",
    f"{PACKAGE}/drift_off_config.yml",
    "src/digitalmodel/subsea/mooring_analysis/designer.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "operations_envelope.G": ("-", "9.80665 m/s^2, standard gravity."),
    "operations_envelope.SMALL_ANGLE_LIMIT_DEG": ("-", "10.0 deg; beyond this slope a response is not used for a verdict."),
    "operations_envelope.LIMIT_NAMES": ("-", "The five utilisation keys: lower and upper flex joint, stroke, conductor bending, riser stress."),
    "operations_envelope.JointType": ("OD, wall, dry mass per metre, drag diameter and Cd, foam lift fraction, auxiliary bore, SMYS, E, steel density; SI; each positive, Cd, foam lift fraction and auxiliary bore >= 0, wall < OD / 2 (F44).", "Per-metre joint properties: bore and steel areas, EI, submerged steel weight."),
    "operations_envelope.RiserString": ("Joints (type, length > 0) from the bottom up; water depth > 0; flex-joint height, drill-floor height, flex-joint stiffnesses >= 0; seawater density > 0; finite reals (F42).", "Riser from the lower to the upper flex joint; the waterline lies above the lower flex joint and below the top."),
    "operations_envelope.CurrentProfileShape": ("Depths finite and increasing, at least two, with finite speed ratios (F45).", "Current speed over surface speed against depth, linear interpolation; 0.0 above sea level."),
    "operations_envelope.Conductor": ("OD, wall, SMYS, soil modulus, E; SI.", "Conductor EI and first-yield moment for the Hetenyi beam."),
    "operations_envelope.OperatingCriteria": ("Angle limits [deg], stress and conductor fractions of yield, stroke limit [m], wave and heave allowances; caller values.", "Limits for one operating condition."),
    "operations_envelope.MinimumTension": ("-", "Steel weight, foam lift, mud term, slip-ring, vertical and setting minimum tensions [N]."),
    "operations_envelope.minimum_tension": ("RiserString; mud density >= 0 [kg/m^3]; whole tensioner and failed counts, 0 <= failed < tensioners; reduction factor in (0, 1]; weight factor > 0; buoyancy factor >= 0 (F35).", "ABS 2017 Eqs. (3.1) and (3.2) at the lower flex joint, wire-rope form; ValueError on overflow (F43)."),
    "operations_envelope.ResponseState": ("-", "Angles, stroke, stack shear, conductor moment, peak von Mises stress and its ratio to yield, small-angle flag at one offset and current."),
    "operations_envelope.RiserModel": ("RiserString, current shape, top tension [N], mud density, optional conductor, element sizes [m].", "Hermite-beam riser with two unit solutions; responses, utilisations, offset windows and natural periods (not worked in revision Q)."),
    "operations_envelope.OffsetWindow": ("-", "Acceptable offsets low_m and high_m with their governing limits; None when none exist."),
    "operations_envelope.shedding_frequency_hz": ("Speed >= 0 [m/s], diameter > 0 [m], Strouhal number > 0, finite reals (F36).", "St U / D [Hz]; ValueError on overflow (F36)."),
    "integrity.riser_effective_tension": ("T_top, w_sub, z >= 0, finite reals (F37); consistent units.", "T_top - w_sub z; negative is effective compression; ValueError on overflow (F38)."),
    "integrity.riser_collapse_pressure": ("E, t, D > 0, t < D / 2; nu 0 to 0.5; consistent units.", "Elastic collapse 2 E (t / D)^3 / (1 - nu^2) in the units of E; ValueError on overflow (F39)."),
    "integrity.minimum_top_tension": ("w_sub, L, bop_weight >= 0; safety factor >= 1.", "(w_sub L + bop_weight) x factor, suspended riser; not the API RP 16Q minimum; ValueError on overflow (F38)."),
    "integrity.tensile_utilization": ("T_eff >= 0; A_steel, F_y > 0.", "T_eff / (A_steel F_y), exact ratio; ValueError on overflow (F40)."),
    "integrity.bending_moment_from_offset": ("T_eff, delta >= 0.", "T_eff delta; ValueError on overflow (F38)."),
    "integrity.combined_loading_utilization": ("T_eff, M >= 0; T_allow, M_allow > 0.", "T_eff / T_allow + M / M_allow, linear sum; ValueError on overflow (F40)."),
    "integrity.annual_fatigue_damage": ("Sea states with n_cycles >= 0 [1/yr] and N_f > 0 or inf, real numbers (F41).", "Miner sum per year, no design fatigue factor; 0.0 when empty; ValueError on overflow (F41)."),
    "operability_screening.BASENAME": ("-", "'drilling_riser_operability', the atlas the screen reads."),
    "operability_screening.OPERABLE": ("-", "Verdict: governing utilisation <= 1.0 and its band clear of 1.0."),
    "operability_screening.INOPERABLE": ("-", "Verdict: governing utilisation > 1.0 and its band clear of 1.0."),
    "operability_screening.ESCALATE": ("-", "Verdict: band straddles 1.0, point outside the atlas, configuration differs or validation unavailable."),
    "operability_screening.OperabilityScreen": ("-", "Config token, point, governing utilisation (None when not evaluated), in-range flag, verdict, reason, provenance, configuration."),
    "operability_screening.atlas_configuration": ("Config token.", "Depth, length, tensions and section dimensions from operability_configs.yml. Steel strength and Young’s modulus use RiserSection defaults. An unknown stack-up returns {}."),
    "operability_screening.screen_operability": ("Config token; offset [% of depth] and current [m/s], real and not NaN (F32); optional own depth, tension, section.", "Atlas uc; band uc x (1 -/+ eps); ESCALATE when the band straddles 1.0 or the case is outside the atlas."),
    "operability_screening.screen_operability_direct": ("Section; depth, tension [N] > 0; offset, current >= 0 (F32, F33); optional bottom tension, length, stroke > 0.", "Exact static envelope at one point; max of the active limits; ValueError on overflow (F34)."),
    "operability.significant_wave_height_limit": ("RAO [m/m] > 0; allowable motion [m] >= 0.", "m: allowable / RAO; ValueError when the result is not finite (F29); amplitude basis not stated (F31)."),
    "operability.operability_fraction": ("Hs entries [m], finite and >= 0 (F28); Hs limit [m] >= 0.", "Count of entries at or below the limit (1e-9 relative) over the count; equal weights; ValueError for an empty scatter (F30)."),
    "operability.watch_circle_radius_m": ("Offset [% of depth] >= 0; water depth [m] >= 0.", "m: offset / 100 x depth; ValueError when the result is not finite (F29)."),
    "conductor_capacity.GRAVITY": ("-", "Default gravity 9.81 m/s2; every weight function takes gravity as an argument."),
    "conductor_capacity.ShaftResistance": ("-", "Increments and running sums of a shaft resistance, first entry zero."),
    "conductor_capacity.tubular_mass_per_length": ("Do [m] > 0; 0 <= Di < Do; rho [kg/m3] >= 0.", "kg/m: pi/4 (Do^2 - Di^2) rho."),
    "conductor_capacity.fluid_column_mass_per_length": ("D [m] >= 0; rho [kg/m3] >= 0.", "kg/m: pi/4 D^2 rho."),
    "conductor_capacity.apparent_mass_per_length": ("Do, Di [m]; rho_steel, rho_i, rho_e [kg/m3] >= 0.", "kg/m: m_steel + pi/4 Di^2 rho_i - pi/4 Do^2 rho_e (Archimedes)."),
    "conductor_capacity.string_weight": ("(mass [kg/m], length [m] >= 0) segments; g [m/s2] > 0.", "N: g sum(m L); ValueError for a huge integer (F24)."),
    "conductor_capacity.submerged_string_weight_to_depth": ("z below mudline [m]; stick-up [m]; (apparent mass, length >= 0 or +inf) sections; top mass [kg].", "N: apparent mass of the hanging length times g; ValueError for a boolean or -inf section length (F25)."),
    "conductor_capacity.weight_on_bit": ("String weight; R [-] >= 0.", "R times the weight, same unit (SPE 77357 R about 0.8)."),
    "conductor_capacity.effective_overburden_profile": ("Non-decreasing depths [m]; submerged unit weights [kN/m3]; surface stress.", "kPa: trapezoidal integral of the unit weight."),
    "conductor_capacity.depth_averaged_profile": ("Non-decreasing depths [m]; values.", "Running trapezoidal average from the first depth."),
    "conductor_capacity.skin_friction_profile": ("Su [kPa] >= 0; sigma'_v [kPa] > 0, same length.", "kPa: alpha Su by the API RP 2GEO alpha method, reused from geotechnical.piles."),
    "conductor_capacity.unit_end_bearing_clay": ("Su [kPa] >= 0; Nc [-] (9).", "kPa: Nc Su, reused from geotechnical.piles."),
    "conductor_capacity.cumulative_shaft_resistance": ("Depths [m]; unit resistance; widths >= 0 (F26).", "ShaftResistance: dQ = (r_i-1 + r_i)/2 w_i dz."),
    "conductor_capacity.factored_resistance": ("Resistance; FS > 0.", "Resistance / FS."),
    "conductor_capacity.cement_bonded_length": ("Conductor penetration [m]; top of cement [m].", "max(L - z_TOC, 0) [m]."),
    "conductor_capacity.cement_bond_capacity": ("D [m] > 0; bond stress [Pa] >= 0; length [m] >= 0.", "N: pi D f L."),
    "conductor_capacity.jetted_conductor_capacity": ("Q0 [kN]; Su_avg [kPa] >= 0; D [m] > 0; z [m] >= 0; t [day] > 0, capped at 10 by default; k 0.055.", "kN: Q0 + k Su_avg (2 + log10 t) pi D z (SPE 77357); below 0.01 day the set-up term is negative (F27)."),
    "conductor_capacity.matlock_shallow_pressure": ("Su, sigma'_v [kPa] >= 0; z [m] >= 0; D [m] > 0; J 0.5.", "kPa: 3 Su + sigma'_v + J Su z / D (Matlock 1970)."),
    "conductor_capacity.matlock_deep_pressure": ("Su [kPa] >= 0.", "kPa: 9 Su (Matlock 1970)."),
    "conductor_capacity.matlock_ultimate_pressure": ("As matlock_shallow_pressure.", "kPa: the lesser of the shallow and deep pressures."),
    "conductor_capacity.shaft_torsional_resistance": ("Axial increments; diameters >= 0 (F26).", "ShaftResistance: dT = dQ D / 2."),
    "conductor_capacity.tube_torsional_yield_torque": ("Do [m] > 0; 0 <= Di < Do; tau >= 0.", "tau J / (Do / 2), J = pi (Do^4 - Di^4) / 32."),
    "conductor_response.ConductorResponse": ("-", "Depth grid x [m] below mudline, M(x) [N.m], beta [1/m], M0 = H h_stack [N.m]; max_moment_nm is the largest |M| on the grid."),
    "conductor_response.solve_conductor_moment": ("H [N] >= 0; h_stack [m] >= 0; k [N/m2] > 0; EI [N.m2] > 0; grid depth in 1/beta; n_nodes >= 2.", "ConductorResponse: M = M0 e^-bx (cos bx + sin bx) + (H/b) e^-bx sin bx; ValueError when beta, the grid depth, M0 or H/b is not finite (F22)."),
    "damping.DAMPING_RATIOS": ("-", "Tabulated structural damping ratios [-] by material (steel, titanium) and joint type (bare, buoyant, bolted_connector); the review found neither document in a public index (assumed not public, F19)."),
    "damping.structural_damping_ratio": ("Material; joint type, keys of DAMPING_RATIOS.", "Damping ratio [-], fraction of critical; ValueError naming the choices for an unknown key (F17)."),
    "damping.rayleigh_damping_coefficients": ("omega_1, omega_2 [rad/s] > 0; zeta [-] >= 0.", "(alpha [1/s], beta [s]): alpha = 2 zeta w1 w2 / (w1 + w2), beta = 2 zeta / (w1 + w2) (F18 units)."),
    "response_correction.VON_MISES_COVERAGE": ("-", "Text marking the von Mises channel as uncorrected (physics only)."),
    "response_correction.FlexjointModels": ("upper, lower: fitted ResidualModel per flex joint.", "Frozen pair of residual models."),
    "response_correction.CorrectedFlexjoint": ("-", "Raw, corrected and decision static angles [deg], escalated flag, status and provenance."),
    "response_correction.fit_flexjoint_models": ("Measured and predicted angle sequences [deg] per joint; magnitudes used.", "FlexjointModels; a joint with fewer than 8 finite pairs or an out-of-bounds fit escalates (identity)."),
    "response_correction.correct_flexjoint_response": ("RiserResponse; FlexjointModels.", "CorrectedFlexjoint: decision = max(corrected, raw) over the joint magnitudes [deg]."),
    "response_correction.flexjoint_utilisation": ("Decision angle [deg], finite, magnitude used (F20); criteria; dyn_angle_deg >= 0; fj_max_limit_deg > 0 if given (F21).", "max(theta / mean limit, (theta + dyn) / max limit) [-]."),
    "damping.modal_damping_equivalent": ("alpha [1/s] >= 0; beta [s] >= 0; frequency [Hz] > 0.", "zeta_n = alpha / (2 w_n) + beta w_n / 2 [-], w_n = 2 pi f."),
    "drift_off.CONFIG_PATH": ("-", "Path of drift_off_config.yml, the generic banded drillship config."),
    "drift_off.SCREENING_DISCLAIMER": ("-", "Text attached to every result: quasi-static estimate conditional on the tension profile."),
    "drift_off.STATION_HELD": ("-", "Status 'station_held': net force <= 0 N."),
    "drift_off.DRIFT_OFF": ("-", "Status 'drift_off': EDS can start before the limit."),
    "drift_off.ESCALATE": ("-", "Status 'escalate': at or over the limit, or lead-time margin <= 0 s (F15)."),
    "drift_off.load_config": ("Path; default CONFIG_PATH.", "Config dict from YAML."),
    "drift_off.DriftOffResult": ("-", "Record: watch circle [m], governing limit, forces [N], time to limit [s], point of disconnect [m], lead-time margin [s], status, provenance."),
    "drift_off.environmental_force_n": ("EnvironmentalConditions (Hs [m], Tp [s], current [m/s], wind [m/s], headings [deg]); config vessel [m, t, m2].",
                                        "(total force [N], components [kN]); wave drift rho g Hs^2 B R^2 / 16, current and wind 0.5 rho Cd A V^2, vector sum; ValueError for a force <= 0."),
    "drift_off.watch_circle_limit": ("Condition; riser section; water depth, length [m]; tension [N]; criteria; offset sweep [% of depth], default 0 to 20 in 0.25.",
                                     "(largest allowable offset on the sweep [m], governing limit name)."),
    "drift_off.drift_off_screen": ("DPState; condition; riser inputs; config; x0 [m], v0 [m/s], t_now [s].",
                                   "DriftOffResult: t = (-v0 + sqrt(v0^2 + 2 a (r - x0))) / a with a = F_net / m_eff,low; margin t - t_EDS - t_now."),
    "stackup.SAFETY_FACTOR_TENSION": ("-", "1.25, a project default; the module states it is not an API RP 16Q factor."),
    "stackup.F_WT_DEFAULT": ("-", "1.05 submerged weight tolerance factor."),
    "stackup.F_BT_DEFAULT": ("-", "0.96 buoyancy loss and tolerance factor."),
    "stackup.SAFETY_FACTOR_BARLOW": ("-", "1.5 wall thickness safety factor (default)."),
    "stackup.top_tension_required": ("Submerged weight [kN]; factor [-].", "Weight x factor [kN]; a flat screen."),
    "stackup.wall_thickness_required": ("OD [mm]; pressure [MPa]; SMYS [MPa]; SF [-].", "Barlow wall P OD SF / (2 SMYS) [mm]."),
    "stackup.effective_tension": ("Top tension [kN]; submerged weight [kN]; depth share [-].", "T_top - W depth share [kN]."),
    "stackup.minimum_slip_ring_tension": ("Ws, Bn [kN]; Ai [m2]; mud and seawater weight density [kN/m3] and column [m]; f_wt, f_bt.", "T_SRmin [kN]."),
    "assembly.StackupItem": ("Normalized component record; integer count >= 1.", "One component type of a stack-up."),
    "assembly.RiserStackupModel": ("StackupItem tuple; RSU and rig handles.", "Net, dry and gross weight, uplift and length; fails closed on missing data."),
    "assembly.tensioner_system_factor": ("Units N; failed n (whole numbers); efficiency Rf in (0, 1].", "N / (Rf (N - n)) [-]."),
    "assembly.minimum_top_tension_16q": ("T_SRmin [kN]; N; n; Rf; fleet-angle factor >= 1.", "Minimum top tension [kN]."),
    "assembly.RigCapabilityCheck": ("-", "Demand, capacity [kN], utilization, unit count, verdict, reason."),
    "assembly.check_rig_capability": ("Demand [kN]; rig interface row; n_fail (whole number >= 0).", "PASS, EXCEEDS or INSUFFICIENT_DATA."),
    "heave_response.WaterplaneInput": ("Column length, width [m]; count; weight density [N/m3].", "Input record."),
    "heave_response.WaterplaneResult": ("-", "Column and total area [m2] and stiffness [N/m]."),
    "heave_response.waterplane_stiffness": ("WaterplaneInput.", "A = L B; K = gamma A per column and summed [N/m]."),
    "heave_response.PeriodInput": ("Baseline period [s]; K_w [N/m]; stiffness per riser [N/m]; riser count.", "Input record."),
    "heave_response.PeriodResult": ("-", "K_r [N/m], K_w / K_r (None without risers), period [s]."),
    "heave_response.heave_period_with_risers": ("PeriodInput.", "T = T0 / sqrt(1 + K_r / K_w) at fixed effective mass [s]."),
    "heave_response.WaveHeaveInput": ("Wave height [m]; heave RAO [m/m]; height multiplier [-].", "Input record."),
    "heave_response.WaveHeaveResult": ("-", "Heave range and amplitude [m]."),
    "heave_response.wave_heave": ("WaveHeaveInput.", "Range = H x multiplier x RAO; amplitude = range / 2 [m]."),
    "heave_response.WaveScaleInput": ("Stroke [m]; reference and target RAO [m/m]; height divisor [-].", "Input record."),
    "heave_response.scale_wave_stroke": ("WaveScaleInput.", "Stroke x target / reference / divisor [m]."),
    "heave_response.StrokeBudgetInput": ("Seven nonnegative allowances [m].", "Input record."),
    "heave_response.StrokeBudgetResult": ("-", "Upstroke, downstroke, total and signed net upstroke [m]."),
    "heave_response.stroke_budget": ("StrokeBudgetInput.", "Independent extremes, net = up [m]."),
    "heave_response.StopMarginInput": ("Up stop [m] (>= 0); signed net upstroke [m].", "Input record."),
    "heave_response.stop_margin": ("StopMarginInput.", "Up stop - net upstroke [m]; negative is past the stop."),
    "heave_response.BuoyancyStretchInput": ("K_w [N/m]; imposed heave [m]; k per riser [N/m]; count; dynamic factor [-].", "Input record."),
    "heave_response.BuoyancyStretchResult": ("-", "Force [N], riser stiffness [N/m], stretch [m], dynamic stretch [m], load per riser [N]."),
    "heave_response.buoyancy_stretch": ("BuoyancyStretchInput.", "F = K_w z; stretch F / (n k); D x stretch; D F / n."),
    "heave_response.StrokeAmplificationInput": ("Stroke [m]; amplification factor [-].", "Input record."),
    "heave_response.amplified_stroke": ("StrokeAmplificationInput.", "Stroke x factor [m]."),
    "heave_response.WavelengthInput": ("Period [s]; coefficient c [m/s2], caller qualified.", "Input record."),
    "heave_response.period_squared_wavelength_m": ("WavelengthInput.", "c T^2 [m]; no depth correction."),
    "heave_response.NEUTRAL_POSITION_BASES": ("-", "'tensioned' or 'untensioned' neutral tensioner position."),
    "heave_response.RISER_TRAVEL_METHOD": ("-", "Method text returned with every riser_travel result."),
    "heave_response.RiserTravelInput": ("L [m]; T_top [N]; w [N/m]; EA [N]; offsets, heave, tide, draft, stops [m]; basis.", "Input record; from_mapping refuses missing or unknown names."),
    "heave_response.RiserTravelResult": ("-", "Set-down, stretch, up and down parts, travel and margins [m]; verdict."),
    "heave_response.riser_travel": ("RiserTravelInput.", "Set-down L - sqrt(L^2 - X^2), stretch (T L - w L^2 / 2) / EA, travel and margins [m]."),
    "motion_clearance.DeckClearanceInput": ("Deck and still-water elevation on one datum, crest, signed upward heave, minimum [m]; datum.", "Input record."),
    "motion_clearance.deck_clearance_with_heave": ("DeckClearanceInput.", "Clearance = deck + heave - still water - crest; margin to the minimum [m]."),
    "section.INCH_TO_METER": ("-", "0.0254 m per inch (exact)."),
    "section.KSI_TO_PA": ("-", "6,894,757.293178 Pa per ksi."),
    "section.SectionProperties": ("-", "A, I, J, G, EA, EI, GJ in the consistent units of the inputs."),
    "section.cross_sectional_area": ("OD, ID [length], 0 <= ID <= OD.", "A = pi/4 (OD^2 - ID^2) [length^2]."),
    "section.moment_of_inertia": ("OD, ID [length].", "I = pi/64 (OD^4 - ID^4) [length^4]."),
    "section.polar_moment_of_inertia": ("OD, ID [length].", "J = 2 I [length^4]."),
    "section.shear_modulus": ("E > 0; -1 < nu <= 0.5.", "G = E / (2 (1 + nu))."),
    "section.section_properties": ("OD, ID [length]; E [force/length^2]; nu [-].", "SectionProperties; EA = E A, EI = E I, GJ = G J."),
    "section.section_properties_imperial": ("OD, ID [in]; E [ksi]; nu [-].", "SectionProperties in SI (m, m^2, m^4, Pa, N, N m^2)."),
    "riser_properties.FOOT_TO_METER": ("-", "0.3048 m per foot (exact, NIST SP 811 Appendix B.8)."),
    "riser_properties.KILO": ("-", "1000 (NIST SP 811 Sec. 4.3 Table 5)."),
    "riser_properties.PACKAGED_CITATION_ROOT": ("-", "Package folder used to revalidate returned citations."),
    "riser_properties.RiserJointInput": ("Count; length, OD, wall [m]; dry and apparent submerged mass per joint [kg]; E [Pa]; nu [-].", "Input record; from_imperial converts ft, in and lb with an explicit kg/lb factor and E in kPa."),
    "riser_properties.JointProperties": ("-", "ID [m]; A [m2]; I, J [m4]; EA [N]; EI, GJ [N m2]; total length [m]; total masses [kg]; masses per metre [kg/m]."),
    "riser_properties.compute_joint_properties": ("RiserJointInput.", "ID = OD - 2t; section properties; n L; n m; m / L."),
    "riser_properties.BuoyancyInput": ("Dry and submerged mass [kg/m]; bore [m]; water density [kg/m3].", "Input record; submerged above dry is refused."),
    "riser_properties.compute_buoyancy_diameter_m": ("BuoyancyInput.", "Db = sqrt(4 (m_dry - m_sub) / (pi rho) + Di^2) [m]."),
    "riser_properties.apparent_mass_from_ratio": ("Dry mass [kg]; ratio r <= 1 [-].", "m_dry r [kg]; negative r is net uplift."),
    "riser_properties.mass_from_linear_density": ("Linear mass [kg/m]; length [m].", "mu L [kg]."),
    "riser_properties.TensionInput": ("Top tension [N]; signed in-service mass [kg]; gravity [m/s2].", "Input record."),
    "riser_properties.TensionBalance": ("-", "In-service weight [N]; bottom tension [N], negative in compression."),
    "riser_properties.compute_tension_balance": ("TensionInput.", "W = m g; T_bottom = T_top - W [N]; no pressure correction."),
    "riser_properties.SoilResistanceInput": ("Deflection [m]; signed line load [N/m]; reference diameter [m].", "Input record; from_imperial with an explicit N/lbf factor."),
    "riser_properties.compute_soil_pressure_pa": ("SoilResistanceInput.", "q = p / D_ref [Pa]."),
    "tool_passage.DEFAULT_MARGIN_M": ("-", "1.5 m spacing margin; the module calls it industry practice and cites no source."),
    "tool_passage.annular_clearance_mm": ("Riser ID, tool OD [mm], both > 0.", "(ID - OD) / 2 [mm]; negative when the tool is larger than the bore."),
    "tool_passage.ToolPassageCheck": ("-", "Result of tool_passage_check: clearance, required clearance and margin [mm], passes."),
    "tool_passage.tool_passage_check": ("Riser ID, tool OD [mm], both > 0; required radial clearance [mm] >= 0, no default.", "Margin = (ID - OD) / 2 - required [mm]; passes when the margin is >= 0 (F11, revision V)."),
    "tool_passage.minimum_riser_id_required": ("Tool OD [mm] > 0; radial clearance [mm] >= 0.", "OD + 2 c [mm]."),
    "tool_passage.spacing_requirement_m": ("Connector and tool length [m] >= 0; margin [m] >= 0, default 1.5.", "Connector + tool + margin [m]."),
    "landing_string.STATUSES": ("-", "'cited' or 'assumed', the allowed input statuses."),
    "landing_string.Quantity": ("Value; SI unit symbol; status; source.", "A checked input; a wrong unit is refused, not converted."),
    "landing_string.StringSection": ("Name; OD, wall, length [m]; steel density [kg/m3]; E [Pa].", "One uniform section, listed top to bottom."),
    "landing_string.Payload": ("Force [N]; load basis, which must be 'effective'.", "Bottom boundary force."),
    "landing_string.LandingStringCase": ("Sections; payload; inside and outside fluid density [kg/m3]; surface pressure [Pa]; overpull [N]; g [m/s2].", "Input record; no defaults."),
    "landing_string.SectionResult": ("-", "Depths [m]; effective and wall tension [N] and axial stress [Pa] at both ends; stretch [m]."),
    "landing_string.LandingStringResult": ("-", "Section results; hook load [N]; total axial-force stretch [m]."),
    "landing_string.analyse_landing_string": ("LandingStringCase.", "Te = Tw - p_i A_i + p_o A_o; Te_top = Te_bot + w_e L; hook = Tw(0) - p_s A_i; stretch from the mean Tw."),
    "landing_string.BoreStress": ("-", "Axial, hoop, radial and von Mises stress [Pa]; utilisation [-]."),
    "landing_string.bore_stress": ("OD, wall [m]; axial, inside and outside pressure, yield [Pa]; allowable ratio in (0, 1].", "Lame hoop stress at the bore, radial -p_i, von Mises, utilisation vm / (ratio x yield)."),
    "oilfield_weight_buildup.GAL_PER_BBL": ("-", "42 US gal per barrel."),
    "oilfield_weight_buildup.IN3_PER_GAL": ("-", "231 in3 per US gallon (NIST Handbook 44, as the module cites)."),
    "oilfield_weight_buildup.FT3_PER_BBL": ("-", "42 x 231 / 1728 = 5.614583 ft3 per barrel."),
    "oilfield_weight_buildup.STEEL_DENSITY_LB_FT3": ("-", "490 lb/ft3 steel."),
    "oilfield_weight_buildup.SEAWATER_DENSITY_LB_FT3": ("-", "64.0 lb/ft3 seawater basis."),
    "oilfield_weight_buildup.FRESHWATER_DENSITY_LB_FT3": ("-", "62.4 lb/ft3 fresh water."),
    "oilfield_weight_buildup.ppg_from_lb_ft3": ("Density [lb/ft3] >= 0.", "rho x 231 / 1728 [ppg]."),
    "oilfield_weight_buildup.gradient_from_lb_ft3": ("Density [lb/ft3] >= 0.", "rho / 144 [psi/ft]."),
    "oilfield_weight_buildup.gradient_from_ppg": ("Density [ppg] >= 0.", "rho x 1728 / 231 / 144 [psi/ft]."),
    "oilfield_weight_buildup.SEAWATER_PPG": ("-", "8.5556 ppg from 64.0 lb/ft3."),
    "oilfield_weight_buildup.FRESHWATER_PPG": ("-", "8.3417 ppg from 62.4 lb/ft3."),
    "oilfield_weight_buildup.SEAWATER_GRADIENT_PSI_FT": ("-", "0.44444 psi/ft from 64.0 lb/ft3."),
    "oilfield_weight_buildup.FRESHWATER_GRADIENT_PSI_FT": ("-", "0.43333 psi/ft from 62.4 lb/ft3."),
    "oilfield_weight_buildup.annulus_area": ("D, d [any length], 0 <= d <= D.", "pi/4 (D^2 - d^2) [length^2]."),
    "oilfield_weight_buildup.steel_weight_per_foot": ("Area [in2] >= 0; density [lb/ft3], default 490.", "A / 144 x rho [lb/ft]."),
    "oilfield_weight_buildup.fluid_column_weight": ("D, d [in]; length [ft]; density [ppg].", "Annulus volume / 5.614583 x 42 x rho [lb]."),
    "oilfield_weight_buildup.displaced_seawater_weight": ("D, d [in]; length [ft]; seawater [ppg]; flooded flag.", "Buoyancy [lb], negative: full outside volume closed-end, wall only flooded."),
    "oilfield_weight_buildup.buoyancy_module_net_upthrust": ("Module OD, pipe OD [in]; length [ft]; module and seawater density [lb/ft3]; count.", "n V (rho_b - rho_sw) [lb]; negative is uplift."),
    "oilfield_weight_buildup.buoyancy_module_weight": ("Module OD, pipe OD [in]; length [ft]; density [lb/ft3]; count.", "n V rho_b [lb] dry."),
    "oilfield_weight_buildup.top_tension": ("Wet weight [lb], finite; factor >= 0.", "Weight x factor [lb]."),
    "oilfield_weight_buildup.buoyancy_compensation": ("Uplift [lb], negative; gross weight [lb], non-zero.", "-U / W [-]."),
    "oilfield_weight_buildup.shut_in_surface_pressure": ("Reservoir pressure [psi]; TVD [ft] >= 0; gradient [psi/ft] >= 0.", "p_res - G TVD [psi]."),
    "oilfield_weight_buildup.hydrostatic_head_pressure": ("Depth [ft], gradient [psi/ft], factor, all >= 0.", "G h x factor [psi]."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "slip_ring": {"submerged_weight_kn": 2000.0, "buoyancy_uplift_kn": 1500.0,
                  "internal_area_m2": 0.18, "mud_density_kn_m3": 15.0, "mud_column_m": 1500.0,
                  "seawater_density_kn_m3": 10.05, "seawater_column_m": 1500.0},
    "tensioners": {"n_units": 6, "n_fail": 1, "efficiency": 0.9, "fleet_angle_factor": 1.0},
    "rig": {"rig_ref": "synthetic", "tensioner_type": "wireline", "n_tensioners": None,
            "n_tension_wires": 6, "tensioner_capacity_kips": 150.0,
            "tensioner_capacity_basis": "per_unit"},
    "barlow": {"od_mm": 533.4, "design_pressure_mpa": 10.0, "smys_mpa": 552.0},
    "depth_share": 0.5,
    "mud_sweep_kn_m3": [10.05, 12.0, 14.0, 16.0, 18.0, 20.0],
    "waterplane": {"column_length_m": 10.0, "column_width_m": 8.0, "column_count": 4,
                   "fluid_weight_density_n_m3": 10050.0},
    "period": {"baseline_period_s": 20.0, "riser_stiffness_n_m": 100000.0, "riser_count": 4},
    "wave": {"wave_height_m": 10.0, "heave_rao_ratio": 0.5, "height_multiplier_ratio": 1.86},
    "budget": {"tide_upstroke_m": 1.0, "offset_downstroke_m": 0.7, "current_downstroke_m": 0.3,
               "surge_downstroke_m": 0.5, "tide_downstroke_m": 1.0, "up_stop_m": 5.0},
    "stretch": {"imposed_heave_m": 0.5, "dynamic_factor_ratio": 1.3},
    "travel": {"riser_length_m": 1500.0, "top_tension_n": 3.0e6, "weight_in_water_n_m": 1000.0,
               "axial_stiffness_n": 5.0e9, "steady_offset_m": 30.0, "dynamic_offset_m": 15.0,
               "heave_amplitude_m": 2.0, "tide_amplitude_m": 1.0, "draft_change_m": 0.5,
               "up_travel_available_m": 8.0, "down_travel_available_m": 8.0},
    "deck": {"deck_elevation_m": 25.0, "still_water_elevation_m": 1.5, "crest_height_m": 12.0,
             "required_clearance_m": 1.5, "datum": "LAT"},
    "deck_heave_sweep_m": [0.0, -2.0, -4.0, -6.0, -8.0, -10.0, -12.0],
    "section": {"outer_diameter": 0.5, "inner_diameter": 0.45, "youngs_modulus": 207.0e9,
                "poisson_ratio": 0.3},
    "section_imperial": {"outer_diameter_in": 21.0, "inner_diameter_in": 19.25,
                         "youngs_modulus_ksi": 30000.0, "poisson_ratio": 0.3},
    # Revision D: the revision C tube as 10 joints of 25 m.
    "joint": {"joint_count_dimensionless": 10, "joint_length_m": 25.0, "outer_diameter_m": 0.5,
              "wall_thickness_m": 0.025, "dry_mass_per_joint_kg": 5000.0,
              "submerged_mass_per_joint_kg": 4000.0, "youngs_modulus_pa": 207.0e9,
              "poisson_ratio_dimensionless": 0.3},
    "water_density_kg_m3": 1025.0,
    "tension": {"top_tension_n": 2.0e6, "inservice_mass_kg": 40000.0, "gravity_m_per_s2": 9.80665},
    "uplift_tension": {"top_tension_n": 1.0e6, "inservice_mass_kg": -20000.0, "gravity_m_per_s2": 9.80665},
    "soil": {"deflection_m": 0.0254, "line_load_n_per_m": 50000.0, "reference_diameter_m": 0.5},
    "joint_imperial": {"joint_count_dimensionless": 1, "joint_length_ft": 75.0, "outer_diameter_in": 21.0,
                       "wall_thickness_in": 0.875, "dry_mass_per_joint_lb": 10000.0,
                       "submerged_mass_per_joint_lb": 8000.0, "youngs_modulus_kpa": 2.07e8,
                       "poisson_ratio_dimensionless": 0.3, "mass_conversion_kg_per_lb": 0.45359237},
    # Revision E: tool passage.
    "tool": {"riser_id_mm": 480.0, "tool_od_mm": 450.0, "clearance_mm": 12.7,
             "connector_length_m": 1.2, "tool_length_m": 9.0},
    "tool_od_sweep_mm": [400.0, 420.0, 440.0, 450.0, 460.0, 470.0, 480.0, 490.0],
    # Revision F: one-section landing string in water (g = 10 for clean arithmetic).
    "landing": {"outer_diameter_m": 0.2, "wall_thickness_m": 0.02, "length_m": 1000.0,
                "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": 2.0e11, "payload_n": 1.0e5,
                "fluid_density_kg_m3": 1000.0, "gravity_m_s2": 10.0, "overpull_n": 50000.0,
                "surface_pressure_pa": 10.0e6},
    "bore": {"od_m": 0.2, "wall_m": 0.02, "axial_pa": 50.0e6, "inside_pa": 10.0e6,
             "outside_pa": 0.0, "yield_pa": 400.0e6, "allowable_ratio": 0.8},
    # Revision F: oilfield tally of a 21 in x 19.5 in riser, 1000 ft.
    "oilfield": {"od_in": 21.0, "id_in": 19.5, "length_ft": 1000.0, "mud_ppg": 12.0,
                 "module_od_in": 40.0, "module_length_ft": 400.0, "module_density_lb_ft3": 30.0, "tension_factor": 1.25,
                 "head_depth_ft": 5000.0, "reservoir_psi": 5000.0, "tvd_ft": 10000.0,
                 "gas_gradient_psi_ft": 0.1},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def _round_floats(value, places=12):
    """Round NumPy-derived floats so the committed results rebuild on every runner.

    A least-squares fit or a NumPy sin/cos differs in its last bits between NumPy
    builds and CPUs (a fitted bias of 4.95e-16 against 0 on another runner).
    """
    if isinstance(value, float):
        return round(value, places) + 0.0
    if isinstance(value, dict):
        return {k: _round_floats(v, places) for k, v in value.items()}
    if isinstance(value, list):
        return [_round_floats(v, places) for v in value]
    return value


def _refusal(call):
    try:
        call()
    except (TypeError, ValueError) as exc:
        return f"{type(exc).__name__}: {exc}"
    return "accepted"


def _chain(slip, tens, rig):
    from digitalmodel.drilling_riser import assembly, stackup

    t_sr = stackup.minimum_slip_ring_tension(**slip)
    factor = assembly.tensioner_system_factor(tens["n_units"], tens["n_fail"], tens["efficiency"])
    t_min = assembly.minimum_top_tension_16q(t_sr, **tens)
    # The installed setting already includes N / (N - n).
    check = assembly.check_rig_capability(t_min, rig, n_fail=0)
    return {"t_srmin_kn": t_sr, "system_factor": factor, "t_min_kn": t_min,
            "capacity_kn": check.capacity_kn, "utilization": check.utilization,
            "verdict": check.verdict}


DRIFT = {"hs_m": 3.0, "tp_s": 10.0, "current_mps": 0.3, "wind_mps": 15.0, "heading_deg": 0.0,
         "od_m": 0.5334, "wall_m": 0.0254, "water_depth_m": 1500.0, "length_m": 1500.0,
         "tension_n": 5.0e6, "bottom_tension_n": 3.0e6, "flexjoint_mean_deg": 2.0, "flexjoint_max_deg": 4.0,
         "von_mises_factor": 0.67, "x0_m": 5.0, "v0_mps": 0.0, "t_now_s": [0.0, 50.0, 100.0]}


def calculate_drift():
    """Call drift_off on the generic drillship config (revision G)."""
    from digitalmodel.drilling_riser import drift_off
    from digitalmodel.drilling_riser.envelope import EnvelopeCriteria, RiserSection
    from digitalmodel.drilling_riser.telemetry_inputs import DPState
    from digitalmodel.subsea.mooring_analysis.models import EnvironmentalConditions

    d = DRIFT
    h = d["heading_deg"]
    condition = EnvironmentalConditions(
        wave_hs=d["hs_m"], wave_tp=d["tp_s"], wave_direction=h, current_speed=d["current_mps"],
        current_direction=h, wind_speed=d["wind_mps"], wind_direction=h)
    config = drift_off.load_config()
    rows = []
    for t_now in d["t_now_s"]:
        r = drift_off.drift_off_screen(
            DPState(thrusters_online=0, total_available_thrust_n=0.0, total_commanded_thrust_n=0.0),
            condition, section=RiserSection(outer_diameter_m=d["od_m"], wall_thickness_m=d["wall_m"]),
            water_depth_m=d["water_depth_m"], length_m=d["length_m"], tension_n=d["tension_n"],
            criteria=EnvelopeCriteria(d["flexjoint_mean_deg"], d["flexjoint_max_deg"], d["von_mises_factor"]),
            config=config, x0_m=d["x0_m"], v0_mps=d["v0_mps"], t_now_s=t_now,
            bottom_tension_n=d["bottom_tension_n"])
        rows.append({"t_now_s": t_now, "r_watch_m": r.r_watch_m, "governing_limit": r.governing_limit,
                     "f_env_n": r.f_env_n, "time_to_limit_s": r.time_to_limit_s,
                     "lead_time_margin_s": r.lead_time_margin_s,
                     "point_of_disconnect_m": r.point_of_disconnect_m, "status": r.status,
                     "components_kn": r.provenance["environmental_force_components_kn"]})
    return {"inputs": d, "config": {k: config[k] for k in ("m_eff_low_kg", "t_eds_s", "thrust_efficiency")},
            "vessel": config["vessel"], "rows": rows}


DAMP = {"f1_hz": 0.05, "f2_hz": 0.5, "zeta": 0.01,
        "check_hz": [0.02, 0.05, 0.158113883008419, 0.5, 1.0]}


def calculate_damping():
    """Call damping on synthetic target frequencies (revision I)."""
    from digitalmodel.drilling_riser import damping

    d = DAMP
    w1, w2 = 2.0 * math.pi * d["f1_hz"], 2.0 * math.pi * d["f2_hz"]
    alpha, beta = damping.rayleigh_damping_coefficients(w1, w2, d["zeta"])
    rows = [{"freq_hz": f, "zeta": damping.modal_damping_equivalent(alpha, beta, f)} for f in d["check_hz"]]
    table = {m: {j: damping.structural_damping_ratio(m, j) for j in joints}
             for m, joints in damping.DAMPING_RATIOS.items()}
    return {"inputs": d, "omega_1": w1, "omega_2": w2, "alpha": alpha, "beta": beta, "rows": rows,
            "table": table,
            "f17_unknown_material": _refusal(lambda: damping.structural_damping_ratio("aluminium", "bare")),
            "f17_unknown_joint": _refusal(lambda: damping.structural_damping_ratio("steel", "welded"))}


RESP = {"pred_deg": [0.5, 0.75, 1.0, 1.25, 1.5, 1.75, 2.0, 2.25],
        "up": {"upper": [1.2, 0.1], "lower": [0.8, 0.0]},
        "down": {"upper": [0.8, 0.0], "lower": [0.8, 0.0]},
        "angle_upper_deg": 1.5, "angle_lower_deg": -1.0, "out_of_domain_upper_deg": 2.5,
        "mean_limit_deg": 2.0, "max_limit_deg": 4.0, "von_mises_factor": 0.67, "dyn_angle_deg": 0.5}


def calculate_response_correction():
    """Call response_correction on synthetic pairs that lie on a line (revision J)."""
    from digitalmodel.drilling_riser import response_correction as rc
    from digitalmodel.drilling_riser.envelope import EnvelopeCriteria
    from digitalmodel.drilling_riser.riser_response import RiserResponse

    d = RESP
    crit = EnvelopeCriteria(d["mean_limit_deg"], d["max_limit_deg"], d["von_mises_factor"])

    def models(case, n=len(d["pred_deg"])):
        p = d["pred_deg"][:n]
        (su, bu), (sl, bl) = d[case]["upper"], d[case]["lower"]
        return rc.fit_flexjoint_models(
            measured_upper_deg=[su * x + bu for x in p], predicted_upper_deg=p,
            measured_lower_deg=[sl * x + bl for x in p], predicted_lower_deg=p)

    def response(upper):
        return RiserResponse(z_m=[0.0, 1.0], deflection_m=[0.0, 0.0], bending_moment_nm=[0.0, 0.0],
                             angle_lower_rad=math.radians(d["angle_lower_deg"]),
                             angle_upper_rad=math.radians(upper))

    def case(m, upper=d["angle_upper_deg"]):
        cf = rc.correct_flexjoint_response(response(upper), m)
        return {"raw_deg": cf.raw_static_angle_deg, "corrected_deg": cf.corrected_static_angle_deg,
                "decision_deg": cf.decision_static_angle_deg, "status": cf.status,
                "utilisation": rc.flexjoint_utilisation(cf.decision_static_angle_deg, crit,
                                                        dyn_angle_deg=d["dyn_angle_deg"])}

    up = models("up")
    fit = {j: {"scale": getattr(up, j).scale, "bias": getattr(up, j).bias, "status": getattr(up, j).status}
           for j in ("upper", "lower")}
    return _round_floats({"inputs": d, "fit_up": fit, "up": case(up), "down": case(models("down")),
            "seven_pairs": case(models("up", n=7)), "out_of_domain": case(up, d["out_of_domain_upper_deg"]),
            "f20_minus_one_deg": rc.flexjoint_utilisation(-1.0, crit),
            "f21_zero_limit": _refusal(lambda: rc.flexjoint_utilisation(1.0, crit, fj_max_limit_deg=0.0)),
            "f21_nan_limit": _refusal(lambda: rc.flexjoint_utilisation(1.0, crit, fj_max_limit_deg=math.nan))})


COND = {"shear_n": 100.0e3, "stand_off_m": 5.0, "soil_modulus_n_per_m2": 4.0e5, "ei_nm2": 1.0e9,
        "profile_x_m": [0.0, 5.0, 10.0, 20.0, 40.0]}


def calculate_conductor():
    """Call conductor_response on a synthetic conductor (revision K)."""
    from digitalmodel.drilling_riser import conductor_response as cr

    d = COND
    kw = {k: d[k] for k in ("shear_n", "stand_off_m", "soil_modulus_n_per_m2", "ei_nm2")}
    r = cr.solve_conductor_moment(**kw)
    beta = r.beta_per_m
    bx = math.atan(1.0 / (1.0 + 2.0 * beta * d["stand_off_m"]))
    m0, h = r.stand_off_moment_nm, d["shear_n"]
    peak = math.exp(-bx) * (m0 * (math.cos(bx) + math.sin(bx)) + h / beta * math.sin(bx))
    soil_only = math.exp(-math.pi / 4.0) * math.sin(math.pi / 4.0) * h / beta
    # The grid maximum comes from NumPy sin/cos, whose last bits differ between
    # NumPy builds and CPUs; round it so the committed results rebuild everywhere.
    grid_max = round(r.max_moment_nm, 3)
    profile = []
    for x in d["profile_x_m"]:
        e, c, s = math.exp(-beta * x), math.cos(beta * x), math.sin(beta * x)
        profile.append({"x_m": x, "moment_nm": m0 * e * (c + s) + h / beta * e * s})
    return {"inputs": d, "beta_per_m": beta, "stand_off_moment_nm": m0,
            "peak_x_m": bx / beta, "peak_moment_nm": peak, "grid_max_moment_nm": grid_max,
            "grid_shortfall_pct": round(100.0 * (peak - grid_max) / peak, 9),
            "soil_only_peak_nm": soil_only, "peak_ratio": peak / soil_only, "profile": profile,
            "f22_large_beta": _refusal(lambda: cr.solve_conductor_moment(**dict(
                kw, soil_modulus_n_per_m2=1.0e300, ei_nm2=1.0e-10))),
            "f22_zero_beta": _refusal(lambda: cr.solve_conductor_moment(**dict(
                kw, soil_modulus_n_per_m2=1.0e-300, ei_nm2=1.0e300))),
            "f22_moment_overflow": _refusal(lambda: cr.solve_conductor_moment(**dict(
                kw, shear_n=1.0e200, stand_off_m=1.0e200)))}


CAP = {"depths_m": [0.0, 20.0, 40.0, 60.0], "su_mudline_kpa": 2.0, "su_gradient_kpa_m": 1.5,
       "submerged_unit_weight_kn_m3": 6.0, "diameter_m": 0.9144, "string_weight_n": 1.25e6,
       "utilisation_ratio": 0.8, "times_day": [0.01, 1.0, 10.0],
       "matlock_points": [{"z_m": 2.0, "su_kpa": 5.0, "sv_kpa": 12.0}, {"z_m": 10.0, "su_kpa": 17.0, "sv_kpa": 60.0}]}


def calculate_conductor_capacity():
    """Call conductor_capacity on a synthetic jetted conductor (revision L)."""
    from digitalmodel.drilling_riser import conductor_capacity as cc

    d = CAP
    z = d["depths_m"]
    su = [d["su_mudline_kpa"] + d["su_gradient_kpa_m"] * x for x in z]
    sv = cc.effective_overburden_profile(z, [d["submerged_unit_weight_kn_m3"]] * len(z))
    su_avg = cc.depth_averaged_profile(z, su)
    friction = cc.skin_friction_profile(su[1:], sv[1:])
    q0 = cc.weight_on_bit(d["string_weight_n"], d["utilisation_ratio"]) / 1000.0
    jetted = [{"t_day": t, "q_kn": cc.jetted_conductor_capacity(q0, su_avg[-1], d["diameter_m"], z[-1], t)}
              for t in d["times_day"]]
    matlock = [{**pt, "shallow_kpa": cc.matlock_shallow_pressure(pt["su_kpa"], pt["sv_kpa"], pt["z_m"], d["diameter_m"]),
                "deep_kpa": cc.matlock_deep_pressure(pt["su_kpa"]),
                "ultimate_kpa": cc.matlock_ultimate_pressure(pt["su_kpa"], pt["sv_kpa"], pt["z_m"], d["diameter_m"])}
               for pt in d["matlock_points"]]
    return {"inputs": d, "su_kpa": su, "sv_kpa": sv, "su_avg_kpa": su_avg,
            "friction_kpa": [0.0] + friction, "q0_kn": q0, "jetted": jetted, "matlock": matlock,
            "f27_below_0_01_day_kn": cc.jetted_conductor_capacity(q0, su_avg[-1], d["diameter_m"], z[-1], 0.001),
            "f24_huge_integer": _refusal(lambda: cc.tubular_mass_per_length(10**400, 0.0, 7850.0)),
            "f25_boolean_length": _refusal(lambda: cc.submerged_string_weight_to_depth(
                30.0, 5.0, [(100.0, True), (50.0, math.inf)])),
            "f25_minus_inf_length": _refusal(lambda: cc.submerged_string_weight_to_depth(
                30.0, 5.0, [(100.0, -math.inf), (50.0, math.inf)])),
            "f26_negative_width": _refusal(lambda: cc.cumulative_shaft_resistance([0.0, 10.0], [5.0, 5.0], [-2.0, -2.0])),
            "f26_negative_diameter": _refusal(lambda: cc.shaft_torsional_resistance([0.0, 100.0], [-1.0, -1.0]))}


OPER = {"rao_m_per_m": 0.8, "allowable_motion_m": 2.0, "hs_scatter_m": [1.0, 2.0, 2.5, 3.0, 4.0],
        "offset_pct": 5.0, "water_depth_m": 1500.0}


def calculate_operability():
    """Call operability on a synthetic RAO, scatter and water depth (revision M)."""
    from digitalmodel.drilling_riser import operability as op

    d = OPER
    hs_limit = op.significant_wave_height_limit(d["rao_m_per_m"], d["allowable_motion_m"])
    return {"inputs": d, "hs_limit_m": hs_limit,
            "rows": [{"hs_m": hs, "operable": hs <= hs_limit} for hs in d["hs_scatter_m"]],
            "fraction": op.operability_fraction(d["hs_scatter_m"], hs_limit),
            "watch_circle_m": op.watch_circle_radius_m(d["offset_pct"], d["water_depth_m"]),
            "f28_nan_entry": _refusal(lambda: op.operability_fraction([1.0, math.nan, 3.0], 2.5)),
            "f28_negative_entry": _refusal(lambda: op.operability_fraction([1.0, -2.0, 3.0], 2.5)),
            "f28_boolean_entry": _refusal(lambda: op.operability_fraction([1.0, True], 2.5)),
            "f29_hs_limit_overflow": _refusal(lambda: op.significant_wave_height_limit(1e-320, 1e10)),
            "f29_watch_circle_overflow": _refusal(lambda: op.watch_circle_radius_m(1e308, 1e308)),
            "f30_empty_scatter": _refusal(lambda: op.operability_fraction([], 3.0))}


SCREEN = {"config": "rsu_a__drilling", "points": [(0.5, 0.25), (1.5, 0.0)], "node": (1.0, 0.0),
          "water_depth_m": 1500.0, "tension_n": 3.0e6, "bottom_tension_n": 0.6e6,
          "tj_stroke_m": 12.0, "outer_diameter_m": 0.5334, "wall_thickness_m": 0.0254}


def calculate_operability_screening():
    """Call operability_screening on the committed generic atlas (revision O)."""
    from digitalmodel.drilling_riser import operability_atlas as oa
    from digitalmodel.drilling_riser import operability_screening as sc
    from digitalmodel.drilling_riser.envelope import RiserSection
    from digitalmodel.parametric.atlas import Atlas

    d = SCREEN
    root = ROOT / "atlases"
    atlas = Atlas.load(root, oa.BASENAME)
    rows = []
    for off, cur in d["points"]:
        point = {"config": d["config"], "offset_pct": off, "current_speed_mps": cur}
        s = sc.screen_operability(d["config"], off, cur, atlas_root=root)
        rows.append({"offset_pct": off, "current_speed_mps": cur,
                     "uc": s.governing_utilisation, "eps": atlas.local_error(point),
                     "light": s.light})
    section = RiserSection(outer_diameter_m=d["outer_diameter_m"], wall_thickness_m=d["wall_thickness_m"])
    case = {"section": section, "water_depth_m": d["water_depth_m"], "tension_n": d["tension_n"],
            "bottom_tension_n": d["bottom_tension_n"], "tj_stroke_m": d["tj_stroke_m"]}
    off, cur = d["node"]
    node = sc.screen_operability(d["config"], off, cur, atlas_root=root)
    direct = sc.screen_operability_direct(**case, offset_pct=off, current_speed_mps=cur)
    return {"inputs": {k: v for k, v in d.items()}, "rows": rows,
            "node_atlas_uc": node.governing_utilisation, "node_direct_uc": direct.governing_utilisation,
            "f32_boolean_offset": _refusal(lambda: sc.screen_operability(d["config"], True, 0.5, atlas_root=root)),
            "f32_string_current": _refusal(lambda: sc.screen_operability(d["config"], 2.0, "0.5", atlas_root=root)),
            "f32_boolean_depth": _refusal(lambda: sc.screen_operability_direct(
                **{**case, "water_depth_m": True}, offset_pct=2.0, current_speed_mps=0.5)),
            "f33_negative_current": _refusal(lambda: sc.screen_operability_direct(
                **case, offset_pct=2.0, current_speed_mps=-0.5)),
            "f34_zero_length": _refusal(lambda: sc.screen_operability_direct(
                **case, offset_pct=2.0, current_speed_mps=0.5, length_m=0.0)),
            "f34_offset_overflow": _refusal(lambda: sc.screen_operability_direct(
                **case, offset_pct=1e300, current_speed_mps=0.5)),
            "negative_offset_light": sc.screen_operability(d["config"], -1.0, 0.5, atlas_root=root).light}


INTEG = {"t_top_n": 1000e3, "w_sub_n_m": 2e3, "z_m": 300.0, "bop_weight_n": 50e3,
         "safety_factor": 1.2, "e_pa": 207e9, "t_m": 0.025, "d_m": 0.5, "nu": 0.3,
         "t_eff_n": 400e3, "a_steel_m2": 0.04, "f_y_pa": 500e6, "moment_tension_n": 500e3,
         "delta_m": 2.0, "t_allow_n": 1000e3, "m_allow_nm": 4000e3,
         "sea_states": [{"n_cycles": 1e5, "N_f": 1e7}, {"n_cycles": 2e4, "N_f": 4e6}]}


def calculate_integrity():
    """Call integrity on synthetic SI inputs (revision P)."""
    from digitalmodel.drilling_riser import integrity as g

    d = INTEG
    moment = g.bending_moment_from_offset(d["moment_tension_n"], d["delta_m"])
    damage = g.annual_fatigue_damage(d["sea_states"])
    return {"inputs": d,
            "effective_tension_n": g.riser_effective_tension(d["t_top_n"], d["w_sub_n_m"], d["z_m"]),
            "minimum_top_tension_n": g.minimum_top_tension(d["w_sub_n_m"], d["z_m"], d["bop_weight_n"],
                                                           d["safety_factor"]),
            "collapse_pressure_pa": g.riser_collapse_pressure(d["e_pa"], d["t_m"], d["d_m"], d["nu"]),
            "tensile_utilization": g.tensile_utilization(d["t_eff_n"], d["a_steel_m2"], d["f_y_pa"]),
            "bending_moment_nm": moment,
            "combined_utilization": g.combined_loading_utilization(d["t_eff_n"], d["t_allow_n"], moment,
                                                                   d["m_allow_nm"]),
            "annual_damage": damage, "life_years": 1.0 / damage,
            "f37_boolean_w_sub": _refusal(lambda: g.riser_effective_tension(1, True, 1)),
            "f38_moment_overflow": _refusal(lambda: g.bending_moment_from_offset(1e308, 10.0)),
            "f39_collapse_overflow": _refusal(lambda: g.riser_collapse_pressure(1e308, 0.25, 0.5000001, 0.3)),
            "f40_tensile_overflow": _refusal(lambda: g.tensile_utilization(1e308, 1e-308, 1e-10)),
            "f40_combined_overflow": _refusal(lambda: g.combined_loading_utilization(1e308, 1e-300, 1.0, 1.0)),
            "f41_boolean_n_f": _refusal(lambda: g.annual_fatigue_damage([{"n_cycles": 1e5, "N_f": True}])),
            "f41_text_n_f": _refusal(lambda: g.annual_fatigue_damage([{"n_cycles": 1e5, "N_f": "1e7"}])),
            "f41_missing_key": _refusal(lambda: g.annual_fatigue_damage([{"n_cycles": 1e5}])),
            "f41_damage_overflow": _refusal(lambda: g.annual_fatigue_damage([{"n_cycles": 1e300, "N_f": 1e-300}]))}


OPENV = {"outer_diameter_m": 0.5334, "wall_thickness_m": 0.022225, "dry_mass_kg_m": 480.0,
         "drag_diameter_m": 1.2446, "drag_coefficient": 1.0, "foam_lift_fraction": 0.9,
         "auxiliary_bore_area_m2": 0.0286, "length_m": 1000.0, "water_depth_m": 1017.0,
         "lower_flex_joint_height_m": 18.0, "drill_floor_height_m": 25.0, "mud_density_kg_m3": 1440.0,
         "tensioners": 6, "failed": 1, "reduction_factor": 0.95}


def calculate_operations_envelope():
    """Call operations_envelope on a synthetic foam-joint string (revision Q)."""
    from digitalmodel.drilling_riser import operations_envelope as oe

    d = OPENV
    foam = oe.JointType("foam", d["outer_diameter_m"], d["wall_thickness_m"], d["dry_mass_kg_m"],
                        d["drag_diameter_m"], d["drag_coefficient"], d["foam_lift_fraction"],
                        d["auxiliary_bore_area_m2"])

    def string(**overrides):
        kwargs = {"joints": ((foam, d["length_m"]),), "water_depth_m": d["water_depth_m"],
                  "lower_flex_joint_height_m": d["lower_flex_joint_height_m"],
                  "drill_floor_height_m": d["drill_floor_height_m"]}
        kwargs.update(overrides)
        return oe.RiserString(**kwargs)

    def budget(s=None, mud=d["mud_density_kg_m3"], failed=d["failed"]):
        return oe.minimum_tension(s or string(), mud, tensioners=d["tensioners"], failed=failed,
                                  reduction_factor=d["reduction_factor"])

    got = budget()
    nan = float("nan")
    return {"inputs": d,
            "steel_weight_n": got.steel_weight_n, "foam_lift_n": got.foam_lift_n,
            "mud_term_n": got.mud_term_n, "slip_ring_minimum_n": got.slip_ring_minimum_n,
            "vertical_minimum_n": got.vertical_minimum_n, "setting_minimum_n": got.setting_minimum_n,
            "shedding_bare_hz": oe.shedding_frequency_hz(1.0, 0.5),
            "shedding_foam_hz": oe.shedding_frequency_hz(0.5, d["drag_diameter_m"]),
            "f35_fractional_failed": _refusal(lambda: budget(failed=0.5)),
            "f35_nan_mud": _refusal(lambda: budget(mud=nan)),
            "f36_nan_speed": _refusal(lambda: oe.shedding_frequency_hz(nan, 0.5)),
            "f36_boolean_diameter": _refusal(lambda: oe.shedding_frequency_hz(1.0, True)),
            "f42_nan_length": _refusal(lambda: string(joints=((foam, nan),))),
            "f42_boolean_length": _refusal(lambda: string(joints=((foam, True), (foam, 1500.0)))),
            "f42_nan_depth": _refusal(lambda: string(water_depth_m=nan)),
            "f42_negative_drill_floor": _refusal(lambda: string(drill_floor_height_m=-2000.0)),
            "f43_budget_overflow": _refusal(lambda: budget(mud=1e308)),
            "f44_thick_wall": _refusal(lambda: oe.JointType("thick", 0.5, 0.3, 480.0, 0.5, 1.0)),
            "f44_nan_diameter": _refusal(lambda: oe.JointType("j", nan, 0.02, 480.0, 0.5, 1.0)),
            "f44_boolean_mass": _refusal(lambda: oe.JointType("j", 0.5, 0.02, True, 0.5, 1.0)),
            "f45_nan_depth": _refusal(lambda: oe.CurrentProfileShape("c", (0.0, nan), (1.0, 0.5))),
            "f45_nan_ratio": _refusal(lambda: oe.CurrentProfileShape("c", (0.0, 10.0), (1.0, nan)))}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.drilling_riser import assembly, stackup

    i = INPUTS
    rig = SimpleNamespace(**i["rig"])
    worked = _chain(i["slip_ring"], i["tensioners"], rig)
    net = i["slip_ring"]["submerged_weight_kn"] - i["slip_ring"]["buoyancy_uplift_kn"]
    worked["net_submerged_kn"] = net
    worked["flat_screen_kn"] = stackup.top_tension_required(net)
    slip = i["slip_ring"]
    fluid = slip["internal_area_m2"] * (
        slip["mud_density_kn_m3"] * slip["mud_column_m"]
        - slip["seawater_density_kn_m3"] * slip["seawater_column_m"])
    worked["effective_tension_kn"] = stackup.effective_tension(
        worked["t_srmin_kn"], net + fluid, i["depth_share"])
    worked["barlow_wall_mm"] = stackup.wall_thickness_required(**i["barlow"])
    worked["f1_negative_n_fail"] = _refusal(lambda: assembly.check_rig_capability(worked["t_min_kn"], rig, n_fail=-1))
    worked["f1_negative_demand"] = _refusal(lambda: assembly.check_rig_capability(-5.0, rig, n_fail=1))
    worked["f2_fractional_n_fail"] = _refusal(lambda: assembly.tensioner_system_factor(8, 1.5, 0.9))
    worked["f3_depth_share_1_5"] = _refusal(lambda: stackup.effective_tension(1000.0, 800.0, 1.5))
    worked["f4_fractional_count"] = _refusal(lambda: assembly.RiserStackupModel.from_records(
        [{"component_id": "joint", "submerged_weight_kn": 10.0, "count": 1.5}]))
    sweep = []
    for mud in i["mud_sweep_kn_m3"]:
        row = _chain(dict(i["slip_ring"], mud_density_kn_m3=mud), i["tensioners"], rig)
        row["mud_density_kn_m3"] = mud
        sweep.append(row)
    heave, clearance_sweep = calculate_heave(i)
    return {"inputs": i, "worked": worked, "mud_sweep": sweep,
            "heave": heave, "clearance_sweep": clearance_sweep,
            "section": calculate_section(i), "joint": calculate_joint(i),
            "tool": calculate_tool(i), "landing": calculate_landing(i), "drift": calculate_drift(),
            "damping": calculate_damping(), "correction": calculate_response_correction(),
            "conductor": calculate_conductor(), "capacity": calculate_conductor_capacity(),
            "operability": calculate_operability(),
            "screening": calculate_operability_screening(), "integrity": calculate_integrity(),
            "operations_envelope": calculate_operations_envelope()}


def calculate_landing(i):
    """Call landing_string and oilfield_weight_buildup on the synthetic inputs (revision F)."""
    from dataclasses import asdict

    from digitalmodel.drilling_riser import landing_string as ls
    from digitalmodel.drilling_riser import oilfield_weight_buildup as ow

    c = i["landing"]

    def q(value, unit):
        return ls.Quantity(value, unit, "assumed", "synthetic report input [H]")

    def run(overpull_n=0.0, surface_pa=0.0):
        section = ls.StringSection(
            "pipe", q(c["outer_diameter_m"], "m"), q(c["wall_thickness_m"], "m"),
            q(c["length_m"], "m"), q(c["steel_density_kg_m3"], "kg/m3"),
            q(c["youngs_modulus_pa"], "Pa"))
        r = ls.analyse_landing_string(ls.LandingStringCase(
            (section,), ls.Payload(q(c["payload_n"], "N"), "effective"),
            q(c["fluid_density_kg_m3"], "kg/m3"), q(c["fluid_density_kg_m3"], "kg/m3"),
            q(surface_pa, "Pa"), q(overpull_n, "N"), q(c["gravity_m_s2"], "m/s2")))
        out = asdict(r.sections[0])
        out.pop("name")
        out.update(hook_load_n=r.hook_load_n, axial_stretch_m=r.axial_stretch_m)
        return out

    o = i["oilfield"]
    area = ow.annulus_area(o["od_in"], o["id_in"])
    per_ft = ow.steel_weight_per_foot(area)
    steel = per_ft * o["length_ft"]
    mud = ow.fluid_column_weight(o["id_in"], 0.0, o["length_ft"], o["mud_ppg"])
    displaced = ow.displaced_seawater_weight(o["od_in"], o["id_in"], o["length_ft"])
    upthrust = ow.buoyancy_module_net_upthrust(o["module_od_in"], o["od_in"], o["module_length_ft"],
                                               o["module_density_lb_ft3"])
    wet = steel + mud + displaced + upthrust
    oil = {
        "area_in2": area, "steel_lb_per_ft": per_ft, "steel_weight_lb": steel,
        "mud_weight_lb": mud, "displaced_lb": displaced, "module_upthrust_lb": upthrust,
        "wet_weight_lb": wet, "top_tension_lb": ow.top_tension(wet, o["tension_factor"]),
        "mud_gradient_psi_ft": ow.gradient_from_ppg(o["mud_ppg"]),
        "seawater_head_psi": ow.hydrostatic_head_pressure(o["head_depth_ft"], ow.SEAWATER_GRADIENT_PSI_FT),
        "shut_in_psi": ow.shut_in_surface_pressure(o["reservoir_psi"], o["tvd_ft"], o["gas_gradient_psi_ft"]),
        "f14_gradient": _refusal(lambda: ow.gradient_from_ppg(float("nan"))),
        "f14_top_tension": _refusal(lambda: ow.top_tension(wet, -1.25)),
        "f14_head": _refusal(lambda: ow.hydrostatic_head_pressure(-100.0, ow.SEAWATER_GRADIENT_PSI_FT)),
        "f14_overflow": _refusal(lambda: ow.steel_weight_per_foot(1.0e308)),
    }
    return {"base": run(), "overpull": run(overpull_n=c["overpull_n"]),
            "pressure": run(surface_pa=c["surface_pressure_pa"]),
            "bore": asdict(ls.bore_stress(**i["bore"])), "oilfield": oil}


def calculate_tool(i):
    """Call tool_passage on the synthetic tool and bore (revisions E and V)."""
    from dataclasses import asdict

    from digitalmodel.drilling_riser import tool_passage as tp

    t = i["tool"]
    return {
        "clearance_mm": tp.annular_clearance_mm(t["riser_id_mm"], t["tool_od_mm"]),
        "minimum_id_mm": tp.minimum_riser_id_required(t["tool_od_mm"], t["clearance_mm"]),
        "spacing_m": tp.spacing_requirement_m(t["connector_length_m"], t["tool_length_m"]),
        "spacing_zero_margin_m": tp.spacing_requirement_m(t["connector_length_m"], t["tool_length_m"], 0.0),
        "sweep": [{"tool_od_mm": od, "clearance_mm": tp.annular_clearance_mm(t["riser_id_mm"], od)}
                  for od in i["tool_od_sweep_mm"]],
        "f10_minimum_id": _refusal(lambda: tp.minimum_riser_id_required(1.0e308, 1.0e308)),
        "f10_spacing": _refusal(lambda: tp.spacing_requirement_m(1.0e308, 1.0e308, 1.0e308)),
        "check_pass": asdict(tp.tool_passage_check(t["riser_id_mm"], t["tool_od_mm"], t["clearance_mm"])),
        "check_oversize": asdict(tp.tool_passage_check(t["riser_id_mm"], 490.0, 0.0)),
    }


def calculate_joint(i):
    """Call riser_properties on the synthetic joint (revision D)."""
    from dataclasses import asdict

    from digitalmodel.drilling_riser import riser_properties as rp

    props = rp.compute_joint_properties(rp.RiserJointInput(**i["joint"]))
    imperial = rp.RiserJointInput.from_imperial(**i["joint_imperial"])
    return {
        "properties": asdict(props),
        "buoyancy_diameter_m": rp.compute_buoyancy_diameter_m(rp.BuoyancyInput(
            props.dry_mass_kg_per_m, props.submerged_mass_kg_per_m, props.inner_diameter_m,
            i["water_density_kg_m3"])),
        "tension": asdict(rp.compute_tension_balance(rp.TensionInput(**i["tension"]))),
        "uplift_tension": asdict(rp.compute_tension_balance(rp.TensionInput(**i["uplift_tension"]))),
        "soil_pressure_pa": rp.compute_soil_pressure_pa(rp.SoilResistanceInput(**i["soil"])),
        "ratio_mass_kg": rp.apparent_mass_from_ratio(5000.0, 0.8),
        "linear_mass_kg": rp.mass_from_linear_density(200.0, 25.0),
        "imperial": {k: getattr(imperial, k) for k in (
            "joint_length_m", "outer_diameter_m", "wall_thickness_m", "dry_mass_per_joint_kg",
            "submerged_mass_per_joint_kg", "youngs_modulus_pa")},
        "f9_mass_per_metre": _refusal(lambda: rp.compute_joint_properties(rp.RiserJointInput(
            1, 1e-300, 0.5, 0.025, 1e300, 0.0, 207.0e9, 0.3))),
        "f9_buoyancy_diameter": _refusal(lambda: rp.compute_buoyancy_diameter_m(
            rp.BuoyancyInput(1e308, -1e308, 0.45, 1025.0))),
        "f9_soil_pressure": _refusal(lambda: rp.compute_soil_pressure_pa(
            rp.SoilResistanceInput(0.0, 1e308, 1e-10))),
        "f9_linear_mass": _refusal(lambda: rp.mass_from_linear_density(1e300, 1e300)),
    }


def calculate_section(i):
    """Call section on the synthetic tubular (revision C)."""
    from dataclasses import asdict

    from digitalmodel.drilling_riser import section as sec

    return {
        "metric": asdict(sec.section_properties(**i["section"])),
        "imperial": asdict(sec.section_properties_imperial(**i["section_imperial"])),
        "f8_overflow_od": _refusal(lambda: sec.section_properties(1.0e100, 0.0, 207.0e9, 0.3)),
        "f8_infinite_ei": _refusal(lambda: sec.section_properties(1.0e70, 0.0, 1.0e300, 0.3)),
    }


def calculate_heave(i):
    """Call heave_response and motion_clearance on the synthetic inputs."""
    from dataclasses import asdict

    from digitalmodel.drilling_riser import heave_response as hr
    from digitalmodel.drilling_riser import motion_clearance as mc

    wp = hr.waterplane_stiffness(hr.WaterplaneInput(**i["waterplane"]))
    k_w = wp.total_stiffness_n_m
    period = hr.heave_period_with_risers(hr.PeriodInput(
        i["period"]["baseline_period_s"], k_w, i["period"]["riser_stiffness_n_m"],
        i["period"]["riser_count"]))
    wave = hr.wave_heave(hr.WaveHeaveInput(**i["wave"]))
    b = i["budget"]
    budget = hr.stroke_budget(hr.StrokeBudgetInput(
        b["tide_upstroke_m"], wave.amplitude_m, b["offset_downstroke_m"], wave.amplitude_m,
        b["current_downstroke_m"], b["surge_downstroke_m"], b["tide_downstroke_m"]))
    margin = hr.stop_margin(hr.StopMarginInput(b["up_stop_m"], budget.net_upstroke_m))
    stretch = hr.buoyancy_stretch(hr.BuoyancyStretchInput(
        k_w, i["stretch"]["imposed_heave_m"], i["period"]["riser_stiffness_n_m"],
        i["period"]["riser_count"], i["stretch"]["dynamic_factor_ratio"]))
    travel = {}
    for basis in hr.NEUTRAL_POSITION_BASES:
        r = asdict(hr.riser_travel(hr.RiserTravelInput(**i["travel"], neutral_position_basis=basis)))
        r.pop("method")
        travel[basis] = r
    deck = i["deck"]

    def clear(heave_m):
        return mc.deck_clearance_with_heave(mc.DeckClearanceInput(
            deck["deck_elevation_m"], deck["still_water_elevation_m"], deck["crest_height_m"],
            heave_m, deck["required_clearance_m"], deck["datum"]))

    sweep = []
    for z in i["deck_heave_sweep_m"]:
        r = clear(z)
        sweep.append({"upward_heave_m": z, "clearance_m": r.clearance_m, "margin_m": r.margin_m,
                      "meets": r.meets_required_clearance})
    heave = {
        "waterplane": asdict(wp), "period": asdict(period), "wave": asdict(wave),
        "budget": asdict(budget), "stop_margin_m": margin, "stretch": asdict(stretch),
        "travel": travel,
        "f7_huge_int_heave": _refusal(lambda: clear(10**400)),
    }
    return heave, sweep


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
    i, w = data["inputs"], data["worked"]
    s = i["slip_ring"]
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    h, cs = data["heave"], data["clearance_sweep"]
    sm, si = data["section"]["metric"], data["section"]["imperial"]
    jd = data["joint"]
    td = data["tool"]
    lf = data["landing"]
    dr = data["drift"]
    d0 = dr["rows"][0]
    dc = d0["components_kn"]
    dm = data["damping"]
    rk = data["correction"]
    cd = data["conductor"]
    cc = data["capacity"]
    om = data["operability"]
    sg = data["screening"]
    ig = data["integrity"]
    oe = data["operations_envelope"]
    screen_rows = "".join(
        f"<tr><td>{r['offset_pct']:.3f}</td><td>{r['current_speed_mps']:.3f}</td><td>{r['uc']:.3f}</td>"
        f"<td>{r['eps']:.3f}</td><td>{r['uc'] * (1 - r['eps']):.3f}</td><td>{r['uc'] * (1 + r['eps']):.3f}</td>"
        f"<td>{r['light']}</td></tr>" for r in sg["rows"])
    oper_rows = "".join(f"<tr><td>{r['hs_m']:.3f}</td><td>{'yes' if r['operable'] else 'no'}</td></tr>"
                        for r in om["rows"])
    cap_rows = "".join(
        f"<tr><td>{z:.3f}</td><td>{su:.3f}</td><td>{sv:.3f}</td><td>{sa:.3f}</td><td>{f:.3f}</td></tr>"
        for z, su, sv, sa, f in zip(cc["inputs"]["depths_m"], cc["su_kpa"], cc["sv_kpa"],
                                    cc["su_avg_kpa"], cc["friction_kpa"]))
    jet_rows = "".join(f"<tr><td>{j['t_day']:.3f}</td><td>{j['q_kn']:.3f}</td></tr>" for j in cc["jetted"])
    cond_rows = "".join(
        f"<tr><td>{p['x_m']:.3f}</td><td>{p['moment_nm'] / 1e3:.3f}</td></tr>" for p in cd["profile"])
    corr_rows = "".join(
        f"<tr><td>{esc(label)}</td><td>{rk[k]['raw_deg']:.3f}</td><td>{rk[k]['corrected_deg']:.3f}</td>"
        f"<td>{rk[k]['decision_deg']:.3f}</td><td>{esc(rk[k]['status'])}</td><td>{rk[k]['utilisation']:.3f}</td></tr>"
        for k, label in (("up", "Upward fit, 1.2 x + 0.1"), ("down", "Downward fit, 0.8 x"),
                         ("seven_pairs", "Seven pairs only"), ("out_of_domain", "Upper angle 2.5 deg")))
    damp_rows = "".join(
        f"<tr><td>{r['freq_hz']:.3f}</td><td>{r['zeta']:.6f}</td></tr>" for r in dm["rows"])
    ratio_rows = "".join(
        f"<tr><td>{esc(m)}</td><td>{esc(j)}</td><td>{v:.3f}</td></tr>"
        for m, joints in dm["table"].items() for j, v in joints.items())
    drift_rows = "".join(
        f"<tr><td>{r['t_now_s']:.0f}</td><td>{r['time_to_limit_s']:.3f}</td><td>{r['lead_time_margin_s']:.3f}</td>"
        f"<td>{r['point_of_disconnect_m']:.3f}</td><td>{esc(r['status'])}</td></tr>" for r in dr["rows"])
    lb, lo, lp, lbs, lw = lf["base"], lf["overpull"], lf["pressure"], lf["bore"], lf["oilfield"]
    tool_rows = "".join(
        f"<tr><td>{p['tool_od_mm']:.1f}</td><td>{p['clearance_mm']:.3f}</td></tr>" for p in td["sweep"])
    jp, jt, ju, ji = jd["properties"], jd["tension"], jd["uplift_tension"], jd["imperial"]
    tv = h["travel"]
    travel_rows = "".join(
        f"<tr><td>{esc(b)}</td><td>{tv[b]['up_travel_m']:.3f}</td><td>{tv[b]['up_margin_m']:.3f}</td>"
        f"<td>{tv[b]['down_travel_m']:.3f}</td><td>{tv[b]['down_margin_m']:.3f}</td><td>{esc(tv[b]['verdict'])}</td></tr>"
        for b in ("tensioned", "untensioned"))
    clear_rows = "".join(
        f"<tr><td>{p['upward_heave_m']:.1f}</td><td>{p['clearance_m']:.3f}</td><td>{p['margin_m']:.3f}</td>"
        f"<td>{'yes' if p['meets'] else 'no'}</td></tr>" for p in cs)
    sweep_rows = "".join(
        f"<tr><td>{p['mud_density_kn_m3']:.2f}</td><td>{p['t_srmin_kn']:.1f}</td><td>{p['t_min_kn']:.1f}</td>"
        f"<td>{p['utilization']:.3f}</td><td>{esc(p['verdict'])}</td></tr>" for p in data["mud_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Drilling riser module report: tension chain, heave and riser travel</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Drilling riser module report: tension chain, heave and riser travel</h1>
<p>Minimum slip-ring tension, minimum top tension with tensioners lost, rig tensioner capacity check and the flat-factor screen (revision A); hull heave, stroke budget, riser travel at the tensioner and deck clearance (revision B); tubular section properties (revision C); joint properties (revision D); tool passage (revision E); landing string and oilfield weight tally (revision F); drift-off screen (revision G); structural damping (revision I); flex-joint response correction (revision J); wellhead conductor moment (revision K); integrity screens (revision P); operations envelope tension budget (revision Q); draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic string (W<sub>s</sub> 2,000 kN, B<sub>n</sub> 1,500 kN, 15.0 kN/m&sup3; mud over 1,500 m) the minimum slip-ring tension is {w['t_srmin_kn']:.1f} kN and the minimum wireline setting with one of six wires lost at R<sub>f</sub> 0.90 is {w['t_min_kn']:.1f} kN [H]. The setting includes one wire loss. Six installed 150-kip wires give {w['capacity_kn']:.1f} kN, a utilization of {w['utilization']:.3f} against the limit of 1.000; the verdict is {esc(w['verdict'])} [H, S]. The flat 1.25 screen on the net submerged weight gives {w['flat_screen_kn']:.1f} kN, {100 * w['flat_screen_kn'] / w['t_min_kn']:.1f} % of the 16Q value, because it carries no mud column and no tensioner loss; it is not a minimum tension [H]. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found two defects, now fixed. <code>check_rig_capability</code> with <code>n_fail=-1</code> counted 7 surviving units of 6 installed (4,670.631 kN) and read PASS; a negative demand also read PASS. <code>tensioner_system_factor</code> truncated a count of 1.5 failed units to 1. Both functions now refuse such inputs. Four further findings are recorded in section 8.</p>
<p>Revision B adds the heave modules. For the synthetic semi-submersible (four 10 m &times; 8 m columns, four risers of 100 kN/m) the heave period falls from 20.000 s to {h['period']['period_s']:.3f} s with the risers [H]. A 10 m wave at RAO 0.5 gives a {h['wave']['amplitude_m']:.2f} m heave amplitude; the stroke budget gives {h['budget']['net_upstroke_m']:.2f} m of upstroke against a 5.00 m up stop, a margin of {h['stop_margin_m']:.2f} m [H]. The upward excursion exceeds the stop. Riser travel at the tensioner for a 1,500 m riser at 45 m peak offset reads {esc(tv['untensioned']['verdict'])} with an untensioned neutral position [H]. The deck clearance with the hull 10 m down equals the 1.5 m minimum and still meets it; at 12 m down it does not [H]. One defect was fixed (F7): an integer heave too large for a float raised <code>OverflowError</code> instead of <code>ValueError</code>.</p>
<p>Revision C adds <code>section</code>. For a synthetic 0.500 m OD, 0.450 m ID steel tube (E 207 GPa, &nu; 0.3) the steel area is {sm['area']:.6f} m&sup2;, I is {sm['moment_of_inertia']:.9f} m&#8308;, EA is {sm['axial_stiffness'] / 1e9:.4f} GN and EI is {sm['bending_stiffness'] / 1e6:.4f} MN m&sup2; [H]. One defect was fixed (F8): finite inputs whose powers or products exceed the float range raised <code>OverflowError</code> or returned an infinite stiffness.</p>
<p>Revision D adds <code>riser_properties</code>. Ten joints of that tube, 25.000 m long, 5,000 kg dry and 4,000 kg apparent submerged each, give 250.000 m, 50,000 kg dry, {jp['dry_mass_kg_per_m']:.3f} kg/m dry and {jp['submerged_mass_kg_per_m']:.3f} kg/m submerged. The 40 kg/m apparent loss in 1,025 kg/m&sup3; water over the 0.450 m bore gives an equivalent buoyancy diameter of {jd['buoyancy_diameter_m']:.6f} m. A top tension of 2,000,000 N over 40,000 kg in service leaves {jt['bottom_tension_n']:,.0f} N at the bottom [H]. One defect was fixed (F9): finite inputs whose products or quotients exceed the float range returned <code>inf</code> from four functions.</p>
<p>Revision E adds <code>tool_passage</code>. A synthetic 450.0 mm tool in a 480.0 mm bore has {td['clearance_mm']:.3f} mm radial clearance; at a required 12.7 mm radial the minimum bore is {td['minimum_id_mm']:.3f} mm; a 1.2 m connector and a 9.0 m tool need {td['spacing_m']:.3f} m with the 1.5 m default margin [H]. One defect is fixed (F10): two functions returned <code>inf</code> on float overflow and now raise <code>ValueError</code>. An oversize tool still returns a negative clearance (F11, open), and the default margin has no source (F12, open).</p>
<p>Revision F adds <code>landing_string</code> and <code>oilfield_weight_buildup</code>. A synthetic 0.200 m by 0.020 m string 1,000 m long in water, carrying a 100 kN effective payload, has a hook load of {lb['hook_load_n'] / 1e3:.3f} kN and an axial-force stretch of {lb['axial_stretch_m'] * 1e3:.3f} mm; a 10 MPa surface pressure raises the top wall tension by p<sub>s</sub> A<sub>i</sub> to {lp['wall_tension_top_n'] / 1e3:,.3f} kN and leaves the hook load unchanged [H]. A synthetic 21 in by 19.5 in riser 1,000 ft long, full of 12 ppg mud, closed-end and with 400 ft of 40 in, 30 lb/ft&sup3; modules, weighs {lw['wet_weight_lb']:,.0f} lb wet and needs {lw['top_tension_lb']:,.0f} lb at a factor of 1.25 [H]. One defect is fixed (F14): seven conversion, tension and pressure helpers returned NaN, <code>inf</code> or a negative density with no error and now raise <code>ValueError</code>.</p>
<p>Revision G adds <code>drift_off</code>. For the generic drillship config (230 m by 40 m, 12 m draft, 4,000 m&sup2; windage, effective mass 150,000 t at the low end of its band) in a collinear 3.0 m Hs, 0.3 m/s current and 15 m/s wind, the environmental force is {d0['f_env_n'] / 1e3:.3f} kN [H, S]. With the 1,500 m riser at 5 MN top and 3 MN bottom effective tension the watch circle is {d0['r_watch_m']:.3f} m ({esc(d0['governing_limit'])} governs), and from a 5 m offset at rest the vessel reaches it in {d0['time_to_limit_s']:.3f} s; with a 60 s EDS the lead-time margin is {d0['lead_time_margin_s']:.3f} s [H, S]. The review found and fixed one defect. F15: the status tested the time to limit less the EDS duration but not the elapsed time <code>t_now_s</code>, which the margin subtracts, so the original 100 s case read drift_off despite a negative margin. With the varying tension profile, the margin at 50 s is {dr['rows'][1]['lead_time_margin_s']:.3f} s and the status is escalate [S, T]. F16 stayed open in revision G; revision H fixes it (section 8).</p>
<p>Revision I adds <code>damping</code>. Rayleigh coefficients for a 1 % target at 0.05 Hz and 0.5 Hz are &alpha; = {dm['alpha']:.9f} 1/s and &beta; = {dm['beta']:.9f} s; the modal damping they give is 1 % at both frequencies and falls to {dm['rows'][2]['zeta']:.6f} at their geometric mean, 0.158 Hz [H]. The review fixed two defects. F17: an unknown material or joint type raised <code>KeyError</code>, which a caller catching <code>ValueError</code> misses; it now raises <code>ValueError</code> naming the choices. F18: the docstrings gave &alpha; and &beta; as dimensionless; they are [1/s] and [s]. F19 stays open. The review found neither cited document in a public index (assumed not public). The tabulated ratios remain unverified. The ISOPE 2012 paper [P] describes a DeepStar test assumed to be the cited one (section 8).</p>
<p>Revision J adds <code>response_correction</code>. Eight synthetic pairs on the line 1.2 x + 0.1 give a fitted scale of {rk['fit_up']['upper']['scale']:.3f} and bias of {rk['fit_up']['upper']['bias']:.3f}; a 1.5 deg physics angle is corrected to {rk['up']['corrected_deg']:.3f} deg, and with 0.5 deg of dynamic angle against the 2 deg mean and 4 deg maximum limits the flex-joint utilisation is {rk['up']['utilisation']:.3f} [H]. A downward fit corrects the angle to {rk['down']['corrected_deg']:.3f} deg, but the decision angle stays at the {rk['down']['decision_deg']:.3f} deg physics value [H]. The review fixed two defects. F20: a signed decision angle of -1 deg gave a utilisation of -0.25; the magnitude is now used, as the envelope does, and gives {rk['f20_minus_one_deg']:.3f}. F21: a maximum-limit override of 0 raised <code>ZeroDivisionError</code>, and a negative, NaN or infinite one was dropped from the max() without a note; each now raises <code>ValueError</code> (section 8).</p>
<p>Revision K adds <code>conductor_response</code>. A synthetic conductor with 100 kN of flex-joint shear over a 5 m stack, a 0.4 MN/m&sup2; Winkler modulus and an EI of 1 GN&middot;m&sup2; has &beta; = {cd['beta_per_m']:.3f} 1/m and a stand-off moment of {cd['stand_off_moment_nm'] / 1e3:.3f} kN&middot;m at the mudline; the moment peaks at {cd['peak_moment_nm'] / 1e3:.3f} kN&middot;m, {cd['peak_x_m']:.3f} m below it [H]. The 201-node grid maximum reads {cd['grid_shortfall_pct']:.3f} % below the analytic peak. The review fixed two defects. F22: an extreme k / EI ratio or H h<sub>stack</sub> product gave NaN or infinite moments or a <code>ZeroDivisionError</code>; each now raises <code>ValueError</code>. F23: the docstring said that omitting the stand-off moment understates the peak about 10 times; the factor depends on &beta; h<sub>stack</sub> and is {cd['peak_ratio']:.3f} here (section 8).</p>
<p>Revision L adds <code>conductor_capacity</code>. A synthetic jetted 0.9144 m conductor 60 m into clay with S<sub>u</sub> 2 kPa at the mudline rising 1.5 kPa/m has a depth-averaged S<sub>u</sub> of {cc['su_avg_kpa'][-1]:.3f} kPa; from a {cc['q0_kn']:.3f} kN weight on bit the SPE 77357 capacity is {cc['jetted'][1]['q_kn']:.3f} kN after 1 day and {cc['jetted'][2]['q_kn']:.3f} kN after 10 days [H]. The review found three defects; #7712 fixed F24 and the boolean half of F25, and this revision fixes the rest. F24: a huge integer input raised <code>OverflowError</code>. F25: a section length of <code>True</code> was read as 1 m and -inf was accepted. F26: a negative width or diameter gave a negative shaft or torsional resistance. Each now raises <code>ValueError</code>. F27 is open: below 0.01 day the set-up term is negative (section 8).</p>
<p>Revision M adds <code>operability</code>. A synthetic 0.8 m/m RAO with a 2.0 m allowable motion gives an H<sub>s</sub> limit of {om['hs_limit_m']:.3f} m; {om['fraction'] * 5:.0f} of the 5 synthetic sea states are at or below it, an operability fraction of {om['fraction']:.3f}; 5 % of 1,500 m water depth gives a watch circle of {om['watch_circle_m']:.3f} m [H]. The review fixed two defects. F28: the scatter entries were not checked, so a NaN H<sub>s</sub> counted as a non-operable sea state and a negative or boolean H<sub>s</sub> as an operable one. F29: finite inputs whose H<sub>s</sub> limit or watch circle left the float range returned inf. Each now raises <code>ValueError</code>. F31 is open, and revision N fixes F30 (section 8). The operability atlas fingerprints <code>operability.py</code>, so it is rebuilt as 52cce70ba717 with a byte-identical grid.</p>
<p>Revision P adds <code>integrity</code>. For synthetic SI inputs, a 1,000 kN top tension less 2 kN/m over 300 m leaves {ig['effective_tension_n'] / 1e3:.3f} kN; the suspended riser with a 50 kN stack at a factor of 1.2 needs {ig['minimum_top_tension_n'] / 1e3:.3f} kN; a 0.500 m by 0.025 m steel pipe has an elastic collapse pressure of {ig['collapse_pressure_pa'] / 1e6:.3f} MPa; the tensile utilisation is {ig['tensile_utilization']:.3f} and the combined utilisation {ig['combined_utilization']:.3f} against 1.0; two sea states give an annual damage of {ig['annual_damage']:.3f}, a life of {ig['life_years']:.3f} years before any design fatigue factor [H]. F37 and F38 were fixed by #8296. The review fixed three more defects. F39: an overflowing collapse pressure returned inf. F40: an overflowing utilisation raised <code>OverflowError</code>. F41: a boolean cycles to failure was read as 1 cycle, text raised <code>TypeError</code>, a missing key raised <code>KeyError</code> and an overflowing damage returned inf. Each now raises <code>ValueError</code> (section 8).</p>
<p>Revision Q adds <code>operations_envelope</code>. A synthetic 1,000 m foam-joint string in 1,017 m of water, with 1,440 kg/m&sup3; mud and one of six tensioners lost, needs a slip-ring tension of {oe['slip_ring_minimum_n'] / 1e3:.3f} kN and a setting tension of {oe['setting_minimum_n'] / 1e3:.3f} kN by ABS 2017 Eqs. (3.1) and (3.2); the shedding frequency St U / D is {oe['shedding_bare_hz']:.3f} Hz for 1.0 m/s on 0.5 m [H]. F35 and F36 were fixed by #8275. The review fixed two more defects. F42: <code>RiserString</code> accepted NaN, infinite, boolean and negative inputs, and <code>minimum_tension</code> then returned NaN, inf or a finite wrong tension (section 8). F43: a tension budget that overflowed returned inf. Each now raises <code>ValueError</code>. F44 and F45 were open at revision Q: <code>JointType</code> checked no input, and <code>CurrentProfileShape</code> checked matching lengths, at least two entries and increasing depths but neither finiteness nor type. Revision R fixes both (section 8).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds about 70 modules: stack-up and tension, section properties, operability, tool passage, damping, heave and riser travel, conductor capacity, drift-off, campaign preparation and monitoring replay [S]. This report covers its tension core, the public names of <code>stackup</code> and <code>assembly</code>, with one worked example and a mud-weight sweep (revision A), the heave, stroke and clearance modules <code>heave_response</code> and <code>motion_clearance</code> (revision B), the tubular section properties of <code>section</code> (revision C), and the joint properties, buoyancy diameter, tension balance and soil normalization of <code>riser_properties</code> (revision D), and the clearance, minimum bore and connector spacing of <code>tool_passage</code> (revision E), and the landing-string tension ledger and bore stress of <code>landing_string</code> and the oilfield weight tally of <code>oilfield_weight_buildup</code> (revision F), and the drift-off screen of <code>drift_off</code> (revision G), and the Rayleigh damping and damping table of <code>damping</code> (revision I), and the residual fit, decision angle and flex-joint utilisation of <code>response_correction</code> (revision J), and the wellhead conductor moment of <code>conductor_response</code> (revision K), and the jetted conductor capacity, Matlock pressures and torsion of <code>conductor_capacity</code> (revision L), and the H<sub>s</sub> limit, operability fraction and watch circle of <code>operability</code> (revision M), and the tension, collapse, utilisation and fatigue screens of <code>integrity</code> (revision P), and the tension budget and shedding frequency of <code>operations_envelope</code> (revision Q); its Hermite-beam <code>RiserModel</code> is not worked here. The other modules are not covered by this revision and are listed as follow-up work on issue #7102.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The factors f<sub>wt</sub> and f<sub>bt</sub> are module defaults with the source the module docstring names [S]; their clause text has not been checked against a held edition of API RP 16Q, as the module itself states.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Submerged steel weight W<sub>s</sub>; buoyancy uplift B<sub>n</sub></td><td>{s['submerged_weight_kn']:.0f}; {s['buoyancy_uplift_kn']:.0f}</td><td>kN</td><td>[H]</td></tr>
<tr><td>Internal area A<sub>i</sub></td><td>{s['internal_area_m2']:.3f}</td><td>m&sup2;</td><td>[H]</td></tr>
<tr><td>Mud weight density; column</td><td>{s['mud_density_kn_m3']:.2f}; {s['mud_column_m']:.0f}</td><td>kN/m&sup3;; m</td><td>[H]</td></tr>
<tr><td>Seawater weight density; column</td><td>{s['seawater_density_kn_m3']:.2f}; {s['seawater_column_m']:.0f}</td><td>kN/m&sup3;; m</td><td>[H]</td></tr>
<tr><td>f<sub>wt</sub>; f<sub>bt</sub></td><td>1.05; 0.96</td><td>-</td><td>[S] ABS Guidance Notes on Drilling Riser Analysis (2017), Sec. 3, Subsec. 3, item iii), Eq. (3.2); API RP 16Q 2nd ed. (2017), as the module docstring states</td></tr>
<tr><td>Tensioner factor N / (R<sub>f</sub> (N - n))</td><td>-</td><td>-</td><td>[S] same ABS Guidance Notes, Eq. (3.1), as the module docstring states</td></tr>
<tr><td>Wireline system, wires N; lost n; efficiency R<sub>f</sub>; fleet-angle factor</td><td>6; 1; 0.90; 1.00</td><td>-</td><td>[H] caller inputs; the module holds no default for R<sub>f</sub></td></tr>
<tr><td>Unit capacity, per-unit basis</td><td>150</td><td>kips</td><td>[H]; 1 kip = 4.44822 kN [S]</td></tr>
<tr><td>Flat screen factor</td><td>1.25</td><td>-</td><td>[S] project default, uncited, as the module states</td></tr>
<tr><td>Barlow: OD; pressure; SMYS; SF</td><td>533.4; 10.0; 552; 1.5</td><td>mm; MPa; MPa; -</td><td>[H]; SF is the module default [S]</td></tr>
<tr><td>Columns: length; width; count</td><td>10.0; 8.0; 4</td><td>m; m; -</td><td>[H]</td></tr>
<tr><td>Seawater weight density (heave)</td><td>10,050</td><td>N/m&sup3;</td><td>[H] rounded synthetic value</td></tr>
<tr><td>Baseline heave period; riser stiffness; riser count</td><td>20.0; 100,000; 4</td><td>s; N/m; -</td><td>[H]</td></tr>
<tr><td>Wave height; heave RAO; height multiplier</td><td>10.0; 0.5; 1.86</td><td>m; m/m; -</td><td>[H] caller inputs; the module holds no default</td></tr>
<tr><td>Allowances: tide up; offset; current; surge; tide down; up stop</td><td>1.0; 0.7; 0.3; 0.5; 1.0; 5.0</td><td>m</td><td>[H]</td></tr>
<tr><td>Imposed heave; dynamic factor</td><td>0.5; 1.3</td><td>m; -</td><td>[H]</td></tr>
<tr><td>Riser: L; T<sub>top</sub>; w; EA</td><td>1,500; 3.0e6; 1,000; 5.0e9</td><td>m; N; N/m; N</td><td>[H]</td></tr>
<tr><td>Offsets steady; dynamic; heave, tide, draft amplitudes; stops up, down</td><td>30; 15; 2.0, 1.0, 0.5; 8.0, 8.0</td><td>m</td><td>[H]</td></tr>
<tr><td>Deck underside; still water; crest; minimum clearance (datum LAT)</td><td>25.0; 1.5; 12.0; 1.5</td><td>m</td><td>[H]; the minimum is a caller criterion, not a code value</td></tr>
<tr><td>Tube OD; ID; E; &nu; (revision C)</td><td>0.500; 0.450; 207e9; 0.3</td><td>m; m; Pa; -</td><td>[H]</td></tr>
<tr><td>Joint: count; length; OD; wall; dry and submerged mass per joint (revision D)</td><td>10; 25.000; 0.500; 0.025; 5,000; 4,000</td><td>-; m; m; m; kg; kg</td><td>[H]; E and &nu; as the revision C tube</td></tr>
<tr><td>Water density; top tension; in-service mass; gravity</td><td>1,025; 2,000,000; 40,000; 9.80665</td><td>kg/m&sup3;; N; kg; m/s&sup2;</td><td>[H]; gravity is a caller input, here the standard value</td></tr>
<tr><td>Net-uplift case: top tension; in-service mass</td><td>1,000,000; -20,000</td><td>N; kg</td><td>[H]</td></tr>
<tr><td>Soil point: deflection; line load; reference diameter</td><td>0.0254; 50,000; 0.500</td><td>m; N/m; m</td><td>[H]</td></tr>
<tr><td>Imperial joint: length; OD; wall; dry and submerged mass; E; kg per lb</td><td>75; 21.000; 0.875; 10,000, 8,000; 2.07e8; 0.45359237</td><td>ft; in; in; lb; kPa; kg/lb</td><td>[H]; 1 ft = 0.3048 m and 1 in = 0.0254 m exact (NIST SP 811 (2008) Appendix B.8); 1 lb = 0.45359237 kg (Appendix B footnote 22), supplied by the caller [S]</td></tr>
<tr><td>Bore ID; tool OD; required radial clearance (revision E)</td><td>480.0; 450.0; 12.7</td><td>mm</td><td>[H]; the clearance is a caller criterion, not a code value</td></tr>
<tr><td>Connector length; tool length; margin</td><td>1.2; 9.0; 1.5</td><td>m</td><td>[H]; the 1.5 m margin is the module default, uncited [S]</td></tr>
<tr><td>Landing string: OD; wall; length; steel density; E (revision F)</td><td>0.200; 0.020; 1,000; 7,850; 2.0e11</td><td>m; m; m; kg/m&sup3;; Pa</td><td>[H]</td></tr>
<tr><td>Payload (effective); overpull; surface pressure; fluid density inside and out; g</td><td>100,000; 50,000; 10.0e6; 1,000; 10</td><td>N; N; Pa; kg/m&sup3;; m/s&sup2;</td><td>[H]; g = 10 for clean arithmetic, not the standard value</td></tr>
<tr><td>Bore stress: axial; inside; outside; yield; allowable ratio</td><td>50e6; 10e6; 0; 400e6; 0.8</td><td>Pa; -</td><td>[H]; the ratio is a caller criterion, not a code value</td></tr>
<tr><td>Oilfield riser: OD; ID; length; mud; module OD; module length; module density; tension factor</td><td>21.0; 19.5; 1,000; 12.0; 40.0; 400; 30.0; 1.25</td><td>in; in; ft; ppg; in; ft; lb/ft&sup3;; -</td><td>[H]; 490 lb/ft&sup3; steel and 64.0 lb/ft&sup3; seawater are module constants [S]</td></tr>
<tr><td>Heads: seawater depth; reservoir pressure; TVD; gas gradient</td><td>5,000; 5,000; 10,000; 0.1</td><td>ft; psi; ft; psi/ft</td><td>[H]</td></tr>
<tr><td>Imperial tube OD; ID; E; &nu;</td><td>21.000; 19.250; 30,000; 0.3</td><td>in; in; ksi; -</td><td>[H]; 1 in = 0.0254 m, 1 ksi = 6,894,757.293178 Pa, the module constants [S]</td></tr>
<tr><td>Drift-off condition: Hs; Tp; current; wind; all headings</td><td>3.0; 10.0; 0.3; 15.0; 0</td><td>m; s; m/s; m/s; deg</td><td>[H]; the inputs of <code>tests/drilling_riser/test_drift_off.py</code></td></tr>
<tr><td>Drift-off riser: OD; wall; depth and length; top and bottom tension; flex-joint mean and max angle; von Mises factor</td><td>0.5334; 0.0254; 1,500; 5.0e6 and 3.0e6; 2.0 and 4.0; 0.67</td><td>m; m; m; N; deg; -</td><td>[H] caller criteria as in <code>test_drift_off.py</code>; the standard values are not re-read here</td></tr>
<tr><td>Drift-off vessel: length; beam; draft; windage; m<sub>eff</sub> low; t<sub>EDS</sub>; thrust efficiency</td><td>230; 40; 12; 4,000; 1.5e8; 60; 0</td><td>m; m; m; m&sup2;; kg; s; -</td><td>[S] <code>drift_off_config.yml</code>, generic banded nominals, not a vessel</td></tr>
<tr><td>Force model: &rho; water; &rho; air; g; C<sub>d</sub> current and wind; R</td><td>1,025; 1.225; 9.81; 1.0 and 1.0; 1.0</td><td>kg/m&sup3;; kg/m&sup3;; m/s&sup2;; -; -</td><td>[S] fixed in <code>mooring_analysis.designer</code>; R from the config default</td></tr>
<tr><td>Drift-off start: offset; velocity; elapsed time</td><td>5.0; 0.0; 0, 50 and 100</td><td>m; m/s; s</td><td>[H]</td></tr>
<tr><td>Damping (revision I): target frequencies f<sub>1</sub>, f<sub>2</sub>; target ratio &zeta;</td><td>0.05, 0.5; 0.01</td><td>Hz; -</td><td>[H]</td></tr>
<tr><td>Response correction (revision J): predicted angles; upward fit; downward fit</td><td>0.50 to 2.25 in 0.25 steps; 1.2 x + 0.1 (upper), 0.8 x (lower); 0.8 x (both)</td><td>deg</td><td>[H] synthetic pairs on a line</td></tr>
<tr><td>Physics angles upper, lower; out-of-domain upper; dynamic angle</td><td>1.5, -1.0; 2.5; 0.5</td><td>deg</td><td>[H]</td></tr>
<tr><td>Conductor (revision K): flex-joint shear H; stack stand-off h<sub>stack</sub>; Winkler modulus k; conductor EI</td><td>100,000; 5.0; 400,000; 1.0 &times; 10<sup>9</sup></td><td>N; m; N/m&sup2;; N&middot;m&sup2;</td><td>[H] synthetic, chosen for &beta; = 0.1 1/m; not a soil or conductor of record</td></tr>
<tr><td>Conductor grid: depth; nodes</td><td>8 / &beta;; 201</td><td>m; -</td><td>[S] module defaults</td></tr>
<tr><td>Flex-joint mean and maximum limits; von Mises factor</td><td>2.0 and 4.0; 0.67</td><td>deg; -</td><td>[H] caller criteria, the literals of <code>test_response_correction.py</code>; not re-read from a standard here</td></tr>
<tr><td>Fit gates: minimum pairs; scale bounds; bias bound; angle clip</td><td>8; 0.5 to 2.0; 1.0; 0 to 30</td><td>-; -; deg; deg</td><td>[S] module constants of <code>residual.model</code> and <code>response_correction</code>, uncited engineering bounds</td></tr>
<tr><td>Integrity (revision P): T<sub>top</sub>; w<sub>sub</sub>; z = L; W<sub>BOP</sub>; SF; E; t; D; &nu;; T<sub>eff</sub>; A<sub>s</sub>; F<sub>y</sub>; T for the moment; &delta;; T<sub>allow</sub>; M<sub>allow</sub>; sea states (n, N<sub>f</sub>)</td><td>1,000,000; 2,000; 300; 50,000; 1.2; 207e9; 0.025; 0.500; 0.3; 400,000; 0.04; 500e6; 500,000; 2.0; 1,000,000; 4,000,000; (1e5, 1e7), (2e4, 4e6)</td><td>N; N/m; m; N; -; Pa; m; m; -; N; m&sup2;; Pa; N; m; N; N&middot;m; 1/yr, cycles</td><td>[H] synthetic; the allowables, safety factor and S-N lives are caller inputs, not code values</td></tr>
<tr><td>Operations envelope (revision Q): OD; wall; dry mass; drag diameter; foam lift fraction; auxiliary bore; length; water depth; lower flex-joint height; drill-floor height; mud density; tensioners, failed; R<sub>f</sub></td><td>0.5334; 0.022225; 480.0; 1.2446; 0.9; 0.0286; 1,000; 1,017; 18; 25; 1,440; 6, 1; 0.95</td><td>m; m; kg/m; m; -; m&sup2;; m; m; m; m; kg/m&sup3;; -; -</td><td>[H] synthetic, the literals of <code>test_minimum_tension_hand_calculation</code>; the weight and buoyancy factors 1.05 and 0.96, seawater 1,025 kg/m&sup3; and steel 7,850 kg/m&sup3; are module defaults [S]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>T<sub>SRmin</sub> = W<sub>s</sub> f<sub>wt</sub> - B<sub>n</sub> f<sub>bt</sub> + A<sub>i</sub> (d<sub>m</sub> H<sub>m</sub> - d<sub>w</sub> H<sub>w</sub>). T<sub>min</sub> = T<sub>SRmin</sub> N / (R<sub>f</sub> (N - n)) &times; fleet-angle factor. The wireline setting includes the loss factor N / (N - n). Compare it with N &times; unit rating or the installed system rating. Direct-acting settings require failed-cylinder loads (ABS 2017, §3, Eq. 3.3), which are not established here. An unstated basis gives INSUFFICIENT_DATA. Utilization = T<sub>min</sub> / capacity, PASS when at most 1.0 to 1e-9 relative. Flat screen T = W &times; 1.25. Effective tension at the post-loss slip-ring minimum assumes uniform apparent weight including differential fluid weight. Barlow t = P OD SF / (2 SMYS) [S].</p>
<p>Heave (revision B): K<sub>w</sub> = &gamma; L B per column, summed; T = T<sub>0</sub> / sqrt(1 + n k / K<sub>w</sub>) at fixed effective mass; heave range = H &times; multiplier &times; RAO, amplitude half of it; upstroke = tide + wave, downstroke = wave + offset + current + surge + tide, net upstroke = upstroke because no downward movement is guaranteed at high tide. Stop margin = up stop - net upstroke; F = K<sub>w</sub> z, stretch = F / (n k). Riser travel: set-down L - sqrt(L&sup2; - X&sup2;) at X = steady + dynamic offset, stretch (T<sub>top</sub> L - w L&sup2; / 2) / EA, down-travel = set-down + heave + tide + draft, up-travel = heave + tide + draft (+ stretch with an untensioned neutral position). Deck clearance = deck + upward heave - still water - crest, through <code>asset_integrity.air_gap.calculate_air_gap</code> [S]. The heave and travel formulas are first principles; the module names API 2MET only for the environmental inputs [S].</p>
<p>Section (revision C): A = &pi;/4 (OD&sup2; - ID&sup2;), I = &pi;/64 (OD&#8308; - ID&#8308;), J = 2 I, G = E / (2 (1 + &nu;)), EA = E A, EI = E I, GJ = G J, in the consistent units of the inputs; the imperial layer converts inches and ksi to SI first [S]. The module docstring names Roark's Formulas and API RP 16Q / 2RD for these closed forms; they are standard hollow-circle geometry.</p>
<p>Joint properties (revision D): D<sub>i</sub> = OD - 2t, then the section properties above; totals n L, n m<sub>dry</sub>, n m<sub>sub</sub>; masses per metre m / L from one joint. Buoyancy diameter D<sub>b</sub> = sqrt(4 (m<sub>dry</sub> - m<sub>sub</sub>) / (&pi; &rho;) + D<sub>i</sub>&sup2;) per metre. Tension balance W = m<sub>service</sub> g and T<sub>bottom</sub> = T<sub>top</sub> - W through <code>stackup.effective_tension</code>, with no pressure correction; a negative mass is net uplift. Soil normalization q = p / D<sub>ref</sub> [S]. The module states that the method was extracted from a legacy calculation; it names API-1111 without edition or clause and claims no compliance.</p>
<p>Tool passage (revision E): radial clearance c = (ID - OD) / 2; minimum bore ID<sub>min</sub> = OD + 2 c; connector spacing = connector length + tool length + margin, the margin defaulting to 1.5 m [S]. The module returns numbers only; it gives no pass or fail and does not compare a clearance with a criterion.</p>
<p>Landing string (revision F): A<sub>o</sub> = &pi; D&sup2;/4, A<sub>i</sub> = &pi; (D - 2t)&sup2;/4; p<sub>o</sub> = &rho;<sub>o</sub> g z, p<sub>i</sub> = p<sub>s</sub> + &rho;<sub>i</sub> g z; T<sub>e</sub> = T<sub>w</sub> - p<sub>i</sub> A<sub>i</sub> + p<sub>o</sub> A<sub>o</sub>; w<sub>e</sub> = g (&rho;<sub>s</sub> A<sub>s</sub> + &rho;<sub>i</sub> A<sub>i</sub> - &rho;<sub>o</sub> A<sub>o</sub>); T<sub>e,top</sub> = T<sub>e,bottom</sub> + w<sub>e</sub> L from the effective payload plus overpull; hook load = T<sub>w</sub>(0) - p<sub>s</sub> A<sub>i</sub>; stretch = mean T<sub>w</sub> L / (E A<sub>s</sub>). The module cites OpenStax University Physics Volume 1 (2016), sections 12.3, 14.1 and 14.4 [S]. Bore stress: Lam&eacute; hoop stress at the bore, radial stress -p<sub>i</sub>, von Mises from the principal differences, utilisation against yield times the caller ratio [S].</p>
<p>Oilfield tally (revision F): w = A / 144 &times; 490 lb/ft; fluid weight = volume / 5.614583 &times; 42 &times; ppg; a closed-end pipe displaces its full outside volume; module upthrust = V (&rho;<sub>b</sub> - &rho;<sub>sw</sub>); top tension = factor &times; wet weight; G = ppg &times; 1728 / 231 / 144; p<sub>s</sub> = p<sub>res</sub> - G TVD. The module cites Bourgoyne et al., Applied Drilling Engineering (1986), Ch. 4, NIST Handbook 44 for 231 in&sup3; per gallon and the USNA EN400 sheet for the water densities [S].</p>
<p>Drift-off (revision G): F<sub>drift</sub> = &rho; g H<sub>s</sub>&sup2; B R&sup2; / 16; F<sub>current</sub> = 0.5 &rho; C<sub>d</sub> L T V&sup2;; F<sub>wind</sub> = 0.5 &rho;<sub>air</sub> C<sub>d</sub> A V&sup2;; the three are summed as vectors by heading. F<sub>net</sub> = F<sub>env</sub> - &eta; T<sub>surviving</sub>; a = F<sub>net</sub> / m<sub>eff,low</sub>; r - x<sub>0</sub> = v<sub>0</sub> t + a t&sup2; / 2 gives the time to limit; margin = t - t<sub>EDS</sub> - t<sub>now</sub>; with positive margin, the point of disconnect is the offset at t - t<sub>EDS</sub>. On escalation the API returns the initial offset, which does not locate the vessel at the elapsed time. The watch circle uses a varying tension profile and is the largest offset on the 0 to 20 % sweep at which every envelope check is allowable, converted to metres [S]. Status: station_held when F<sub>net</sub> &le; 0, escalate when x<sub>0</sub> &ge; r or the margin is &le; 0 s (F15), otherwise drift_off [S].</p>
<p>Damping (revision I): C = &alpha; M + &beta; K; &alpha; = 2 &zeta; &omega;<sub>1</sub> &omega;<sub>2</sub> / (&omega;<sub>1</sub> + &omega;<sub>2</sub>) [1/s], &beta; = 2 &zeta; / (&omega;<sub>1</sub> + &omega;<sub>2</sub>) [s]; the modal ratio is &zeta;<sub>n</sub> = &alpha; / (2 &omega;<sub>n</sub>) + &beta; &omega;<sub>n</sub> / 2 with &omega;<sub>n</sub> = 2 &pi; f, the standard Rayleigh relations [S]. <code>structural_damping_ratio</code> reads a fixed table of ratios by material and joint type (Table 10) [S].</p>
<p>Response correction (revision J): per joint, a least-squares line m = s p + b is fitted to (measured, predicted) angle magnitudes; fewer than 8 finite pairs, s outside 0.5 to 2.0 or |b| above 1.0 deg escalate to the identity model, and a query outside the fitted range of p escalates [S]. The corrected angle is clip(s p + b, 0, 30) deg; the tracking value is the larger joint value, and the decision angle is max(corrected, raw) so the correction only tightens [S]. Utilisation U = max(&theta; / &theta;<sub>mean</sub>, (&theta; + &theta;<sub>dyn</sub>) / &theta;<sub>max</sub>), with the limits from the caller's criteria [S]. The von Mises channel is not corrected [S].</p>
<p>Conductor moment (revision K): the conductor below the mudline is a semi-infinite beam on a Winkler foundation, EI y&#8243;&#8243; + k y = 0 with &beta; = (k / (4 EI))<sup>1/4</sup>, loaded at its top by the shear H and the stand-off moment M<sub>0</sub> = H h<sub>stack</sub>; M(x) = M<sub>0</sub> e<sup>-&beta;x</sup>(cos &beta;x + sin &beta;x) + (H / &beta;) e<sup>-&beta;x</sup> sin &beta;x, after Het&eacute;nyi, Beams on Elastic Foundation (1946), as the module cites it [S]. dM/dx = H at the mudline, and the peak lies where tan &beta;x = 1 / (1 + 2 &beta; h<sub>stack</sub>) [H]. The model is static, with one Winkler modulus and no conductor axial load [S].</p>
<p>Integrity (revision P): T<sub>eff</sub>(z) = T<sub>top</sub> - w<sub>sub</sub> z; T<sub>min</sub> = (w<sub>sub</sub> L + W<sub>BOP</sub>) &times; SF; P<sub>c</sub> = 2 E (t / D)&sup3; / (1 - &nu;&sup2;), the Bresse and Bryan elastic collapse as the module cites Windenburg and Trilling (1934), equation [A]; U<sub>t</sub> = T<sub>eff</sub> / (A<sub>s</sub> F<sub>y</sub>); M = T<sub>eff</sub> &delta;; U<sub>c</sub> = T<sub>eff</sub> / T<sub>allow</sub> + M / M<sub>allow</sub>; D<sub>annual</sub> = &Sigma; n<sub>i</sub> / N<sub>i</sub>, the Palmgren-Miner sum as the module cites DNV-RP-C203 [S]. The suspended-riser tension is not the API RP 16Q minimum; the module states that it leaves out the mud column, tolerances, tensioner efficiency and tensioner loss [S].</p>
<p>Operations envelope (revision Q): with the waterline z<sub>w</sub> = d - h<sub>LFJ</sub> above the lower flex joint, W<sub>s</sub> = &Sigma; (w<sub>sub</sub> L<sub>wet</sub> + m g L<sub>dry</sub>), B<sub>n</sub> = &Sigma; f<sub>foam</sub> w<sub>sub</sub> L<sub>wet</sub> and the mud term A<sub>i</sub> g (&rho;<sub>m</sub> (z<sub>w</sub> + h<sub>DF</sub>) - &rho;<sub>w</sub> z<sub>w</sub>) at the bottom joint; T<sub>SRmin</sub> = 1.05 W<sub>s</sub> - 0.96 B<sub>n</sub> + mud term, T<sub>min</sub> = T<sub>SRmin</sub> N / (R<sub>f</sub> (N - n)), ABS Guidance Notes on Drilling Riser Analysis (2017), Section 3, Eqs. (3.1) and (3.2), as the module cites them [S]. The vertical minimum T<sub>SRmin</sub> N / (N - n) is reported before R<sub>f</sub>. Eq. (3.3) for direct-acting cylinders is not implemented [S]. Shedding frequency f = St U / D with St a caller input, default 0.2 [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>stackup</code>, <code>assembly</code>, <code>heave_response</code>, <code>motion_clearance</code>, <code>section</code>, <code>riser_properties</code>, <code>tool_passage</code>, <code>landing_string</code>, <code>oilfield_weight_buildup</code>, <code>drift_off</code>, <code>damping</code>, <code>response_correction</code>, <code>conductor_response</code>, <code>conductor_capacity</code>, <code>operability</code>, <code>operability_screening</code>, <code>integrity</code> and <code>operations_envelope</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Slip ring: 2,000 &times; 1.05 = 2,100.0 kN; 1,500 &times; 0.96 = 1,440.0 kN; mud term 0.18 &times; (15.0 &times; 1,500 - 10.05 &times; 1,500) = 0.18 &times; 7,425 = 1,336.5 kN; T<sub>SRmin</sub> = 2,100.0 - 1,440.0 + 1,336.5 = {w['t_srmin_kn']:.1f} kN [H].</p>
<p>Top tension: 6 / (0.90 &times; 5) = {w['system_factor']:.6f}; T<sub>min</sub> = 1,996.5 &times; 1.333333 &times; 1.00 = {w['t_min_kn']:.1f} kN. Installed capacity 6 &times; 150 &times; 4.44822 = {w['capacity_kn']:.3f} kN; utilization 2,662.0 / 4,003.398 = {w['utilization']:.6f}, {esc(w['verdict'])} against 1.0 [H].</p>
<p>Flat screen: net weight 2,000 - 1,500 = {w['net_submerged_kn']:.1f} kN; 500 &times; 1.25 = {w['flat_screen_kn']:.1f} kN. Effective tension at mid-length: 1,996.5 - (500 + 1,336.5) &times; 0.5 = {w['effective_tension_kn']:.2f} kN. Barlow wall: 10.0 &times; 533.4 &times; 1.5 / (2 &times; 552) = 8,001 / 1,104 = {w['barlow_wall_mm']:.3f} mm [H].</p>
<h3>Revision B: heave, stroke and travel</h3>
<p>Waterplane: 10 &times; 8 = 80 m&sup2;; 80 &times; 10,050 = 804,000 N/m per column; K<sub>w</sub> = 4 &times; 804,000 = {h['waterplane']['total_stiffness_n_m']:,.0f} N/m. Period: 4 &times; 100,000 / 3,216,000 = 0.124378; 20 / sqrt(1.124378) = {h['period']['period_s']:.4f} s [H].</p>
<p>Wave heave: 10 &times; 1.86 &times; 0.5 = {h['wave']['range_m']:.2f} m range, {h['wave']['amplitude_m']:.2f} m amplitude. Budget: up 1.0 + 4.65 = {h['budget']['upstroke_m']:.2f} m; non-wave down 0.7 + 0.3 + 0.5 + 1.0 = 2.50 m; down 4.65 + 2.50 = {h['budget']['downstroke_m']:.2f} m; independent upstroke {h['budget']['net_upstroke_m']:.2f} m; margin to the 5.00 m stop {h['stop_margin_m']:.2f} m [H].</p>
<p>Buoyancy stretch: F = 3,216,000 &times; 0.5 = {h['stretch']['buoyancy_force_n']:,.0f} N; stretch 1,608,000 / 400,000 = {h['stretch']['quasi_static_stretch_m']:.3f} m; &times; 1.3 = {h['stretch']['dynamic_stretch_m']:.3f} m; load per riser 1.3 &times; 1,608,000 / 4 = {h['stretch']['dynamic_load_per_riser_n']:,.0f} N [H]. The force is the imposed-heave increment, not an equilibrium of hull and riser springs, as the module states.</p>
<p>Riser travel: set-down 1,500 - sqrt(1,500&sup2; - 45&sup2;) = 1,500 - 1,499.32485 = {tv['tensioned']['set_down_total_m']:.5f} m; stretch (3.0e6 &times; 1,500 - 1,000 &times; 1,500&sup2; / 2) / 5.0e9 = 3.375e9 / 5.0e9 = {tv['tensioned']['stretch_m']:.3f} m; bottom tension 3.0e6 - 1.5e6 = {tv['tensioned']['bottom_tension_n']:,.0f} N. Down-travel 0.67515 + 2.0 + 1.0 + 0.5 = {tv['tensioned']['down_travel_m']:.3f} m, margin {tv['tensioned']['down_margin_m']:.3f} m; up-travel {tv['tensioned']['up_travel_m']:.3f} m (tensioned) or 3.5 + 0.675 = {tv['untensioned']['up_travel_m']:.3f} m (untensioned), margin {tv['tensioned']['up_margin_m']:.3f} m or {tv['untensioned']['up_margin_m']:.3f} m [H].</p>
<h3>Revision C: tubular section</h3>
<p>OD&sup2; - ID&sup2; = 0.25 - 0.2025 = 0.0475 m&sup2;; A = &pi;/4 &times; 0.0475 = {sm['area']:.6f} m&sup2;. OD&#8308; - ID&#8308; = 0.0625 - 0.04100625 = 0.02149375 m&#8308;; I = &pi;/64 &times; 0.02149375 = {sm['moment_of_inertia']:.9f} m&#8308;; J = 2 I = {sm['polar_moment']:.9f} m&#8308;. G = 207e9 / 2.6 = {sm['shear_modulus'] / 1e9:.4f} GPa. EA = 207e9 &times; {sm['area']:.6f} = {sm['axial_stiffness'] / 1e9:.4f} GN; EI = {sm['bending_stiffness'] / 1e6:.4f} MN m&sup2;; GJ = {sm['torsional_stiffness'] / 1e6:.4f} MN m&sup2; [H]. The imperial 21 in &times; 19.25 in tube at 30,000 ksi gives A = {si['area']:.6f} m&sup2; and EI = {si['bending_stiffness'] / 1e6:.4f} MN m&sup2;, identical to the metric call on the converted inputs [T].</p>
<h3>Revision D: joint properties</h3>
<p>D<sub>i</sub> = 0.500 - 2 &times; 0.025 = {jp['inner_diameter_m']:.3f} m, so A, I, EA and EI equal revision C: A = {jp['area_m2']:.6f} m&sup2;, EA = {jp['axial_stiffness_n'] / 1e9:.4f} GN. Totals: 10 &times; 25.000 = {jp['total_length_m']:.3f} m; 10 &times; 5,000 = {jp['total_dry_mass_kg']:,.0f} kg dry; 10 &times; 4,000 = {jp['total_submerged_mass_kg']:,.0f} kg submerged. Per metre: 5,000 / 25 = {jp['dry_mass_kg_per_m']:.3f} kg/m; 4,000 / 25 = {jp['submerged_mass_kg_per_m']:.3f} kg/m [H].</p>
<p>Buoyancy diameter: 4 &times; (200 - 160) / (&pi; &times; 1,025) = 160 / 3,220.13 = 0.049687 m&sup2;; + 0.450&sup2; = 0.252187 m&sup2;; D<sub>b</sub> = sqrt(0.252187) = {jd['buoyancy_diameter_m']:.6f} m [H].</p>
<p>Tension: W = 40,000 &times; 9.80665 = {jt['inservice_weight_n']:,.0f} N; T<sub>bottom</sub> = 2,000,000 - 392,266 = {jt['bottom_tension_n']:,.0f} N. Net uplift: W = -20,000 &times; 9.80665 = {ju['inservice_weight_n']:,.0f} N; T<sub>bottom</sub> = 1,000,000 + 196,133 = {ju['bottom_tension_n']:,.0f} N [H].</p>
<p>Soil: q = 50,000 / 0.500 = {jd['soil_pressure_pa']:,.0f} Pa. Helpers: 5,000 &times; 0.8 = {jd['ratio_mass_kg']:,.0f} kg; 200 &times; 25 = {jd['linear_mass_kg']:,.0f} kg. Imperial joint: 75 &times; 0.3048 = {ji['joint_length_m']:.3f} m; 21 &times; 0.0254 = {ji['outer_diameter_m']:.4f} m; 0.875 &times; 0.0254 = {ji['wall_thickness_m']:.6f} m; 10,000 &times; 0.45359237 = {ji['dry_mass_per_joint_kg']:.4f} kg; 2.07e8 kPa &times; 1,000 = {ji['youngs_modulus_pa']:.4e} Pa [H].</p>
<h3>Revision E: tool passage</h3>
<p>Clearance: (480.0 - 450.0) / 2 = {td['clearance_mm']:.3f} mm radial. Minimum bore for that tool at 12.7 mm radial: 450.0 + 2 &times; 12.7 = {td['minimum_id_mm']:.3f} mm, so the 480.0 mm bore exceeds it by 4.600 mm. Spacing: 1.2 + 9.0 + 1.5 = {td['spacing_m']:.3f} m; with a zero margin, {td['spacing_zero_margin_m']:.3f} m [H].</p>
<h3>Revision F: landing string and oilfield tally</h3>
<p>Areas: A<sub>o</sub> = &pi; &times; 0.04 / 4 = 0.0314159 m&sup2;; A<sub>i</sub> = &pi; &times; 0.0256 / 4 = 0.0201062 m&sup2;; A<sub>s</sub> = 0.0113097 m&sup2;. With equal fluids, w<sub>e</sub> = 10 &times; 0.0113097 &times; (7,850 - 1,000) = 774.71 N/m; T<sub>e,top</sub> = 100,000 + 774.71 &times; 1,000 = {lb['effective_tension_top_n']:,.1f} N. At the bottom (z = 1,000 m, p = 10 MPa inside and out) T<sub>w</sub> = 100,000 - 10e6 &times; 0.0113097 = {lb['wall_tension_bottom_n']:,.1f} N. Hook load = T<sub>w</sub>(0) = {lb['hook_load_n']:,.1f} N; stretch = ({lb['wall_tension_top_n']:,.1f} + {lb['wall_tension_bottom_n']:,.1f}) / 2 &times; 1,000 / (2.0e11 &times; 0.0113097) = {lb['axial_stretch_m'] * 1e3:.3f} mm [H].</p>
<p>A 50 kN overpull raises the hook load to {lo['hook_load_n']:,.1f} N. A 10 MPa surface pressure adds 10e6 &times; 0.0201062 = 201,062 N to the top wall tension, {lp['wall_tension_top_n']:,.1f} N, which the cap pressure takes back, so the hook load stays {lp['hook_load_n']:,.1f} N [H].</p>
<p>Bore stress (b = 0.100 m, a = 0.080 m, 10 MPa inside): hoop = 10 &times; (0.0064 + 0.01) / (0.01 - 0.0064) = {lbs['hoop_pa'] / 1e6:.3f} MPa; radial -10.000 MPa; with 50 MPa axial the von Mises stress is {lbs['von_mises_pa'] / 1e6:.3f} MPa and the utilisation against 0.8 &times; 400 MPa is {lbs['utilisation']:.3f} [H].</p>
<p>Oilfield: A = &pi;/4 (441 - 380.25) = {lw['area_in2']:.4f} in&sup2;; w = {lw['area_in2']:.4f} / 144 &times; 490 = {lw['steel_lb_per_ft']:.3f} lb/ft; steel {lw['steel_weight_lb']:,.0f} lb over 1,000 ft. Mud: &pi;/4 &times; 1.625&sup2; &times; 1,000 = 2,073.9 ft&sup3; / 5.614583 &times; 42 &times; 12 = {lw['mud_weight_lb']:,.0f} lb. Closed-end buoyancy: &pi;/4 &times; 1.75&sup2; &times; 1,000 = 2,405.3 ft&sup3; &times; 64 = {lw['displaced_lb']:,.0f} lb. Modules on 400 ft: &pi;/4 (3.3333&sup2; - 1.75&sup2;) &times; 400 &times; (30 - 64) = {lw['module_upthrust_lb']:,.0f} lb. Wet weight {lw['wet_weight_lb']:,.0f} lb; &times; 1.25 = {lw['top_tension_lb']:,.0f} lb [H].</p>
<p>Heads: 12 ppg is {lw['mud_gradient_psi_ft']:.5f} psi/ft; 5,000 ft of seawater at 64 / 144 = 0.44444 psi/ft is {lw['seawater_head_psi']:,.1f} psi; 5,000 - 0.1 &times; 10,000 = {lw['shut_in_psi']:,.1f} psi shut-in at surface [H].</p>
<h3>Revision G: drift-off</h3>
<p>Force: wave drift 1,025 &times; 9.81 &times; 3.0&sup2; &times; 40 &times; 1.0&sup2; / 16 = {dc['wave_drift_kn']:.3f} kN; current 0.5 &times; 1,025 &times; 1.0 &times; 230 &times; 12 &times; 0.3&sup2; = {dc['current_kn']:.3f} kN; wind 0.5 &times; 1.225 &times; 1.0 &times; 4,000 &times; 15&sup2; = {dc['wind_kn']:.3f} kN; collinear, so F<sub>env</sub> = {d0['f_env_n'] / 1e3:.3f} kN. Acceleration: {d0['f_env_n']:,.3f} / 1.5e8 = {d0['f_env_n'] / 1.5e8:.9f} m/s&sup2; with no thrust credit. Watch circle from the API: {d0['r_watch_m']:.3f} m, {100 * d0['r_watch_m'] / 1500:.2f} % of 1,500 m. Time: 2 &times; ({d0['r_watch_m']:.3f} - 5.000) / a = {2 * (d0['r_watch_m'] - 5.0) * 1.5e8 / d0['f_env_n']:.3f} s&sup2;, t = {d0['time_to_limit_s']:.3f} s. Margin {d0['time_to_limit_s']:.3f} - 60 - 0 = {d0['lead_time_margin_s']:.3f} s; disconnect offset 5 + a &times; {d0['time_to_limit_s'] - 60:.3f}&sup2; / 2 = {d0['point_of_disconnect_m']:.3f} m [H].</p>
<table><thead><tr><th>Elapsed time t<sub>now</sub> [s]</th><th>Time to limit [s]</th><th>Lead-time margin [s]</th><th>API offset [m] (initial offset on escalation)</th><th>Status</th></tr></thead><tbody>{drift_rows}</tbody></table>
<p class="caption">Table 8. Drift-off screen of the generic drillship against elapsed time; before fix F15 the 100 s row read drift_off with a negative margin.</p>
<h3>Revision I: damping</h3>
<p>&omega;<sub>1</sub> = 2&pi; &times; 0.05 = {dm['omega_1']:.9f} rad/s; &omega;<sub>2</sub> = 2&pi; &times; 0.5 = {dm['omega_2']:.9f} rad/s. &alpha; = 2 &times; 0.01 &times; {dm['omega_1']:.6f} &times; {dm['omega_2']:.6f} / {dm['omega_1'] + dm['omega_2']:.6f} = {dm['alpha']:.9f} 1/s; &beta; = 0.02 / {dm['omega_1'] + dm['omega_2']:.6f} = {dm['beta']:.9f} s. At the geometric mean the ratio is 2 &zeta; sqrt(&omega;<sub>1</sub> &omega;<sub>2</sub>) / (&omega;<sub>1</sub> + &omega;<sub>2</sub>) = 0.02 &times; sqrt(10) / 11 = {dm['rows'][2]['zeta']:.6f} [H].</p>
<table><thead><tr><th>Frequency [Hz]</th><th>Modal damping ratio [-]</th></tr></thead><tbody>{damp_rows}</tbody></table>
<p class="caption">Table 9. Modal damping of the Rayleigh model fitted to 1 % at 0.05 Hz and 0.5 Hz.</p>
<table><thead><tr><th>Material</th><th>Joint type</th><th>Damping ratio [-]</th></tr></thead><tbody>{ratio_rows}</tbody></table>
<p class="caption">Table 10. Tabulated structural damping ratios of <code>DAMPING_RATIOS</code>, as the module holds them; source status F19.</p>
<h3>Revision J: response correction</h3>
<p>The upper pairs lie on m = 1.2 p + 0.1 exactly, so the fit returns s = {rk['fit_up']['upper']['scale']:.3f} and b = {rk['fit_up']['upper']['bias']:.3f}; the lower pairs give s = {rk['fit_up']['lower']['scale']:.3f}, b = {rk['fit_up']['lower']['bias']:.3f} [H]. Upward case: upper 1.2 &times; 1.5 + 0.1 = 1.9 deg; lower 0.8 &times; |-1.0| = 0.8 deg; raw max(1.5, 1.0) = {rk['up']['raw_deg']:.3f} deg; corrected max(1.9, 0.8) = {rk['up']['corrected_deg']:.3f} deg; decision max(1.9, 1.5) = {rk['up']['decision_deg']:.3f} deg; U = max(1.9 / 2.0, 2.4 / 4.0) = max(0.950, 0.600) = {rk['up']['utilisation']:.3f} [H]. Downward case: corrected max(0.8 &times; 1.5, 0.8 &times; 1.0) = {rk['down']['corrected_deg']:.3f} deg; decision max(1.2, 1.5) = {rk['down']['decision_deg']:.3f} deg; U = max(1.5 / 2.0, 2.0 / 4.0) = {rk['down']['utilisation']:.3f} [H]. With seven pairs both joints escalate and every angle stays at the physics value; a 2.5 deg upper angle lies above the fitted 0.50 to 2.25 deg range and escalates the same way [H].</p>
<table><thead><tr><th>Case</th><th>Raw [deg]</th><th>Corrected [deg]</th><th>Decision [deg]</th><th>Status</th><th>Utilisation [-]</th></tr></thead><tbody>{corr_rows}</tbody></table>
<p class="caption">Table 11. Flex-joint correction of the synthetic 1.5 deg upper and -1.0 deg lower physics angles, with 0.5 deg dynamic angle against 2 deg mean and 4 deg maximum limits.</p>
<h3>Revision K: conductor moment</h3>
<p>&beta; = (400,000 / (4 &times; 10<sup>9</sup>))<sup>1/4</sup> = (10<sup>-4</sup>)<sup>1/4</sup> = {cd['beta_per_m']:.3f} 1/m; M<sub>0</sub> = 100,000 &times; 5.0 = {cd['stand_off_moment_nm'] / 1e3:.3f} kN&middot;m [H]. Peak: tan &beta;x = 1 / (1 + 2 &times; 0.1 &times; 5.0) = 0.5, &beta;x = 0.463648, x = {cd['peak_x_m']:.3f} m; cos &beta;x = 0.894427, sin &beta;x = 0.447214, e<sup>-0.463648</sup> = 0.628985; M = 0.628985 &times; (500,000 &times; 1.341641 + 1,000,000 &times; 0.447214) = 0.628985 &times; 1,118,034 = {cd['peak_moment_nm'] / 1e3:.3f} kN&middot;m [H]. The grid maximum is {cd['grid_max_moment_nm'] / 1e3:.3f} kN&middot;m at the node nearest the peak. Without M<sub>0</sub> the peak is e<sup>-&pi;/4</sup> sin(&pi;/4) H / &beta; = {cd['soil_only_peak_nm'] / 1e3:.3f} kN&middot;m, so the stand-off moment raises it {cd['peak_ratio']:.3f} times [H].</p>
<table><thead><tr><th>Depth below mudline [m]</th><th>M(x) [kN&middot;m]</th></tr></thead><tbody>{cond_rows}</tbody></table>
<p class="caption">Table 12. Conductor bending moment of the synthetic case against depth, from the closed form.</p>
<h3>Revision L: conductor capacity</h3>
<p>&sigma;'<sub>v</sub> = 6 z kPa, so 120, 240 and 360 kPa at 20, 40 and 60 m. S<sub>u</sub> is linear, so its running average is the mid-depth value 2 + 0.75 z: {cc['su_avg_kpa'][-1]:.3f} kPa over 60 m. Every &psi; = S<sub>u</sub> / &sigma;'<sub>v</sub> is at most 1, so &alpha; = 0.5 &psi;<sup>-0.5</sup>; at 60 m &psi; = 92 / 360 and f = 0.5 &times; (92 / 360)<sup>-0.5</sup> &times; 92 = {cc['friction_kpa'][-1]:.3f} kPa [H]. Q<sub>0</sub> = 0.8 &times; 1,250 kN = {cc['q0_kn']:.3f} kN. Q(1 day) = 1,000 + 0.055 &times; 47 &times; 2 &times; &pi; &times; 0.9144 &times; 60 = {cc['jetted'][1]['q_kn']:.3f} kN; at 10 days the factor 2 + log<sub>10</sub> t is 3, so the set-up term is 1.5 times larger: {cc['jetted'][2]['q_kn']:.3f} kN [H]. Matlock at 2 m: 3 &times; 5 + 12 + 0.5 &times; 5 &times; 2 / 0.9144 = {cc['matlock'][0]['shallow_kpa']:.3f} kPa against 9 S<sub>u</sub> = {cc['matlock'][0]['deep_kpa']:.3f} kPa, so the wedge governs; at 10 m the wedge gives {cc['matlock'][1]['shallow_kpa']:.3f} kPa and the flow-around {cc['matlock'][1]['ultimate_kpa']:.3f} kPa governs [H].</p>
<table><thead><tr><th>Depth [m]</th><th>S<sub>u</sub> [kPa]</th><th>&sigma;'<sub>v</sub> [kPa]</th><th>Average S<sub>u</sub> [kPa]</th><th>f [kPa]</th></tr></thead><tbody>{cap_rows}</tbody></table>
<p class="caption">Table 13. Soil profile, depth-averaged strength and alpha-method skin friction of the synthetic jetted conductor; the mudline friction is zero because &sigma;'<sub>v</sub> is zero there.</p>
<table><thead><tr><th>Time after jetting [day]</th><th>Q(t) [kN]</th></tr></thead><tbody>{jet_rows}</tbody></table>
<p class="caption">Table 14. SPE 77357 jetted conductor axial capacity of the synthetic case.</p>
<h3>Revision M: operability</h3>
<p>H<sub>s,limit</sub> = 2.0 / 0.8 = {om['hs_limit_m']:.3f} m. Of the sea states 1.0, 2.0, 2.5, 3.0 and 4.0 m, the first three are at or below 2.5 m (2.5 m itself counts), so the fraction is 3 / 5 = {om['fraction']:.3f}. Watch circle: 5 / 100 &times; 1,500 = {om['watch_circle_m']:.3f} m [H].</p>
<table><thead><tr><th>H<sub>s</sub> [m]</th><th>At or below the H<sub>s</sub> limit</th></tr></thead><tbody>{oper_rows}</tbody></table>
<p class="caption">Table 15. Synthetic sea states against the 2.5 m H<sub>s</sub> limit; each entry counts once.</p>
<h3>Revision O: operability screening</h3>
<p>The screen reads the governing utilisation uc of the committed generic atlas (stack-up rsu_a, drilling mode) and its local interpolation error &epsilon;, and forms the band uc (1 &minus; &epsilon;) to uc (1 + &epsilon;). At 0.5 % offset and 0.25 m/s, {sg['rows'][0]['uc']:.3f} &times; (1 &plusmn; {sg['rows'][0]['eps']:.3f}) gives [{sg['rows'][0]['uc'] * (1 - sg['rows'][0]['eps']):.3f}, {sg['rows'][0]['uc'] * (1 + sg['rows'][0]['eps']):.3f}], clear of 1.0 and below it, so the verdict is {sg['rows'][0]['light']}. At 1.5 % and 0 m/s, {sg['rows'][1]['uc']:.3f} &times; (1 &plusmn; {sg['rows'][1]['eps']:.3f}) gives [{sg['rows'][1]['uc'] * (1 - sg['rows'][1]['eps']):.3f}, {sg['rows'][1]['uc'] * (1 + sg['rows'][1]['eps']):.3f}], which straddles 1.0, so the verdict is {sg['rows'][1]['light']} to the exact run [H]. At the node 1.0 % and 0 m/s the atlas holds {sg['node_atlas_uc']:.6f} and the direct run with the atlas configuration gives {sg['node_direct_uc']:.6f} [T]. The comparator is the atlas built by the same envelope code, so this is a representation check, not an independent validation.</p>
<table><thead><tr><th>Offset [% of depth]</th><th>Current [m/s]</th><th>uc [-]</th><th>&epsilon; [-]</th><th>Band low [-]</th><th>Band high [-]</th><th>Verdict</th></tr></thead><tbody>{screen_rows}</tbody></table>
<p class="caption">Table 16. Verdict bands of the synthetic atlas points; the band low and high are computed by hand from uc and &epsilon;.</p>
<h3>Revision P: integrity</h3>
<p>T<sub>eff</sub> = 1,000 - 2 &times; 300 = {ig['effective_tension_n'] / 1e3:.3f} kN. T<sub>min</sub> = (2 &times; 300 + 50) &times; 1.2 = {ig['minimum_top_tension_n'] / 1e3:.3f} kN. P<sub>c</sub> = 2 &times; 207 GPa &times; (0.025 / 0.500)&sup3; / (1 - 0.09) = 51.75 / 0.91 = {ig['collapse_pressure_pa'] / 1e6:.3f} MPa. U<sub>t</sub> = 400 / (0.04 &times; 500,000) = {ig['tensile_utilization']:.3f}. M = 500 &times; 2 = {ig['bending_moment_nm'] / 1e3:.3f} kN&middot;m; U<sub>c</sub> = 400 / 1,000 + 1,000 / 4,000 = {ig['combined_utilization']:.3f}, below the 1.0 limit of the linear sum. D<sub>annual</sub> = 10<sup>5</sup> / 10<sup>7</sup> + 2 &times; 10<sup>4</sup> / (4 &times; 10<sup>6</sup>) = {ig['annual_damage']:.3f}, so 1 / D = {ig['life_years']:.3f} years [H].</p>
<table><thead><tr><th>Screen</th><th>Value</th><th>Unit</th></tr></thead><tbody>
<tr><td>Effective tension at 300 m</td><td>{ig['effective_tension_n'] / 1e3:.3f}</td><td>kN</td></tr>
<tr><td>Suspended top tension, factor 1.2</td><td>{ig['minimum_top_tension_n'] / 1e3:.3f}</td><td>kN</td></tr>
<tr><td>Elastic collapse pressure</td><td>{ig['collapse_pressure_pa'] / 1e6:.3f}</td><td>MPa</td></tr>
<tr><td>Tensile utilisation</td><td>{ig['tensile_utilization']:.3f}</td><td>-</td></tr>
<tr><td>Bending moment from a 2 m offset</td><td>{ig['bending_moment_nm'] / 1e3:.3f}</td><td>kN&middot;m</td></tr>
<tr><td>Combined utilisation</td><td>{ig['combined_utilization']:.3f}</td><td>-</td></tr>
<tr><td>Annual fatigue damage; life without a design fatigue factor</td><td>{ig['annual_damage']:.3f}; {ig['life_years']:.3f}</td><td>1/yr; yr</td></tr>
</tbody></table>
<p class="caption">Table 17. Integrity screens of the synthetic SI case; every value is worked by hand above.</p>
<h3>Revision Q: operations envelope</h3>
<p>z<sub>w</sub> = 1,017 - 18 = 999 m, so 999 m of the 1,000 m string is wet and 1 m dry. w<sub>sub</sub> = 480 &times; 9.80665 &times; (1 - 1,025 / 7,850) = {oe['steel_weight_n'] / 1e3 / (999.0 + 1.0 / (1.0 - 1025.0 / 7850.0)):.6f} kN/m. W<sub>s</sub> = w<sub>sub</sub> &times; 999 + 480 &times; 9.80665 &times; 1 = {oe['steel_weight_n'] / 1e3:.3f} kN; B<sub>n</sub> = 0.9 &times; w<sub>sub</sub> &times; 999 = {oe['foam_lift_n'] / 1e3:.3f} kN. A<sub>i</sub> = &pi; / 4 &times; 0.48895&sup2; + 0.0286 m&sup2;, and the mud term is A<sub>i</sub> &times; 9.80665 &times; (1,440 &times; 1,024 - 1,025 &times; 999) = {oe['mud_term_n'] / 1e3:.3f} kN. T<sub>SRmin</sub> = 1.05 W<sub>s</sub> - 0.96 B<sub>n</sub> + mud = {oe['slip_ring_minimum_n'] / 1e3:.3f} kN; with one of six tensioners lost, &times; 6 / 5 = {oe['vertical_minimum_n'] / 1e3:.3f} kN, and / 0.95 = {oe['setting_minimum_n'] / 1e3:.3f} kN. Shedding: 0.2 &times; 1.0 / 0.5 = {oe['shedding_bare_hz']:.3f} Hz on a bare 0.5 m pipe, and 0.2 &times; 0.5 / 1.2446 = {oe['shedding_foam_hz']:.6f} Hz on the 1.2446 m foam diameter at 0.5 m/s [H].</p>
<table><thead><tr><th>Term</th><th>Value</th><th>Unit</th></tr></thead><tbody>
<tr><td>Steel weight W<sub>s</sub></td><td>{oe['steel_weight_n'] / 1e3:.3f}</td><td>kN</td></tr>
<tr><td>Foam lift B<sub>n</sub></td><td>{oe['foam_lift_n'] / 1e3:.3f}</td><td>kN</td></tr>
<tr><td>Mud term</td><td>{oe['mud_term_n'] / 1e3:.3f}</td><td>kN</td></tr>
<tr><td>Slip-ring minimum T<sub>SRmin</sub></td><td>{oe['slip_ring_minimum_n'] / 1e3:.3f}</td><td>kN</td></tr>
<tr><td>Vertical minimum, one of six lost</td><td>{oe['vertical_minimum_n'] / 1e3:.3f}</td><td>kN</td></tr>
<tr><td>Setting minimum T<sub>min</sub>, R<sub>f</sub> 0.95</td><td>{oe['setting_minimum_n'] / 1e3:.3f}</td><td>kN</td></tr>
<tr><td>Shedding frequency, 1.0 m/s on 0.5 m; 0.5 m/s on 1.2446 m</td><td>{oe['shedding_bare_hz']:.3f}; {oe['shedding_foam_hz']:.6f}</td><td>Hz</td></tr>
</tbody></table>
<p class="caption">Table 18. Tension budget of the synthetic foam-joint string and two shedding frequencies; every value is worked by hand above.</p>
<p>Deck clearance with the hull 10 m down: 25.0 - 10.0 - 1.5 - 12.0 = {cs[5]['clearance_m']:.3f} m, equal to the 1.5 m minimum, so the margin is {cs[5]['margin_m']:.3f} m and the minimum is met [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/drilling_riser/test_tension_chain_counts_7102.py</code> asserts the capacity and utilization by hand and the F1 and F2 refusals; the existing <code>tests/drilling_riser/test_assembly.py</code> and <code>test_input_checks_and_small_values.py</code> assert the 16Q composition. <code>tests/reporting/test_drilling_riser_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on synthetic inputs and module constants; no rig data, riser analysis or second implementation is compared. Revision B: <code>tests/drilling_riser/test_heave_clearance_7102.py</code> asserts the heave chain, riser travel and deck clearance by hand and the F7 refusal; the existing <code>test_heave_response.py</code> and <code>test_motion_clearance.py</code> cover the input contracts. Revision C: <code>tests/drilling_riser/test_section_report_7102.py</code> asserts the section values by hand, the imperial layer and the F8 refusals; the existing <code>test_section_properties.py</code> covers the diameter checks. Revision D: <code>tests/drilling_riser/test_riser_properties_report_7102.py</code> asserts the joint, buoyancy, tension, soil and imperial values by hand and the F9 refusals; the existing <code>test_riser_properties.py</code> covers the input contracts. <code>tests/drilling_riser/test_tool_passage_report_7102.py</code> asserts the revision E hand values, the negative clearance of F11 and the F10 refusals. Revision F: <code>tests/drilling_riser/test_landing_oilfield_report_7102.py</code> asserts the landing-string ledger, bore stress and oilfield tally by hand and the F14 refusals; <code>test_oilfield_weight_buildup_report_7102.py</code> asserts the F13 refusals; the existing <code>test_landing_string.py</code> and <code>test_oilfield_weight_buildup.py</code> cover the input contracts. Revision G: <code>tests/drilling_riser/test_drift_off_margin_7102.py</code> asserts the constant-acceleration time, margin and disconnect offset by hand and the F15 status; it failed on the unfixed code (2 failed, 2 passed). The report test repeats the force components, acceleration and time from the formulas; the existing <code>test_drift_off.py</code> and <code>test_drift_off_constructed_benchmark.py</code> cover the input contracts and a constructed kinematics benchmark. Revision I: <code>tests/drilling_riser/test_damping_report_7102.py</code> asserts the Rayleigh coefficients and the modal ratio at both targets and the geometric mean by hand, the F17 refusals and the F18 units; it failed on the unfixed code (4 failed, 2 passed). The existing <code>test_damping_doc_verified.py</code> covers the table lookups. Revision J: <code>tests/drilling_riser/test_response_correction_report_7102.py</code> asserts the fitted line, the corrected and decision angles and the utilisation of each case in Table 11 by hand and the F20 and F21 fixes; it failed on the unfixed code (5 failed, 7 passed). The existing <code>test_response_correction.py</code> and <code>test_operability_monitor.py</code> cover the conservative-only rule, the escalation gates and the twin loop. Revision K: <code>tests/drilling_riser/test_conductor_response_report_7102.py</code> asserts &beta;, M<sub>0</sub>, the mudline moment and the analytic peak by hand, that the grid maximum does not exceed the analytic peak, and the F22 refusals; it failed on the unfixed code (3 failed, 1 passed). The existing <code>test_conductor_response.py</code> covers the input contracts. Revision L: <code>tests/drilling_riser/test_conductor_capacity_revision_l_7102.py</code> asserts the overburden, averaged strength, skin friction, jetted capacity and Matlock values by hand and the F24 to F26 refusals; it failed on the code before #7712 and this revision (4 failed, 1 passed). <code>test_conductor_capacity_report_7102.py</code> (#7712) asserts the F24 and F25 refusals and further hand values; the existing <code>test_conductor_capacity.py</code> covers the building blocks. Revision M: <code>tests/drilling_riser/test_operability_revision_m_7102.py</code> asserts the H<sub>s</sub> limit, fraction and watch circle by hand and the F28 and F29 refusals; it failed on the unfixed code (5 failed, 2 passed). The existing <code>test_input_sweep_5364_operability.py</code>, <code>test_input_checks_and_small_values.py</code> and <code>test_operability_doc_verified.py</code> cover the scalar input contracts. Revision O: <code>tests/drilling_riser/test_operability_screening_revision_o_7102.py</code> asserts the verdict band by hand and the F32 to F34 refusals; it failed on the unfixed code (19 failed, 4 passed). The existing <code>test_operability_screening_config.py</code> and <code>test_operability_atlas.py</code> cover the configuration match and the atlas range. Revision P: <code>tests/drilling_riser/test_integrity_revision_p_7102.py</code> asserts the collapse pressure, utilisations and annual damage by hand and the F39 to F41 refusals; it failed on the unfixed code (8 failed, 3 passed). <code>test_integrity_inputs_7102.py</code> (#8296) asserts the F37 and F38 refusals, and the existing <code>test_scalar_screens.py</code> covers the input contracts. Revision Q: <code>tests/drilling_riser/test_operations_envelope_revision_q_7102.py</code> asserts the tension budget and the shedding frequencies by hand and the F42 and F43 refusals; it failed on the unfixed code (14 failed, 5 passed). <code>test_operations_envelope_inputs_7102.py</code> (#8275) asserts the F35 and F36 refusals, and the existing <code>test_operations_envelope.py</code> covers the beam model against hand and closed-form cases. Revision R: <code>tests/drilling_riser/test_operations_envelope_revision_r_7102.py</code> asserts the F44 and F45 refusals and that valid joints and profiles are unchanged; it failed on the unfixed code (64 failed, 5 passed). Revision U: <code>tests/drilling_riser/test_depth_share_and_count_7102.py</code> asserts the mid-depth effective tension by hand (1000 − 800 × 0.5 = 600 kN), the F3 and F4 refusals and that whole counts are kept; it failed on the unfixed code (4 failed, 10 passed). Revision V: <code>tests/drilling_riser/test_tool_passage_check_7102.py</code> asserts the 2.3 mm margin by hand, the inclusive comparator at zero margin, the failing oversize tool, the missing default and the refusals of a negative, NaN, infinite, boolean, text or missing criterion and of an overflowing margin; it failed on the unfixed code (ImportError: <code>tool_passage_check</code> did not exist).</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Mud weight density [kN/m&sup3;]</th><th>T<sub>SRmin</sub> [kN]</th><th>T<sub>min</sub>, one unit lost [kN]</th><th>Utilization [-]</th><th>Verdict</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 4. Tension chain of the synthetic string against mud weight (six 150-kip units, one lost, R<sub>f</sub> 0.90).</p>
<p>Each 1 kN/m&sup3; of mud adds 0.18 &times; 1,500 = 270 kN to the slip-ring tension and 360 kN to the top tension. With seawater in the riser the top tension is {data['mud_sweep'][0]['t_min_kn']:.1f} kN; at 18 kN/m&sup3; ({data['mud_sweep'][4]['t_min_kn']:.1f} kN, utilization {data['mud_sweep'][4]['utilization']:.3f}) the setting passes. At 20 kN/m&sup3; the setting exceeds installed capacity. The mud term governs the demand of this string. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<table><thead><tr><th>Neutral position</th><th>Up-travel [m]</th><th>Up margin [m]</th><th>Down-travel [m]</th><th>Down margin [m]</th><th>Verdict</th></tr></thead><tbody>{travel_rows}</tbody></table>
<p class="caption">Table 5. Riser travel at the tensioner of the synthetic 1,500 m riser at 45 m peak offset, 8.0 m stops each way.</p>
<p>The neutral-position basis moves the 0.675 m static stretch into the up-travel; with these inputs both bases pass. Set-down at 45 m offset is 0.675 m and grows with the square of the offset.</p>
<table><thead><tr><th>Upward heave [m]</th><th>Clearance [m]</th><th>Margin to 1.5 m [m]</th><th>Meets minimum</th></tr></thead><tbody>{clear_rows}</tbody></table>
<p class="caption">Table 6. Deck clearance of the synthetic deck (25.0 m above LAT, still water 1.5 m, crest 12.0 m) against downward heave.</p>
<p>Clearance falls one for one with downward heave. At 10 m down the clearance equals the minimum and is reported as meeting it; at 12 m down the deck is 0.5 m into the crest.</p>
<table><thead><tr><th>Tool OD [mm]</th><th>Radial clearance in a 480.0 mm bore [mm]</th></tr></thead><tbody>{tool_rows}</tbody></table>
<p class="caption">Table 7. Radial clearance of the synthetic 480.0 mm bore against tool OD.</p>
<p>Clearance falls 0.5 mm per 1 mm of tool OD. At 480.0 mm it is zero, and a 490.0 mm tool returns -5.000 mm. Revision V: <code>tool_passage_check</code> against the required 12.7 mm gives a margin of {td['check_pass']['margin_mm']:.3f} mm for the 450.0 mm tool (passes: {td['check_pass']['passes']}); the 490.0 mm tool against 0.0 mm gives {td['check_oversize']['margin_mm']:.3f} mm (passes: {td['check_oversize']['passes']}) [H, T].</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>check_rig_capability(2662.0, rig, n_fail=-1)</code> returned capacity 4,670.631 kN from 7 surviving units of 6 and PASS; a demand of -5.0 kN read PASS and a NaN demand read EXCEEDS with no reason. Now: <code>{esc(w['f1_negative_n_fail'])}</code>; <code>{esc(w['f1_negative_demand'])}</code> [S, T].</li>
<li><b>F2, fixed.</b> <code>tensioner_system_factor(8, 1.5, 0.9)</code> truncated 1.5 to 1 and returned 1.270. Now: <code>{esc(w['f2_fractional_n_fail'])}</code>. Whole-number floats such as 8.0 are still accepted [S, T].</li>
<li><b>F3, fixed (revision U).</b> <code>effective_tension</code> accepted a depth share above 1: <code>effective_tension(1000, 800, 1.5)</code> returned -200.0 kN, a point below the mudline. A share outside 0 to 1 is now refused: <code>{esc(w['f3_depth_share_1_5'])}</code> [S, T].</li>
<li><b>F4, fixed (revision U).</b> <code>RiserStackupModel.from_records</code> applied <code>int()</code> to a record's count, so a count of 1.5 became one joint before <code>StackupItem</code> checked it. A fractional count is now refused: <code>{esc(w['f4_fractional_count'])}</code>; a whole-number float (3.0) or digit text ("3") is read as that integer [S, T].</li>
<li><b>F5, open.</b> <code>top_tension_required</code> is a flat screen on submerged weight with an uncited 1.25 factor. In this example it gives {w['flat_screen_kn']:.1f} kN against {w['t_min_kn']:.1f} kN from the 16Q chain; its name reads as a requirement [S, H].</li>
<li><b>F6, open.</b> The API RP 16Q clause text and the ABS equation numbers are stated as the module docstrings give them; they are not checked against publisher copies here [S].</li>
<li><b>F7, fixed.</b> <code>deck_clearance_with_heave</code> with an integer heave or deck elevation of 10**400 raised <code>OverflowError: int too large to convert to float</code>, which a caller catching <code>ValueError</code> misses. Now: <code>{esc(h['f7_huge_int_heave'])}</code> [S, T].</li>
<li><b>F8, fixed.</b> <code>section_properties(1e100, 0, 207e9, 0.3)</code> raised <code>OverflowError: (34, 'Numerical result out of range')</code>, and <code>section_properties(1e70, 0, 1e300, 0.3)</code> returned EI = inf. Now: <code>{esc(data['section']['f8_overflow_od'])}</code>; <code>{esc(data['section']['f8_infinite_ei'])}</code> [S, T].</li>
<li><b>F9, fixed.</b> Finite inputs whose products or quotients exceed the float range returned <code>inf</code>: a 1e300 kg joint 1e-300 m long gave an infinite mass per metre, and the buoyancy diameter, soil pressure and linear-mass helpers did the same. Now: <code>{esc(jd['f9_mass_per_metre'])}</code>; <code>{esc(jd['f9_buoyancy_diameter'])}</code>; <code>{esc(jd['f9_soil_pressure'])}</code>; <code>{esc(jd['f9_linear_mass'])}</code> [S, T].</li>
<li><b>F10, fixed.</b> <code>minimum_riser_id_required(1e308, 1e308)</code> and <code>spacing_requirement_m(1e308, 1e308, 1e308)</code> returned <code>inf</code>. Now: <code>{esc(td['f10_minimum_id'])}</code>; <code>{esc(td['f10_spacing'])}</code>. The functions also compute on the validated Python floats, so a float32 input no longer gives a float32 result [S, T].</li>
<li><b>F11, fixed (revision V).</b> <code>annular_clearance_mm</code> returns a negative clearance for a tool larger than the bore, for example {td['sweep'][-1]['clearance_mm']:.3f} mm for 490.0 mm in 480.0 mm, and nothing in the module compared a clearance with a criterion. <code>tool_passage_check</code> now compares it with a caller-stated required radial clearance (no default) and returns the margin and a verdict; <code>annular_clearance_mm</code> keeps its sign and documents it [S, T].</li>
<li><b>F12, open.</b> The module docstrings name an internal drawing and API SPEC 16F without a clause, and the 1.5 m default margin is called industry practice without a source. None of these values is traced to a public source here [S].</li>
<li><b>F13, fixed by #7553.</b> <code>oilfield_weight_buildup</code> returned NaN, inf or negative weights for NaN, infinite or negative lengths, densities, areas and counts; it now refuses them [S, T].</li>
<li><b>F14, fixed.</b> <code>ppg_from_lb_ft3</code>, <code>gradient_from_lb_ft3</code>, <code>gradient_from_ppg</code>, <code>top_tension</code>, <code>buoyancy_compensation</code>, <code>shut_in_surface_pressure</code> and <code>hydrostatic_head_pressure</code> had no input checks: <code>gradient_from_ppg(nan)</code> returned NaN, <code>top_tension(w, -1.25)</code> a negative tension, <code>hydrostatic_head_pressure(-100, G)</code> a negative head and <code>steel_weight_per_foot(1e308)</code> inf. Now: <code>{esc(lw['f14_gradient'])}</code>; <code>{esc(lw['f14_top_tension'])}</code>; <code>{esc(lw['f14_head'])}</code>; <code>{esc(lw['f14_overflow'])}</code> [S, T].</li>
<li><b>F15, fixed (revision G).</b> <code>drift_off_screen</code> decided escalate on t - t<sub>EDS</sub> &le; 0 but reported the margin t - t<sub>EDS</sub> - t<sub>now</sub>. With t<sub>now</sub> = 100 s the original constant-tension case reported a negative margin and status drift_off, although the result docstring defines escalate as a non-positive EDS window. The status now follows the margin [S, T].</li>
<li><b>F16, fixed (revision H).</b> <code>watch_circle_limit</code> scans offsets of 0 to 20 % of water depth. When every offset was allowable it returned the 20 % offset as the watch circle and named the check that governs there, although no limit was reached. It now returns no governing limit, and <code>drift_off_screen</code> records <code>watch_circle_basis</code> as <code>sweep_end</code>, a lower bound on the watch circle, instead of <code>limit</code>. <code>tests/drilling_riser/test_drift_off_sweep_end_7102.py</code> failed on the unfixed code (3 failed, 1 passed). The radius is still resolved to the 0.25 % grid below the boundary, which understates the watch circle by less than one grid step [S, T].</li>
<li><b>F17, fixed (revision I).</b> <code>structural_damping_ratio</code> indexed the table directly, so an unknown material or joint type raised <code>KeyError</code>. Now: <code>{esc(dm['f17_unknown_material'])}</code>; <code>{esc(dm['f17_unknown_joint'])}</code> [S, T].</li>
<li><b>F18, fixed (revision I).</b> The docstrings of <code>rayleigh_damping_coefficients</code> and <code>modal_damping_equivalent</code> gave &alpha; and &beta; as dimensionless. With M in kg and K in N/m, &alpha; is in 1/s and &beta; in s; the docstrings now say so. No number changes [S, T].</li>
<li><b>F19, open (revision I).</b> <code>DAMPING_RATIOS</code> and its docstring cite a DeepStar test report and a design note by document number. The review found neither document number in a public index (both documents assumed not public). A published account of a DeepStar full-scale damping test of bare and buoyant joints, assumed to be the test the document number cites, is <i>Drilling Riser Structural Damping Test</i> (2H Offshore, ISOPE 2012) [P]. The link is not established because the cited page does not identify the report by number. The review did not verify the six ratios in Table 10 against the paper. A design should use measured or cited damping for the riser [S].</li>
<li><b>F20, fixed (revision J).</b> <code>flexjoint_utilisation</code> checked only that the decision angle was finite, so <code>flexjoint_utilisation(-1.0, criteria)</code> returned max(-1 / 2, -1 / 4) = -0.25, a utilisation below zero that reads as GO. The envelope takes max(abs(...)) of the joint angles; the function now uses the magnitude too and returns {rk['f20_minus_one_deg']:.3f}. The 20 Dec input sweep had pinned -0.125 for -1 deg with 0.5 deg dynamic angle as a signed input; that pin is now 0.500 [S, T].</li>
<li><b>F21, fixed (revision J).</b> The <code>fj_max_limit_deg</code> override was not checked: 0 raised <code>ZeroDivisionError</code>, and -4, NaN or infinity left the second term negative, NaN or zero, so max() kept the first term with no note. Now: <code>{esc(rk['f21_zero_limit'])}</code>; <code>{esc(rk['f21_nan_limit'])}</code> [S, T].</li>
<li><b>F22, fixed (revision K).</b> <code>solve_conductor_moment</code> checked each input but not the derived values: k = 10<sup>300</sup> N/m&sup2; with EI = 10<sup>-10</sup> N&middot;m&sup2; made &beta; infinite and every moment NaN; k = 10<sup>-300</sup> with EI = 10<sup>300</sup> made &beta; zero and raised <code>ZeroDivisionError</code>; H = h<sub>stack</sub> = 10<sup>200</sup> made M<sub>0</sub> infinite. Now: <code>{esc(cd['f22_large_beta'])}</code>; <code>{esc(cd['f22_zero_beta'])}</code>; <code>{esc(cd['f22_moment_overflow'])}</code> [S, T].</li>
<li><b>F23, fixed (revision K).</b> The module docstring said that omitting the stand-off moment understates the moment about 10 times. The factor is the analytic peak over 0.322 H / &beta; and grows with &beta; h<sub>stack</sub>; it is {cd['peak_ratio']:.3f} for &beta; h<sub>stack</sub> = 0.5. The docstring now says so; no number changes [S, T].</li>
<li><b>F24, fixed (revision L, by #7712).</b> The shared input check called <code>float()</code> directly, so an integer too large for a float raised <code>OverflowError</code>, and finite inputs whose result left the float range gave inf. Now: <code>{esc(cc['f24_huge_integer'])}</code> [S, T].</li>
<li><b>F25, fixed (revision L).</b> <code>submerged_string_weight_to_depth</code> accepted any int or float section length that was infinite or non-negative, so <code>True</code> counted as a 1 m section (fixed by #7712) and -inf was accepted (fixed here). Now: <code>{esc(cc['f25_boolean_length'])}</code>; <code>{esc(cc['f25_minus_inf_length'])}</code> [S, T].</li>
<li><b>F26, fixed (revision L).</b> <code>cumulative_shaft_resistance</code> and <code>shaft_torsional_resistance</code> did not check the sign of the widths and diameters, so -2 m widths gave -100 and -1 m diameters gave -50. Now: <code>{esc(cc['f26_negative_width'])}</code>; <code>{esc(cc['f26_negative_diameter'])}</code> [S, T].</li>
<li><b>F27, open (revision L).</b> <code>jetted_conductor_capacity</code> accepts any t &gt; 0. Below 0.01 day the factor 2 + log<sub>10</sub> t is negative, so the capacity falls below the weight on bit: {cc['f27_below_0_01_day_kn']:.3f} kN at 0.001 day for the synthetic case. The lower time bound of the SPE 77357 correlation is not established here; the paper has not been re-read [S].</li>
<li><b>F28, fixed (revision M).</b> <code>operability_fraction</code> checked the H<sub>s</sub> limit but not the scatter entries: [1, NaN, 3] gave 0.333 (NaN counted as non-operable), [1, -2, 3] gave 0.667 and [1, True] gave 1.0. Now: <code>{esc(om['f28_nan_entry'])}</code>; <code>{esc(om['f28_negative_entry'])}</code>; <code>{esc(om['f28_boolean_entry'])}</code> [S, T].</li>
<li><b>F29, fixed (revision M).</b> <code>significant_wave_height_limit</code> (RAO 10<sup>-320</sup>, allowable 10<sup>10</sup> m) and <code>watch_circle_radius_m</code> (10<sup>308</sup> %, 10<sup>308</sup> m) returned inf. Now: <code>{esc(om['f29_hs_limit_overflow'])}</code>; <code>{esc(om['f29_watch_circle_overflow'])}</code> [S, T].</li>
<li><b>F30, fixed (revision N).</b> An empty scatter gave an operability fraction of 0.000, which read as never operable although no sea state was evaluated. It now raises <code>{esc(om['f30_empty_scatter'])}</code>; the two tests that pinned 0.0 assert the refusal [S, T].</li>
<li><b>F32, fixed (revision O).</b> <code>screen_operability</code> read <code>True</code> as a 1 % offset and the string "2" as 2 %, and <code>screen_operability_direct</code> read a water depth of <code>True</code> as 1 m and returned OPERABLE. Now: <code>{esc(sg['f32_boolean_offset'])}</code>; <code>{esc(sg['f32_string_current'])}</code>; <code>{esc(sg['f32_boolean_depth'])}</code> [S, T].</li>
<li><b>F33, fixed (revision O).</b> The direct run screened a current of -0.5 m/s as +0.5 m/s, while the atlas screen escalates it as out of range. Now: <code>{esc(sg['f33_negative_current'])}</code>. A negative atlas offset still gives {sg['negative_offset_light']} [S, T].</li>
<li><b>F34, fixed (revision O).</b> The direct run raised <code>ZeroDivisionError</code> for a riser length of 0 m and <code>OverflowError</code> for a 10<sup>300</sup> % offset. Now: <code>{esc(sg['f34_zero_length'])}</code>; <code>{esc(sg['f34_offset_overflow'])}</code> [S, T].</li>
<li><b>F37, fixed (revision P).</b> The <code>integrity</code> checks read a boolean as 1: <code>riser_effective_tension(1, True, 1)</code> returned 0.0, and text raised <code>TypeError</code>. #8296 routes them through <code>common.validate.finite</code>. Now: <code>{esc(ig['f37_boolean_w_sub'])}</code> [S, T].</li>
<li><b>F38, fixed (revision P).</b> <code>w_sub z</code>, <code>w_sub L + bop_weight</code> and <code>T_eff &delta;</code> could overflow to an infinite tension or moment; #8296 checks each result. Now: <code>{esc(ig['f38_moment_overflow'])}</code> [S, T].</li>
<li><b>F39, fixed (revision P).</b> <code>riser_collapse_pressure</code> returned inf for E = 10<sup>308</sup> Pa. Now: <code>{esc(ig['f39_collapse_overflow'])}</code> [S, T].</li>
<li><b>F40, fixed (revision P).</b> <code>tensile_utilization</code> and <code>combined_loading_utilization</code> raised <code>OverflowError</code> when the exact ratio left the float range. Now: <code>{esc(ig['f40_tensile_overflow'])}</code>; <code>{esc(ig['f40_combined_overflow'])}</code> [S, T].</li>
<li><b>F41, fixed (revision P).</b> <code>annual_fatigue_damage</code> read N<sub>f</sub> = <code>True</code> as 1 cycle (damage 100,000 per year from 10<sup>5</sup> cycles), raised <code>TypeError</code> for text and <code>KeyError</code> for a missing key, and returned inf for 10<sup>300</sup> cycles over 10<sup>-300</sup>. Now: <code>{esc(ig['f41_boolean_n_f'])}</code>; <code>{esc(ig['f41_text_n_f'])}</code>; <code>{esc(ig['f41_missing_key'])}</code>; <code>{esc(ig['f41_damage_overflow'])}</code> [S, T].</li>
<li><b>F35, fixed (revision Q).</b> <code>minimum_tension</code> read a fractional or boolean tensioner count and a NaN, negative or boolean density or factor as numbers and returned a tension; #8275 checks each input. Now: <code>{esc(oe['f35_fractional_failed'])}</code>; <code>{esc(oe['f35_nan_mud'])}</code> [S, T].</li>
<li><b>F36, fixed (revision Q).</b> <code>shedding_frequency_hz</code> returned NaN for a NaN speed or diameter, inf for an infinite speed and a silent 0.0 Hz for an infinite diameter; it read a <code>True</code> speed or diameter as 1.0 and a <code>False</code> speed as 0.0 (0.0 Hz), while a <code>False</code> diameter was refused and a <code>True</code> Strouhal number raised <code>TypeError</code>; #8275 checks each input and the result. Now: <code>{esc(oe['f36_nan_speed'])}</code>; <code>{esc(oe['f36_boolean_diameter'])}</code> [S, T].</li>
<li><b>F42, fixed (revision Q).</b> <code>RiserString</code> checked only that each length was not at or below zero, so NaN, infinite, boolean and negative inputs were accepted, with three kinds of outcome in <code>minimum_tension</code>. A NaN length, water depth, height or seawater density gave a NaN tension, and an infinite length an infinite one. A <code>True</code> length was read as 1 m: lengths <code>(True, 1500.0)</code> made a 1,501 m string and gave a finite slip-ring tension of 4,197.682 kN, against 1,721.464 kN for the 1,000 m string; a <code>False</code> length was refused as zero. A negative water depth, drill-floor height or seawater density gave a finite wrong tension; a -2,000 m drill-floor height gave -4,465.803 kN. A NaN or negative flex-joint stiffness was accepted and left the tension at 1,721.464 kN, since the stiffnesses do not enter the budget. Now: <code>{esc(oe['f42_nan_length'])}</code>; <code>{esc(oe['f42_boolean_length'])}</code>; <code>{esc(oe['f42_nan_depth'])}</code>; <code>{esc(oe['f42_negative_drill_floor'])}</code> [S, T].</li>
<li><b>F43, fixed (revision Q).</b> <code>minimum_tension</code> returned an infinite budget for a mud density of 10<sup>308</sup> kg/m&sup3;. Now: <code>{esc(oe['f43_budget_overflow'])}</code> [S, T].</li>
<li><b>F44, fixed (revision R).</b> <code>JointType</code> checked no input. A 0.5 m joint with a 0.3 m wall had an inner diameter of -0.100 m and a positive bore area of 0.007854 m&sup2;, which the tension budget and the beam model used. Now: <code>{esc(oe['f44_thick_wall'])}</code>; <code>{esc(oe['f44_nan_diameter'])}</code>; <code>{esc(oe['f44_boolean_mass'])}</code> [S, T].</li>
<li><b>F45, fixed (revision R).</b> <code>CurrentProfileShape</code> checked that depths increase with <code>b &lt;= a</code>, which a NaN passes, and did not check the ratios or the types; a NaN depth gave a ratio of nan at 10 m, and ratios 1.0 and False were used as 1.0 and 0.0, giving 0.0 at 10 m. Now: <code>{esc(oe['f45_nan_depth'])}</code>; <code>{esc(oe['f45_nan_ratio'])}</code> [S, T].</li>
<li><b>F31, open (revision M).</b> H<sub>s,limit</sub> = allowable / RAO compares RAO &times; H<sub>s</sub> with the allowable, so the allowable is a significant motion height (double amplitude) when the RAO is amplitude per amplitude; the docstring calls it an amplitude. The review did not find the cited design note in a public index (assumed not public). The intended basis in 2H-TNE-0050-03 Sec. 5.2 is not established [S].</li>
<li>Operations-envelope limits as the module states: quasi-static, wave dynamics entered only as allowances, no vortex-induced vibration, fatigue, recoil or layered soil; the tension budget is the wire-rope form of Eq. (3.1), and direct-acting cylinders need Eq. (3.3) and rig data; the mud term uses the bore of the bottom joint for the whole column. A screening model; it does not qualify a rig or a well [S].</li>
<li>Integrity limits as the module states: the collapse pressure is elastic only, for a thin, perfect pipe, and ignores yield and ovality, so it overstates the capacity of a thick pipe; the suspended top tension is a static sum, not the API RP 16Q minimum; the combined utilisation is a linear sum without hoop stress; the fatigue damage applies no design fatigue factor and takes N<sub>f</sub> from the caller's S-N curve [S].</li>
<li>Operability limits as the module states: one RAO value at the critical period, not a spectral response; every scatter entry counts once, with no occurrence probability; the watch circle is a percentage of water depth supplied by the caller [S].</li>
<li>Conductor capacity limits as the module states: clay only; set-up coefficient 0.055 derived for Gulf of Mexico clays; the correlation is stated to about 10 days; the cement bond stress and the Matlock J are caller inputs. No conductor capacity is compared with a field record or a second method [S].</li>
<li>Conductor limits as the module states: static; one Winkler modulus, not a layered p-y curve; no conductor axial load, so no beam-column term; the flex joint passes no moment. <code>max_moment_nm</code> is the largest grid value, not the analytic peak, and reads {cd['grid_shortfall_pct']:.3f} % low for the synthetic case [S, H].</li>
<li>Response-correction limits as the module states: the fit corrects the static flex-joint angle magnitude only; the scale, bias and pair-count gates and the 30 deg clip are uncited engineering bounds; the corrected value is an empirical estimate, not a cited value; the von Mises channel is uncorrected [S].</li>
<li>Drift-off limits as the module states: quasi-static, constant acceleration from a scalar force, no hull damping, riser restoring force or thruster ramp-down, with time conditional on the watch circle. A conservative assessment requires bottom tension. Assuming constant tension at 5 MN would increase this circle from 30 to 45 m and overstate the time available. The vessel particulars, mass band and EDS duration are generic config values, not a vessel; the force coefficients are fixed in the reused model and not cited there [S].</li>
<li>Landing-string and tally limits as the modules state: static, hydrostatic, vertical string; the stretch is the axial-force part only, without pressure-driven Poisson strain; slip crush, dynamic heave loads and BOP shear are not established; the tally is a screening sum on one seawater basis of 64.0 lb/ft&sup3;, and the tension factor is a caller input, not a code value [S].</li>
<li>Joint limits as the module states: dry and submerged masses on one load basis; the buoyancy diameter is an equivalent from apparent weights, not a geometric buoyancy module; no hydrostatic pressure correction, continuity or dynamic equilibrium; no p-y relation is evaluated, only the normalization of a supplied point [S].</li>
<li>Section limits as the module states: a plain hollow circle; no corrosion allowance, coating, buoyancy, auxiliary lines or joint ends are included [S].</li>
<li>Heave limits as the module states: linear uncoupled heave, constant waterplane, identical parallel riser springs, scalar RAOs; stroke budgets and riser travel are arithmetic envelopes that assume coincident peaks, not a time history [S].</li>
<li>NOT_EVALUATED: dynamic tension, stroke and recoil; heave phase, damping and coupled hull-riser dynamics; wave run-up and wave-structure interaction at the deck; riser angles and stresses; the fleet-angle factor of a real wireline rig; every module outside <code>stackup</code>, <code>assembly</code>, <code>heave_response</code>, <code>motion_clearance</code>, <code>section</code>, <code>riser_properties</code>, <code>tool_passage</code>, <code>landing_string</code>, <code>oilfield_weight_buildup</code>, <code>drift_off</code>, <code>damping</code>, <code>response_correction</code>, <code>conductor_response</code>, <code>conductor_capacity</code>, <code>operability</code>, <code>operability_screening</code>, <code>integrity</code> and <code>operations_envelope</code> (whose <code>RiserModel</code> responses, offset windows and natural periods are not worked here); the response correction against measured flex-joint data; the conductor moment against a p-y or finite-element model.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F12 needs a public source for the margin or its removal as a default. F19 needs a source for each ratio in Table 10. <i>Drilling Riser Structural Damping Test</i> (ISOPE 2012) [P] describes a DeepStar test assumed to be the test the document number cites. Once that link is confirmed, the review should compare the rows the paper covers, particularly the buoyant joints. Ratios without a source should become caller inputs. F27 should be settled by re-reading the time range of SPE 77357 and refusing times below it, or by a documented lower bound. F31 needs a public statement of the allowable-motion basis (single or double amplitude) or a caller input naming it. F5 should be settled by renaming the flat screen or documenting it beside the 16Q chain in the public API. The other modules of the package should each receive a report revision, starting with <code>operability_atlas</code>. The beam model of <code>RiserModel</code> should receive its own revision with a hand or closed-form case. A riser collapse check should add yield and ovality collapse to the elastic value of revision P before it is compared with a design pressure. A stroke or clearance design should use vessel RAOs, a metocean basis and tensioner data for the rig. A tension design should use rig tensioner data and a held edition of API RP 16Q, not these synthetic values.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and docstrings, including NIST SP 811 (2008) Appendix B.8, footnote 22 and Sec. 4.3 Table 5 as <code>riser_properties</code> cites them; digests below.</li>
<li>[T] The test files named in section 6.</li>
<li>[P] 2H Offshore, <i>Drilling Riser Structural Damping Test</i>, ISOPE conference, June 2012: a published account of a DeepStar full-scale damping test of bare and buoyant drilling riser joints, assumed to be the test the document number cites (the page gives no document number). <a href="https://2hoffshore.com/knowledge/drilling-riser-structural-damping-test">https://2hoffshore.com/knowledge/drilling-riser-structural-damping-test</a>. Cited for F19 only. This report takes no values from the paper.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Drilling riser module report: tension chain, heave and riser travel

The [module report](index.html) reviews `stackup`, `assembly`,
`heave_response`, `motion_clearance`, `section`, `riser_properties`, `tool_passage`,
`landing_string`, `oilfield_weight_buildup`, `drift_off`, `damping`, `response_correction`, `conductor_response`, `conductor_capacity`, `operability`, `operability_screening`, `integrity` and `operations_envelope` in `{PACKAGE}`. It works the minimum
slip-ring tension, the minimum top tension with one tensioner lost and the rig
capacity check by hand and sweeps the mud weight (revision A). It works the
heave period with risers, the stroke budget, riser travel at the tensioner and
the deck clearance against downward heave by hand (revision B), and the
tubular section properties of `section` (revision C), and the joint
properties, buoyancy diameter and tension balance of `riser_properties`
(revision D), and the clearance, minimum bore and connector spacing of
`tool_passage` (revision E), and the landing-string tension ledger, bore stress
and oilfield weight tally of `landing_string` and `oilfield_weight_buildup`
(revision F), and the drift-off screen of `drift_off` (revision G), with the F16 fix of revision H, and the Rayleigh damping of `damping` (revision I), and the flex-joint response correction of `response_correction` (revision J), and the wellhead conductor moment of `conductor_response` (revision K), and the
jetted conductor capacity of `conductor_capacity` (revision L), and the Hs limit,
operability fraction and watch circle of `operability` (revision M), and the
atlas and direct verdicts of `operability_screening` (revision O), and the
tension, collapse, utilisation and fatigue screens of `integrity` (revision P), and the
tension budget and shedding frequency of `operations_envelope` (revision Q). It records thirty-four fixed defects (a negative failure count read
PASS; a fractional failure count was truncated; a huge integer heave raised
OverflowError; a float overflow in the section properties raised OverflowError
or gave inf; a float overflow in the joint properties gave inf; a float overflow in the
tool-passage sums gave inf; the oilfield tally returned NaN, inf or negative
values without input checks, F13 and F14; a negative drift-off lead-time margin read
drift_off, F15; a sweep end reported as a limit, F16; an unknown damping key raised KeyError, F17;
Rayleigh coefficient units, F18; a negative decision angle gave a negative utilisation, F20;
an unchecked maximum-limit override, F21; conductor moments that overflowed to NaN or inf, F22;
an overstated stand-off moment factor in a docstring, F23; a huge integer raised
OverflowError, F24; a boolean or -inf section length, F25; negative widths and
diameters, F26; unchecked scatter entries, F28; an Hs limit or watch circle
that overflowed to inf, F29; an empty scatter read 0.0, F30, revision N; boolean and string inputs read as
numbers, F32; a negative current screened as positive, F33; overflow and a zero
length raised the wrong error, F34; booleans read as 1 in the integrity
screens, F37; tensions and moments that overflowed to inf, F38; an infinite
collapse pressure, F39; a utilisation overflow raised OverflowError, F40; a
boolean, text or missing cycles to failure and an infinite damage, F41;
unchecked tensioner counts, densities and factors, F35; unchecked shedding
inputs, F36; a riser string with a NaN, infinite or boolean length or a NaN or
negative depth or height, F42; an infinite tension budget, F43; unchecked joint
properties, F44; a NaN current-profile depth or ratio, F45; a depth share above
1, F3, and a fractional joint count, F4, revision U; no clearance criterion in
tool_passage, F11, revision V) and six open findings. The other drilling_riser modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_drilling_riser_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_drilling_riser_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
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
