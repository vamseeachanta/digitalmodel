# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the code_sensitivity module report: core, towline, splash allowance, tubular column, lift point, berthing energy, Morison, bracelet anode plate buckling and free-span VIV worked examples (#7108)."""

import argparse
import ast
from copy import deepcopy
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/code_sensitivity"
OUT = "docs/reports/modules/code_sensitivity"
MODULES = ("__init__.py", "core.py", "towline.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the core of code_sensitivity: code review, the "
        "comparison rules of run_module, and a towline worked example by hand (three "
        "class rules at a 60 t bollard pull, a 150 t line, one verdict that changes) "
        "with a bollard-pull sweep. The wind_basis entry had no input check, and the "
        "wind functions check only positive and finite, so True was read as 1 m/s, "
        "1 s or 1 kg/m3 and gave a force with no error; text and None raised "
        "TypeError. The five wind inputs now pass the shared finite-number check and "
        "a non-number raises ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Validate wind and pipe inputs before calculation. Refuse unresolved wind speeds "
        "and invalid wind forces. Apply the step tolerance to unexplained differences, "
        "retain disagreement when the chosen verdict is missing and show the sweep minimum."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": (
        "Review the splash_allowance adapter and work it by hand: a 25-year thin-coated "
        "structure with an 8 mm allowance under NORSOK M-001 and the two DNV-OS-J101 "
        "rate bounds (8.0, 7.5 and 12.5 mm; the upper bound fails), with a design-life "
        "sweep and the thick-coating refusals at 15 and 17.5 years. Its input checks "
        "refuse boolean, NaN and infinite inputs; no code change. Finding F6 is open: a "
        "thick coating above 17.5 years gets (life - 10) x 0.4 mm with no minimum, "
        "because the thick-coating minimum is not held."
    ),
}, {
    "revision": "D", "date": "2026-12-27",
    "change": (
        "Review the tubular_column adapter and work it by hand: a 610 x 20.000 mm tube, "
        "20 m effective length, S355, 4500 kN unfactored, under API RP 2A-WSD 3.2.2 "
        "(Eq. 3.2.2-1, utilisation 1.077, fail) and EN 1993-1-1 6.3.1.2 (curve a, load "
        "factor 1.35, utilisation 0.929, pass), with an effective-length sweep and the "
        "class 4 refusal of an 8.000 mm wall. Its input checks refuse boolean, NaN and "
        "infinite inputs, an unknown buckling curve and a wall of half the diameter or "
        "more; no code change."
    ),
}, {
    "revision": "E", "date": "2026-12-27",
    "change": (
        "Review the lift_point adapter and work it by hand: a 40 t offshore lift on one "
        "lift point, 4000 mm2 net section, S355, DNV 2.7-3 R60 chosen. With the factors "
        "held in lifting_lug.code_checks, DNVGL-ST-N001 gives a utilisation of 0.749 "
        "(pass), DNV 2.7-3 1.044 (fail) and API RP 2A-WSD 0.921 (pass), with a gross-mass "
        "sweep. Its input checks refuse an unknown location or operational class and a "
        "non-positive mass, net area or yield; no code change."
    ),
}, {
    "revision": "F", "date": "2026-12-27",
    "change": (
        "Review the berthing adapter and work it by hand: a 50,000 t (40,000 DWT) bulk "
        "carrier at an open berth, keel clearance 0.3 of the draught, first contact at "
        "the quarter point, PIANC WG33 (2002) chosen, a 700 kNm fender. PIANC 2002 needs "
        "534.704 kNm (pass), WG211 971.246 (fail), BS 6349-4 466.084 (pass), EAU 2012 "
        "1022.426 (fail), ROM 2.0-11 691.797 (pass) and UFC 4-152-01 569.017 kNm (pass), "
        "with a water-depth sweep. Finding F7 fixed: a ship outside one method's table "
        "(EAU velocities from 5,000 DWT) made the whole comparison raise; that method is "
        "now listed as not available with its reason, and the case errors common to "
        "every method (no keel clearance, a contact off the ship) are refused first."
    ),
}, {
    "revision": "G", "date": "2026-12-27",
    "change": (
        "Review the morison adapter and work it by hand: a 1.5 m vertical cylinder in 40 m, "
        "Airy wave 5 m and 9 s, 0.6 m/s uniform current, rough surface, extratropical storm, "
        "DNV-RP-C205 chosen. DNV-RP-C205 gives a maximum base shear of 118,253.8 N (KC 10.822, "
        "Cd 1.415, Cm 1.656), API RP 2A-WSD and ISO 19902 73,062.5 N (Cd 1.05, Cm 1.2, F_k 0.95, "
        "blockage 0.80), a spread of 1.6185 with the inertia coefficient the main cause. Its "
        "input checks refuse a kinematics factor outside the API range and a surface label "
        "that contradicts k/D; no code change."
    ),
}, {
    "revision": "H", "date": "2026-12-27",
    "change": (
        "Review the bracelet_anode adapter and work it by hand: a 323.9 mm coated pipeline, "
        "10 km, three-layer FBE/PP linepipe, 4 % field joints, non-buried, fluid 60 degC, "
        "25 years, 100 kg aluminium bracelets, 180 kg provided, DNV-RP-F103 (2010) chosen. "
        "The 2010 edition needs 156.271 kg (pass) and the 2019 edition 195.338 kg (fail); "
        "the spread of 1.25 is the mean current density alone (0.060 against 0.075 A/m2). "
        "A fluid-temperature sweep shows the editions agree at 25 degC and below; no code change."
    ),
}, {
    "revision": "I", "date": "2026-12-28",
    "change": (
        "Review the plate_buckling adapter and work it by hand: an 800 x 15.000 mm simply supported "
        "plate, f_y 355 MPa, 200 MPa longitudinal compression, gamma_M 1.15, DNV-RP-C201 chosen. "
        "C201 Sec. 6.2 (assumed, edition unspecified) gives utilisation 0.922 (pass). The "
        "Classification Note 30.1 method recorded in the legacy workbook gives 1.057 (fail). "
        "The reduction formulas account for most of the spread of 1.146. The different slenderness "
        "coefficients make a smaller contribution. "
        "A b/t sweep shows the verdicts agree at 40 and 80; no code change."
    ),
}, {
    "revision": "J", "date": "2026-12-28",
    "change": (
        "Review the viv adapter and work it by hand on a pinned-pinned 323.9 x 15.9 mm span of "
        "25 m in 0.6 m/s current, gap 0.5 m, damping 0.01, DNV-RP-F105 chosen: EI 37.865 MN m2, "
        "m_e 218.632 kg/m, f_n 1.045968 Hz, V_R 1.771014 and K_S 0.255492. In line both rows fail "
        "(F105 onset 1.0 / 1.1, utilisation 1.948; C205 onset 1.0, 1.771); cross flow both pass "
        "(0.708 and 0.590). The spreads are the onset safety factors alone, 1.1 and 1.2. F8 fixed. "
        "Above K_S 1.8 the C205 pure in-line onset is unavailable."
    ),
}, {
    "revision": "K", "date": "2026-12-28",
    "change": (
        "Review the corroded_pipe adapter and work it by hand on a 508 x 12.7 mm pipe with one "
        "defect 5.08 mm deep (d/t 0.4) and 254 mm long (z = 10), SMYS 358.5 MPa, SMTS 455 MPa, "
        "design factor 0.72, modified B31G chosen: original B31G 11.427 MPa (failure 15.870, M 3), "
        "modified 11.661 MPa (failure 16.197, M 2.634), DNV-RP-F101 Part B 11.305 MPa (capacity "
        "17.446, Q 2.025, F1 0.9); spread 1.0315. At MAOP 11.4 MPa only the DNV row fails. At d/t "
        "0.82 and MAOP 5 MPa both B31G verdicts are withheld (limit 0.80). No defect found; no code change."
    ),
}, {
    "revision": "L", "date": "2026-12-28",
    "change": (
        "Correct the hot-finished S460 curve selection at 440 MPa and document the optional "
        "product grade. The S355 example in section 5.3 still uses curve a."
    ),
}, {
    "revision": "M", "date": "2026-12-29",
    "change": (
        "Review the mooring_line_fatigue adapter and work it by hand on one 76 mm stud-link chain, "
        "100 kN tension range, 1e6 cycles a year for 20 years, d_F 0.5, API RP 2SK chosen: API "
        "utilisation 0.608 (ORQ breaking strength 4621.447 kN, R 0.021638, N 9.870e7, damage 0.2026, "
        "factor 3, pass); DNV-OS-E301 (2008/2009) 1.116 (two-bar area 9072.920 mm2, 11.022 MPa, "
        "N 8.962e7, damage 0.2232, gamma_F 5, fail); spread 1.8355, the verdict changes. The 2018 "
        "row needs a caller-supplied factor. At d_F 0.9 gamma_F is 6.5. A connecting link has no "
        "DNV curve (F202). No defect found; no code change."
    ),
}, {
    "revision": "N", "date": "2026-12-29",
    "change": (
        "Cap chi at 1.0 in Table 2, identify the shell check for the class 4 tube in section 5.3 "
        "and correct the EN 1993-1-1 equation references. The calculated utilisations are unchanged."
    ),
}, {
    "revision": "O", "date": "2026-12-29",
    "change": (
        "Separate API tension ratios from E301 stresses when comparing fatigue results. "
        "Record Morison shears and their ratios to 13 significant digits for reproducible reports."
    ),
}, {
    "revision": "P", "date": "2026-12-29",
    "change": (
        "Mark the 3 t minimum for the offshore dynamic factor and the constant "
        "R60 design factor from 50 t as assumed. The lift calculations are unchanged."
    ),
}, {
    "revision": "Q", "date": "2026-12-31",
    "change": "Correct the B31G depth screen in section 8. The pressure results are unchanged.",
}, {
    "revision": "R", "date": "2027-01-01",
    "change": (
        "Amend revision I and section 5.8 to mark the C201 clause as assumed and separate "
        "the effects of the reduction formulas and the slenderness coefficients. Correct the "
        "rounding of the elastic stress factor. Show both frequencies used to find "
        "the corrected frequency drop in section 5.9 in Hz. Both comparisons now check "
        "their inputs before rendering. The calculated results and verdicts are unchanged."
    ),
}]
SPLASH_MODULE = "splash_allowance.py"
TUBULAR_MODULE = "tubular_column.py"
LIFT_MODULE = "lift_point.py"
BERTH_MODULE = "berthing.py"
MORISON_MODULE = "morison.py"
BRACELET_MODULE = "bracelet_anode.py"
PLATE_MODULE = "plate_buckling.py"
VIV_MODULE = "viv.py"
CORRODED_MODULE = "corroded_pipe.py"
MOORING_MODULE = "mooring_line_fatigue.py"
SOURCES = [f"{PACKAGE}/{name}" for name in (*MODULES, SPLASH_MODULE, TUBULAR_MODULE, LIFT_MODULE, BERTH_MODULE, MORISON_MODULE, BRACELET_MODULE, PLATE_MODULE, VIV_MODULE, CORRODED_MODULE, MOORING_MODULE, "registry.py", "runners.py")] + [
    "src/digitalmodel/mooring_fatigue/curves.py",
    "tests/reporting/test_code_sensitivity_mooring_fatigue_report_7108.py",
    "src/digitalmodel/asset_integrity/corroded_pipe.py",
    "src/digitalmodel/asset_integrity/dnv_rp_f101.py",
    "tests/reporting/test_code_sensitivity_corroded_pipe_report_7108.py",
    "src/digitalmodel/subsea/pipeline/free_span/span_natural_frequency.py",
    "src/digitalmodel/subsea/pipeline/free_span/span_onset_screening.py",
    "src/digitalmodel/viv_lock_in_bands.py",
    "tests/reporting/test_code_sensitivity_viv_report_7108.py",
    "src/digitalmodel/infrastructure/calculations/plate_buckling.py",
    "src/digitalmodel/cathodic_protection/dnv_rp_f103.py",
    "src/digitalmodel/cathodic_protection/f103_tables.py",
    "tests/code_sensitivity/test_bracelet_anode_codes.py",
    "tests/code_sensitivity/test_morison_codes.py",
    "tests/reporting/test_code_sensitivity_morison_report_7108.py",
    "src/digitalmodel/hydrodynamics/fender_design.py",
    "src/digitalmodel/hydrodynamics/berthing_energy.py",
    "tests/code_sensitivity/test_berthing_energy_codes.py",
    "src/digitalmodel/lifting_lug/code_checks.py",
    "tests/code_sensitivity/test_lift_point_codes.py",
    "src/digitalmodel/structural/jacket_topside/member_checks.py",
    "src/digitalmodel/structural/structural_analysis/buckling.py",
    "tests/code_sensitivity/test_tubular_column_codes.py",
    "src/digitalmodel/corrosion_allowance/allowance.py",
    "src/digitalmodel/corrosion_allowance/data/corrosion_basis_register.yml",
    "tests/code_sensitivity/test_splash_allowance_codes.py",
    "src/digitalmodel/tug/towline.py",
    "src/digitalmodel/tug/constants.py",
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/common/validate.py",
    "src/digitalmodel/wind/mooring.py",
    "tests/code_sensitivity/test_pipe_wall_codes.py",
    "tests/wind/test_wind_mooring.py",
    "scripts/reports/build_code_sensitivity_module_report.py",
    "tests/reporting/test_code_sensitivity_module_report.py",
    "tests/code_sensitivity/test_code_sensitivity.py",
    "tests/code_sensitivity/test_towline_codes.py",
    "tests/code_sensitivity/test_wind_basis.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "code_sensitivity": ("Module name; inputs mapping; chosen code.", "Per code: value, verdict, ratio to the chosen code, differing steps, main cause; lowest, highest, spread, most onerous code, verdict change."),
    "LOAD_FACTOR": ("-", "Step kind: load or safety factor."),
    "RESISTANCE": ("-", "Step kind: resistance formula."),
    "MATERIAL_FACTOR": ("-", "Step kind: material factor."),
    "DEFAULT_VALUE": ("-", "Step kind: default value."),
    "RESULT": ("-", "Step kind: intermediate result (never a main cause)."),
    "STEP_KINDS": ("-", "The five step kinds."),
    "NotAvailable": ("Reason text.", "Raised by a runner: the code cannot run this case."),
    "Step": ("Value; kind; unit.", "One named intermediate value; an unknown kind raises."),
    "CodeRun": ("Value; verdict or None; steps; basis; notes.", "What one code function returned."),
    "CodeEntry": ("Code label; function path; runner; safety format; not_comparable rule.", "One code of a module."),
    "OtherCode": ("Code label; reason.", "A code the module cannot run, listed with the reason."),
    "ModuleEntry": ("Module, title, quantity, unit, direction, inputs and units, codes, note, input check.", "One registered comparison."),
    "REQUIRED": ("-", "Marker of an input without a default."),
    "resolve_inputs": ("ModuleEntry; inputs mapping.", "Inputs with defaults; unknown or missing names raise; the module check runs."),
    "run_module": ("ModuleEntry; inputs; chosen code.", "The comparison; fewer than two codes, an unknown code or a chosen code that cannot answer raises."),
    "DNV_2020": ("-", "Label DNVGL-RU-SHIP Pt.5 Ch.10 (2020)."),
    "DNV_2010": ("-", "Label DNV Rules for Ships Pt.5 Ch.7 (2010)."),
    "ABS": ("-", "Label ABS Steel Vessels Under 90 m (2014)."),
    "INPUTS": ("-", "Towline inputs: bollard_pull_t (required), dynamic_factor 1.0, selected_mbl_t None."),
    "UNITS": ("-", "Towline input units."),
    "check_inputs": ("Towline inputs.", "Refuses a non-positive pull, a dynamic factor below 1 and a non-positive line."),
    "run": ("Code label.", "Runner that calls tug.towline.towline_load for that rule."),
    "TOWLINE_MBL": ("-", "The towline_mbl ModuleEntry."),
}
SPLASH_INVENTORY = {
    "NORSOK": ("-", "Label NORSOK M-001 Rev. 4 (2004)."),
    "J101_LOW": ("-", "Label DNV-OS-J101 (2007), lower bound 0.3 mm/yr."),
    "J101_HIGH": ("-", "Label DNV-OS-J101 (2007), upper bound 0.5 mm/yr."),
    "INPUTS": ("-", "Splash inputs: design_life_yr (required), coating 'thin', coating_credit_yr 0.0, provided_allowance_mm None."),
    "UNITS": ("-", "Splash input units."),
    "check_inputs": ("Splash inputs.", "Refuses a coating other than thin or thick, a non-positive life, a credit outside 0 to the life and a non-positive provided allowance."),
    "run": ("Code label.", "Runner that calls corrosion_allowance.allowance.evaluate for that rule; a missing value raises NotAvailable."),
    "SPLASH_CORROSION_ALLOWANCE": ("-", "The splash_corrosion_allowance ModuleEntry."),
}
TUBULAR_INVENTORY = {
    "MPA_PER_KSI": ("-", "6.894757293168361 MPa per ksi (the API runner works in kips and inches)."),
    "API": ("-", "Label API RP 2A-WSD (21st edition)."),
    "EC3": ("-", "Label EN 1993-1-1 (2005)."),
    "INPUTS": ("-", "Supply outside_diameter_mm, wall_thickness_mm, effective_length_m, yield_strength_mpa and axial_force_kn. Defaults are youngs_modulus_mpa 210000, ec3_load_factor 1.35, manufacturing_route 'hot_finished', steel_grade 'auto', ec3_buckling_curve 'auto' and ec3_gamma_m1 1.0."),
    "UNITS": ("-", "Tube input units."),
    "check_inputs": ("Tube inputs.", "Requires positive finite real scalars and a wall below half the diameter. The route is hot_finished or cold_formed. Grade is auto, S460NH or S460NLH. An explicit curve must match Table 6.2 for the route and grade."),
    "api_2a_wsd": ("Tube inputs (mm, m, MPa, kN).", "Unity check fa / Fa of jacket_topside.member_checks.axial_compression_uc, with Fa split into column strength and safety factor."),
    "en_1993_1_1": ("Tube inputs (mm, m, MPa, kN).", "Utilisation of ColumnBucklingAnalyzer.check_column_buckling; a class 4 tube (d/t above 90 eps^2) raises NotAvailable."),
    "TUBULAR_COLUMN": ("-", "The tubular_column_compression ModuleEntry."),
}
LIFT_INVENTORY = {
    "N001": ("-", "Label DNVGL-ST-N001 (2016-06)."),
    "D273": ("-", "Label DNV 2.7-3 (2011-05)."),
    "API": ("-", "Label API RP 2A-WSD (21st edition)."),
    "INPUTS": ("-", "Lift inputs: gross_mass_t, net_area_mm2 and yield_strength_mpa (required); location 'offshore', operational_class 'R60'."),
    "UNITS": ("-", "Lift input units."),
    "check_inputs": ("Lift inputs.", "Refuses a location other than onshore, inshore or offshore, an operational class other than R60, R45 or R30 and a non-positive mass, net area or yield."),
    "run": ("Code label.", "Runner: static load (t x 9.81 kN) times the code's total factor from lifting_lug.code_checks, over the net area, against the code's stress limit times yield."),
    "LIFT_POINT_TENSION": ("-", "The lift_point_tension ModuleEntry."),
}
BERTH_INVENTORY = {
    "PIANC2002": ("-", "Label PIANC WG33 (2002)."),
    "WG211": ("-", "Label PIANC WG211 (2024)."),
    "BS6349": ("-", "Label BS 6349-4:2014."),
    "EAU": ("-", "Label EAU 2012."),
    "ROM": ("-", "Label ROM 2.0-11 (2012)."),
    "UFC": ("-", "Label UFC 4-152-01 (2017 C1)."),
    "UEDA": ("-", "Label of PIANC 2002 with the Ueda added mass (shown, not compared)."),
    "IS4651": ("-", "Label IS 4651-3:1974, withdrawn (shown, not compared)."),
    "METHOD_KEY": ("-", "Label to fender_design.energy_by_method key."),
    "SHIP": ("-", "Input names passed to fender_design.Ship."),
    "BERTH": ("-", "Input names passed to fender_design.Berth."),
    "CASE": ("-", "Input names passed to fender_design.Case."),
    "INPUTS": ("-", "Berthing inputs: displacement_t, lbp_m, beam_m, draft_m, dwt_t, water_depth_m and contact_x_from_bow_m (required); ship_type 'bulk', berthing_angle_deg 0, navigation 'b', structure 'open', fender_deflection_m 1.0, condition 'moderate', tugs True, berthings_per_year 100, consequence_class 'B', cov_m 'low', multiple_contact False, factor_position 'smallest', fender_rated_energy_knm None."),
    "UNITS": ("-", "Berthing input units."),
    "check_inputs": ("Berthing inputs.", "Refuses a factor position other than smallest or largest, a non-positive fender energy, what Ship, Berth and Case refuse, no keel clearance and a first contact off the ship or on the far end."),
    "run": ("Code label.", "Runner: design energy x capacity divisor from fender_design.energy_by_method for that method; a method whose table does not cover the case raises NotAvailable."),
    "BERTHING_ENERGY": ("-", "The berthing_energy ModuleEntry."),
}
MORISON_INVENTORY = {
    "DNV": ("-", "Label DNV-RP-C205 (2010)."),
    "API": ("-", "Label API RP 2A-WSD (21st ed.)."),
    "ISO": ("-", "Label ISO 19902 with ISO 19901-1."),
    "check_inputs": ("Cylinder, wave, current and coefficient inputs.",
                     "Refuses non-finite or non-positive sizes, a negative current or roughness, a surface "
                     "label that contradicts k/D (smooth above 1e-2, rough below 1e-4), an unknown storm "
                     "type and a kinematics factor outside the API RP 2A-WSD range for the storm."),
    "run": ("Code label.", "Runner: Cd, Cm, kinematics and blockage factors of that code, then "
                           "wave_loads.loads.morison_member_load for the maximum base shear [N]."),
    "MORISON_MEMBER": ("-", "The morison_member ModuleEntry: diameter_m, water_depth_m, wave_height_m, "
                            "wave_period_s, roughness_m, surface, storm_type, kinematics_factor (required); "
                            "current_speed_ms 0, structure 'isolated_member', stretching 'wheeler', "
                            "psi_high_kc None."),
}
BRACELET_INVENTORY = {
    "F103_2010": ("-", "Label DNV-RP-F103 (2010)."),
    "F103_2019": ("-", "Label DNVGL-RP-F103 (2019, amended 2021)."),
    "INPUTS": ("-", "Pipeline inputs: outer_diameter_m, wall_thickness_m, length_m, fluid_temperature_c, "
                    "design_life_years, bracelet_net_mass_kg, bracelet_length_m and bracelet_thickness_m (required); "
                    "linepipe_coating 'three_layer_fbe_pp', concrete_weight_coating False, field_joint_area_fraction 0, "
                    "field_joint_coating_2010 '3C', field_joint_coating_2019 '2C(2)', exposure 'Non-Buried', "
                    "provided_net_mass_kg None."),
    "UNITS": ("-", "Bracelet input units and table ids."),
    "check_inputs": ("Bracelet inputs.", "Refuses a coating, field-joint or exposure id outside the edition's "
                                         "tables, a non-boolean concrete flag, a field-joint fraction outside "
                                         "0 to below 1, non-positive sizes or life and a non-positive provided mass."),
    "run": ("Code label.", "Runner: cathodic_protection.dnv_rp_f103.design_bracelet_cp with that edition's tables; "
                           "required net anode mass [kg], and a verdict when a provided mass is given."),
    "BRACELET_ANODE_MASS": ("-", "The bracelet_anode_mass ModuleEntry."),
}
PLATE_INVENTORY = {
    "CN301": ("-", "Label DNV Classification Note 30.1."),
    "C201": ("-", "Label DNV-RP-C201."),
    "INPUTS": ("-", "Plate inputs: breadth_mm, thickness_mm, yield_strength_mpa and applied_stress_mpa (required); "
                    "youngs_modulus_mpa 210000, poissons_ratio 0.3, material_factor 1.15."),
    "UNITS": ("-", "Plate input units; compression positive."),
    "check_inputs": ("Plate inputs.", "Refuses non-positive sizes, yield, modulus or stress, a Poisson's ratio "
                                      "outside 0 to 0.5, a material factor below 1.0 and a thickness not below "
                                      "the breadth."),
    "run": ("Code label.", "Runner: utilisation = applied stress / design resistance, with the step values "
                           "and a verdict at utilisation <= 1."),
    "PLATE_LONGITUDINAL_BUCKLING": ("-", "The plate_longitudinal_buckling ModuleEntry."),
}
# [H] synthetic plate; not a structure on file.
PLATE = {"inputs": {"breadth_mm": 800.0, "thickness_mm": 15.0, "yield_strength_mpa": 355.0,
                    "applied_stress_mpa": 200.0},
         "chosen_code": "DNV-RP-C201", "sweep_thickness_mm": [20.0, 15.0, 10.0]}
# [H] synthetic pinned-pinned free span; not a pipeline on file.
VIV = {"inputs": {"od_m": 0.3239, "wt_m": 0.0159, "span_length_m": 25.0, "e_modulus_pa": 207e9,
                  "steel_density_kgm3": 7850.0, "content_density_kgm3": 200.0, "water_density_kgm3": 1025.0,
                  "current_velocity_ms": 0.6, "seabed_gap_m": 0.5, "structural_damping": 0.01,
                  "gamma_on_IL": 1.1, "gamma_on_CF": 1.2, "gamma_k": 1.3},
       "chosen_code": "DNV-RP-F105 (2006), free-span onset"}
# [H] synthetic corroded pipe (D/t 40, d/t 0.4, z = 10); not a pipeline on file.
CORRODED = {"inputs": {"outside_diameter_mm": 508.0, "wall_thickness_mm": 12.7, "defect_depth_mm": 5.08,
                       "defect_length_mm": 254.0, "smys_mpa": 358.5, "smts_mpa": 455.0, "design_factor": 0.72},
            "chosen_code": "ASME B31G (2012), modified (0.85 dL)", "maop_mpa": 11.4,
            "deep_defect_depth_mm": 10.414, "deep_maop_mpa": 5.0}
# [H] synthetic mooring line: one 76 mm stud-link chain in a constant-amplitude block; not a line on file.
MOORING = {"inputs": {"component": "stud_chain", "diameter_mm": 76.0, "tension_range_kn": 100.0,
                      "cycles_per_year": 1.0e6, "service_life_years": 20.0, "adjacent_damage_ratio": 0.5},
           "chosen_code": "API RP 2SK (2005)", "high_adjacent_damage_ratio": 0.9}
# [H] synthetic pipeline of tests/code_sensitivity/test_bracelet_anode_codes.py; not a pipeline on file.
BRACELET = {"inputs": {"outer_diameter_m": 0.3239, "wall_thickness_m": 0.0159, "length_m": 10000.0,
                       "field_joint_area_fraction": 0.04, "fluid_temperature_c": 60.0, "design_life_years": 25.0,
                       "bracelet_net_mass_kg": 100.0, "bracelet_length_m": 0.5, "bracelet_thickness_m": 0.05,
                       "provided_net_mass_kg": 180.0},
            "chosen_code": "DNV-RP-F103 (2010)",
            "sweep_fluid_temperature_c": [20.0, 40.0, 60.0, 90.0]}
# [H] synthetic cylinder of tests/code_sensitivity/test_morison_codes.py; not a structure on file.
MORISON = {"inputs": {"diameter_m": 1.5, "water_depth_m": 40.0, "wave_height_m": 5.0, "wave_period_s": 9.0,
                      "current_speed_ms": 0.6, "roughness_m": 0.02, "surface": "rough",
                      "storm_type": "extratropical", "kinematics_factor": 0.95,
                      "structure": "four_leg_end_on", "stretching": "none"},
           "chosen_code": "DNV-RP-C205 (2010)"}
# [H] synthetic berth: one bulk carrier, chosen for clean hand arithmetic and a verdict that changes; not a berth on file.
BERTH = {"inputs": {"displacement_t": 50000.0, "dwt_t": 40000.0, "lbp_m": 190.0, "beam_m": 32.2, "draft_m": 11.0,
                    "water_depth_m": 14.3, "contact_x_from_bow_m": 47.5, "fender_rated_energy_knm": 700.0},
         "chosen_code": "PIANC WG33 (2002)",
         "sweep_water_depth_m": [12.1, 13.2, 14.3, 16.5, 22.0],
         # [H] a 2,400 DWT coaster for F7: below the 5,000 DWT start of the EAU velocities.
         "small_ship": {"displacement_t": 3000.0, "dwt_t": 2400.0, "lbp_m": 80.0, "beam_m": 13.0, "draft_m": 4.5,
                        "water_depth_m": 6.0, "contact_x_from_bow_m": 20.0}}
# [H] synthetic lift: one lift point carries the whole lift, chosen for a verdict that changes; not a lift on file.
LIFT = {"inputs": {"gross_mass_t": 40.0, "net_area_mm2": 4000.0, "yield_strength_mpa": 355.0},
        "chosen_code": "DNV 2.7-3 (2011-05)",
        "sweep_gross_mass_t": [10.0, 25.0, 40.0, 50.0, 100.0]}
# [H] synthetic tube: hot-finished S355, chosen for a verdict that changes; not a member on file.
TUBULAR = {"inputs": {"outside_diameter_mm": 610.0, "wall_thickness_mm": 20.0, "effective_length_m": 20.0,
                      "yield_strength_mpa": 355.0, "axial_force_kn": 4500.0},
           "chosen_code": "API RP 2A-WSD (21st edition)",
           "sweep_effective_length_m": [10.0, 15.0, 20.0, 25.0, 30.0, 40.0],
           "class4_wall_thickness_mm": 8.0}
# [H] synthetic splash case: one carbon-steel structure, not a structure on file.
SPLASH = {"inputs": {"design_life_yr": 25.0, "coating": "thin", "provided_allowance_mm": 8.0},
          "chosen_code": "NORSOK M-001 Rev. 4 (2004)",
          "sweep": [(10.0, "thin"), (17.5, "thin"), (20.0, "thin"), (25.0, "thin"), (40.0, "thin"),
                    (20.0, "thick"), (25.0, "thick"), (40.0, "thick")],
          "thick_below_threshold_yr": [15.0, 17.5]}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a tug or a towline on file.
INPUTS = {"bollard_pull_t": 60.0, "dynamic_factor": 1.0, "selected_mbl_t": 150.0,
          "chosen_code": "DNVGL-RU-SHIP Pt.5 Ch.10 (2020)",
          "sweep_bollard_pull_t": [20.0, 40.0, 60.0, 90.0, 120.0],
          "wind_probe": {"speed_m_s": 30.0, "period_s": 600.0}}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.code_sensitivity import code_sensitivity

    i = INPUTS
    r = code_sensitivity("towline_mbl", {k: i[k] for k in ("bollard_pull_t", "dynamic_factor", "selected_mbl_t")},
                         i["chosen_code"])
    rows = [{k: c[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "main_cause_kind",
                               "verdict_differs", "cause_not_separable", "basis")}
            | {"class_factor": c["steps"]["class factor on the design load"]["value"],
               "design_load_t": c["steps"]["towline design load"]["value"]} for c in r["codes"]]
    sweep = []
    for bp in i["sweep_bollard_pull_t"]:
        s = code_sensitivity("towline_mbl", {"bollard_pull_t": bp}, i["chosen_code"])
        sweep.append({"bollard_pull_t": bp, "spread_ratio": s["spread_ratio"],
                      "most_onerous_code": s["most_onerous_code"], "lowest": s["lowest"],
                      "required_mbl_t": {c["code"]: c["value"] for c in s["codes"]}})
    refusals = {}
    for name in ("speed_m_s", "period_s", "rho", "area_m2", "cf"):
        try:
            code_sensitivity("wind_basis", {**i["wind_probe"], name: True}, "BS 6349-1 (2000)")
            refusals[name] = "accepted"
        except ValueError as exc:
            refusals[name] = str(exc)
    errors = {}
    for key, args in (("one_code", ("on_bottom_stability", {}, "x")),
                      ("unknown_code", ("towline_mbl", {"bollard_pull_t": 60.0}, "Lloyd's Register")),
                      ("unknown_input", ("towline_mbl", {"bollard_pull_t": 60.0, "speed_kn": 4.0},
                                         i["chosen_code"]))):
        try:
            code_sensitivity(*args)
            errors[key] = "accepted"
        except ValueError as exc:
            errors[key] = str(exc)
    return {"inputs": i, "codes": rows, "splash": calculate_splash(), "tubular": calculate_tubular(),
            "lift_point": calculate_lift(), "berthing": calculate_berth(), "morison": calculate_morison(),
            "bracelet_anode": calculate_bracelet(),
            "plate_buckling": calculate_plate(),
            "viv": calculate_viv(),
            "corroded_pipe": calculate_corroded_pipe(),
            "mooring_line_fatigue": calculate_mooring_fatigue(),
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"],
            "codes_with_another_verdict": r["codes_with_another_verdict"], "not_comparable": r["not_comparable"],
            "statement": r["statement"], "sweep": sweep, "wind_boolean_refusals": refusals, "refusals": errors}


def calculate_splash():
    """Call the public API on the synthetic splash case."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, chosen = "splash_corrosion_allowance", SPLASH["chosen_code"]
    r = code_sensitivity(module, SPLASH["inputs"], chosen)
    rows = [{k: c[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause")}
            | {"basis": ("Assumed for this example from corrosion_basis_register.yml. "
                         f"The register records {c['basis']}"),
               "notes": [f"Register {n}" if n.startswith("clause status") else n for n in c["notes"]],
               "rate_mm_per_yr": c["steps"]["splash-zone corrosion rate"]["value"],
               "coating_credit_yr": c["steps"]["coating credit"]["value"]} for c in r["codes"]]
    sweep = []
    for life, coating in SPLASH["sweep"]:
        s = code_sensitivity(module, {"design_life_yr": life, "coating": coating}, chosen)
        sweep.append({"design_life_yr": life, "coating": coating, "spread_ratio": s["spread_ratio"],
                      "most_onerous_code": s["most_onerous_code"],
                      "allowance_mm": {c["code"]: c["value"] for c in s["codes"]}})
    thick = []
    for life in SPLASH["thick_below_threshold_yr"]:
        try:
            code_sensitivity(module, {"design_life_yr": life, "coating": "thick"}, chosen)
            refusal = "accepted"
        except ValueError as exc:
            refusal = str(exc)
        thick.append({"design_life_yr": life, "refusal": refusal})
    return {"inputs": SPLASH["inputs"], "chosen_code": chosen, "codes": rows,
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"],
            "codes_with_another_verdict": r["codes_with_another_verdict"],
            "not_comparable": r["not_comparable"], "sweep": sweep, "thick_below_threshold": thick}


def calculate_tubular():
    """Call the public API on the synthetic tube."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, chosen, t = "tubular_column_compression", TUBULAR["chosen_code"], TUBULAR
    r = code_sensitivity(module, t["inputs"], chosen)
    rows = [{k: c[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "basis", "notes")}
            | {"chi": c["steps"]["column strength over yield"]["value"],
               "factor": c["steps"]["safety or partial resistance factor"]["value"],
               "load_factor": c["steps"]["load factor"]["value"],
               "slenderness": c["steps"]["slenderness KL/r"]["value"],
               "stress_mpa": c["steps"]["axial stress checked"]["value"],
               "allowable_mpa": c["steps"]["allowable or design axial stress"]["value"]} for c in r["codes"]]
    sweep = []
    for length in t["sweep_effective_length_m"]:
        s = code_sensitivity(module, {**t["inputs"], "effective_length_m": length}, chosen)
        sweep.append({"effective_length_m": length, "spread_ratio": s["spread_ratio"],
                      "most_onerous_code": s["most_onerous_code"], "verdict_changes": s["verdict_changes"],
                      "utilisation": {c["code"]: c["value"] for c in s["codes"]}})
    thin = code_sensitivity(module, {**t["inputs"], "wall_thickness_mm": t["class4_wall_thickness_mm"]}, chosen)
    reason = next(n["reason"] for n in thin["not_comparable"] if n["code"] == "EN 1993-1-1 (2005)")
    return {"inputs": t["inputs"], "chosen_code": chosen, "codes": rows,
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"],
            "codes_with_another_verdict": r["codes_with_another_verdict"],
            "not_comparable": r["not_comparable"], "sweep": sweep,
            "class4": {"wall_thickness_mm": t["class4_wall_thickness_mm"], "reason": reason}}


def calculate_lift():
    """Call the public API on the synthetic lift."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, chosen, t = "lift_point_tension", LIFT["chosen_code"], LIFT
    r = code_sensitivity(module, t["inputs"], chosen)
    rows = [{k: c[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "basis", "notes")}
            | {"total_factor": c["steps"]["total load factor on the static load"]["value"],
               "limit_over_yield": c["steps"]["stress limit over yield"]["value"],
               "design_tension_kn": c["steps"]["design tension"]["value"],
               "stress_mpa": c["steps"]["design stress"]["value"],
               "allowable_mpa": c["steps"]["allowable stress"]["value"]} for c in r["codes"]]
    sweep = []
    for mass in t["sweep_gross_mass_t"]:
        s = code_sensitivity(module, {**t["inputs"], "gross_mass_t": mass}, chosen)
        sweep.append({"gross_mass_t": mass, "spread_ratio": s["spread_ratio"],
                      "most_onerous_code": s["most_onerous_code"], "verdict_changes": s["verdict_changes"],
                      "utilisation": {c["code"]: c["value"] for c in s["codes"]}})
    refusals = {}
    for key, probe in (("location", {"location": "harbour"}), ("operational_class", {"operational_class": "R90"}),
                       ("net_area_mm2", {"net_area_mm2": 0.0})):
        try:
            code_sensitivity(module, {**t["inputs"], **probe}, chosen)
            refusals[key] = "accepted"
        except ValueError as exc:
            refusals[key] = str(exc)
    return {"inputs": t["inputs"], "chosen_code": chosen, "codes": rows,
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"],
            "codes_with_another_verdict": r["codes_with_another_verdict"],
            "not_comparable": r["not_comparable"], "sweep": sweep, "refusals": refusals}


def calculate_berth():
    """Call the public API on the synthetic berth."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, chosen, t = "berthing_energy", BERTH["chosen_code"], BERTH
    r = code_sensitivity(module, t["inputs"], chosen)
    names = {"velocity_m_s": "berthing velocity", "cm": "added mass factor", "ce": "eccentricity factor",
             "cs": "softness factor", "cc": "berth configuration factor", "other": "other energy coefficients",
             "factor": "abnormal or partial energy factor", "divisor": "fender capacity divisor",
             "normal_knm": "normal berthing energy", "design_knm": "design berthing energy"}
    rows = [{k: c[k] for k in ("code", "comparable", "reason", "value", "verdict", "ratio_to_chosen", "main_cause",
                               "basis")}
            | {k: c["steps"][step]["value"] for k, step in names.items()} for c in r["codes"]]
    sweep = []
    for depth in t["sweep_water_depth_m"]:
        s = code_sensitivity(module, {**t["inputs"], "water_depth_m": depth}, chosen)
        sweep.append({"water_depth_m": depth, "spread_ratio": s["spread_ratio"],
                      "most_onerous_code": s["most_onerous_code"], "verdict_changes": s["verdict_changes"],
                      "required_knm": {c["code"]: c["value"] for c in s["codes"] if c["comparable"]}})
    small = code_sensitivity(module, t["small_ship"], chosen)
    small_ship = {"inputs": t["small_ship"],
                  "unavailable": [{"code": c["code"], "reason": c["reason"]} for c in small["codes"]
                                  if not c["available"]],
                  "required_knm": {c["code"]: c["value"] for c in small["codes"] if c["comparable"]}}
    refusals = {}
    for key, probe in (("water_depth_m", {"water_depth_m": t["inputs"]["draft_m"]}),
                       ("contact_x_from_bow_m", {"contact_x_from_bow_m": 200.0}),
                       ("factor_position", {"factor_position": "middle"})):
        try:
            code_sensitivity(module, {**t["inputs"], **probe}, chosen)
            refusals[key] = "accepted"
        except ValueError as exc:
            refusals[key] = str(exc)
    return {"inputs": t["inputs"], "chosen_code": chosen, "codes": rows,
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"],
            "codes_with_another_verdict": r["codes_with_another_verdict"],
            "not_comparable": r["not_comparable"], "sweep": sweep, "small_ship": small_ship, "refusals": refusals}


def calculate_morison():
    """Call the public API on the synthetic cylinder."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, chosen, t = "morison_member", MORISON["chosen_code"], MORISON
    r = code_sensitivity(module, t["inputs"], chosen)
    names = {"u_m_ms": "wave crest velocity at still water level", "kinematics_factor": "kinematics factor",
             "blockage": "current blockage factor", "kc": "Keulegan-Carpenter number", "reynolds": "Reynolds number",
             "cd": "drag coefficient", "cm": "inertia coefficient", "drag_only_n": "drag-only base shear",
             "inertia_only_n": "inertia-only base shear"}
    rows = [{k: c[k] for k in ("code", "value", "ratio_to_chosen", "main_cause", "basis")}
            | {k: c["steps"][step]["value"] for k, step in names.items()} for c in r["codes"]]
    refusals = {}
    for key, probe in (("kinematics_factor", {"kinematics_factor": 1.2}), ("surface", {"surface": "smooth"})):
        try:
            code_sensitivity(module, {**t["inputs"], **probe}, chosen)
            refusals[key] = "accepted"
        except ValueError as exc:
            refusals[key] = str(exc)
    return {"inputs": t["inputs"], "chosen_code": chosen, "codes": rows,
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "not_comparable": r["not_comparable"],
            "refusals": refusals}


def calculate_bracelet():
    """Call the public API on the synthetic coated pipeline."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, chosen, t = "bracelet_anode_mass", BRACELET["chosen_code"], BRACELET
    r = code_sensitivity(module, t["inputs"], chosen)
    names = {"mean_current_density": "mean current density", "f_cm_linepipe": "mean breakdown factor, linepipe",
             "f_cm_field_joint": "mean breakdown factor, field joint", "anode_capacity": "anode capacity",
             "utilisation_factor": "utilisation factor", "mean_current_demand": "mean current demand",
             "final_current_demand": "final current demand"}
    rows = [{k: c[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "basis")}
            | {"tables": c["notes"][0]} | {k: c["steps"][step]["value"] for k, step in names.items()}
            for c in r["codes"]]
    sweep = []
    for temperature in t["sweep_fluid_temperature_c"]:
        s = code_sensitivity(module, {**t["inputs"], "fluid_temperature_c": temperature}, chosen)
        sweep.append({"fluid_temperature_c": temperature, "spread_ratio": s["spread_ratio"],
                      "most_onerous_code": s["most_onerous_code"], "verdict_changes": s["verdict_changes"],
                      "required_kg": {c["code"]: c["value"] for c in s["codes"]}})
    refusals = {}
    for key, probe in (("field_joint_area_fraction", {"field_joint_area_fraction": 1.0}),
                       ("exposure", {"exposure": "Splash"})):
        try:
            code_sensitivity(module, {**t["inputs"], **probe}, chosen)
            refusals[key] = "accepted"
        except ValueError as exc:
            refusals[key] = str(exc)
    return {"inputs": t["inputs"], "chosen_code": chosen, "codes": rows,
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"],
            "not_comparable": r["not_comparable"], "sweep": sweep, "refusals": refusals}


def calculate_plate():
    """Revision I: call the public API on the synthetic plate."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, chosen, t = "plate_longitudinal_buckling", PLATE["chosen_code"], PLATE
    r = code_sensitivity(module, t["inputs"], chosen)
    names = {"elastic_buckling_stress_mpa": "elastic buckling stress", "reduced_slenderness": "reduced slenderness",
             "characteristic_resistance_mpa": "characteristic resistance",
             "design_resistance_mpa": "design resistance"}
    rows = [{k: c[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "basis")}
            | {k: c["steps"][step]["value"] if step in c["steps"] else None for k, step in names.items()}
            for c in r["codes"]]
    sweep = []
    for thickness in t["sweep_thickness_mm"]:
        s = code_sensitivity(module, {**t["inputs"], "thickness_mm": thickness}, chosen)
        sweep.append({"thickness_mm": thickness,
                      "breadth_over_thickness": round(t["inputs"]["breadth_mm"] / thickness, 6),
                      "spread_ratio": s["spread_ratio"], "most_onerous_code": s["most_onerous_code"],
                      "verdict_changes": s["verdict_changes"],
                      "utilisation": {c["code"]: c["value"] for c in s["codes"]}})
    refusals = {}
    for key, probe in (("thickness_mm", {"thickness_mm": 800.0}), ("material_factor", {"material_factor": 0.9})):
        try:
            code_sensitivity(module, {**t["inputs"], **probe}, chosen)
            refusals[key] = "accepted"
        except ValueError as exc:
            refusals[key] = str(exc)
    return {"inputs": t["inputs"], "chosen_code": chosen, "codes": rows,
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"],
            "not_comparable": r["not_comparable"], "sweep": sweep, "refusals": refusals}


def calculate_viv():
    """Revision J: call the public API on the synthetic free span, in line and cross flow."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, chosen, v = "viv_screening", VIV["chosen_code"], VIV
    names = {"natural_frequency_hz": "natural frequency", "effective_mass_kgm": "effective mass",
             "bending_stiffness_nm2": "bending stiffness", "characteristic_ks": "characteristic stability parameter",
             "design_ks": "design stability parameter", "onset_vr": "onset Vr",
             "reduced_velocity": "reduced velocity", "onset_current_ms": "onset current"}

    def rows(result):
        return [{k: c[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "basis")}
                | {k: c["steps"][step]["value"] for k, step in names.items()} for c in result["codes"]]

    out = {"inputs": v["inputs"], "chosen_code": chosen}
    for direction in ("in_line", "cross_flow"):
        r = code_sensitivity(module, {**v["inputs"], "direction": direction}, chosen)
        out[direction] = {"codes": rows(r), "spread_ratio": r["spread_ratio"],
                          "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"]}
    i = v["inputs"]
    fn = out["in_line"]["codes"][0]["natural_frequency_hz"]
    out["fn_with_pi_squared_hz"] = fn * math.pi ** 2 / 9.87
    damped = code_sensitivity(module, {**i, "structural_damping": 0.1, "direction": "in_line"}, chosen)
    # Both codes use the same Ks. Only F105 supplies steps above the C205 limit.
    f105 = next(c for c in damped["codes"] if c["code"] == chosen)
    c205 = next(c for c in damped["codes"] if c["code"].startswith("DNV-RP-C205"))
    out["c205_il_damping_0_1"] = {
        "characteristic_ks": f105["steps"]["characteristic stability parameter"]["value"],
        "value": c205["value"], "verdict": c205["verdict"], "reason": c205["reason"],
    }
    return out


def calculate_corroded_pipe():
    """Revision K: call the public API on the synthetic corroded pipe, with an MAOP and a deep defect."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, c = "corroded_pipe_pressure", CORRODED
    names = {"flow_stress_mpa": "flow stress", "bulging_factor": "bulging factor",
             "area_ratio": "metal-loss area ratio", "modelling_factor": "modelling factor",
             "defect_free_pressure_mpa": "defect-free pressure", "failure_pressure_mpa": "failure pressure"}

    def rows(result):
        return [{k: r[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "notes")}
                | {k: r["steps"][step]["value"] for k, step in names.items()} for r in result["codes"]]

    r = code_sensitivity(module, c["inputs"], c["chosen_code"])
    out = {"inputs": c["inputs"], "chosen_code": c["chosen_code"], "codes": rows(r),
           "spread_ratio": r["spread_ratio"], "most_onerous_code": r["most_onerous_code"],
           "not_comparable": r["not_comparable"]}
    m = code_sensitivity(module, {**c["inputs"], "maop_mpa": c["maop_mpa"]}, c["chosen_code"])
    out["maop_11_4"] = {"codes": rows(m), "verdict_changes": m["verdict_changes"]}
    d = code_sensitivity(module, {**c["inputs"], "defect_depth_mm": c["deep_defect_depth_mm"],
                                  "maop_mpa": c["deep_maop_mpa"]}, c["chosen_code"])
    out["deep_defect"] = {"codes": rows(d), "verdict_changes": d["verdict_changes"]}
    return out


def calculate_mooring_fatigue():
    """Revision M: call the public API on the synthetic chain, at d_F 0.9 and for a connecting link."""
    from digitalmodel.code_sensitivity import code_sensitivity

    module, c = "mooring_line_fatigue", MOORING
    names = {"reference_breaking_strength_kn": "reference breaking strength", "nominal_area_mm2": "nominal area",
             "load_variable": "load variable", "curve_slope": "curve slope", "curve_intercept": "curve intercept",
             "cycles_to_failure": "cycles to failure", "miner_damage": "Miner damage over the service life",
             "fatigue_safety_factor": "fatigue safety factor"}

    # Table 25 reports each code's own load variable and intercept. The API
    # ratio and T-N intercept have different units from their E301 counterparts.
    api_names = names | {"load_variable": "tension range ratio", "curve_intercept": "T-N curve intercept"}

    def rows(result):
        return [{k: r[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "notes")}
                | {k: (r["steps"] or {}).get(step, {}).get("value") for k, step in
                   (api_names if r["code"] == "API RP 2SK (2005)" else names).items()}
                for r in result["codes"]]

    def block(result):
        return {"codes": rows(result), "verdict_changes": result["verdict_changes"],
                "not_comparable": result["not_comparable"]}

    r = code_sensitivity(module, c["inputs"], c["chosen_code"])
    out = {"inputs": c["inputs"], "chosen_code": c["chosen_code"], **block(r),
           "spread_ratio": r["spread_ratio"], "most_onerous_code": r["most_onerous_code"]}
    out["adjacent_damage_0_9"] = block(code_sensitivity(
        module, {**c["inputs"], "adjacent_damage_ratio": c["high_adjacent_damage_ratio"]}, c["chosen_code"]))
    out["connecting_link"] = block(code_sensitivity(
        module, {**c["inputs"], "component": "connecting_link"}, c["chosen_code"]))
    return out


def plate_inventory_rows():
    """Bind the plate inventory to the public top-level names of plate_buckling.py."""
    names = _public_names(PLATE_MODULE)
    if {n for _, n in names} != set(PLATE_INVENTORY):
        raise ValueError(f"Plate API inventory has drifted from the module: {sorted({n for _, n in names} ^ set(PLATE_INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(PLATE_INVENTORY[n][0])}</td>"
        f"<td>{html.escape(PLATE_INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def bracelet_inventory_rows():
    """Bind the bracelet inventory to the public top-level names of bracelet_anode.py."""
    names = _public_names(BRACELET_MODULE)
    if {n for _, n in names} != set(BRACELET_INVENTORY):
        raise ValueError(f"Bracelet API inventory has drifted from the module: {sorted({n for _, n in names} ^ set(BRACELET_INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(BRACELET_INVENTORY[n][0])}</td>"
        f"<td>{html.escape(BRACELET_INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def morison_inventory_rows():
    """Bind the Morison inventory to the public top-level names of morison.py."""
    names = _public_names(MORISON_MODULE)
    if {n for _, n in names} != set(MORISON_INVENTORY):
        raise ValueError(f"Morison API inventory has drifted from the module: {sorted({n for _, n in names} ^ set(MORISON_INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(MORISON_INVENTORY[n][0])}</td>"
        f"<td>{html.escape(MORISON_INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def _public_names(module):
    tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            found = [node.name]
        elif isinstance(node, (ast.Assign, ast.AnnAssign)):
            targets = node.targets if isinstance(node, ast.Assign) else [node.target]
            found = [e.id for t in targets for e in (t.elts if isinstance(t, ast.Tuple) else [t])
                     if isinstance(e, ast.Name)]
        else:
            found = []
        names += [(module, n) for n in found if not n.startswith("_") and n != "Offset"]
    return names


def splash_inventory_rows():
    """Bind the splash inventory to the public top-level names of splash_allowance.py."""
    names = _public_names(SPLASH_MODULE)
    if {n for _, n in names} != set(SPLASH_INVENTORY):
        raise ValueError(f"Splash API inventory has drifted from the module: {sorted({n for _, n in names} ^ set(SPLASH_INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(SPLASH_INVENTORY[n][0])}</td>"
        f"<td>{html.escape(SPLASH_INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def tubular_inventory_rows():
    """Bind the tube inventory to the public top-level names of tubular_column.py."""
    names = _public_names(TUBULAR_MODULE)
    if {n for _, n in names} != set(TUBULAR_INVENTORY):
        raise ValueError(f"Tube API inventory has drifted from the module: {sorted({n for _, n in names} ^ set(TUBULAR_INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(TUBULAR_INVENTORY[n][0])}</td>"
        f"<td>{html.escape(TUBULAR_INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def lift_inventory_rows():
    """Bind the lift inventory to the public top-level names of lift_point.py."""
    names = _public_names(LIFT_MODULE)
    if {n for _, n in names} != set(LIFT_INVENTORY):
        raise ValueError(f"Lift API inventory has drifted from the module: {sorted({n for _, n in names} ^ set(LIFT_INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(LIFT_INVENTORY[n][0])}</td>"
        f"<td>{html.escape(LIFT_INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def berth_inventory_rows():
    """Bind the berthing inventory to the public top-level names of berthing.py."""
    names = _public_names(BERTH_MODULE)
    if {n for _, n in names} != set(BERTH_INVENTORY):
        raise ValueError(f"Berthing API inventory has drifted from the module: {sorted({n for _, n in names} ^ set(BERTH_INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(BERTH_INVENTORY[n][0])}</td>"
        f"<td>{html.escape(BERTH_INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def inventory_rows():
    """Bind the inventory to the public top-level names of the three reviewed modules."""
    names = []
    for module in MODULES:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, (ast.Assign, ast.AnnAssign)):
                targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                found = [t.id for t in targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [(module, n) for n in found if not n.startswith("_") and n != "Offset"]
    if {n for _, n in names} != set(INVENTORY):
        raise ValueError(f"Public API inventory has drifted from the modules: {sorted({n for _, n in names} ^ set(INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def render(data):
    """Render the complete worked cases returned by calculate().

    The plate spread and both reduced slendernesses must be finite reals
    at least one. The two span frequencies must be positive finite reals
    in Hz, with the pi-squared frequency below the one for 9.87.
    """
    from digitalmodel.common import validate

    # Keep the embedded JSON and the displayed values in sync without changing the caller's data.
    data = deepcopy(data)
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i = data["inputs"]
    rows = {r["code"]: r for r in data["codes"]}
    d20, d10, ab = (rows[k] for k in ("DNVGL-RU-SHIP Pt.5 Ch.10 (2020)", "DNV Rules for Ships Pt.5 Ch.7 (2010)",
                                      "ABS Steel Vessels Under 90 m (2014)"))
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    if any(type(r["verdict"]) is not bool for r in data["codes"]):
        raise ValueError("The worked example needs a verdict for each rule")
    code_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['class_factor']:.6f}</td><td>{r['value']:.3f}</td>"
        f"<td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.5f}</td>"
        f"<td>{esc(r['main_cause'] or '-')}</td><td>{esc(r['basis'])}</td></tr>" for r in data["codes"])
    sp = data["splash"]
    sr = {r["code"]: r for r in sp["codes"]}
    nk, jl, jh = (sr[k] for k in ("NORSOK M-001 Rev. 4 (2004)", "DNV-OS-J101 (2007), lower bound 0.3 mm/yr",
                                  "DNV-OS-J101 (2007), upper bound 0.5 mm/yr"))
    if any(type(r["verdict"]) is not bool for r in sp["codes"]):
        raise ValueError("The splash worked example needs a verdict for each rule")
    provided = sp["inputs"]["provided_allowance_mm"]
    splash_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['rate_mm_per_yr']:.3f}</td><td>{r['coating_credit_yr']:.1f}</td>"
        f"<td>{r['value']:.3f}</td><td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.5f}</td>"
        f"<td>{esc(r['main_cause'] or '-')}</td></tr>" for r in sp["codes"])
    splash_labels = [r["code"] for r in sp["codes"]]
    splash_sweep = "".join(
        f"<tr><td>{p['design_life_yr']:g}</td><td>{esc(p['coating'])}</td>"
        + "".join(f"<td>{p['allowance_mm'][c]:.3f}</td>" for c in splash_labels)
        + f"<td>{p['spread_ratio']:.4f}</td><td>{esc(p['most_onerous_code'])}</td></tr>" for p in sp["sweep"])
    tb = data["tubular"]
    tr = {r["code"]: r for r in tb["codes"]}
    api, ec3 = tr["API RP 2A-WSD (21st edition)"], tr["EN 1993-1-1 (2005)"]
    if any(type(r["verdict"]) is not bool for r in tb["codes"]):
        raise ValueError("The tube worked example needs a verdict for each code")
    ti = tb["inputs"]
    tube_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['slenderness']:.3f}</td><td>{r['chi']:.5f}</td><td>{r['factor']:.5f}</td>"
        f"<td>{r['load_factor']:.2f}</td><td>{r['stress_mpa']:.3f}</td><td>{r['allowable_mpa']:.3f}</td>"
        f"<td>{r['value']:.4f}</td><td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.5f}</td>"
        f"<td>{esc(r['main_cause'] or '-')}</td></tr>" for r in tb["codes"])
    tube_labels = [r["code"] for r in tb["codes"]]
    tube_sweep = "".join(
        f"<tr><td>{p['effective_length_m']:g}</td>"
        + "".join(f"<td>{p['utilisation'][c]:.4f}</td>" for c in tube_labels)
        + f"<td>{p['spread_ratio']:.4f}</td><td>{esc(p['most_onerous_code'])}</td>"
        f"<td>{'yes' if p['verdict_changes'] else 'no'}</td></tr>" for p in tb["sweep"])
    lf = data["lift_point"]
    lr = {r["code"]: r for r in lf["codes"]}
    ln, ld, la = lr["DNVGL-ST-N001 (2016-06)"], lr["DNV 2.7-3 (2011-05)"], lr["API RP 2A-WSD (21st edition)"]
    if any(type(r["verdict"]) is not bool for r in lf["codes"]):
        raise ValueError("The lift worked example needs a verdict for each code")
    li = lf["inputs"]
    lift_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['total_factor']:.6f}</td><td>{r['limit_over_yield']:.6f}</td>"
        f"<td>{r['design_tension_kn']:.3f}</td><td>{r['stress_mpa']:.3f}</td><td>{r['allowable_mpa']:.3f}</td>"
        f"<td>{r['value']:.4f}</td><td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.5f}</td>"
        f"<td>{esc(r['main_cause'] or '-')}</td></tr>" for r in lf["codes"])
    lift_labels = [r["code"] for r in lf["codes"]]
    lift_sweep = "".join(
        f"<tr><td>{p['gross_mass_t']:g}</td>"
        + "".join(f"<td>{p['utilisation'][c]:.4f}</td>" for c in lift_labels)
        + f"<td>{p['spread_ratio']:.4f}</td><td>{esc(p['most_onerous_code'])}</td>"
        f"<td>{'yes' if p['verdict_changes'] else 'no'}</td></tr>" for p in lf["sweep"])
    mo = data["morison"]
    mr = {r["code"]: r for r in mo["codes"]}
    md, ma = mr["DNV-RP-C205 (2010)"], mr["API RP 2A-WSD (21st ed.)"]
    morison_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['u_m_ms']:.6f}</td><td>{r['kinematics_factor']:.2f}</td>"
        f"<td>{r['blockage']:.2f}</td><td>{r['kc']:.3f}</td><td>{r['reynolds']:,.0f}</td><td>{r['cd']:.6f}</td>"
        f"<td>{r['cm']:.6f}</td><td>{r['drag_only_n']:,.1f}</td><td>{r['inertia_only_n']:,.1f}</td>"
        f"<td>{r['value']:,.1f}</td><td>{r['ratio_to_chosen']:.4f}</td><td>{esc(r['main_cause'] or '-')}</td></tr>"
        for r in mo["codes"])
    ba = data["bracelet_anode"]
    bar = {r["code"]: r for r in ba["codes"]}
    b10, b19 = bar["DNV-RP-F103 (2010)"], bar["DNVGL-RP-F103 (2019, amended 2021)"]
    bracelet_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['mean_current_density']:.3f}</td><td>{r['f_cm_linepipe']:.6f}</td>"
        f"<td>{r['f_cm_field_joint']:.6f}</td><td>{r['anode_capacity']:.0f}</td><td>{r['utilisation_factor']:.2f}</td>"
        f"<td>{r['mean_current_demand']:.6f}</td><td>{r['final_current_demand']:.6f}</td><td>{r['value']:.3f}</td>"
        f"<td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.4f}</td>"
        f"<td>{esc(r['main_cause'] or '-')}</td></tr>" for r in ba["codes"])
    bracelet_labels = [r["code"] for r in ba["codes"]]
    bracelet_sweep = "".join(
        f"<tr><td>{p['fluid_temperature_c']:g}</td>"
        + "".join(f"<td>{p['required_kg'][c]:.3f}</td>" for c in bracelet_labels)
        + f"<td>{p['spread_ratio']:.4f}</td><td>{esc(p['most_onerous_code'])}</td>"
        f"<td>{'yes' if p['verdict_changes'] else 'no'}</td></tr>" for p in ba["sweep"])
    pl = data["plate_buckling"]
    vv = data["viv"]
    cp = data["corroded_pipe"]
    cpr = {r["code"]: r for r in cp["codes"]}
    cpo, cpm, cpf = (cpr["ASME B31G (2012), original"], cpr["ASME B31G (2012), modified (0.85 dL)"],
                     cpr["DNV-RP-F101 (2010), Part B"])
    cpv = {r["code"]: r["verdict"] for r in cp["maop_11_4"]["codes"]}
    cpd = {r["code"]: r for r in cp["deep_defect"]["codes"]}
    verdict_word = {True: "pass", False: "fail", None: "withheld"}
    corroded_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['flow_stress_mpa']:.3f}</td><td>{r['bulging_factor']:.6f}</td>"
        f"<td>{r['defect_free_pressure_mpa']:.4f}</td><td>{r['failure_pressure_mpa']:.4f}</td>"
        f"<td>{r['modelling_factor']:g}</td><td>{r['value']:.4f}</td><td>{r['ratio_to_chosen']:.4f}</td>"
        f"<td>{verdict_word[cpv[r['code']]]}</td><td>{verdict_word[cpd[r['code']]['verdict']]}</td></tr>"
        for r in cp["codes"])
    mf = data["mooring_line_fatigue"]
    mfr = {r["code"]: r for r in mf["codes"]}
    mfa, mfe = mfr["API RP 2SK (2005)"], mfr["DNV-OS-E301 (2008, amended 2009)"]
    mfh = {r["code"]: r for r in mf["adjacent_damage_0_9"]["codes"]}["DNV-OS-E301 (2008, amended 2009)"]
    mf18 = next(n["reason"] for n in mf["not_comparable"] if n["code"] == "DNVGL-OS-E301 (2018)")
    mfl = next(n["reason"] for n in mf["connecting_link"]["not_comparable"]
               if n["code"] == "DNV-OS-E301 (2008, amended 2009)")

    def _cell(value, fmt):
        return "&ndash;" if value is None else format(value, fmt)

    mooring_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{_cell(r['load_variable'], '.6f')}</td>"
        f"<td>{_cell(r['cycles_to_failure'], '.4e')}</td><td>{_cell(r['miner_damage'], '.4f')}</td>"
        f"<td>{_cell(r['fatigue_safety_factor'], 'g')}</td><td>{_cell(r['value'], '.4f')}</td>"
        f"<td>{_cell(r['ratio_to_chosen'], '.4f')}</td><td>{verdict_word[r['verdict']]}</td></tr>"
        for r in mf["codes"])
    vil = {r["code"]: r for r in vv["in_line"]["codes"]}
    vcf = {r["code"]: r for r in vv["cross_flow"]["codes"]}
    vfi, vci = vil[vv["chosen_code"]], next(r for c, r in vil.items() if c != vv["chosen_code"])
    vfc, vcc = vcf[vv["chosen_code"]], next(r for c, r in vcf.items() if c != vv["chosen_code"])
    vfi["natural_frequency_hz"] = validate.positive("natural_frequency_hz", vfi["natural_frequency_hz"])
    vv["fn_with_pi_squared_hz"] = validate.positive("fn_with_pi_squared_hz", vv["fn_with_pi_squared_hz"])
    frequency_drop = validate.positive(
        "frequency drop", vfi["natural_frequency_hz"] - vv["fn_with_pi_squared_hz"])
    viv_rows = "".join(
        f"<tr><td>{esc(direction.replace('_', ' '))}</td><td>{esc(r['code'])}</td><td>{r['onset_vr']:.6f}</td>"
        f"<td>{r['reduced_velocity']:.6f}</td><td>{r['onset_current_ms']:.4f}</td><td>{r['value']:.6f}</td>"
        f"<td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.4f}</td></tr>"
        for direction in ("in_line", "cross_flow") for r in vv[direction]["codes"])
    plr = {r["code"]: r for r in pl["codes"]}
    pcn, pc2 = plr["DNV Classification Note 30.1"], plr["DNV-RP-C201"]
    # The Note utilisation scales linearly only when both slendernesses are at least one.
    for record, key in ((pl, "spread_ratio"), (pcn, "reduced_slenderness"), (pc2, "reduced_slenderness")):
        record[key] = validate.positive(key, record[key])
        if record[key] < 1:
            raise ValueError(f"{key} must be at least one for this plate comparison")
    shared_spread = validate.positive(
        "shared spread", pl["spread_ratio"] * (pc2["reduced_slenderness"] / pcn["reduced_slenderness"]))
    plate_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{'-' if r['elastic_buckling_stress_mpa'] is None else format(r['elastic_buckling_stress_mpa'], '.3f')}</td>"
        f"<td>{r['reduced_slenderness']:.6f}</td><td>{r['characteristic_resistance_mpa']:.3f}</td>"
        f"<td>{r['design_resistance_mpa']:.3f}</td><td>{r['value']:.6f}</td>"
        f"<td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.4f}</td></tr>" for r in pl["codes"])
    plate_sweep = "".join(
        f"<tr><td>{p['thickness_mm']:.3f}</td><td>{p['breadth_over_thickness']:.3f}</td>"
        + "".join(f"<td>{p['utilisation'][c]:.6f}</td>" for c in ("DNV Classification Note 30.1", "DNV-RP-C201"))
        + f"<td>{p['spread_ratio']:.4f}</td><td>{'yes' if p['verdict_changes'] else 'no'}</td></tr>" for p in pl["sweep"])
    bf = data["berthing"]
    br = {r["code"]: r for r in bf["codes"]}
    bp, bw, bb, be, bo, bu = (br[k] for k in ("PIANC WG33 (2002)", "PIANC WG211 (2024)", "BS 6349-4:2014", "EAU 2012",
                                              "ROM 2.0-11 (2012)", "UFC 4-152-01 (2017 C1)"))
    if any(type(r["verdict"]) is not bool for r in bf["codes"] if r["comparable"]):
        raise ValueError("The berthing worked example needs a verdict for each compared method")
    bi = bf["inputs"]
    berth_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['velocity_m_s']:.6f}</td><td>{r['cm']:.6f}</td><td>{r['ce']:.6f}</td>"
        f"<td>{r['cs'] * r['cc'] * r['other']:.3f}</td><td>{r['normal_knm']:.3f}</td><td>{r['factor']:.6f}</td>"
        f"<td>{r['divisor']:.2f}</td><td>{r['value']:.3f}</td>"
        + (f"<td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.5f}</td>"
           f"<td>{esc(r['main_cause'] or '-')}</td></tr>" if r["comparable"] else
           f"<td colspan=\"3\">shown, not compared: {esc(r['reason'])}</td></tr>") for r in bf["codes"])
    berth_labels = [r["code"] for r in bf["codes"] if r["comparable"]]
    berth_sweep = "".join(
        f"<tr><td>{p['water_depth_m']:.1f}</td><td>{(p['water_depth_m'] - bi['draft_m']) / bi['draft_m']:.1f}</td>"
        + "".join(f"<td>{p['required_knm'][c]:.3f}</td>" for c in berth_labels)
        + f"<td>{p['spread_ratio']:.4f}</td><td>{esc(p['most_onerous_code'])}</td>"
        f"<td>{'yes' if p['verdict_changes'] else 'no'}</td></tr>" for p in bf["sweep"])
    small = bf["small_ship"]
    labels = [r["code"] for r in data["codes"]]
    sweep_rows = "".join(
        f"<tr><td>{p['bollard_pull_t']:.0f}</td>" + "".join(f"<td>{p['required_mbl_t'][c]:.3f}</td>" for c in labels)
        + f"<td>{p['spread_ratio']:.4f}</td><td>{esc(p['lowest']['code'])}</td><td>{esc(p['most_onerous_code'])}</td></tr>" for p in data["sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Code sensitivity module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Code sensitivity module report</h1>
<p>Code choice as an input: one case run through every code a module holds, with the ratio to the chosen code, the step that causes each difference and whether the verdict changes; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a 60 t bollard pull and a 150 t towline, the three class rules held by <code>tug.towline</code> require {d20['value']:.3f} t (DNVGL-RU-SHIP 2020, the chosen code), {d10['value']:.3f} t (DNV 2010) and {ab['value']:.3f} t (ABS 2014). The spread is {data['spread_ratio']:.4f} and DNV 2010 is the most onerous. The 150 t line falls short by {d10['value'] - i['selected_mbl_t']:.3f} t under DNV 2010. Its margins under DNV 2020 and ABS are +{i['selected_mbl_t'] - d20['value']:.3f} t and +{i['selected_mbl_t'] - ab['value']:.3f} t. The cause is the class factor alone, since the design load is the same 60 t in every rule. Unrounded results agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [H, S, T].</p>
<p>Under the assumed splash-zone rules from <code>corrosion_basis_register.yml</code>, a 25-year thin-coated steel structure gives {nk['value']:.3f} mm for NORSOK M-001 and, at the DNV-OS-J101 rate bounds, {jl['value']:.3f} mm (0.3 mm/yr) and {jh['value']:.3f} mm (0.5 mm/yr). The {provided:.3f} mm allowance meets the first two estimates and falls short of the upper bound by {jh['value'] - provided:.3f} mm. The spread is {sp['spread_ratio']:.4f} and the main cause is the corrosion rate [H, S, T].</p>
<p>For a {ti['outside_diameter_mm']:.0f} x {ti['wall_thickness_mm']:.3f} mm S355 tube with a {ti['effective_length_m']:.0f} m effective length and {ti['axial_force_kn']:.0f} kN unfactored, API RP 2A-WSD 3.2.2 (the chosen code) gives a unity check of {api['value']:.4f}, a fail. EN 1993-1-1 6.3.1.2 on curve a, with a load factor of 1.35 and gamma_M1 = 1.0, gives {ec3['value']:.4f}, a pass. The spread is {tb['spread_ratio']:.4f} and API RP 2A-WSD is the most onerous. The first differing step that is not an intermediate result is the safety or partial resistance factor (1.912 against 1.0); the column strength over yield also differs (0.607 against 0.497) [H, S, T].</p>
<p>For a {li['gross_mass_t']:.0f} t offshore lift on one lift point with a {li['net_area_mm2']:.0f} mm2 net section in S355, DNV 2.7-3 R60 (the chosen code) gives a net-section utilisation of {ld['value']:.4f}, a fail. DNVGL-ST-N001 gives {ln['value']:.4f} and API RP 2A-WSD {la['value']:.4f}, both passes. The spread is {lf['spread_ratio']:.4f} and DNV 2.7-3 is the most onerous. The main cause is the total load factor on the static load ({ld['total_factor']:.3f} against {ln['total_factor']:.3f} and {la['total_factor']:.3f}); the stress limit over yield also differs (0.850, 0.870 and 0.600) [H, S, T].</p>
<p>For a {bi['displacement_t']:,.0f} t ({bi['dwt_t']:,.0f} DWT) bulk carrier at an open berth with a keel clearance of 0.3 of the draught and first contact at the quarter point, PIANC WG33 (2002) (the chosen code) needs a fender rated energy of {bp['value']:.3f} kNm. The other methods need {bw['value']:.3f} (WG211), {bb['value']:.3f} (BS 6349-4), {be['value']:.3f} (EAU 2012), {bo['value']:.3f} (ROM 2.0-11) and {bu['value']:.3f} kNm (UFC 4-152-01). A {bi['fender_rated_energy_knm']:.0f} kNm fender passes four and fails WG211 and EAU. The spread is {bf['spread_ratio']:.4f} and EAU 2012 is the most onerous. The berthing velocity is the main cause for four methods and the added mass factor for UFC [H, S, T].</p>
<p>For a 1.5 m vertical cylinder in 40 m under a 5 m, 9 s Airy wave with a 0.6 m/s current and marine growth, DNV-RP-C205 (the chosen code) gives a maximum base shear of {md['value']:,.1f} N, and API RP 2A-WSD and ISO 19902 give {ma['value']:,.1f} N. The spread is {mo['spread_ratio']:.4f}, and the inertia coefficient (1.656 against 1.2 at KC {md['kc']:.1f}) is the main cause [H, S, T].</p>
<p>For a 10 km, 323.9 mm coated pipeline with 100 kg aluminium bracelets, non-buried, at a fluid temperature of 60 degC for 25 years, DNV-RP-F103 (2010) (the chosen edition) needs {b10['value']:.3f} kg of net anode mass, and a 180 kg provision passes. DNVGL-RP-F103 (2019, amended 2021) needs {b19['value']:.3f} kg, and 180 kg fails. The spread is {ba['spread_ratio']:.4f}; the mean current density ({b10['mean_current_density']:.3f} against {b19['mean_current_density']:.3f} A/m2) is the only independent change. Three steps differ because the mean and final current demands both rise by 25% with the density [H, S, T].</p>
<p>Screening result. Verify with a qualified engineer before use. Confirm the governing rule and the line condition before selection. Section 8 covers the input checks and comparison limits.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> registers 27 comparisons in <code>registry.py</code>. Two have no runnable codes [S]. This report covers the entry point (<code>__init__.code_sensitivity</code>), the comparison rules in <code>core.py</code> and eleven worked examples covering <code>towline.py</code> (revision A), <code>splash_allowance.py</code> (revision C), <code>tubular_column.py</code> (revision D), <code>lift_point.py</code> (revision E), <code>berthing.py</code> (revision F), <code>morison.py</code> (revision G), <code>bracelet_anode.py</code> (revision H), <code>plate_buckling.py</code> (revision I), <code>viv.py</code> (revision J), <code>corroded_pipe.py</code> (revision K) and <code>mooring_line_fatigue.py</code> (revision M). The wind_basis input check is fixed in <code>registry.py</code>. The other adapters (<code>fea_capacity</code>, <code>padeye_fea</code>, <code>tank_acceleration</code>), the runners in <code>registry.py</code> and <code>runners.py</code>, <code>report.py</code> and <code>workflow.py</code> are left to follow-up reports.</p>
<h2 id="s3">3. Input basis</h2>
<p>The inputs are synthetic and chosen for clean hand arithmetic [H]; they are not a tug or a towline on file. The rule factors are those that <code>tug.towline</code> holds, with the rule, edition and clause it names [S]; no text of the rules is reproduced.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Bollard pull; dynamic factor; selected line minimum breaking load</td><td>{i['bollard_pull_t']:.1f}; {i['dynamic_factor']:.1f}; {i['selected_mbl_t']:.1f}</td><td>t; -; t</td><td>[H]</td></tr>
<tr><td>g (bollard pull in kN for the DNV 2020 factor)</td><td>9.80665</td><td>m/s2</td><td>[S] tug.constants</td></tr>
<tr><td>DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3] (July 2020, amended October 2020) factor K</td><td>2.5 up to 200 kN; 2.625 - Tb/1600 up to 1000 kN; 2.0 above</td><td>-; Tb in kN</td><td>[S] tug.towline</td></tr>
<tr><td>DNV Rules for Classification of Ships Pt.5 Ch.7 Sec.2 D104 (January 2010) factor</td><td>3.0 below 40 t; 3.64 - 0.8 BP/50 up to 90 t; 2.2 above</td><td>-; BP in t</td><td>[S] tug.towline</td></tr>
<tr><td>ABS Steel Vessels Under 90 m (2014) 5-11-1/9.3 factor</td><td>2.0 (discretionary reduction above 51 tf not applied)</td><td>-</td><td>[S] tug.towline</td></tr>
<tr><td>Splash case: design life; coating; provided allowance</td><td>{sp['inputs']['design_life_yr']:.1f}; {esc(sp['inputs']['coating'])}; {provided:.3f}</td><td>yr; -; mm</td><td>[H]</td></tr>
<tr><td>NORSOK M-001 Rev. 4 (2004) 4.3.4 splash allowance for structures</td><td>(design life - X) x 0.4 above 17.5 years, X = 5 (thin) or 10 (thick); thin coating at least 5</td><td>mm; yr</td><td>[S] assumed from corrosion_basis_register.yml</td></tr>
<tr><td>DNV-OS-J101 (2007) Sec. 11 B200 splash-zone rate, North Sea</td><td>0.3 to 0.5, times the design life less coating_credit_yr (0 here)</td><td>mm/yr</td><td>[S] assumed from corrosion_basis_register.yml</td></tr>
<tr><td>Tube case: outside diameter; wall; effective length; yield; axial force (unfactored)</td><td>{ti['outside_diameter_mm']:.1f}; {ti['wall_thickness_mm']:.3f}; {ti['effective_length_m']:.1f}; {ti['yield_strength_mpa']:.1f}; {ti['axial_force_kn']:.1f}</td><td>mm; mm; m; MPa; kN</td><td>[H]</td></tr>
<tr><td>Tube defaults for Young's modulus, EN 1993-1-1 load factor, buckling curve and gamma_M1</td><td>210000, 1.35, auto, 1.0</td><td>MPa, -, -, -</td><td>[S] tubular_column.INPUTS</td></tr>
<tr><td>API RP 2A-WSD (21st edition) 3.2.2, Eq. 3.2.2-1 and 3.2.2-2</td><td>Fa = [1 - (KL/r)^2 / (2 Cc^2)] Fy / FS, FS = 5/3 + 3/8 (KL/r)/Cc - (KL/r)^3 / (8 Cc^3), Cc = (2 pi^2 E / Fy)^0.5 for KL/r below Cc; 12 pi^2 E / (23 (KL/r)^2) above</td><td>MPa</td><td>[S] jacket_topside.member_checks</td></tr>
<tr><td>EN 1993-1-1 (2005) 6.3.1.2, eq. 6.49; Table 6.1 (curve a imperfection factor); Table 5.2 (class 3 limit d/t 90 eps^2)</td><td>chi = min(1.0, 1 / (Phi + (Phi^2 - lambda^2)^0.5)), Phi = 0.5 [1 + alpha (lambda - 0.2) + lambda^2], alpha = 0.21</td><td>-</td><td>[S] structural_analysis.buckling</td></tr>
<tr><td>Tube sweep effective lengths</td><td>{", ".join(f"{x:g}" for x in TUBULAR['sweep_effective_length_m'])}</td><td>m</td><td>[H]</td></tr>
<tr><td>Lift case: gross mass; net area; yield; location; operational class; lift points</td><td>{li['gross_mass_t']:.1f}; {li['net_area_mm2']:.1f}; {li['yield_strength_mpa']:.1f}; offshore; R60; 1</td><td>t; mm2; MPa; -; -; -</td><td>[H]</td></tr>
<tr><td>DNVGL-ST-N001 (2016-06): Table 16-1 (assumed) offshore dynamic factor up to 100 t (3 t minimum in the factor only); skew; Table 16-5 consequence (lift points); 16.8.2.4 load factor; 5.9.8.4 material factor</td><td>1 + 0.25 (100 / max(mass, 3))^0.5; 1.0; 1.3; 1.3; 1.15</td><td>-</td><td>[S] lifting_lug.code_checks</td></tr>
<tr><td>DNV 2.7-3 (2011-05): Table 3-4 (assumed) R60 design factor; 3.5.4 single lift-point factor; 3.4.3 stress limit</td><td>1.4 + 0.8 (50 / mass)^0.5 below 50 t, 2.2 at and above 50 t; 1.4; 0.85 x yield</td><td>-</td><td>[S] lifting_lug.code_checks</td></tr>
<tr><td>API RP 2A-WSD (21st edition): 2.4.2.c offshore lift-point factor; 2.4.2.d and 3.2.1 basic tension allowable</td><td>2.0; 0.6 x yield</td><td>-</td><td>[S] lifting_lug.code_checks</td></tr>
<tr><td>Gravity on the static load; lift sweep gross masses</td><td>9.81; {", ".join(f"{x:g}" for x in LIFT['sweep_gross_mass_t'])}</td><td>m/s2; t</td><td>[S] code_checks.G_M_S2; [H]</td></tr>
<tr><td>Berth case: displacement; DWT; LBP; beam; draught at berthing; water depth; first contact from the bow; fender rated energy</td><td>{bi['displacement_t']:.1f}; {bi['dwt_t']:.1f}; {bi['lbp_m']:.1f}; {bi['beam_m']:.1f}; {bi['draft_m']:.1f}; {bi['water_depth_m']:.1f}; {bi['contact_x_from_bow_m']:.1f}; {bi['fender_rated_energy_knm']:.1f}</td><td>t; t; m; m; m; m; m; kNm</td><td>[H]</td></tr>
<tr><td>Berth defaults: ship type; berthing angle; Brolsma curve; structure; fender deflection; condition; tugs; berthings a year; consequence class; CoV of displacement; contact; abnormal factor position</td><td>bulk; 0; b; open; 1.0; moderate; yes; 100; B; low; single; smallest</td><td>-; deg; -; -; m; -; -; 1/yr; -; -; -; -</td><td>[S] berthing.INPUTS</td></tr>
<tr><td>PIANC WG33 (2002) 4.2.4: Cb = M / (rho L B T), K = (0.19 Cb + 0.11) L, Ce = (K^2 + R^2 cos^2 phi) / (K^2 + R^2); 4.2.5 Cm 1.8 at KC/D 0.1 to 1.5 at 0.5, linear; Cs = Cc = 1.0; Table 4.2.5 bulk, smallest ships</td><td>rho 1.025; abnormal factor 1.75</td><td>t/m3; -</td><td>[S] berthing_energy, fender_design</td></tr>
<tr><td>Brolsma curve b (PIANC 2002 and Ueda at DWT, BS 6349-4 at displacement), as read in the vendor manuals</td><td>0.119 at 40,000; 0.110 at 50,000</td><td>m/s; t</td><td>[S] fender_design.BROLSMA_TABLE</td></tr>
<tr><td>BS 6349-4:2014: Vasco Costa Cm = 1 + 2 T / B; abnormal factor taken from PIANC 2002 (its own table not held)</td><td>1.75</td><td>-</td><td>[S] fender_design</td></tr>
<tr><td>PIANC WG211 (2024), from the 2024 background papers: moderate velocity; gamma_Eref (moderate, CoV low, class B, single); gamma_n = 0.0605 ln n + 0.7207; gamma_m</td><td>0.15; 1.82; n = 100; 1.10</td><td>m/s; -; 1/yr; -</td><td>[S] fender_design.WG211_*</td></tr>
<tr><td>EAU 2012 velocity, normal condition, digitized from a secondary source; abnormal factor of PIANC 2002</td><td>0.39 at 5,000 and 0.15 at 50,000 DWT, log-log; 1.75</td><td>m/s</td><td>[S] fender_design.EAU_VELOCITY</td></tr>
<tr><td>ROM 2.0-11 (2012): Table 4.6.4.36 moderate velocity with tugs; Cg continuous berth; Cs soft fender; Table 4.6.4.43 accidental factor</td><td>0.15 from 40,000 to 100,000 t; 0.95; 1.0; 1.50</td><td>m/s; -; -; -</td><td>[S] fender_design.ROM_*</td></tr>
<tr><td>UFC 4-152-01 (2017, Change 1 2024): Figs. 5-3 and 5-4 moderate velocity, digitized; Ce = k^2 / (a^2 + k^2); Cg at the quarter point; Cd; 5-2.1.1 e Cm with F from the berthing coefficient; 5-1.5.3 accidental factor</td><td>0.41 at 30,000 and 0.35 at 50,000 LT, log-log; 0.95; 1.0; C_M0 = 1.3 + 1.5 T/B, C_m1 = F [12.4 (T/B)^0.3 - 50 T/L]; 1.5</td><td>ft/s; -; -; -; -</td><td>[S] fender_design.UFC_*</td></tr>
<tr><td>Berth sweep water depths</td><td>{", ".join(f"{x:g}" for x in BERTH['sweep_water_depth_m'])}</td><td>m</td><td>[H]</td></tr>
<tr><td>Sweep bollard pulls</td><td>{", ".join(f"{b:g}" for b in i['sweep_bollard_pull_t'])}</td><td>t</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p><code>code_sensitivity</code> fills defaults and refuses unknown or missing inputs, then runs the module's input check. It calls every code with the same inputs. A code that cannot run the case (<code>NotAvailable</code>) or answers another question is listed with its reason and kept out of the lowest, highest and verdict comparison; it is never averaged [S]. For each code it reports the ratio of its value to the chosen code's value. It lists the steps whose values differ by more than 1e-9 relative, largest |ln ratio| first. The main cause is the first step that is not an intermediate result. A pairwise verdict differs only when both codes give one. The overall flag records any pass and fail among comparable results. A line passes when its MBL meets the requirement, allowing 1e-9 relative for rounding [S]. The spread is highest / lowest when the lowest is positive. The most onerous code is the highest for a utilisation and the lowest for a capacity or a life [S]. Fewer than two codes, an unknown code, or a chosen code that cannot answer raises ValueError [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public top-level names of <code>__init__</code>, <code>core</code> and <code>towline</code>.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{splash_inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public top-level names of <code>splash_allowance</code>.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{tubular_inventory_rows()}</tbody></table>
<p class="caption">Table 5. Public top-level names of <code>tubular_column</code>.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{lift_inventory_rows()}</tbody></table>
<p class="caption">Table 6. Public top-level names of <code>lift_point</code>.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{berth_inventory_rows()}</tbody></table>
<p class="caption">Table 7. Public top-level names of <code>berthing</code>.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{morison_inventory_rows()}</tbody></table>
<p class="caption">Table 7b. Public top-level names of <code>morison</code> (revision G).</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{bracelet_inventory_rows()}</tbody></table>
<p class="caption">Table 7c. Public top-level names of <code>bracelet_anode</code> (revision H).</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{plate_inventory_rows()}</tbody></table>
<p class="caption">Table 7d. Public top-level names of <code>plate_buckling</code> (revision I).</p>
<h2 id="s5">5. Worked example</h2>
<p>Design load: 60 t x dynamic factor 1.0 = 60 t for every rule. DNV 2020: Tb = 60 x 9.80665 = 588.399 kN, between 200 and 1000 kN, so K = 2.625 - 588.399 / 1600 = 2.257251. The required minimum breaking load is 60 x 2.257251 = 135.435 t, and 150 t is enough. DNV 2010: 60 t is between 40 and 90 t, so the factor is 3.64 - 0.8 x 60 / 50 = 2.680. It requires 160.800 t, and 150 t fails. ABS 2014: factor 2.0, 120.000 t required, pass [H].</p>
<p>Comparison with DNV 2020 chosen: ratio 160.8 / 135.435 = 1.18729 for DNV 2010 and 120 / 135.435 = 0.88603 for ABS. Spread 160.8 / 120 = 1.34000, most onerous DNV 2010 (higher is more onerous). The only step that differs is the class factor; the design load is equal and is an intermediate result, so it cannot be the main cause. One code gives another verdict, so <code>verdict_changes</code> is {str(data['verdict_changes']).lower()} [H]. Lloyd's Register is listed as not comparable: "{esc(data['not_comparable'][0]['reason'])}" [S].</p>
<h3>5.2 Splash-zone corrosion allowance</h3>
<p>This example assumes the register values for a 25-year design life, thin coating and no DNV-OS-J101 coating credit. NORSOK M-001: (25 - 5) x 0.4 = 8.000 mm, above the 5 mm thin-coating minimum, so the rate governs; the {provided:.3f} mm allowance passes. DNV-OS-J101 lower bound: 0.3 x 25 = 7.500 mm, pass. Upper bound: 0.5 x 25 = 12.500 mm, fail. With NORSOK chosen, the ratios are 7.5 / 8 = 0.93750 and 12.5 / 8 = 1.56250. The spread is 12.5 / 7.5 = 1.66667 and the upper bound is the most onerous (higher is more onerous). The first differing step is the corrosion rate, so it is the main cause; the coating credit also differs (5 against 0 years) [H].</p>
<p>A thin coating at 17.5 years or less gives the register's thin-coating minimum, 5.000 mm, since (17.5 - 5) x 0.4 = 5.000 mm. A thick coating at 15 and 17.5 years has no NORSOK value, because the thick-coating minimum is not held. With NORSOK chosen the comparison then raises: "{esc(sp['thick_below_threshold'][0]['refusal'][:150])}..." [S].</p>
<h3>5.3 Tubular column in axial compression</h3>
<p>Section: A = pi / 4 x (610^2 - 570^2) = 37070.8 mm2, r = ((610^2 + 570^2) / 16)^0.5 = 208.716 mm, KL/r = 20000 / 208.716 = 95.824. Axial stress 4500 kN / A = 121.389 MPa. API RP 2A-WSD: Cc = (2 pi^2 x 210000 / 355)^0.5 = 108.06, so Eq. 3.2.2-1 applies (KL/r below Cc). With KL/r / Cc = 0.88677, the column strength over yield is 1 - 0.88677^2 / 2 = 0.60682. The safety factor is 5/3 + 3/8 x 0.88677 - 0.88677^3 / 8 = 1.91204, so Fa = 0.60682 x 355 / 1.91204 = 112.665 MPa. The unity check is 121.389 / 112.665 = 1.0774, a fail. D/t = 30.5 is below 60, so Fy is not reduced for local buckling [H].</p>
<p>EN 1993-1-1: lambda = 95.824 / (pi x (210000 / 355)^0.5) = 95.824 / 76.409 = 1.25409. On curve a, Phi = 0.5 x [1 + 0.21 x (1.25409 - 0.2) + 1.25409^2] = 1.39705 and chi = 1 / (1.39705 + (1.39705^2 - 1.25409^2)^0.5) = 0.49685. N_b,Rd = 0.49685 x 37070.8 x 355 / 1.0 = 6538.7 kN against N_Ed = 1.35 x 4500 = 6075 kN: utilisation 0.9291, a pass. d/t = 30.5 is within the class 3 limit 90 x 235 / 355 = 59.58. With API chosen the ratio is 0.9291 / 1.0774 = 0.86232 and the spread is 1.15966 [H].</p>
<p>Of the swept lengths only 20 m changes the verdict (Table 13): at 10 and 15 m both codes pass, and at 25 m and above both fail. From 25 m, KL/r is above Cc and API uses Eq. 3.2.2-2. For an 8.000 mm wall the EN 1993-1-1 comparison is unavailable. {esc(tb['class4']['reason'])} [S].</p>
<h3>5.4 Lift-point member in axial tension</h3>
<p>Static load 40 x 9.81 = 392.400 kN on the one lift point. DNVGL-ST-N001: dynamic factor 1 + 0.25 x (100 / 40)^0.5 = 1.395285, skew 1.0, consequence 1.3 and load factor 1.3 give 2.358031; design tension 925.291 kN, stress 925.291 kN / 4000 mm2 = 231.323 MPa against 355 / 1.15 = 308.696 MPa, utilisation 0.7494, a pass. DNV 2.7-3 R60: design factor 1.4 + 0.8 x (50 / 40)^0.5 = 2.294427 and single lift-point factor 1.4 give 3.212198; 1260.467 kN, 315.117 MPa against 0.85 x 355 = 301.750 MPa, utilisation 1.0443, a fail. API RP 2A-WSD: lift-point factor 2.0; 784.800 kN, 196.200 MPa against 0.6 x 355 = 213.000 MPa, utilisation 0.9211, a pass [H].</p>
<p>With DNV 2.7-3 chosen the ratios are 0.7494 / 1.0443 = 0.71757 (N001) and 0.9211 / 1.0443 = 0.88205 (API); the spread is 1.0443 / 0.7494 = 1.39359. The first differing step that is not an intermediate result is the total load factor, so it is the main cause. Two codes give another verdict, so <code>verdict_changes</code> is {str(lf['verdict_changes']).lower()} [H]. The gross-mass sweep is in Table 15. The adapter refuses an unknown location ("{esc(lf['refusals']['location'][:110])}"), an unknown operational class ("{esc(lf['refusals']['operational_class'][:110])}") and a zero net area ("{esc(lf['refusals']['net_area_mm2'][:110])}") [S].</p>
<h3>5.5 Fender energy for one design ship</h3>
<p>Hull: Cb = 50,000 / (1.025 x 190 x 32.2 x 11) = 0.724843 and K = (0.19 x 0.724843 + 0.11) x 190 = 47.067 m. The contact is 47.5 m from the bow, 47.5 m forward of mid-LBP, so R = (47.5^2 + 16.1^2)^0.5 = 50.154 m. At a berthing angle of 0 the component of R along the velocity is the half beam, 16.1 m, and Ce = (47.067^2 + 16.1^2) / (47.067^2 + 50.154^2) = 0.523067. The keel clearance is (14.3 - 11) / 11 = 0.3 of the draught, so Cm = 1.8 - 0.3 x (0.3 - 0.1) / 0.4 = 1.650. The open berth gives Cc = 1.0. PIANC 2002 uses the default fender softness factor Cs = 1.0. ROM gives the same Cs here because the fender deflection is 1.0 m and the ship length is 190 m [S, H].</p>
<p>PIANC WG33 (2002): v = 0.119 m/s (curve b at 40,000 DWT, a table row). E = 0.5 x 50,000 x 0.119^2 x 1.650 x 0.523067 = 305.545 kNm, and x 1.75 = 534.704 kNm. Ueda, the same method with Cm = 1 + pi x 11 / (2 x 0.724843 x 32.2) = 1.740308, gives 563.969 kNm. BS 6349-4: v = 0.110 m/s (curve b at 50,000 t displacement), Cm = 1 + 2 x 11 / 32.2 = 1.683230; E = 266.334 kNm, and x 1.75 = 466.084 kNm. PIANC WG211: v = 0.15 m/s; E = 485.471 kNm; gamma_E = 1.82 x (0.0605 x ln 100 + 0.7207) = 1.82 x 0.999313 = 1.818749, so 882.951 kNm; over gamma_m the fender needs 1.1 x 882.951 = 971.246 kNm [H].</p>
<p>EAU 2012: v = 0.39 x (0.15 / 0.39)^(ln 8 / ln 10) = 0.164553 m/s; E = 584.243 kNm, and x 1.75 = 1022.426 kNm. ROM 2.0-11: v = 0.15 m/s; with Cg = 0.95, E = 461.198 kNm; the accidental factor is 1.50 x 1.00 (tugs) x 1.00 (v above 0.10 m/s) x 1.00 (300 calls a year or fewer) = 1.50, so 691.797 kNm. UFC 4-152-01: 50,000 t = 49,210.3 LT, so v = 0.41 x (0.35 / 0.41)^0.968836 = 0.351730 ft/s = 0.107207 m/s. Ce = 47.067^2 / (47.5^2 + 47.067^2) = 0.495420 and Cg = 0.95 (contact at the quarter point). The berthing coefficient 0.495420 x 0.95 = 0.470649 is below 0.6, so F = 1.5 x 0.470649 = 0.705973. Then C_M0 = 1.3 + 1.5 x 11 / 32.2 = 1.812422, C_m1 = 0.705973 x (12.4 x (11 / 32.2)^0.3 - 50 x 11 / 190) = 4.299044 and Cm = 1.812422 + (4.299044 - 1.812422) x (11 / 14.3)^3.5 = 2.805100. E = 379.345 kNm, and x 1.5 = 569.017 kNm. IS 4651-3: v = 0.20 m/s, Cm = 1.683230, Ce = (1 + 0) / (1 + (47.5 / 47.5)^2) = 0.5 and Cs = 0.9, so 757.453 kNm with no abnormal factor [H].</p>
<p>With PIANC 2002 chosen, the ratios are 1.8164 (WG211), 0.8717 (BS 6349-4), 1.9121 (EAU), 1.2938 (ROM) and 1.0642 (UFC). The spread is 1022.426 / 466.084 = 2.1937. Against a {bi['fender_rated_energy_knm']:.0f} kNm fender, WG211 and EAU fail and the other four pass, so <code>verdict_changes</code> is {str(bf['verdict_changes']).lower()}. The berthing velocity differs most for WG211, BS 6349-4, EAU and ROM, and the added mass factor for UFC (2.805 against 1.650), so these are the main causes. Ueda and IS 4651-3 are shown and not compared [H]. The water-depth sweep is in Table 17.</p>
<p>Finding F7: a 2,400 DWT coaster of {small['inputs']['displacement_t']:,.0f} t is below the 5,000 DWT start of the EAU velocities. EAU is now listed as not available ("{esc(small['unavailable'][0]['reason'][:110])}"), and the other methods still run; PIANC 2002 needs {small['required_knm']['PIANC WG33 (2002)']:.3f} kNm. Before the fix the whole comparison raised. The adapter refuses no keel clearance ("{esc(bf['refusals']['water_depth_m'][:90])}"), a contact off the ship ("{esc(bf['refusals']['contact_x_from_bow_m'][:90])}") and an unknown factor position ("{esc(bf['refusals']['factor_position'][:90])}") [S].</p>
<p>Refusals: a boolean wind speed now raises "{esc(data['wind_boolean_refusals']['speed_m_s'])}". The towline module refuses an unknown code ("{esc(data['refusals']['unknown_code'][:120])}...") and an unknown input ("{esc(data['refusals']['unknown_input'][:110])}..."). A module with fewer than two codes raises "{esc(data['refusals']['one_code'][:110])}..." [S].</p>
<h3>5.6 Morison base shear on one vertical cylinder (revision G)</h3>
<p>Case: D = 1.5 m, d = 40 m, Airy wave H = 5 m (a = 2.5 m), T = 9 s, uniform in-line current U = 0.6 m/s, marine growth k = 0.02 m (k/D = 0.0133, rough), extratropical storm, four legs end-on, no stretching, DNV-RP-C205 chosen; g = 9.80665 m/s², ρ = 1025 kg/m³, ν = 1.19 × 10<sup>−6</sup> m²/s [H, S]. ω = 2π / 9 = 0.698132 rad/s, and ω² = g k tanh(kd) gives k = 0.0513599 1/m (kd = 2.0544). From the seabed to still water level, S1 = ∫u dz = ωa / k = 33.982334 m²/s, S2 = ∫u² dz = (ωa)² / sinh²(kd) × (d/2 + sinh(2kd) / 4k) = 34.783933 m³/s² and SI = ∫∂u/∂t dz = g a tanh(kd) = 23.724145 m²/s². The base shear over the cycle is F(θ) = ½ρ C<sub>d</sub> D (F<sub>k</sub>² S2 cos²θ + 2 F<sub>k</sub> b U S1 cos θ + b² U² d) + ρ C<sub>m</sub> (πD²/4) F<sub>k</sub> SI sin θ, maximised over 0 ≤ θ ≤ π/2 [H].</p>
<p>DNV-RP-C205 (F<sub>k</sub> = 1, no blockage rule held, b = 1): u<sub>m</sub> = ωa / tanh(kd) = {md['u_m_ms']:.6f} m/s and KC = u<sub>m</sub> T / D = {md['kc']:.3f}. With k/D above 10<sup>−2</sup>, C<sub>DS</sub> = 1.05; C<sub>π</sub> = 1.50 − 0.024 (12 / 1.05 − 10) = 1.465714, ψ = C<sub>π</sub> + 0.10 (KC − 12) = 1.347892, so C<sub>d</sub> = 1.05 ψ = {md['cd']:.6f}; C<sub>m</sub> = max(2.0 − 0.044 (KC − 3), 1.6 − (1.05 − 0.65)) = {md['cm']:.6f}. The maximum base shear is {md['value']:,.1f} N [H, S].</p>
<p>API RP 2A-WSD and ISO 19902: C<sub>d</sub> 1.05 and C<sub>m</sub> 1.2 for a rough surface, F<sub>k</sub> 0.95 and b 0.80, so the maximum is {ma['value']:,.1f} N, ratio {ma['ratio_to_chosen']:.4f} to DNV; ISO 19902 holds the API values and gives the same result. The spread is {mo['spread_ratio']:.4f}, DNV-RP-C205 is the most onerous, and the main cause is the {esc(ma['main_cause'])} (1.656 against 1.2). A kinematics factor of 1.2 is refused ("{esc(mo['refusals']['kinematics_factor'])}"), and so is a smooth label for this growth ("{esc(mo['refusals']['surface'])}") [H, S, T]. Table 18 lists every step.</p>
<h3>5.7 Bracelet anode mass on a coated pipeline (revision H)</h3>
<p>Case: OD 0.3239 m, 10,000 m, three-layer FBE/PP linepipe, 4 % of the surface in field joints (2010 system 3C, 2019 system 2C(2), both FBE with a PP heat-shrink sleeve), non-buried, fluid 60 degC, design life 25 years, 100 kg aluminium bracelets at ambient anode temperature, 180 kg provided, DNV-RP-F103 (2010) chosen [H]. Surface A = π × 0.3239 × 10,000 = 10,175.619 m², of which 407.025 m² is field joint and 9,768.594 m² linepipe. Mean coating breakdown f<sub>cm</sub> = a + b t<sub>f</sub>/2: linepipe 0.001 + 0.00003 × 12.5 = 0.001375 and field joint 0.01 + 0.0003 × 12.5 = 0.01375, the same constants in both editions (2010 Tables A.1 and A.2, 2019 Tables A-1 and A-2), so Σ A f<sub>cm</sub> = 13.43182 + 5.59659 = 19.02841 m² [H, S].</p>
<p>Mean current density for a non-buried line at 60 degC: 2010 Table 5-1 (&gt;50-80 degC) {b10['mean_current_density']:.3f} A/m², 2019 Table 6-2 (&gt;50-80 degC) {b19['mean_current_density']:.3f} A/m² [S]. Mean current demand I<sub>cm</sub> = 19.02841 × i<sub>cm</sub> = {b10['mean_current_demand']:.6f} A (2010) and {b19['mean_current_demand']:.6f} A (2019). Net anode mass M = I<sub>cm</sub> × t<sub>f</sub> × 8760 / (ε u) with ε = {b10['anode_capacity']:.0f} Ah/kg and u = {b10['utilisation_factor']:.2f} in both editions: {b10['value']:.3f} kg (2010) and {b19['value']:.3f} kg (2019). A 180 kg provision passes 2010 and fails 2019, so <code>verdict_changes</code> is {str(ba['verdict_changes']).lower()}; the ratio is {b19['ratio_to_chosen']:.4f} = 0.075 / 0.060 [H, S, T].</p>
<p>Table 20 sweeps the fluid temperature. At 25 degC and below both editions take 0.050 A/m², so the spread is 1. Between 25 and 50 degC the 2019 table takes 0.060 against 0.050; above 50 to 80 degC 0.075 against 0.060; above 80 to 120 degC 0.100 against 0.070. A field-joint fraction of 1 is refused ("{esc(ba['refusals']['field_joint_area_fraction'][:90])}"), and so is an exposure outside the tables ("{esc(ba['refusals']['exposure'][:90])}") [S, T].</p>
<h3>5.8 Unstiffened plate in longitudinal compression (revision I)</h3>
<p>Case: simply supported plate, b = 800 mm, t = 15.000 mm (b/t = 53.333), f<sub>y</sub> = 355 MPa, E = 210,000 MPa, &nu; = 0.3, 200 MPa uniform longitudinal compression, &gamma;<sub>M</sub> = 1.15, DNV-RP-C201 chosen [H].</p>
<p>Classification Note 30.1 method as recorded: &sigma;<sub>E</sub> = 4 &pi;² &times; 210,000 / (12 &times; 0.91) &times; (15 / 800)² = {4 * math.pi**2 * 210000 / (12 * 0.91):,.1f} &times; 3.515625 &times; 10<sup>&minus;4</sup> = {pcn['elastic_buckling_stress_mpa']:.3f} MPa; &lambda; = (355 / {pcn['elastic_buckling_stress_mpa']:.3f})<sup>0.5</sup> = {pcn['reduced_slenderness']:.6f} &ge; 1, so f<sub>k</sub> = 355 / (&radic;2 &times; {pcn['reduced_slenderness']:.6f}) = {pcn['characteristic_resistance_mpa']:.3f} MPa; f<sub>d</sub> = f<sub>k</sub> / 1.15 = {pcn['design_resistance_mpa']:.3f} MPa and the utilisation 200 / {pcn['design_resistance_mpa']:.3f} = {pcn['value']:.6f} (fail) [H, S].</p>
<p>DNV-RP-C201 Sec. 6.2 (assumed, edition unspecified). &lambda;<sub>p</sub> = 0.525 &times; (800 / 15) &times; (355 / 210,000)<sup>0.5</sup> = {pc2['reduced_slenderness']:.6f} &gt; 0.673, so C<sub>x</sub> = ({pc2['reduced_slenderness']:.6f} &minus; 0.22) / {pc2['reduced_slenderness']:.6f}² = {pc2['characteristic_resistance_mpa'] / 355:.6f}; f<sub>k</sub> = {pc2['characteristic_resistance_mpa']:.3f} MPa, f<sub>d</sub> = {pc2['design_resistance_mpa']:.3f} MPa and the utilisation {pc2['value']:.6f} (pass) [H, S]. The verdict changes. The reduction formulas account for most of the spread. Applying both formulas at the same slenderness gives a spread of {shared_spread:.6f} using &lambda;<sub>p</sub> = {pc2['reduced_slenderness']:.6f}. The different slenderness coefficients raise it to {pl['spread_ratio']:.6f} [H].</p>
<p>Table 22 sweeps the thickness. At b/t = 40 both pass and at 80 both fail; the verdicts differ only near b/t = 53. A thickness equal to the breadth is refused ("{esc(pl['refusals']['thickness_mm'][:80])}"), and so is a material factor below 1.0. The Classification Note rows rest on clauses recorded from a legacy workbook, not checked against the Classification Note; the C201 edition is not stated in the module [S].</p>
<h3>5.9 Free-span VIV onset (revision J)</h3>
<p>Case: pinned-pinned span, OD 0.3239 m, wall 0.0159 m, 25 m long, E = 207 GPa, steel 7850, content 200 and sea water 1025 kg/m³, current 0.6 m/s, gap 0.5 m, structural damping 0.01, &gamma;<sub>on,IL</sub> = 1.1, &gamma;<sub>on,CF</sub> = 1.2, &gamma;<sub>k</sub> = 1.3, DNV-RP-F105 chosen [H]. Both rows use one frequency, mass and stability parameter, so only the onset criteria differ [S].</p>
<p>D<sub>i</sub> = 0.3239 &minus; 2 &times; 0.0159 = 0.2921 m; I = &pi;/64 &times; (0.3239<sup>4</sup> &minus; 0.2921<sup>4</sup>) = 1.829216 &times; 10<sup>&minus;4</sup> m<sup>4</sup> and EI = {vfi['bending_stiffness_nm2']:,.1f} N m² [H]. Mass per metre: steel 7850 &times; &pi;/4 &times; (0.3239² &minus; 0.2921²) = 120.772, content 200 &times; &pi;/4 &times; 0.2921² = 13.402, and added mass with e/D = 0.5 / 0.3239 = 1.544 &ge; 0.8, so C<sub>a</sub> = 1: 1025 &times; &pi;/4 &times; 0.3239² = 84.457; m<sub>e</sub> = {vfi['effective_mass_kgm']:.3f} kg/m [H, S]. f<sub>n</sub> = C<sub>1</sub> / (2&pi; L²) &times; (EI / m<sub>e</sub>)<sup>0.5</sup> with the module&#x27;s C<sub>1</sub> = 9.87 gives {vfi['natural_frequency_hz']:.12f} Hz. With &pi;² it is {vv['fn_with_pi_squared_hz']:.12f} Hz, {frequency_drop:.10f} Hz lower. V<sub>R</sub> = 0.6 / ({vfi['natural_frequency_hz']:.6f} &times; 0.3239) = {vfi['reduced_velocity']:.6f} and K<sub>S</sub> = 4&pi; m<sub>e</sub> &zeta; / (&rho; D²) = {vfi['characteristic_ks']:.6f} [H, S].</p>
<p>In line: K<sub>S</sub> / &gamma;<sub>k</sub> = {vfi['design_ks']:.6f} &lt; 0.4, so the F105 onset is 1.0 / 1.1 = {vfi['onset_vr']:.6f} and the utilisation {vfi['value']:.6f} (fail; onset current {vfi['onset_current_ms']:.4f} m/s). The C205 boundary is 1.0 unfactored, utilisation {vci['value']:.6f} (fail). Spread {vv['in_line']['spread_ratio']:.4f}, the onset safety factor alone; the verdicts agree. Cross flow: &psi;<sub>proxi</sub> = 1 at e/D &ge; 0.8, so the F105 onset is 3.0 / 1.2 = {vfc['onset_vr']:.6f} and the utilisation {vfc['value']:.6f} (pass); C205 takes 3.0, {vcc['value']:.6f} (pass); spread {vv['cross_flow']['spread_ratio']:.4f} [H, S]. Table 23 lists both directions. With damping 0.1 the comparison reports “{esc(vv['c205_il_damping_0_1']['reason'])}” (F8, section 8). The F105 and C205 factors and onset values are those recorded in the source modules; the editions were not reopened in this revision [S].</p>
<h3>5.10 Corroded pipe allowable pressure (revision K)</h3>
<p>Case: OD 508 mm, wall 12.7 mm, one blunt defect 5.08 mm deep (d/t 0.4) and 254 mm long, SMYS 358.5 MPa, SMTS 455 MPa, design factor F = 0.72, modified B31G chosen [H]. z = L² / (D t) = 254² / (508 &times; 12.7) = 10 [H].</p>
<p>Original B31G: flow stress 1.1 &times; 358.5 = {cpo['flow_stress_mpa']:.3f} MPa; M = (1 + 0.8 &times; 10)<sup>0.5</sup> = {cpo['bulging_factor']:.6f}; the defect-free pressure 2 &times; 394.35 &times; 12.7 / 508 = {cpo['defect_free_pressure_mpa']:.4f} MPa; failure = 19.7175 &times; (1 &minus; 2/3 &times; 0.4) / (1 &minus; 2/3 &times; 0.4 / 3) = 19.7175 &times; 0.733333 / 0.911111 = {cpo['failure_pressure_mpa']:.4f} MPa; times F, {cpo['value']:.4f} MPa [H, S].</p>
<p>Modified B31G: flow stress 358.5 + 68.948 (10 ksi) = {cpm['flow_stress_mpa']:.3f} MPa; M = (1 + 0.6275 &times; 10 &minus; 0.003375 &times; 10²)<sup>0.5</sup> = 6.9375<sup>0.5</sup> = {cpm['bulging_factor']:.6f}; defect-free 2 &times; {cpm['flow_stress_mpa']:.3f} &times; 12.7 / 508 = {cpm['defect_free_pressure_mpa']:.4f} MPa; failure = {cpm['defect_free_pressure_mpa']:.4f} &times; (1 &minus; 0.34) / (1 &minus; 0.34 / {cpm['bulging_factor']:.6f}) = {cpm['failure_pressure_mpa']:.4f} MPa; times F, {cpm['value']:.4f} MPa [H, S].</p>
<p>DNV-RP-F101 Part B: Q = (1 + 0.31 &times; 10)<sup>0.5</sup> = 4.1<sup>0.5</sup> = {cpf['bulging_factor']:.6f}; defect-free 2 &times; 12.7 &times; 455 / (508 &minus; 12.7) = {cpf['defect_free_pressure_mpa']:.4f} MPa; capacity = {cpf['defect_free_pressure_mpa']:.4f} &times; 0.6 / (1 &minus; 0.4 / {cpf['bulging_factor']:.6f}) = {cpf['failure_pressure_mpa']:.4f} MPa; times F1 0.9 and F2 0.72, {cpf['value']:.4f} MPa [H, S]. The spread is {cp['spread_ratio']:.4f}, and DNV-RP-F101 Part B is the most onerous. Its SMTS basis and lower bulging factor raise the capacity, and F1 = 0.9 then brings it below both B31G rows [H].</p>
<p>At an MAOP of 11.4 MPa, between the DNV row and both B31G rows, only the DNV row fails. At d/t 0.82 (depth 10.414 mm, MAOP 5 MPa), both B31G verdicts are withheld because the depth is past their 0.80 limit (“{esc(next(n for n in cpd['ASME B31G (2012), original']['notes'] if 'validity' in n))}”); DNV-RP-F101 (limit 0.85) gives {cpd['DNV-RP-F101 (2010), Part B']['value']:.4f} MPa, a fail. Table 24 lists the rows. The flow stresses, bulging factors, F1 and the validity limits are those recorded in <code>asset_integrity.corroded_pipe</code> and <code>dnv_rp_f101</code>; the ASME B31G (2012) and DNV-RP-F101 (2010) editions were not reopened in this revision [S].</p>
<h3>5.11 Mooring line tension fatigue (revision M)</h3>
<p>Case: one 76 mm stud-link chain, a constant tension range of 100 kN (double amplitude), 1 &times; 10<sup>6</sup> cycles a year for 20 years (2 &times; 10<sup>7</sup> cycles), adjacent fatigue damage ratio d<sub>F</sub> = 0.5, not inspected ashore, API RP 2SK (2005) chosen [H].</p>
<p>API RP 2SK (2005) 6.2.1, Table 3: the reference breaking strength is that of ORQ common chain of the same size, 0.0211 &times; 76² &times; (44 &minus; 0.08 &times; 76) = {mfa['reference_breaking_strength_kn']:.3f} kN (API Spec 2F); R = 100 / {mfa['reference_breaking_strength_kn']:.3f} = {mfa['load_variable']:.6f}; N = 1000 R<sup>&minus;3</sup> = {mfa['cycles_to_failure']:.4e}; damage 2 &times; 10<sup>7</sup> / N = {mfa['miner_damage']:.4f}; with the life factor 3 of 7.5, utilisation {mfa['value']:.4f} (pass) [H, S].</p>
<p>DNV-OS-E301 (2008/2009) Ch.2 Sec.2 F102, F201 and Table F1: the nominal area of a chain is two bars, 2 &times; &pi; &times; 76² / 4 = {mfe['nominal_area_mm2']:.3f} mm²; s = 100 000 / {mfe['nominal_area_mm2']:.3f} = {mfe['load_variable']:.6f} MPa; n<sub>c</sub> = 1.2 &times; 10<sup>11</sup> s<sup>&minus;3</sup> = {mfe['cycles_to_failure']:.4e}; damage {mfe['miner_damage']:.4f}; &gamma;<sub>F</sub> = 5 at d<sub>F</sub> &le; 0.8 (F402), utilisation {mfe['value']:.4f} (fail) [H, S]. The spread is {mf['spread_ratio']:.4f} and the verdict changes. The damages differ by only {mfe['miner_damage'] / mfa['miner_damage']:.4f}; the factor on damage (5 against 3) gives most of the spread [H].</p>
<p>The DNVGL-OS-E301 (2018) row uses the same curve but is not compared: “{esc(mf18)}”. At d<sub>F</sub> = 0.9, &gamma;<sub>F</sub> = 5 + 3 &times; (0.9 &minus; 0.8) / 0.2 = {mfh['fatigue_safety_factor']:.4g} and the 2009 utilisation is {mfh['value']:.4f}. For a connecting link API Table 3 gives a curve, while the DNV rows report “{esc(mfl)}”. Table 25 lists the rows. The curve constants and the ORQ formula are those held in <code>mooring_fatigue.curves</code>; API RP 2SK (2005), API Spec 2F and DNV-OS-E301 (2008/2009) were not reopened in this revision [S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/code_sensitivity/</code> asserts every registered comparison against its source functions; <code>test_towline_codes.py</code> asserts the three factors, and <code>test_wind_basis.py</code> now refuses boolean, text and missing wind inputs. <code>test_berthing_energy_codes.py</code> asserts the berthing methods by hand and the F7 listing of a method outside its table; <code>tests/reporting/test_code_sensitivity_berthing_report_7108.py</code> repeats the section 5.5 arithmetic on the delivered results and on a fresh run. <code>test_morison_codes.py</code> works the Morison rows from the closed forms, and <code>tests/reporting/test_code_sensitivity_morison_report_7108.py</code> repeats section 5.6 to a relative 1e-7 on the delivered results and on a fresh run. <code>test_bracelet_anode_codes.py</code> works the bracelet masses by hand, and <code>tests/reporting/test_code_sensitivity_bracelet_report_7108.py</code> repeats section 5.7 and the Table 20 sweep on the delivered results and on a fresh run. <code>tests/reporting/test_code_sensitivity_viv_report_7108.py</code> repeats section 5.9 from the closed forms on the delivered results and on a fresh run; it failed on the revision I builder (4 failed). <code>tests/reporting/test_code_sensitivity_corroded_pipe_report_7108.py</code> repeats section 5.10 from the closed forms on the delivered results and on a fresh run; it failed on the revision J builder (4 failed). <code>tests/reporting/test_code_sensitivity_mooring_fatigue_report_7108.py</code> repeats section 5.11 from the closed forms on the delivered results and on a fresh run; it failed on the revision L builder (4 failed). <code>tests/reporting/test_code_sensitivity_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The independent arithmetic uses the factors in <code>tug.towline</code>. Agreement with the original DNV and ABS clauses is not established because the editions were unavailable for review.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Code</th><th>Class factor [-]</th><th>Required MBL [t]</th><th>150 t line</th><th>Ratio to chosen</th><th>Main cause</th><th>Basis returned</th></tr></thead><tbody>{code_rows}</tbody></table>
<p class="caption">Table 8. Towline comparison at a 60 t bollard pull, DNVGL-RU-SHIP 2020 chosen.</p>
<table><thead><tr><th>Bollard pull [t]</th>{"".join(f"<th>{esc(c)} [t]</th>" for c in labels)}<th>Spread</th><th>Lowest</th><th>Most onerous</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 9. Required minimum breaking load over bollard pull, dynamic factor 1.0. The DNV 2010 factor is continuous at 40 t (3.0) and 90 t (2.2).</p>
<table><thead><tr><th>Code</th><th>Rate [mm/yr]</th><th>Coating credit [yr]</th><th>Required allowance [mm]</th><th>{provided:.3f} mm allowance</th><th>Ratio to chosen</th><th>Main cause</th></tr></thead><tbody>{splash_rows}</tbody></table>
<p class="caption">Table 10. Assumed splash-zone rules at a 25-year design life, thin coating, NORSOK M-001 chosen.</p>
<table><thead><tr><th>Design life [yr]</th><th>Coating</th>{"".join(f"<th>{esc(c)} [mm]</th>" for c in splash_labels)}<th>Spread</th><th>Most onerous</th></tr></thead><tbody>{splash_sweep}</tbody></table>
<p class="caption">Table 11. Splash-zone allowance under the assumed rules. The DNV-OS-J101 calculation uses the same credit for both coatings.</p>
<table><thead><tr><th>Code</th><th>KL/r [-]</th><th>Column strength over yield [-]</th><th>Safety or partial factor [-]</th><th>Load factor [-]</th><th>Axial stress [MPa]</th><th>Allowable or design stress [MPa]</th><th>Utilisation [-]</th><th>Verdict</th><th>Ratio to chosen</th><th>Main cause</th></tr></thead><tbody>{tube_rows}</tbody></table>
<p class="caption">Table 12. Tubular column at a 20 m effective length and 4500 kN unfactored, API RP 2A-WSD chosen.</p>
<table><thead><tr><th>Effective length [m]</th>{"".join(f"<th>{esc(c)} [-]</th>" for c in tube_labels)}<th>Spread</th><th>Most onerous</th><th>Verdict changes</th></tr></thead><tbody>{tube_sweep}</tbody></table>
<p class="caption">Table 13. Column utilisation over effective length at 4500 kN unfactored.</p>
<table><thead><tr><th>Code</th><th>Total load factor [-]</th><th>Stress limit over yield [-]</th><th>Design tension [kN]</th><th>Design stress [MPa]</th><th>Allowable stress [MPa]</th><th>Utilisation [-]</th><th>Verdict</th><th>Ratio to chosen</th><th>Main cause</th></tr></thead><tbody>{lift_rows}</tbody></table>
<p class="caption">Table 14. Lift-point net-section tension for a 40 t offshore lift on one lift point, 4000 mm2, S355, DNV 2.7-3 R60 chosen.</p>
<table><thead><tr><th>Gross mass [t]</th>{"".join(f"<th>{esc(c)} [-]</th>" for c in lift_labels)}<th>Spread</th><th>Most onerous</th><th>Verdict changes</th></tr></thead><tbody>{lift_sweep}</tbody></table>
<p class="caption">Table 15. Lift-point utilisation over gross mass, 4000 mm2 net section, S355, offshore, R60. The N001 dynamic factor falls across the sweep. The assumed R60 design factor decreases as mass rises to 50 t and stays at 2.2 thereafter. The API factor is constant.</p>
<table><thead><tr><th>Method</th><th>Velocity [m/s]</th><th>Cm [-]</th><th>Ce [-]</th><th>Cs Cc Cg [-]</th><th>Normal energy [kNm]</th><th>Abnormal or partial factor [-]</th><th>Capacity divisor [-]</th><th>Fender energy needed [kNm]</th><th>{bi['fender_rated_energy_knm']:.0f} kNm fender</th><th>Ratio to chosen</th><th>Main cause</th></tr></thead><tbody>{berth_rows}</tbody></table>
<p class="caption">Table 16. Fender rated energy needed for a 50,000 t (40,000 DWT) bulk carrier at an open berth, keel clearance 0.3 of the draught, quarter-point contact, PIANC WG33 (2002) chosen.</p>
<table><thead><tr><th>Water depth [m]</th><th>Keel clearance over draught [-]</th>{"".join(f"<th>{esc(c)} [kNm]</th>" for c in berth_labels)}<th>Spread</th><th>Most onerous</th><th>Verdict changes</th></tr></thead><tbody>{berth_sweep}</tbody></table>
<p class="caption">Table 17. Fender rated energy needed over water depth, draught 11 m, {bi['fender_rated_energy_knm']:.0f} kNm fender. The keel-clearance Cm of PIANC 2002, WG211, EAU and ROM falls from 1.8 to 1.5 between 0.1 and 0.5; BS 6349-4 does not depend on depth; the UFC Cm falls with (T/d)^3.5.</p>
<p>The <a href="results.json">result file</a> records Morison shears and their ratios to 13 significant digits to keep numerical integration roundoff out of the report. The calculation retains full precision.</p>
<table><thead><tr><th>Code</th><th>u<sub>m</sub> [m/s]</th><th>F<sub>k</sub> [-]</th><th>Blockage [-]</th><th>KC [-]</th><th>Re [-]</th><th>C<sub>d</sub> [-]</th><th>C<sub>m</sub> [-]</th><th>Drag only [N]</th><th>Inertia only [N]</th><th>Maximum base shear [N]</th><th>Ratio to chosen</th><th>Main cause</th></tr></thead><tbody>{morison_rows}</tbody></table>
<p class="caption">Table 18. Morison maximum base shear on a 1.5 m vertical cylinder in 40 m, Airy wave 5 m and 9 s with 0.6 m/s current, DNV-RP-C205 chosen (revision G).</p>
<table><thead><tr><th>Edition</th><th>i<sub>cm</sub> [A/m²]</th><th>f<sub>cm</sub> linepipe [-]</th><th>f<sub>cm</sub> field joint [-]</th><th>ε [Ah/kg]</th><th>u [-]</th><th>I<sub>cm</sub> [A]</th><th>I<sub>cf</sub> [A]</th><th>Net mass [kg]</th><th>180 kg</th><th>Ratio to chosen</th><th>Main cause</th></tr></thead><tbody>{bracelet_rows}</tbody></table>
<p class="caption">Table 19. Net bracelet anode mass for a 10 km, 323.9 mm coated pipeline, non-buried, 60 degC, 25 years, DNV-RP-F103 (2010) chosen (revision H).</p>
<table><thead><tr><th>Fluid temperature [degC]</th>{"".join(f"<th>{esc(c)} [kg]</th>" for c in bracelet_labels)}<th>Spread</th><th>Most onerous</th><th>Verdict changes</th></tr></thead><tbody>{bracelet_sweep}</tbody></table>
<p class="caption">Table 20. Net bracelet anode mass over fluid temperature, same pipeline, 180 kg provided.</p>
<table><thead><tr><th>Method</th><th>&sigma;<sub>E</sub> [MPa]</th><th>Slenderness [-]</th><th>f<sub>k</sub> [MPa]</th><th>f<sub>d</sub> [MPa]</th><th>Utilisation [-]</th><th>Verdict</th><th>Ratio to chosen</th></tr></thead><tbody>{plate_rows}</tbody></table>
<p class="caption">Table 21. Unstiffened 800 x 15.000 mm plate, f<sub>y</sub> 355 MPa, 200 MPa compression, &gamma;<sub>M</sub> 1.15, DNV-RP-C201 chosen (revision I).</p>
<table><thead><tr><th>t [mm]</th><th>b/t [-]</th><th>DNV Classification Note 30.1 [-]</th><th>DNV-RP-C201 [-]</th><th>Spread</th><th>Verdict changes</th></tr></thead><tbody>{plate_sweep}</tbody></table>
<p class="caption">Table 22. Plate utilisation over thickness, same plate and load.</p>
<table><thead><tr><th>Direction</th><th>Method</th><th>Onset V<sub>R</sub> [-]</th><th>V<sub>R</sub> [-]</th><th>Onset current [m/s]</th><th>Utilisation [-]</th><th>Verdict</th><th>Ratio to chosen</th></tr></thead><tbody>{viv_rows}</tbody></table>
<p class="caption">Table 23. Free-span VIV onset, 323.9 x 15.9 mm pinned-pinned span of 25 m, 0.6 m/s current, gap 0.5 m, damping 0.01, DNV-RP-F105 chosen (revision J).</p>
<table><thead><tr><th>Method</th><th>Flow stress [MPa]</th><th>Bulging factor [-]</th><th>Defect-free [MPa]</th><th>Failure [MPa]</th><th>Modelling factor [-]</th><th>Allowable [MPa]</th><th>Ratio to chosen</th><th>MAOP 11.4 MPa</th><th>d/t 0.82, MAOP 5 MPa</th></tr></thead><tbody>{corroded_rows}</tbody></table>
<p class="caption">Table 24. Corroded pipe allowable pressure, 508 x 12.700 mm pipe, defect 5.08 mm deep and 254 mm long, SMYS 358.5 MPa, SMTS 455 MPa, F 0.72, modified B31G chosen (revision K).</p>
<table><thead><tr><th>Code</th><th>Load variable</th><th>Cycles to failure</th><th>Miner damage [-]</th><th>Safety factor [-]</th><th>Utilisation [-]</th><th>Ratio to chosen</th><th>Verdict</th></tr></thead><tbody>{mooring_rows}</tbody></table>
<p class="caption">Table 25. Mooring line tension fatigue, one 76 mm stud-link chain, 100 kN tension range, 1e6 cycles a year for 20 years, d<sub>F</sub> 0.5, API RP 2SK (2005) chosen (revision M). The API load variable is R over the ORQ breaking strength; the DNV one is the nominal stress in MPa.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> The five <code>wind_basis</code> inputs must be positive finite numbers. The wind comparison rejects an unresolved averaging conversion or a non-positive or non-finite force [S, T].</li>
<li><b>F2, fixed.</b> The pipe comparisons now check numeric inputs before unit conversion. Previously a boolean could enter the calculation as a pressure. <code>required_wall_thickness</code> checks the zone and requires internal pressure to exceed external pressure. <code>propagating_buckle</code> also checks numeric inputs. Two entries, <code>on_bottom_stability</code> and <code>tubular_joints</code>, have no codes and refuse comparison [S, T].</li>
<li><b>F3, fixed.</b> The result and its steps use the same relative tolerance of 1e-9. Round-off alone no longer sets <code>cause_not_separable</code> [S, T].</li>
<li><b>F4, fixed.</b> If the chosen code gives no verdict, <code>verdict_changes</code> still records disagreement among comparable codes. The list of verdicts differing from the chosen code stays empty [S, T].</li>
<li><b>F5, tie.</b> At 120 t, DNV 2020 and ABS both require 240 t (Table 9). The API returns the first listed code for a tied minimum or maximum, here DNV 2020 for the minimum [S, T].</li>
<li><b>F6, open.</b> A thick coating above 17.5 years gets (life - 10) x 0.4 mm with no minimum: 4.000 mm at 20 years (Table 11), below the 5 mm thin-coating minimum. Whether NORSOK M-001 4.3.4 sets a thick-coating minimum is not established; the register holds none (to verify). The rule lives in <code>corrosion_allowance.allowance</code>, not in the adapter [S, T].</li>
<li>The splash adapter refuses boolean, NaN and infinite inputs through the shared finite-number check, a coating other than thin or thick and a coating credit outside 0 to the design life; this revision found no defect in it [S].</li>
<li>The tubular_column adapter runs EN 1993-1-1 for class 1 to 3 tubes only. Both checks use the same Young's modulus (210 000 MPa by default against API's own 29 000 ksi, 199 948 MPa). For hot-finished S460NH and S460NLH, 440 MPa applies above 16.000 mm through 40.000 mm. These tubes use curve a0. Cold-formed tubes use curve c. A named grade requires the product minimum for the wall thickness. Automatic selection infers the grade and labels the assumption [S, T, P].</li>
<li>The lift_point adapter refuses an unknown location or operational class and a non-positive (or boolean, NaN or infinite) mass, net area or yield. It compares one lift point carrying the whole lift and net-section tension only. This revision found no defect in it [S].</li>
<li><b>F8, fixed.</b> The C205 pure in-line screen in <code>viv_screening</code> withholds utilisation and verdict above K<sub>S</sub> 1.8. At damping 0.1 the shared K<sub>S</sub> is {vv['c205_il_damping_0_1']['characteristic_ks']:.4f}. The limit follows <code>viv_lock_in_bands</code>. The attribution to DNV-RP-C205 (October 2010) Sec. 9.6.3.2 is assumed [S, T].</li>
<li><b>F7, fixed.</b> A ship outside one method's own table made the whole berthing comparison raise. A 2,400 DWT coaster is below the 5,000 DWT start of the EAU velocities. The runner now raises <code>NotAvailable</code> with the method's reason, so that method is listed and the others are compared. <code>check_inputs</code> refuses the case errors common to every method (no keel clearance, a first contact off the ship or on the far end) before any method runs, so they are never hidden as one unavailable method. A chosen method that cannot run the case still raises [S, T].</li>
<li>The berthing adapter applies no coefficient of its own; each method keeps its own velocity, added mass and factor. The PIANC 2002, BS 6349-4 and Ueda velocities come from <code>navigation</code> and the others from <code>condition</code>, so the two inputs must describe the same approach. The UFC Cm reads the Cb in F as the berthing coefficient (the printed wording); the block-coefficient reading (F = 0.9 here) would change the UFC result and is not compared [S].</li>
<li>The corroded_pipe adapter refuses a non-positive (or boolean, NaN or infinite) input, a defect as deep as the wall, a design factor above 1 and SMTS below SMYS. Above d/t 0.80, B31G withholds numerical passes and retains failures. This revision found no defect in it [S].</li>
<li>The mooring_line_fatigue adapter refuses an unknown component, a non-positive (or boolean, NaN or infinite) diameter, tension range, cycle rate or life, a mean load ratio outside [0, 1) and a d<sub>F</sub> outside [0, 1]. It applies one constant-amplitude block. This revision found no defect in it [S].</li>
<li>NOT_EVALUATED: independent verification of NORSOK M-001 Rev. 4 (2004) 4.3.4 and DNV-OS-J101 (2007) Sec. 11 B200. The clause status in the splash results records the register's earlier check.</li>
<li>NOT_EVALUATED: the API RP 2SK (2005) Table 3 constants, the ORQ breaking strength of API Spec 2F and the DNV-OS-E301 (2008/2009) Table F1 constants and F402 factor against the printed editions (held by <code>mooring_fatigue.curves</code> and the adapter; the editions were not reopened), the DNVGL-OS-E301 (2018) fatigue safety factor (not public), wire rope and connecting-link rows, fibre ropes, out-of-plane bending and variable-amplitude spectra.</li>
<li>NOT_EVALUATED: the B31G flow stresses, bulging factors and the 0.80 limit against ASME B31G (2012), and F1 = 0.9, the 0.85 limit and the Part B equation against DNV-RP-F101 (2010) (held by <code>asset_integrity</code>; the editions were not reopened), RSTRENG, Part A partial factors, interacting or complex defects and combined loads.</li>
<li>NOT_EVALUATED: the berthing coefficients against the PIANC WG33 (2002), WG211 (2024), BS 6349-4, EAU 2012, ROM 2.0-11, UFC 4-152-01 and IS 4651-3 texts (held by <code>hydrodynamics.fender_design</code>, partly from vendor manuals and background papers; the WG211 final guideline tables and the EAU 2012 text were not read), fender reaction, hull pressure and the catalogue fender factors.</li>
<li>NOT_EVALUATED: the F103 current densities, coating breakdown constants, anode capacity and utilisation against the printed DNV-RP-F103 (2010), DNVGL-RP-F103 (2019) and DNV-RP-B401 tables (held in <code>cathodic_protection.f103_tables</code> with the table numbers named in section 5.7; the printed editions were not read for this revision), the final current demand check by anode resistance, other field-joint systems, concrete-coated lines and heated anodes.</li>
<li>NOT_EVALUATED: the Morison coefficients and factors against the DNV-RP-C205, API RP 2A-WSD and ISO 19902 texts (held in the <code>wave_loads</code> and <code>current_loads</code> registers; every wave clause there is "to verify" except C<sub>DS</sub>), the DNV ψ at KC ≥ 12 (a figure not held), the API KC adjustment, stream-function waves and a cross-solver check.</li>
<li>NOT_EVALUATED: the lifting factors of DNVGL-ST-N001, DNV 2.7-3 and API RP 2A-WSD against their editions (held by <code>lifting_lug.code_checks</code>; the editions were not available for review), lifts on more than one lift point, bending and weld checks.</li>
<li>NOT_EVALUATED: which code applies to a project, the equation forms of API RP 2A-WSD 3.2.2 and EN 1993-1-1 6.3.1.2 against the editions (held by the engine functions; the editions were not available for review), the rule factors against the rule texts (held by <code>tug.towline</code>), the dynamic factor for a given speed or sea state, and the line's condition and splice efficiency.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Later work could list every tied code, settle F6 from the NORSOK M-001 text and extend the review to the other adapters named in section 2.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source, including the rule, edition and clause named in <code>src/digitalmodel/tug/towline.py</code>, in <code>src/digitalmodel/corrosion_allowance/data/corrosion_basis_register.yml</code>, in <code>src/digitalmodel/lifting_lug/code_checks.py</code>, in <code>src/digitalmodel/hydrodynamics/fender_design.py</code> and in <code>src/digitalmodel/cathodic_protection/f103_tables.py</code>; digests below.</li>
<li>[T] The test files named in section 6.</li>
<li>[P] <a href="https://www.steel-sci.com/assets/downloads/High-Strength-Steel-and-Execution-Guide-P432.pdf#page=38">SCI P432, Tables 3.4 and 3.5</a> gives the product strengths. <a href="https://spiral.imperial.ac.uk/server/api/core/bitstreams/9f261a97-7daf-4d7e-b9a5-47946385d64f/content#page=43">Meng and Gardner, Table 7</a> lists the EC3 curves by grade and production route.</li>
</ul>
<p>Delivery files: <a href="results.json">calculation results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Confirm the hot-finished product strength above 65.000 mm before extending named grade checks. Automatic selection at 430 MPa through 80.000 mm remains an assumption beyond that limit.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Code sensitivity module report

The [module report](index.html) reviews the entry point and the comparison
rules of `{PACKAGE}` and works eleven comparisons by hand: the towline (three
class rules at a 60 t bollard pull and a 150 t line, one verdict that changes),
the splash-zone corrosion allowance (NORSOK M-001 and the DNV-OS-J101 rate
bounds for a 25-year structure and an 8 mm allowance) and a tubular column
(API RP 2A-WSD 3.2.2 and EN 1993-1-1 6.3.1.2 for a 610 x 20.000 mm tube at
20 m and 4500 kN, one verdict that changes), and a lift-point member in tension
(DNVGL-ST-N001, DNV 2.7-3 and API RP 2A-WSD for a 40 t offshore lift on a
4000 mm2 net section, one verdict that changes), and the fender energy a berth
needs (six berthing methods for a 50,000 t bulk carrier and a 700 kNm fender,
one verdict that changes), and the Morison base shear on a vertical cylinder
(DNV-RP-C205, API RP 2A-WSD and ISO 19902 for a 1.5 m cylinder in 40 m with a
5 m, 9 s wave and 0.6 m/s current; spread 1.6185), and the net bracelet anode
mass on a coated pipeline (DNV-RP-F103 2010 and 2019 for a 10 km, 323.9 mm line
at 60 degC and 180 kg provided, one verdict that changes; spread 1.25), and an
unstiffened plate in compression (DNV-RP-C201 and the Classification Note 30.1
method for an 800 x 15.000 mm plate at 200 MPa, one verdict that changes; spread
1.1460), and the free-span VIV onset (DNV-RP-F105 and DNV-RP-C205 for a 25 m
323.9 mm span in 0.6 m/s current; in line both fail, cross flow both pass; spreads
1.1 and 1.2, the onset safety factors. F8 is fixed), and the corroded pipe allowable
pressure (original and modified B31G and DNV-RP-F101 Part B for a 508 x 12.700 mm
pipe with a defect at d/t 0.4; spread 1.0315; at MAOP 11.4 MPa only the DNV row
fails), and the mooring line tension fatigue (API RP 2SK and DNV-OS-E301 2008/2009
for one 76 mm stud-link chain at a 100 kN range, 2e7 cycles; API 0.608 passes, DNV
1.116 fails; spread 1.8355). The sweeps show how the results and their spread
change with pull, design life, effective length, gross mass, water depth, fluid temperature and plate thickness.
Section 8 covers wind and pipe input checks, comparison fixes and limits.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_code_sensitivity_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_code_sensitivity_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts to a directory path and bind their bytes in a manifest."""
    from digitalmodel.common import validate

    data = calculate()
    # Quadrature varies by a few ulps across platforms. Round only the
    # reported nonnegative shears and ratios, after all comparisons.
    morison = data["morison"]
    for row in [*morison["codes"], morison["lowest"], morison["highest"], morison]:
        for key in ("value", "drag_only_n", "inertia_only_n", "ratio_to_chosen", "spread_ratio"):
            if key in row:
                row[key] = float(f"{validate.non_negative(key, row[key]):.13g}")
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
