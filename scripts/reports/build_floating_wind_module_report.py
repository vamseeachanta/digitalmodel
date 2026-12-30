# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the floating_wind module report: LCOE/TOTEX economics core, its
reliability and scaling drivers, and the concept screen on a spar and a
semi-submersible and a TLP (#7105)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/floating_wind"
MODULE = "economics"
OUT = "docs/reports/modules/floating_wind"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the floating_wind economics core: code "
        "review, a synthetic project worked by closed-form annuities, the "
        "packaged base case and a discount-rate sweep. The engine read a "
        "boolean as a count (design_life_years=True gave a one-year life and "
        "$1,989.78/MWh for the base case) and accepted infinite inputs (an "
        "infinite turbine rating gave a NaN LCOE). Both are now refused."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds the reliability and scaling drivers: a 50 % failure-rate "
        "reduction and a 10 MW to 20 MW re-costing of the synthetic project, "
        "both worked by closed-form annuities (H8, H9), and the packaged "
        "calibration points as regression values. Two defects are fixed. "
        "scale_economics did not validate the scaled project: "
        "turbine_count=True gave one turbine and $1,395.62/MWh for the base "
        "case, 33.5 turbines were accepted, an infinite rating gave a NaN LCOE "
        "and a zero rating raised ZeroDivisionError (F6). ReliabilityScenario "
        "read failure_rate_reduction=True as a 100 % reduction (F7)."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Adds the concept screen (floaters and screening): a synthetic spar "
        "with the IEA 15 MW topside, its hydrostatics, natural periods and the "
        "four screening checks worked by hand (H10). Three defects are fixed. "
        "LoadCase accepted an infinite peak period, which gave a dynamic "
        "amplification of 1.0 and passed the motion check, and read tp_s=True "
        "as 1 s (F8). ScreeningCriteria accepted a reversed or NaN modal band, "
        "which let natural periods inside the band pass, infinite limits, "
        "which made a check vacuous, and a mooring stiffness without an "
        "allowable offset, which skipped the offset check (F9). An empty "
        "load-case list raised a bare min() error (F10)."
    ),
}, {
    "revision": "D", "date": "2026-12-25",
    "change": (
        "Adds the semi-submersible floater: a synthetic three-column semi with "
        "the IEA 15 MW topside, its waterplane, KB, BM, KG, GM, natural periods "
        "and the four screening checks worked by hand (H11). Two defects are "
        "fixed. SemiSubmersible accepted infinite dimensions, masses and "
        "coefficients, which gave a NaN or infinite GM or period while feasible "
        "stayed True, and read column_diameter=True as a 1 m column (F12). It "
        "accepted columns that overlap on their ring, which counts the shared "
        "waterplane and volume twice (F13)."
    ),
}, {
    "revision": "E", "date": "2026-12-25",
    "change": (
        "Adds the tension-leg platform: a synthetic four-column TLP with the "
        "IEA 15 MW topside, its waterplane, KB, BM, KG, GM and the tendon "
        "heave and pitch periods worked by hand (H12). TLP had the F12 "
        "defects: it accepted infinite dimensions, masses and tendon "
        "stiffness, and read a boolean as 1; both are now refused (F14, TLP "
        "part). The tendon periods use a fixed 1.3 mass factor and a pitch "
        "radius of gyration of 0.45 x 2R that the source does not cite (F15)."
    ),
}, {
    "revision": "F", "date": "2026-12-25",
    "change": (
        "Adds the barge floater: a synthetic 60 m x 50 m x 10 m barge with "
        "the IEA 15 MW topside, its waterplane, KB, BM, KG, GM and natural "
        "periods worked by hand (H13). Spar, Barge and TurbineTopside had the "
        "F12 defects: they accepted infinite dimensions, masses and "
        "coefficients, and read a boolean as 1; all three now refuse both "
        "(F14, rest). The barge takes KB = T/2 and scales the box waterplane "
        "inertia by the waterplane coefficient for every block coefficient, "
        "which the source does not justify (F16)."
    ),
}, {
    "revision": "G", "date": "2026-12-25",
    "change": (
        "Adds the cost-driver sweep: two lever changes on the synthetic "
        "project (substructure CAPEX -25 %, capacity factor 0.45), each "
        "worked by hand (H14). apply_change copied the project without "
        "validation, so a capacity factor of 1.5 or a discount rate of 0 was "
        "computed and an infinite scale gave an infinite LCOE (F17); a boolean "
        "lever was read as 1 (F18); an integer field was rounded, so design "
        "life 25 x 1.01 stayed 25 years without a note (F19). All three are "
        "now refused."
    ),
}, {
    "revision": "H", "date": "2026-12-25",
    "change": (
        "Adds the trade space: the Pareto front over steel mass and governing "
        "margin of a six-variant spar sweep, checked against an independent "
        "non-dominated filter, and the parameter correlations, checked against "
        "the Python statistics module (H15). pareto_front with an objective key "
        "that no record holds returned every variant as the front (F20), and "
        "correlation_map dropped an unknown column without a note (F21). Both "
        "are now refused."
    ),
}, {
    "revision": "I", "date": "2026-12-25",
    "change": (
        "Adds tradespace_economics: the LCOE of each revision H spar variant, with "
        "substructure CAPEX scaled by steel mass against the 3,000 t mean, worked by "
        "hand (H16), and the front over LCOE and governing margin. A NaN reference "
        "steel mass gave a NaN LCOE and an infinite one dropped the substructure "
        "CAPEX without a note (F22); pareto_front_with_lcoe with an objective key "
        "that no record holds returned every variant as the front (F23), the defect "
        "F20 fixed in tradespace. Both are now refused."
    ),
}, {
    "revision": "J", "date": "2026-12-25",
    "change": (
        "Adds economics_report: the LCOE/TOTEX data sheet of the synthetic project, "
        "every CAPEX and TOTEX cell recomputed from closed forms (H17). The sheet "
        "printed any LCOEResult under any project: the packaged base-case result "
        "rendered under the synthetic project's inputs with a headline of "
        "$184.0/MWh against the project's own 126.9 $/MWh (F24). A result that "
        "compute_lcoe(econ) does not reproduce is now refused."
    ),
}, {
    "revision": "K", "date": "2026-12-25",
    "change": (
        "Adds economics_workflow: the router summary of the synthetic project "
        "equals the closed-form annuities of H1 to the printed precision (H18). "
        "A key under floating_wind_economics that no part of the workflow reads "
        "was ignored, so a misspelt reliablity block ran the case without the "
        "scenario (F25); an empty reliability block or a sensitivities block "
        "that is not a list was skipped or failed on its keys (F26). Both are "
        "now refused with a ValueError."
    ),
}, {
    "revision": "L", "date": "2026-12-25",
    "change": (
        "Adds an optional centre column to SemiSubmersible: the revision D semi "
        "with a 10 m centre column, worked by hand (H19). Before this revision a "
        "centre_column_diameter was dropped without a note and the semi was "
        "screened without it; it now enters the waterplane, the volume and the "
        "own-section inertia, and a centre column that overlaps the ring columns "
        "is refused (F14, semi centre column). Heave plates stay open."
    ),
}, {
    "revision": "M", "date": "2026-12-25",
    "change": (
        "Adds the qualification gate: three synthetic concepts scored on the "
        "packaged criteria and ranked, worked by hand (H20). Four defects are "
        "fixed. trl_to_maturity read True as TRL 1, returned NaN for a NaN TRL "
        "and took a fractional TRL (F27). A criterion weight of inf gave a NaN "
        "score with a not_qualified verdict, and a boolean weight was read as 1 "
        "(F28). A boolean maturity score or threshold was read as 1.0 (F29). A "
        "score key that no criterion reads was ignored, so a misspelt key "
        "scored 0 without a note (F30). Each is now refused."
    ),
}, {
    "revision": "N", "date": "2026-12-25",
    "change": (
        "Adds the standardisation lever: the synthetic project on the packaged "
        "learning curve at 400 cumulative units (two doublings, factor 0.81) "
        "with a 10 % standardisation discount, worked by hand (H21). Three "
        "defects are fixed. LearningCurve.factor took a NaN count (NaN CAPEX), "
        "an infinite count (zero CAPEX) and True as one unit (F31). A boolean "
        "learning rate, reference count or discount fraction was read as a "
        "number, and an infinite reference count passed construction and "
        "failed later with a ZeroDivisionError (F32). A component named twice "
        "in a discount took the discount twice (F33). Each is now refused."
    ),
}, {
    "revision": "O", "date": "2026-12-25",
    "change": (
        "Adds the elastic catenary of fowt_static_checks: one synthetic line "
        "with part of it on the seabed, at touchdown and fully suspended, "
        "checked against an integration of the line equations (H22). One "
        "defect is fixed. catenary_endpoint and solve_catenary read a boolean "
        "as 1 (True as H gave a 300.014 m span for a 1 N tension), and inputs "
        "whose spans overflow raised OverflowError or returned NaN spans (F34). "
        "Each is now refused with ValueError."
    ),
}, {
    "revision": "P", "date": "2026-12-25",
    "change": (
        "Adds the mooring stiffness of a whole fowt_static_checks model: a "
        "synthetic three-line spread 120 deg apart, each line the revision O "
        "line with 300 m on the seabed, worked by hand from the closed-form "
        "catenary partials (H23). One defect is fixed. mooring_stiffness took a "
        "zero, negative or boolean finite-difference step or angle: a zero "
        "step gave a NaN stiffness and True was read as 1 m (F35). Each is now "
        "refused with ValueError, and a NaN or infinite step is refused with a "
        "message about the step."
    ),
}, {
    "revision": "Q", "date": "2026-12-25",
    "change": (
        "Adds the still-water equilibrium of a whole fowt_static_checks model: "
        "the revision P spread with its anchors set so that each line carries "
        "H 1,000 kN and V 500 kN at a heave of -2 m, and the hull mass from the "
        "heave balance by hand (H24). One defect is fixed. equilibrium took "
        "steps=0 and failed with UnboundLocalError, read a boolean steps, "
        "thrust or tilt as 1, accepted a repeated or out-of-range degree of "
        "freedom, and passed a NaN thrust to the line solver (F36). Each is now "
        "refused with ValueError naming the input."
    ),
}, {
    "revision": "R", "date": "2026-12-25",
    "change": (
        "Adds the full 6x6 mooring stiffness of the revision P spread, every "
        "entry checked against a closed-form linearisation of the lines, with "
        "heave and yaw also in closed form (H25). One defect is fixed. "
        "mooring_stiffness took the finite-difference step in place on q0, so "
        "an all-zero integer q0 truncated every step to zero and returned an all-zero "
        "stiffness; a boolean q0 was read as numbers, a wrong shape raised "
        "IndexError or TypeError and a NaN position failed inside the line "
        "solver (F37). An integer q0 is now taken as floats and the others are "
        "refused with ValueError naming q0."
    ),
}, {
    "revision": "S", "date": "2026-12-25",
    "change": (
        "Adds the equilibrium under a steady thrust of a whole "
        "fowt_static_checks model: the revision P spread pushed in surge by "
        "200 kN at a 100 m hub, checked against an independent bisection solve "
        "of the surge balance with its own catenary inversion (H26), and a "
        "1 kN thrust against T / K11. One defect is fixed. equilibrium took the "
        "hub without a check: a NaN, infinite or boolean hub was accepted and a "
        "surge-only solve returned an offset as if it were valid, and a text or "
        "wrong-length hub failed inside NumPy (F38). A list or integer hub is "
        "now taken as floats and the others are refused with ValueError naming hub."
    ),
}, {
    "revision": "T", "date": "2026-12-25",
    "change": (
        "Adds the equilibrium under a steady thrust with heave and pitch free: "
        "the revision P spread on a synthetic hull with K33 = 1.0e6 N/m and "
        "K55 = 1.0e9 N m/rad, pushed by 200 kN at a 100 m hub with "
        "free=(0, 2, 4), checked against an independent Newton solve of the "
        "surge, heave and pitch balances with its own rotation, catenary "
        "inversion and loads (H27). No defect was found in this path; the "
        "module matches the hand solve within 1e-6 m and 1e-8 rad."
    ),
}, {
    "revision": "U", "date": "2026-12-25",
    "change": (
        "Adds the natural periods of a whole fowt_static_checks model: the "
        "revision P spread on a synthetic hull with its centre of mass at the "
        "origin and a constant added mass, checked against the closed-form "
        "heave and yaw periods and the 2x2 surge-pitch eigenvalues with the "
        "revision R closed-form mooring stiffness (H28). Two defects are fixed. "
        "iterations=0 returned the starting guesses as the periods and a "
        "boolean count was taken (F39). Each mode was the eigenvalue nearest a "
        "fixed guess, so the stiff hull reported its heave period for both "
        "heave and pitch. The coupled modes are now assigned one to one to "
        "surge, heave and pitch by the largest total mass-weighted share, and a non-positive "
        "stiffness eigenvalue or a period that does not settle is refused (F40)."
    ),
}, {
    "revision": "V", "date": "2026-12-26",
    "change": (
        "Adds the natural periods of the revision U hull with its centre of mass "
        "moved to (3, 0, -8) m and an added mass that changes with frequency "
        "(rows at 100, 40 and 15 s, a zero-frequency matrix and a surge-pitch "
        "a15), checked against independent roots of det(K - w^2 (M + A(w))) = 0 "
        "with a hand mass matrix, a hand interpolation of the table and the "
        "revision R closed-form stiffness (H29). No defect was found in this "
        "path. The uncoupled yaw leaves out the m c_x sway-yaw coupling; on this "
        "hull the coupled sway-roll-yaw period is 0.085 % longer."
    ),
}, {
    "revision": "W", "date": "2026-12-26",
    "change": (
        "Completes F1. Revision A refused a Python boolean count, but a NumPy "
        "boolean (np.True_, a 0-d boolean array or a 0-d object array holding "
        "True) still passed, so design_life_years=np.True_ gave a one-year life "
        "and $1,989.78/MWh for the base case, and a boolean in any float field "
        "was read as 1 or 0. Every numeric field of FinancialParameters, "
        "CapexBreakdown and ProjectEconomics, and the year of opex_year_usd, now "
        "pass digitalmodel.common.validate first, which refuses every boolean "
        "kind, NaN, infinities, None, text, complex, masked and time values. "
        "Every value that is still accepted gives the same result; numeric "
        "text, one-element arrays and 0-d object arrays, which were read as "
        "numbers before, are now refused."
    ),
}, {
    "revision": "X", "date": "2026-12-26",
    "change": (
        "Fixes F41 with a note in the result. natural_periods now returns "
        "yaw_coupling: the yaw column of M + A(w) and of K at the yaw frequency "
        "(M16 to M56, K16 to K56), the terms larger than 1e-6 sqrt(|X_ii X_66|) "
        "and, when any is listed, a note that the yaw period is uncoupled and "
        "the coupled mode is not solved. On the revision V hull the note names "
        "M26 = m c_x and M46 = -m c_x c_z; with the centre of mass on the yaw "
        "axis no term is listed and the note is None. The periods are unchanged."
    ),
}, {
    "revision": "Y", "date": "2026-12-26",
    "change": (
        "Solves the coupled sway-roll-yaw modes beside the F41 note. "
        "natural_periods now returns yaw_coupling['coupled_periods']: the sway, "
        "roll and yaw periods from the same fixed-point iteration and one-to-one "
        "mode assignment as surge-heave-pitch, over sway, roll and yaw. On the "
        "revision V hull each matches an independent determinant root within "
        "1e-6 relative, and the coupled yaw is the root revision V named. "
        "periods['yaw'] stays the uncoupled value; the full 6x6 coupling is not solved."
    ),
}, {
    "revision": "Z", "date": "2026-12-26",
    "change": (
        "Adds the full 6x6 coupling. natural_periods now returns "
        "coupled_periods_6dof: the cross terms of K and of M + A(w) that join "
        "surge-heave-pitch to sway-roll-yaw, and, when there are any, the six "
        "periods solved over all six degrees of freedom with the same iteration "
        "and assignment. On a hull with the centre of mass off both axes the six "
        "periods match independent determinant roots within 1e-6 relative. The "
        "revision V hull has no cross term, so its six periods are the block "
        "periods; the block results are unchanged."
    ),
}, {
    "revision": "AA", "date": "2026-12-26",
    "change": (
        "Adds fowt_flexible_body: the parallel-axis combination of two synthetic "
        "parts, worked by hand, and the static deflection of a synthetic uniform "
        "tower on a hull pitched and rolled 30 deg, checked against the "
        "cantilever formulas for a uniform and a tip load. Fixes F42: "
        "combine_mass_properties accepted invalid part masses and centres. At "
        "the origin an infinite part gave infinite total mass and equal opposite "
        "masses gave zero total mass. Both gave NaN centre and inertia. No parts "
        "raised ZeroDivisionError. Fixes "
        "F43: tower_top_deflection returned zero deflection for a negative "
        "steps_per_section, raised ZeroDivisionError for zero, read True as one "
        "step or a 1 rad hull rotation and returned NaN for a NaN rotation. Each "
        "is now refused with ValueError; every accepted input gives the same result."
    ),
}, {
    "revision": "AB", "date": "2026-12-26",
    "change": (
        "Records F44 in platform_cases (fixed by #8323): to_modular_spec sent any "
        "builder name other than 'iea15' to the OC4 builder, so 'orcaflex' on an "
        "OC4 case built an OC4 model without a word and 'IEA15' on the IEA case "
        "failed with a bare KeyError. Only 'iea15' and 'oc4' build modular specs. "
        "None marks a neutral-only catalogue case and conversion raises ValueError."
    ),
}, {
    "revision": "AC", "date": "2026-12-26",
    "change": (
        "Fixes F45 in iea15_mass_basis: the disposition sentence printed 'outside the "
        "0.05 m draft tolerance', 'inside it', 'above' and 'sinks' whatever the computed "
        "heaves and mass deviation were. The words now follow the signs and the two "
        "tolerance flags; the packaged IEA 15 MW sentence is unchanged."
    ),
}, {
    "revision": "AD", "date": "2026-12-26",
    "change": (
        "Completes F7. Revision B rejected Python booleans, but NumPy booleans "
        "still became 1.0. The reduction controls the failure rate. The OPEX "
        "fraction controls the share of cost affected by that reduction. "
        "ReliabilityScenario now checks all three coefficients on creation, "
        "assignment and use. It accepts zero-dimensional numeric arrays and "
        "refuses booleans, numeric text and non-scalar arrays."
    ),
}, {
    "revision": "AE", "date": "2026-12-26",
    "change": (
        "States the sea state of the revision H trade space. Its governing "
        "margins are for the operational sea state only (Hs 3 m, Tp 10 s); "
        "revision C screened the spar against Tp 10 s and Tp 14 s, so the two "
        "margins are not comparable. results.json now records the load case "
        "in inputs.tradespace and tradespace.load_case. No value changes."
    ),
}, {
    "revision": "AF", "date": "2026-12-26",
    "change": (
        "Adds the OC3 spar builder oc3_orcaflex_spec and its member drag integral (H31). "
        "F46 covers invalid density, drag coefficients and member geometry. Joint "
        "elevations may be negative. F47 covers invalid AddBLin and AddCLin entries. "
        "The builders reject invalid inputs with ValueError and retain the packaged results."
    ),
}, {
    "revision": "AG", "date": "2026-12-26",
    "change": (
        "Corrects the TLP mass balance and pitch inertia (H12), longitudinal barge pitch "
        "(H13) and integration of tower bending (H30). The mass comparison keeps the "
        "published component sum fixed. Screening now uses the deepest modal incursion. "
        "The barge keeps a separate beam-based roll radius of gyration (H13), and the "
        "1.0 m GM screening default is marked assumed."
    ),
}, {
    "revision": "AH", "date": "2026-12-27",
    "change": (
        "Refuses NumPy booleans and boolean modal band endpoints (F8, F9), "
        "accepts named tuples for the band and limits the motion result to H10 (F11)."
    ),
}, {
    "revision": "AI", "date": "2026-12-28",
    "change": (
        "Adds the ITI barge and MIT/NREL TLP builders (iti_barge_orcaflex_spec, "
        "mit_nrel_tlp_orcaflex_spec): the member drag of each, one vertical cylinder "
        "below still water, worked by hand (H32), and the refusal of a non-zero AddCLin. "
        "No defect was found."
    ),
}, {
    "revision": "AJ", "date": "2026-12-29",
    "change": (
        "Adds the OC4-DeepCwind builder (oc4_orcaflex_spec): the whole-system mass, "
        "centre of mass and inertia tensor aggregated by hand from the four held "
        "components (H33). No defect was found."
    ),
}, {
    "revision": "AK", "date": "2026-12-29",
    "change": "Identifies synthetic model masses in F45 and rejects unknown project cost keys. "
              "Preserves flat workflow options and repeated runs.",
}]
SOURCES = [
    "tests/floating_wind/test_screening.py",
    "tests/floating_wind/test_fowt_static_checks.py",
    f"{PACKAGE}/economics.py",
    f"{PACKAGE}/reliability.py",
    f"{PACKAGE}/scaling.py",
    "src/digitalmodel/base_configs/modules/floating_wind_economics/economies_of_scale.yml",
    "src/digitalmodel/base_configs/modules/floating_wind_economics/floating_wind_economics.yml",
    "scripts/reports/build_floating_wind_module_report.py",
    "tests/reporting/test_floating_wind_module_report.py",
    "tests/floating_wind/test_economics.py",
    "tests/floating_wind/test_economics_inputs_7105.py",
    "tests/floating_wind/test_scaling_reliability_inputs_7105.py",
    f"{PACKAGE}/floaters.py",
    f"{PACKAGE}/screening.py",
    "tests/floating_wind/test_screening_inputs_7105.py",
    "tests/floating_wind/test_semi_inputs_7105.py",
    "tests/floating_wind/test_semi_centre_column_7105.py",
    "tests/floating_wind/test_tlp_inputs_7105.py",
    "tests/floating_wind/test_barge_inputs_7105.py",
    f"{PACKAGE}/sweep.py",
    "tests/floating_wind/test_sweep_inputs_7105.py",
    f"{PACKAGE}/tradespace.py",
    "tests/floating_wind/test_tradespace_report_7105.py",
    f"{PACKAGE}/tradespace_economics.py",
    "tests/floating_wind/test_tradespace_economics_report_7105.py",
    f"{PACKAGE}/economics_report.py",
    "tests/floating_wind/test_economics_report_7105.py",
    f"{PACKAGE}/economics_workflow.py",
    "tests/floating_wind/test_economics_workflow_report_7105.py",
    f"{PACKAGE}/qualification.py",
    "src/digitalmodel/base_configs/modules/floating_wind_qualification/floating_wind_qualification.yml",
    "tests/floating_wind/test_qualification_inputs_7105.py",
    f"{PACKAGE}/standardization.py",
    "src/digitalmodel/base_configs/modules/floating_wind_economics/standardization.yml",
    "tests/floating_wind/test_standardization_inputs_7105.py",
    f"{PACKAGE}/fowt_static_checks.py",
    "tests/floating_wind/test_fowt_static_checks_inputs_7105.py",
    "tests/floating_wind/test_fowt_mooring_stiffness_7105.py",
    "tests/floating_wind/test_fowt_equilibrium_7105.py",
    "tests/floating_wind/test_fowt_spread_stiffness_7105.py",
    "tests/floating_wind/test_fowt_thrust_equilibrium_7105.py",
    "tests/floating_wind/test_fowt_free_thrust_equilibrium_7105.py",
    "tests/floating_wind/test_fowt_natural_periods_7105.py",
    "tests/floating_wind/test_fowt_natural_periods_frequency_7105.py",
    "tests/floating_wind/test_fowt_yaw_coupling_note_7105.py",
    "tests/floating_wind/test_fowt_sway_roll_yaw_coupled_7105.py",
    "tests/floating_wind/test_fowt_six_dof_coupled_7105.py",
    f"{PACKAGE}/fowt_flexible_body.py",
    "tests/floating_wind/test_fowt_flexible_body_7105.py",
    f"{PACKAGE}/platform_cases.py",
    "tests/floating_wind/test_platform_cases_builder_7105.py",
    f"{PACKAGE}/iea15_mass_basis.py",
    "tests/floating_wind/test_iea15_mass_basis_disposition_7105.py",
    f"{PACKAGE}/oc3_orcaflex_spec.py",
    f"{PACKAGE}/iea15_orcaflex_spec.py",
    "docs/domains/orcaflex/wind/fowt-oc3-hywind/basis.yml",
    "docs/domains/orcaflex/wind/fowt-oc3-hywind/generator_data.yml",
    "tests/floating_wind/test_oc3_spec_inputs_7105.py",
    f"{PACKAGE}/iti_barge_orcaflex_spec.py",
    f"{PACKAGE}/mit_nrel_tlp_orcaflex_spec.py",
    "docs/domains/orcaflex/wind/fowt-iti-barge/basis.yml",
    "docs/domains/orcaflex/wind/fowt-iti-barge/generator_data.yml",
    "docs/domains/orcaflex/wind/fowt-mit-nrel-tlp/basis.yml",
    "docs/domains/orcaflex/wind/fowt-mit-nrel-tlp/generator_data.yml",
    "tests/floating_wind/test_barge_tlp_member_drag_7307.py",
    f"{PACKAGE}/oc4_orcaflex_spec.py",
    "docs/domains/orcaflex/wind/fowt-oc4/basis.yml",
    "tests/floating_wind/test_fowt_oc4.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "HOURS_PER_YEAR": ("-", "8760 h."),
    "FinancialParameters": ("Discount rate d in (0, 1); OPEX escalation g in [0, 1); design life N [years], integer >= 1; each a finite real or NumPy number.", "Settings record; ValidationError outside the ranges and for a boolean of any kind, NaN, an infinity, None, text, complex or a time value."),
    "CapexBreakdown": ("Seven overnight CAPEX components [$/kW], each a finite real >= 0, not a boolean.", "Components and total_per_kw [$/kW]."),
    "ProjectEconomics": ("Turbine rating [MW], count (integer), capacity factor; site provenance; FinancialParameters; CapexBreakdown; OPEX [$/kW/yr]; DECOMEX [$/kW].", "Project record; farm capacity [MW, kW]; from_mapping and from_yaml."),
    "LCOEResult": ("-", "LCOE [$/MWh]; discounted TOTEX, CAPEX, OPEX and DECOMEX [$]; AEP and discounted energy [MWh]; per-MWh split."),
    "annual_energy_production_mwh": ("ProjectEconomics.", "AEP = P 8760 CF [MWh/yr]."),
    "capex_total_usd": ("ProjectEconomics.", "Overnight CAPEX at t = 0 [$]."),
    "opex_year_usd": ("ProjectEconomics; operating year, a whole number >= 1, not a boolean.", "OPEX_0 (1 + g)^(t - 1) [$]."),
    "decomex_total_usd": ("ProjectEconomics.", "DECOMEX at t = N [$]."),
    "compute_lcoe": ("ProjectEconomics.", "LCOEResult."),
    "base_case": ("-", "The packaged public base case, 15 MW x 33."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a project or a cost estimate.
OPERATIONAL_CASE = {"name": "operational", "hs_m": 3.0, "tp_s": 10.0, "steady_load_kN": 1500.0}
SEVERE_CASE = {"name": "severe", "hs_m": 8.0, "tp_s": 14.0, "steady_load_kN": 2000.0}
INPUTS = {
    "synthetic": {
        "name": "synthetic_100MW", "turbine_rating_mw": 10.0, "turbine_count": 10, "capacity_factor": 0.4,
        "financial": {"discount_rate": 0.05, "inflation_rate": 0.02, "design_life_years": 20},
        "capex": {"turbine": 1500.0, "substructure": 1000.0, "mooring": 300.0, "array_cable": 200.0,
                  "export_cable": 300.0, "installation": 500.0, "development": 200.0},
        "opex_per_kw_year": 100.0, "decomex_per_kw": 200.0,
    },
    "discount_sweep": [0.03, 0.05, 0.06, 0.08, 0.10],
    # Revision B. phi and lambda are the module defaults; the scaling bases are synthetic.
    "reliability": {"failure_rate_reduction": 0.5, "failure_related_opex_fraction": 0.93,
                    "base_availability_loss": 0.033},
    "scaling": {"reference_turbine_mw": 10.0, "reference_farm_mw": 100.0,
                "capex": {"substructure": {"per_unit": 0.5},
                          "installation": {"per_farm": 0.6}},
                "opex": {"per_unit": 0.4}},
    "scale_target": {"turbine_rating_mw": 20.0, "turbine_count": 10},
    # Revision C. Synthetic spar and sea states, chosen for hand arithmetic; the
    # topside is the module's IEA 15 MW reference (IEA_15MW_RNA).
    "spar": {"diameter": 15.0, "draft": 120.0, "steel_mass_t": 3000.0},
    "load_cases": [dict(OPERATIONAL_CASE), dict(SEVERE_CASE)],
    "criteria": {"mooring_stiffness_kN_per_m": 100.0, "max_offset_m": 30.0},
    # Revision D. Synthetic three-column semi-submersible, chosen for hand
    # arithmetic; the module defaults apply to the steel VCG (0.45 T) and the
    # added-mass ratios (heave 1.0, pitch 0.4). Same sea states and criteria.
    "semi": {"n_columns": 3, "column_diameter": 12.5, "column_radius": 40.0, "draft": 20.0,
             "pontoon_height": 7.0, "pontoon_volume": 10000.0, "steel_mass_t": 4000.0},
    # Revision E. Synthetic four-column TLP, chosen for hand arithmetic; the
    # module default applies to the steel VCG (0.45 T). Tendon EA and length
    # are synthetic, not a design.
    "tlp": {"n_columns": 4, "column_diameter": 10.0, "column_radius": 30.0, "draft": 25.0,
            "pontoon_height": 6.0, "pontoon_volume": 8000.0, "steel_mass_t": 3000.0,
            "n_tendons": 4, "tendon_EA_N": 5.0e9, "tendon_length_m": 175.0},
    # Revision F. Synthetic barge, chosen for hand arithmetic; the module
    # defaults apply to the block coefficient (0.95), the waterplane
    # coefficient (1.0), the steel VCG (0.50 T) and the added-mass ratios
    # (heave 0.8, pitch 0.3). Not a design.
    "barge": {"length": 60.0, "beam": 50.0, "draft": 10.0, "steel_mass_t": 3000.0},
    # Revision G. Two synthetic lever changes on the synthetic project; not a
    # cost study.
    "sweep": [{"name": "substructure -25 %", "changes": [{"path": "capex.substructure", "scale": 0.75}]},
              {"name": "capacity factor 0.45", "changes": [{"path": "capacity_factor", "value": 0.45}]}],
    # Revision H. The revision C spar swept over steel mass and draft, one
    # operational load case; a screening grid, not a design. Revision AE
    # records that load case by name (revision C used both).
    "tradespace": {"steel_mass_t": [2500.0, 3000.0, 3500.0], "draft": [110.0, 130.0],
                   "load_case": "operational",
                   "objectives": [["steel_mass_t", "min"], ["governing_margin", "max"]],
                   "columns": ["param_steel_mass_t", "param_draft", "governing_margin", "GM_m"]},
    # Revision L. The revision D semi with a synthetic 10 m centre column; not a design.
    "semi_centre_column_diameter": 10.0,
    # Revision M. Synthetic concepts: (TRL, track record, supply chain, cost
    # confidence); maturity scores on 0..1. Not an assessment of any concept.
    "qualification": {
        "mature_semi": [7, 0.8, 0.7, 0.6],
        "pilot_spar": [5, 0.6, 0.8, 0.5],
        "novel_tlp": [2, 0.4, 0.5, 0.4],
    },
    # Revision N. The synthetic project on the packaged learning curve at a
    # synthetic deployment count and discount; not a deployment forecast.
    "standardization": {"cumulative_units": 400.0, "discount_fraction": 0.10,
                        "discount_components": ["substructure", "installation", "development"]},
    # Revision O. A synthetic mooring line (not a design): length [m], submerged
    # weight [N/m], axial stiffness EA [N], fairlead horizontal tension H [N] and
    # three fairlead vertical forces V [N]: grounded, touchdown at the anchor, suspended.
    "catenary": {"length_m": 800.0, "w_n_per_m": 1000.0, "ea_n": 5.0e8, "h_n": 1.0e6,
                 "v_n": [5.0e5, 8.0e5, 1.2e6]},
    # Revision P. Three revision O lines at H 1.0 MN and V 0.5 MN, 120 deg apart,
    # fairleads on a 10 m radius at -15 m; synthetic, not a mooring design.
    "spread": {"fairlead_radius_m": 10.0, "fairlead_z_m": -15.0, "v_n": 5.0e5,
               "headings_deg": [0.0, 120.0, 240.0]},
    # Revision Q. The revision P spread with the anchors lowered by the target heave,
    # a hull of 10,000 m3 with heave stiffness 3.0e6 N/m; synthetic, not a design.
    "still_water": {"volume_m3": 1.0e4, "rho": 1025.0, "g": 9.80665, "k33_n_per_m": 3.0e6,
                    "k_rot_n_m_per_rad": 1.0e9, "target_heave_m": -2.0},
    # Revision S. The revision P spread held in heave and pitch and pushed in
    # surge by a steady thrust [N] along +x at a hub [m, hull axes], and a
    # small thrust [N] for the linear limit; synthetic, not a rotor load case.
    "thrust": {"thrust_n": 2.0e5, "hub_m": [0.0, 0.0, 100.0], "small_thrust_n": 1.0e3},
    # Revision T. The revision P spread on a hull of 10,000 m3 with heave
    # stiffness [N/m] and pitch stiffness [N m/rad], floating at zero heave
    # unloaded, free in surge, heave and pitch under the revision S thrust;
    # synthetic, not a design.
    "free_thrust": {"volume_m3": 1.0e4, "rho": 1025.0, "g": 9.80665,
                    "k33_n_per_m": 1.0e6, "k55_n_m_per_rad": 1.0e9},
    # Revision U. The revision P spread on a hull of 1.0e7 kg with its centre of
    # mass at the origin, inertia [kg m2] about it, hydrostatic heave [N/m] and
    # roll/pitch [N m/rad] stiffness, and a constant non-dimensional added mass
    # a11, a33, a55, a15, a66 (dimensional = rho x value); synthetic, not a design.
    "natural": {"mass_kg": 1.0e7, "inertia_kg_m2": [2.0e10, 2.0e10, 1.0e10],
                "rho": 1025.0, "g": 9.80665, "k33_n_per_m": 3.0e5,
                "k55_n_m_per_rad": 2.0e9, "added_nd": [5.0e3, 1.0e4, 1.0e7, 0.0, 2.0e6]},
    # Revision V. The revision U hull with its centre of mass at cog_m [m, hull
    # axes] and an added mass that changes with frequency: rows of period [s]
    # and non-dimensional a11, a33, a55, a15, a66, with the zero- and
    # infinite-frequency matrices in the same order; synthetic, not a design.
    "natural_frequency": {
        "cog_m": [3.0, 0.0, -8.0],
        "rows": [[100.0, 6.0e3, 1.2e4, 1.2e7, -2.0e4, 2.4e6],
                 [40.0, 5.0e3, 1.0e4, 1.0e7, -1.5e4, 2.0e6],
                 [15.0, 4.0e3, 8.0e3, 8.0e6, -1.0e4, 1.6e6]],
        "zero_nd": [7.0e3, 1.4e4, 1.4e7, -2.5e4, 2.8e6],
        "infinite_nd": [3.0e3, 6.0e3, 6.0e6, -5.0e3, 1.2e6],
    },
    # Revision AA. Two parts (mass [kg], centre [m], inertia about own centre
    # [kg m2]) and a uniform cantilever tower on the IEA 15 MW flexible hull
    # with the RNA mass at the tower top; synthetic, not a design.
    "flexible_body": {
        "parts": [[2.0, [0.0, 0.0, 0.0], [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]]],
                  [6.0, [4.0, 4.0, 0.0], [[0.0, 0.0, 0.0], [0.0, 0.0, 0.0], [0.0, 0.0, 0.0]]]],
        "tower": {"length_m": 100.0, "outer_diameter_m": 8.0, "mass_per_length_kg_per_m": 1000.0,
                  "ei_n_m2": 1.0e12, "rna_mass_kg": 1.0e5, "hull_angle_deg": 30.0,
                  "steps_per_section": 400},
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




def calculate():
    """Call the public API on the synthetic inputs and the packaged base case."""
    from digitalmodel.floating_wind import economics as ec

    i = INPUTS
    econ = ec.ProjectEconomics.from_mapping(i["synthetic"])

    def sweep(d):
        data = json.loads(json.dumps(i["synthetic"]))
        data["financial"]["discount_rate"] = d
        return ec.compute_lcoe(ec.ProjectEconomics.from_mapping(data)).model_dump()

    base = ec.base_case()
    bad = json.loads(json.dumps(i["synthetic"]))
    bad["financial"]["design_life_years"] = True
    try:
        ec.ProjectEconomics.from_mapping(bad)
        f1 = "accepted"
    except ValueError as exc:
        f1 = f"ValidationError: {exc.errors()[0]['msg']}"
    import numpy as np

    def numpy_refused(**fields):
        # Revision W: a NumPy boolean passed the revision A check (F1).
        data = base.model_dump()
        for key, value in fields.items():
            (data["financial"] if key in data["financial"] else data)[key] = value
        try:
            ec.ProjectEconomics.model_validate(data)
        except ValueError as exc:
            return f"ValidationError: {exc.errors()[0]['msg']}"
        return "accepted"
    return {
        **calculate_drivers(econ, base),
        "screening": calculate_screening(),
        "semi": calculate_semi(),
        "semi_centre": calculate_semi_centre(),
        "tlp": calculate_tlp(),
        "barge": calculate_barge(),
        "sweep": calculate_sweep(),
        "tradespace": calculate_tradespace(),
        "tradespace_economics": calculate_tradespace_economics(),
        "economics_report": calculate_economics_report(),
        "economics_workflow": calculate_economics_workflow(),
        "qualification": calculate_qualification(),
        "standardization": calculate_standardization(econ),
        "catenary": calculate_catenary(),
        "spread": calculate_spread(),
        "still_water": calculate_still_water(),
        "spread_stiffness": calculate_spread_stiffness(),
        "thrust": calculate_thrust(),
        "free_thrust": calculate_free_thrust(),
        "natural": calculate_natural(),
        "natural_frequency": calculate_natural_frequency(),
        "flexible_body": calculate_flexible_body(),
        "platform_builder": calculate_platform_builder(),
        "mass_basis_disposition": calculate_mass_basis_disposition(),
        "oc3_spec": calculate_oc3_spec(),
        "barge_tlp_specs": calculate_barge_tlp_specs(),
        "oc4_spec_mass": calculate_oc4_spec_mass(),
        "inputs": i,
        "worked": {"capex_per_kw": econ.capex.total_per_kw, "result": ec.compute_lcoe(econ).model_dump(),
                   "opex_year_20_usd": ec.opex_year_usd(econ, 20)},
        "base_case": {"inputs": base.model_dump(), "result": ec.compute_lcoe(base).model_dump()},
        "discount_sweep": [sweep(d) for d in i["discount_sweep"]],
        "f1_boolean_life": f1,
        "f1_numpy_boolean_life": numpy_refused(design_life_years=np.True_),
        "f1_numpy_boolean_count": numpy_refused(turbine_count=np.array(True, dtype=object)),
        "f1_numpy_boolean_capacity_factor": numpy_refused(capacity_factor=np.True_),
    }


def calculate_drivers(econ, base):
    """Revision B: reliability and scaling on the synthetic project; packaged calibration."""
    import numpy as np

    from digitalmodel.floating_wind import economics as ec
    from digitalmodel.floating_wind.reliability import (
        ReliabilityScenario, apply_reliability, lcoe_with_reliability,
    )
    from digitalmodel.floating_wind.scaling import (
        EconomiesOfScale, lcoe_at_scale, scale_economics,
    )

    i = INPUTS
    rel = apply_reliability(econ, ReliabilityScenario(**i["reliability"]))
    bases = EconomiesOfScale.from_mapping(i["scaling"])
    scaled = scale_economics(econ, scaling=bases, **i["scale_target"])
    identity = lcoe_at_scale(econ, scaling=bases, turbine_rating_mw=10.0, turbine_count=10)

    def refused(call):
        try:
            call()
        except ValueError as exc:
            return f"ValidationError: {exc.errors()[0]['msg']}"
        return "accepted"

    return {
        "reliability": {"opex_per_kw_year": rel.opex_per_kw_year,
                        "capacity_factor": rel.capacity_factor,
                        "result": ec.compute_lcoe(rel).model_dump()},
        "scaling": {"capex_per_kw": scaled.capex.total_per_kw,
                    "opex_per_kw_year": scaled.opex_per_kw_year,
                    "result": ec.compute_lcoe(scaled).model_dump(),
                    "identity_lcoe": identity.lcoe_usd_per_mwh},
        "packaged_calibration": {
            "scale_20mw_x33": lcoe_at_scale(base, turbine_rating_mw=20.0, turbine_count=33).lcoe_usd_per_mwh,
            "scale_20mw_x25": lcoe_at_scale(base, turbine_rating_mw=20.0, turbine_count=25).lcoe_usd_per_mwh,
            **{f"reliability_{round(r * 100)}": lcoe_with_reliability(
                base, ReliabilityScenario(failure_rate_reduction=r)).lcoe_usd_per_mwh
               for r in (0.25, 0.5, 1.0)}},
        "f6_boolean_count": refused(lambda: scale_economics(
            base, turbine_rating_mw=15.0, turbine_count=True)),
        "f7_all_opex_half_reduction": lcoe_with_reliability(
            base, ReliabilityScenario(failure_rate_reduction=0.5,
                                      failure_related_opex_fraction=1.0)).lcoe_usd_per_mwh,
        "f7_boolean_reduction": refused(lambda: ReliabilityScenario(failure_rate_reduction=True)),
        "f7_numpy_boolean_reduction": refused(
            lambda: ReliabilityScenario(failure_rate_reduction=np.True_)),
        "f7_numpy_boolean_opex_fraction": refused(lambda: ReliabilityScenario(
            failure_rate_reduction=0.5, failure_related_opex_fraction=np.array(True))),
    }


def calculate_screening():
    """Revision C: the concept screen on a synthetic spar, and the refused inputs."""
    from pydantic import ValidationError

    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, build_floater
    from digitalmodel.floating_wind.screening import LoadCase, ScreeningCriteria, screen_concept

    i = INPUTS
    props = build_floater("spar", **i["spar"]).properties(IEA_15MW_RNA)
    cases = [LoadCase(**lc) for lc in i["load_cases"]]
    result = screen_concept("spar", i["spar"], [], IEA_15MW_RNA, cases,
                            ScreeningCriteria(**i["criteria"]))
    v = result.variants[0]

    def refused(call):
        try:
            call()
        except ValidationError as exc:
            return f"ValidationError: {exc.errors()[0]['msg']}"
        except ValueError as exc:
            return f"ValueError: {exc}"
        return "accepted"

    return {
        "topside": IEA_15MW_RNA.model_dump(),
        "topside_cg_above_swl_m": IEA_15MW_RNA.cg_above_waterline_m(),
        "properties": props.model_dump(mode="json"),
        "checks": [c.model_dump() for c in v.checks],
        "passed": v.passed, "governing_check": v.governing_check,
        "governing_margin": v.governing_margin,
        "f8_infinite_tp": refused(lambda: LoadCase(name="x", hs_m=3.0, tp_s=float("inf"))),
        "f9_reversed_band": refused(lambda: ScreeningCriteria(modal_band_s=(16.0, 5.0))),
        "f9_half_mooring": refused(lambda: ScreeningCriteria(mooring_stiffness_kN_per_m=100.0)),
        "f10_no_load_case": refused(lambda: screen_concept("spar", i["spar"], [], IEA_15MW_RNA, [])),
    }


def calculate_semi():
    """Revision D: the concept screen on a synthetic semi-submersible, and F12, F13."""
    from pydantic import ValidationError

    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, build_floater
    from digitalmodel.floating_wind.screening import LoadCase, ScreeningCriteria, screen_concept

    i = INPUTS
    props = build_floater("semi", **i["semi"]).properties(IEA_15MW_RNA)
    cases = [LoadCase(**lc) for lc in i["load_cases"]]
    v = screen_concept("semi", i["semi"], [], IEA_15MW_RNA, cases,
                       ScreeningCriteria(**i["criteria"])).variants[0]

    def refused(**change):
        try:
            build_floater("semi", **{**i["semi"], **change})
        except ValidationError as exc:
            return f"ValidationError: {exc.errors()[0]['msg']}"
        return "accepted"

    return {
        "properties": props.model_dump(mode="json"),
        "checks": [c.model_dump() for c in v.checks],
        "passed": v.passed, "governing_check": v.governing_check,
        "governing_margin": v.governing_margin,
        "f12_infinite_diameter": refused(column_diameter=float("inf")),
        "f12_boolean_diameter": refused(column_diameter=True),
        "f13_overlapping_columns": refused(column_radius=7.0),
    }


def calculate_semi_centre():
    """Revision L: the revision D semi with a centre column, and its overlap refusal."""
    from pydantic import ValidationError

    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, build_floater

    i = INPUTS
    props = build_floater("semi", **i["semi"], centre_column_diameter=i["semi_centre_column_diameter"])
    try:
        build_floater("semi", **i["semi"], centre_column_diameter=70.0)
        overlap = "accepted"
    except ValidationError as exc:
        overlap = f"ValidationError: {exc.errors()[0]['msg']}"
    return {"properties": props.properties(IEA_15MW_RNA).model_dump(mode="json"),
            "f14_centre_overlap": overlap}


def calculate_qualification():
    """Revision M: the qualification gate on three synthetic concepts, and the F27 to F30 refusals."""
    from pydantic import ValidationError

    from digitalmodel.floating_wind import qualification as q

    criteria = q.default_criteria()
    keys = ["technology_readiness", "track_record", "supply_chain_readiness", "cost_confidence"]
    concepts = []
    for name, (trl, *rest) in INPUTS["qualification"].items():
        concepts.append(q.ConceptMaturity(name=name, scores=dict(zip(keys, [q.trl_to_maturity(trl), *rest]))))

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValidationError as exc:
            return f"ValidationError: {exc.errors()[0]['msg']}"
        except ValueError as exc:
            return f"ValueError: {exc}"

    misspelt = q.ConceptMaturity(name="x", scores={"technology_readines": 1.0, **{k: 1.0 for k in keys[1:]}})
    return {
        "criteria": criteria.model_dump(mode="json"),
        "ranked": [r.model_dump(mode="json") for r in q.rank_concepts(concepts, criteria)],
        "f27_boolean_trl": refusal(lambda: q.trl_to_maturity(True)),
        "f27_fractional_trl": refusal(lambda: q.trl_to_maturity(3.5)),
        "f28_infinite_weight": refusal(lambda: q.Criterion(key="a", weight=math.inf)),
        "f29_boolean_score": refusal(lambda: q.ConceptMaturity(name="x", scores={"track_record": True})),
        "f30_unknown_key": refusal(lambda: q.score_concept(misspelt, criteria)),
    }


def calculate_standardization(econ):
    """Revision N: the standardisation lever on the synthetic project, and the F31 to F33 refusals."""
    from pydantic import ValidationError

    from digitalmodel.floating_wind import economics as ec
    from digitalmodel.floating_wind import standardization as st

    cfg = INPUTS["standardization"]
    lc = st.default_learning_curve()
    disc = st.StandardizationDiscount(fraction=cfg["discount_fraction"], components=cfg["discount_components"])
    n = cfg["cumulative_units"]

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValidationError as exc:
            return f"ValidationError: {exc.errors()[0]['msg']}"
        except ValueError as exc:
            return f"ValueError: {exc}"

    learned = st.apply_standardization(econ, cumulative_units=n, learning=lc)
    both = st.apply_standardization(econ, cumulative_units=n, learning=lc, discount=disc)
    return {
        "learning_curve": lc.model_dump(mode="json"),
        "factor": lc.factor(n),
        "capex_learning": learned.capex.model_dump(mode="json"),
        "capex_both": both.capex.model_dump(mode="json"),
        "capex_both_total_per_kw": both.capex.total_per_kw,
        "lcoe_learning": ec.compute_lcoe(learned).lcoe_usd_per_mwh,
        "lcoe_both": st.lcoe_with_standardization(econ, cumulative_units=n, learning=lc, discount=disc).lcoe_usd_per_mwh,
        "f31_nan_units": refusal(lambda: lc.factor(math.nan)),
        "f31_infinite_units": refusal(lambda: lc.factor(math.inf)),
        "f31_boolean_units": refusal(lambda: lc.factor(True)),
        "f32_boolean_rate": refusal(lambda: st.LearningCurve(learning_rate=True)),
        "f32_infinite_reference": refusal(lambda: st.LearningCurve(reference_units=math.inf)),
        "f33_repeated_component": refusal(
            lambda: st.StandardizationDiscount(fraction=0.1, components=["substructure", "substructure"])
        ),
    }


def calculate_catenary():
    """Revision O: the elastic catenary endpoint of one synthetic line, and the F34 refusals."""
    from digitalmodel.floating_wind import fowt_static_checks as fs

    cfg = INPUTS["catenary"]
    length, w, ea, h = cfg["length_m"], cfg["w_n_per_m"], cfg["ea_n"], cfg["h_n"]

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValueError as exc:
            return f"ValueError: {exc}"
        except OverflowError as exc:
            return f"OverflowError: {exc}"

    rows = []
    for v in cfg["v_n"]:
        x, z = fs.catenary_endpoint(h, v, length, w, ea)
        # Rounded to 1e-9 m: math.asinh differs in the last bit between C
        # libraries, and the committed report must rebuild byte for byte.
        rows.append({"v_n": v, "grounded_m": max(0.0, length - v / w),
                     "x_m": round(x, 9), "z_m": round(z, 9)})
    h_back, v_back = fs.solve_catenary(x, z, length, w, ea)
    x, z = round(x, 9), round(z, 9)
    return {
        "rows": rows,
        # fsolve output: rounded to 0.01 N so the committed report rebuilds
        # byte for byte on another machine (its last digits are solver noise).
        "round_trip": {"span_m": x, "rise_m": z, "h_n": round(h_back, 2), "v_n": round(v_back, 2)},
        "f34_boolean_tension": refusal(lambda: fs.catenary_endpoint(True, 5.0e5, length, w, ea)),
        "f34_boolean_span": refusal(lambda: fs.solve_catenary(True, 100.0, length, w, ea)),
        "f34_overflow": refusal(lambda: fs.catenary_endpoint(h, 1.0e200, length, w, ea)),
    }


def calculate_spread():
    """Revision P: the horizontal mooring stiffness of a synthetic three-line spread, and F35."""
    import math

    import numpy as np

    from digitalmodel.floating_wind import fowt_static_checks as fs

    ca, cfg = INPUTS["catenary"], INPUTS["spread"]
    length, w, ea, h, v = ca["length_m"], ca["w_n_per_m"], ca["ea_n"], ca["h_n"], cfg["v_n"]
    span, rise = fs.catenary_endpoint(h, v, length, w, ea)
    rf, zf = cfg["fairlead_radius_m"], cfg["fairlead_z_m"]
    heads = [math.radians(a) for a in cfg["headings_deg"]]
    model = fs.Model(
        mass=1.0, cog=np.zeros(3), inertia_cg=np.eye(3), volume=0.0, rho=1025.0, g=9.80665,
        k_hydro=np.zeros((3, 3)),
        fairleads=np.array([[rf * math.cos(a), rf * math.sin(a), zf] for a in heads]),
        anchors=np.array([[(rf + span) * math.cos(a), (rf + span) * math.sin(a), zf - rise]
                          for a in heads]),
        length=length, w=w, ea=ea, mbl=None)
    k = fs.mooring_stiffness(model, np.zeros(6))

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValueError as exc:
            return f"ValueError: {exc}"

    # Rounded to 0.01 N/m: the finite-difference stiffness carries solver noise in
    # its last digits, and the committed report must rebuild byte for byte.
    return {
        "span_m": round(span, 9), "rise_m": round(rise, 9),
        "k11_n_per_m": round(float(k[0, 0]), 2), "k22_n_per_m": round(float(k[1, 1]), 2),
        "k12_n_per_m": round(float(k[0, 1]), 2) + 0.0,  # + 0.0 drops a -0.0
        "f35_zero_step": refusal(lambda: fs.mooring_stiffness(model, np.zeros(6), step=0.0)),
        "f35_boolean_angle": refusal(lambda: fs.mooring_stiffness(model, np.zeros(6), angle=True)),
    }


def calculate_still_water():
    """Revision Q: still-water equilibrium of a synthetic moored hull, and F36."""
    import math

    import numpy as np

    from digitalmodel.floating_wind import fowt_static_checks as fs

    ca, cfg, sw = INPUTS["catenary"], INPUTS["spread"], INPUTS["still_water"]
    length, w, ea, h, v = ca["length_m"], ca["w_n_per_m"], ca["ea_n"], ca["h_n"], cfg["v_n"]
    span, rise = fs.catenary_endpoint(h, v, length, w, ea)
    rf, zf, zs = cfg["fairlead_radius_m"], cfg["fairlead_z_m"], sw["target_heave_m"]
    rho, g, vol, k33 = sw["rho"], sw["g"], sw["volume_m3"], sw["k33_n_per_m"]
    heads = [math.radians(a) for a in cfg["headings_deg"]]
    mass = (rho * g * vol - len(heads) * v - k33 * zs) / g
    model = fs.Model(
        mass=mass, cog=np.zeros(3), inertia_cg=np.eye(3), volume=vol, rho=rho, g=g,
        k_hydro=np.diag([k33, sw["k_rot_n_m_per_rad"], sw["k_rot_n_m_per_rad"]]),
        fairleads=np.array([[rf * math.cos(a), rf * math.sin(a), zf] for a in heads]),
        anchors=np.array([[(rf + span) * math.cos(a), (rf + span) * math.sin(a), zf + zs - rise]
                          for a in heads]),
        length=length, w=w, ea=ea, mbl=None)
    eq = fs.equilibrium(model)
    q = eq["position"]

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValueError as exc:
            return f"ValueError: {exc}"

    # Rounded so that solver noise in the last digits does not change the
    # committed report, which must rebuild byte for byte.
    return {
        "mass_kg": round(mass, 6),
        "heave_m": round(float(q[2]), 9),
        "surge_m": round(float(q[0]), 9) + 0.0,
        "pitch_deg": round(math.degrees(float(q[4])), 9) + 0.0,
        "line_h_n": [round(line["horizontal"], 3) for line in eq["lines"]],
        "line_v_n": [round(line["vertical"], 3) for line in eq["lines"]],
        "f36_zero_steps": refusal(lambda: fs.equilibrium(model, thrust=1.0e5, steps=0)),
        "f36_repeated_free": refusal(lambda: fs.equilibrium(model, free=(0, 0, 2))),
    }


def calculate_spread_stiffness():
    """Revision R: the full 6x6 mooring stiffness of the revision P spread, and F37."""
    import math

    import numpy as np

    from digitalmodel.floating_wind import fowt_static_checks as fs

    ca, cfg = INPUTS["catenary"], INPUTS["spread"]
    length, w, ea, h, v = ca["length_m"], ca["w_n_per_m"], ca["ea_n"], ca["h_n"], cfg["v_n"]
    span, rise = fs.catenary_endpoint(h, v, length, w, ea)
    rf, zf = cfg["fairlead_radius_m"], cfg["fairlead_z_m"]
    heads = [math.radians(a) for a in cfg["headings_deg"]]
    model = fs.Model(
        mass=1.0, cog=np.zeros(3), inertia_cg=np.eye(3), volume=0.0, rho=1025.0, g=9.80665,
        k_hydro=np.zeros((3, 3)),
        fairleads=np.array([[rf * math.cos(a), rf * math.sin(a), zf] for a in heads]),
        anchors=np.array([[(rf + span) * math.cos(a), (rf + span) * math.sin(a), zf - rise]
                          for a in heads]),
        length=length, w=w, ea=ea, mbl=None)
    k = fs.mooring_stiffness(model, np.zeros(6))
    k_int = fs.mooring_stiffness(model, np.zeros(6, dtype=int))

    # H25 closed-form values for this spread, before any display rounding.
    # Translation and rotation use their own diagonal scales, coupling their geometric mean.
    kt, kr = 141691.937835, 60613930.154
    hand = np.diag([kt, kt, 22202.672764, kr, kr, 30383233.863])
    hand[0, 4] = hand[4, 0] = -1796149.418
    hand[1, 3] = hand[3, 1] = 1796149.418
    scales = [kt] * 3 + [kr] * 3
    tolerance = 1e-6 * np.sqrt(np.outer(scales, scales))
    for matrix in (k, k_int):
        if (matrix.shape != hand.shape or not np.isfinite(matrix).all()
                or np.any(np.abs(matrix - hand) > tolerance)):
            raise ValueError("H25 raw mooring stiffness failed the closed-form check")

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValueError as exc:
            return f"ValueError: {exc}"

    # Rounded to 0.1 N/m or N m/rad: the finite-difference stiffness carries
    # solver noise in its last digits, and the report must rebuild byte for byte.
    # Entries below 1 in magnitude are that noise (the H25 hand value is 0 for
    # each of them, the largest is 0.204 N m/rad) and are stored as 0.
    return {
        "k_matrix": [[round(float(x), 1) + 0.0 if abs(x) >= 1.0 else 0.0 for x in row]
                     for row in k],  # + 0.0 drops -0.0
        "int_q0_k33_n_per_m": round(float(k_int[2, 2]), 1),
        "f37_boolean_q0": refusal(lambda: fs.mooring_stiffness(model, np.zeros(6, dtype=bool))),
        "f37_short_q0": refusal(lambda: fs.mooring_stiffness(model, np.zeros(5))),
        "f37_nan_q0": refusal(lambda: fs.mooring_stiffness(model, np.array([math.nan] + [0.0] * 5))),
    }


def calculate_free_thrust():
    """Revision T: surge, heave and pitch of the revision P spread under the revision S thrust."""
    import math

    import numpy as np

    from digitalmodel.floating_wind import fowt_static_checks as fs

    ca, cfg, th, ft = INPUTS["catenary"], INPUTS["spread"], INPUTS["thrust"], INPUTS["free_thrust"]
    length, w, ea, h, v = ca["length_m"], ca["w_n_per_m"], ca["ea_n"], ca["h_n"], cfg["v_n"]
    span, rise = fs.catenary_endpoint(h, v, length, w, ea)
    rf, zf = cfg["fairlead_radius_m"], cfg["fairlead_z_m"]
    heads = [math.radians(a) for a in cfg["headings_deg"]]
    n = len(heads)
    # Mass from the unloaded heave balance m g = rho g Vol - n V.
    mass = (ft["rho"] * ft["g"] * ft["volume_m3"] - n * v) / ft["g"]
    model = fs.Model(
        mass=mass, cog=np.zeros(3), inertia_cg=np.eye(3), volume=ft["volume_m3"],
        rho=ft["rho"], g=ft["g"],
        k_hydro=np.diag([ft["k33_n_per_m"], ft["k55_n_m_per_rad"], ft["k55_n_m_per_rad"]]),
        fairleads=np.array([[rf * math.cos(a), rf * math.sin(a), zf] for a in heads]),
        anchors=np.array([[(rf + span) * math.cos(a), (rf + span) * math.sin(a), zf - rise]
                          for a in heads]),
        length=length, w=w, ea=ea, mbl=None)
    eq = fs.equilibrium(model, th["thrust_n"], th["hub_m"], 0.0, free=(0, 2, 4))
    q = eq["position"]
    # Rounded so that solver noise in the last digits does not change the
    # committed report, which must rebuild byte for byte.
    return {
        "mass_kg": round(mass, 3),
        "surge_m": round(float(q[0]), 9),
        "heave_m": round(float(q[2]), 9) + 0.0,
        "pitch_rad": round(float(q[4]), 11) + 0.0,
        "mooring_fx_n": round(float(eq["mooring_load"][0]), 3) + 0.0,
        "line_h_n": [round(line["horizontal"], 3) for line in eq["lines"]],
        "line_v_n": [round(line["vertical"], 3) for line in eq["lines"]],
    }


def calculate_natural():
    """Revision U: natural periods of the revision P spread on a synthetic hull, and F39/F40."""
    import math

    import numpy as np

    from digitalmodel.floating_wind import fowt_static_checks as fs
    from digitalmodel.floating_wind.iea15_orcaflex_spec import _expand

    ca, cfg, nt = INPUTS["catenary"], INPUTS["spread"], INPUTS["natural"]
    length, w, ea, h, v = ca["length_m"], ca["w_n_per_m"], ca["ea_n"], ca["h_n"], cfg["v_n"]
    span, rise = fs.catenary_endpoint(h, v, length, w, ea)
    rf, zf = cfg["fairlead_radius_m"], cfg["fairlead_z_m"]
    heads = [math.radians(a) for a in cfg["headings_deg"]]

    def build(k33, k55, inertia, added):
        row = [1.0, *added, 0.0, 0.0, 0.0, 0.0, 0.0]
        a_nd = np.array(_expand(row)[0])
        data = {"hydrodynamics": {
            "radiation_by_period_nondimensional": {"value": [row]},
            "added_mass_zero_frequency_nondimensional": {"value": a_nd.tolist()},
            "added_mass_infinite_frequency_nondimensional": {"value": a_nd.tolist()},
        }}
        model = fs.Model(
            mass=nt["mass_kg"], cog=np.zeros(3), inertia_cg=np.diag(inertia),
            volume=(nt["mass_kg"] + len(heads) * v / nt["g"]) / nt["rho"],
            rho=nt["rho"], g=nt["g"], k_hydro=np.diag([k33, k55, k55]),
            fairleads=np.array([[rf * math.cos(a), rf * math.sin(a), zf] for a in heads]),
            anchors=np.array([[(rf + span) * math.cos(a), (rf + span) * math.sin(a), zf - rise]
                              for a in heads]),
            length=length, w=w, ea=ea, mbl=None,
            radiation_added_mass=((0.0, nt["rho"] * a_nd), (row[0], nt["rho"] * a_nd)))
        return model, data

    model, data = build(nt["k33_n_per_m"], nt["k55_n_m_per_rad"], nt["inertia_kg_m2"],
                        nt["added_nd"])
    periods = fs.natural_periods(model, data, np.zeros(6))["periods"]
    # F40 case: heave about 16.3 s and pitch about 6.4 s.
    stiff, stiff_data = build(3.0e6, 1.0e9, [1.0e9, 1.0e9, 1.0e9], [1.0e3, 1.0e4, 1.0e5, 0.0, 1.0e5])
    f40 = fs.natural_periods(stiff, stiff_data, np.zeros(6))["periods"]

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValueError as exc:
            return f"ValueError: {exc}"

    # Rounded so that solver noise in the last digits does not change the
    # committed report, which must rebuild byte for byte.
    return {
        "volume_m3": round(model.volume, 6),
        "periods_s": {name: round(value, 6) for name, value in periods.items()},
        "f40_periods_s": {name: round(value, 6) for name, value in f40.items()},
        "f39_zero_iterations": refusal(lambda: fs.natural_periods(
            model, data, np.zeros(6), iterations=0)),
        "f40_negative_pitch": refusal(lambda: fs.natural_periods(
            *build(nt["k33_n_per_m"], -1.0e11, nt["inertia_kg_m2"], nt["added_nd"]),
            np.zeros(6))),
    }


def calculate_natural_frequency():
    """Revision V: natural periods with a frequency-dependent added mass and an offset centre."""
    import math

    import numpy as np

    from digitalmodel.floating_wind import fowt_static_checks as fs
    from digitalmodel.floating_wind.iea15_orcaflex_spec import _expand

    ca, cfg, nt = INPUTS["catenary"], INPUTS["spread"], INPUTS["natural"]
    nf = INPUTS["natural_frequency"]
    length, w, ea, h, v = ca["length_m"], ca["w_n_per_m"], ca["ea_n"], ca["h_n"], cfg["v_n"]
    span, rise = fs.catenary_endpoint(h, v, length, w, ea)
    rf, zf = cfg["fairlead_radius_m"], cfg["fairlead_z_m"]
    heads = [math.radians(a) for a in cfg["headings_deg"]]
    rows = [[*row, 0.0, 0.0, 0.0, 0.0, 0.0] for row in nf["rows"]]

    def nd(values):
        return np.array(_expand([0.0, *values, 0.0, 0.0, 0.0, 0.0, 0.0])[0])

    data = {"hydrodynamics": {
        "radiation_by_period_nondimensional": {"value": rows},
        "added_mass_zero_frequency_nondimensional": {"value": nd(nf["zero_nd"]).tolist()},
        "added_mass_infinite_frequency_nondimensional": {"value": nd(nf["infinite_nd"]).tolist()},
    }}
    radiation = ((0.0, nt["rho"] * nd(nf["infinite_nd"])),) + tuple(
        (row[0], nt["rho"] * np.array(_expand(row)[0])) for row in sorted(rows))
    model = fs.Model(
        mass=nt["mass_kg"], cog=np.array(nf["cog_m"]), inertia_cg=np.diag(nt["inertia_kg_m2"]),
        volume=1.0e4, rho=nt["rho"], g=nt["g"],
        k_hydro=np.diag([nt["k33_n_per_m"], nt["k55_n_m_per_rad"], nt["k55_n_m_per_rad"]]),
        fairleads=np.array([[rf * math.cos(a), rf * math.sin(a), zf] for a in heads]),
        anchors=np.array([[(rf + span) * math.cos(a), (rf + span) * math.sin(a), zf - rise]
                          for a in heads]),
        length=length, w=w, ea=ea, mbl=None, radiation_added_mass=radiation)
    out = fs.natural_periods(model, data, np.zeros(6))
    a_inf = fs.natural_periods(model, data, np.zeros(6), infinite_frequency_added_mass=True)

    # The coupled sway-roll-yaw mode nearest the module's uncoupled yaw: roots
    # of det(K - w^2 (M + A(w))) over sway, roll and yaw, with the module's
    # own stiffness, mass matrix and added-mass interpolation.
    stiffness = out["mooring_stiffness"] + fs._hydro6(model)
    mass = fs.rigid_mass_matrix(model)
    added = fs.added_mass_function(data, model.rho)
    lateral = np.ix_([1, 3, 5], [1, 3, 5])

    def det(omega):
        return float(np.linalg.det(stiffness[lateral]
                                   - omega * omega * (mass + added(omega))[lateral]))

    grid = np.linspace(0.01, 1.0, 10000)
    values = [det(x) for x in grid]
    roots = [_bisect(det, grid[i], grid[i + 1])
             for i in range(len(grid) - 1) if values[i] * values[i + 1] < 0.0]
    yaw = out["periods"]["yaw"]
    coupled = min((2 * math.pi / r for r in roots), key=lambda t: abs(t - yaw))
    return {
        "cog_m": list(nf["cog_m"]),
        "periods_s": {name: round(value, 6) for name, value in out["periods"].items()},
        "infinite_frequency_periods_s": {name: round(value, 6)
                                         for name, value in a_inf["periods"].items()},
        "yaw_coupled_s": round(coupled, 6),
        "yaw_coupling_gap_pct": round(100.0 * (coupled / yaw - 1.0), 4),
        "yaw_coupled_terms": list(out["yaw_coupling"]["coupled_terms"]),
        "yaw_coupling_note": out["yaw_coupling"]["note"],
        # Revision Y: the module's own coupled sway-roll-yaw solve.
        "coupled_periods_s": {name: round(value, 6) for name, value
                              in out["yaw_coupling"]["coupled_periods"].items()},
        # Revision Z: the 6x6 basis on this hull (no cross-block term).
        "coupled_6dof_basis": out["coupled_periods_6dof"]["basis"],
        "coupled_6dof_cross_terms": list(out["coupled_periods_6dof"]["cross_terms"]),
    }


def calculate_flexible_body():
    """Revision AA: fowt_flexible_body mass combination and tower deflection, F42 and F43."""
    import copy
    import math

    import numpy as np

    from digitalmodel.floating_wind import fowt_flexible_body as fb
    from digitalmodel.floating_wind.iea15_orcaflex_spec import build_flexible_spec, load_sources
    from digitalmodel.solvers.orcaflex.modular_generator.schema.fowt import FowtSpec

    fi = INPUTS["flexible_body"]
    mass, centre, inertia = fb.combine_mass_properties(
        [(m, c, np.array(i, dtype=float)) for m, c, i in fi["parts"]])
    tw = fi["tower"]
    fowt = copy.deepcopy(build_flexible_spec(*load_sources())["fowt"])
    fowt["tower"]["sections"] = [{
        "length": tw["length_m"], "outer_diameter": tw["outer_diameter_m"],
        "mass_per_length": tw["mass_per_length_kg_per_m"] / 1000.0,
        "bending_stiffness": tw["ei_n_m2"] / 1000.0, "axial_stiffness": 1.0e8,
        "torsional_stiffness": 1.0e9, "poisson_ratio": 0.3}]
    fowt["rna"]["mass"] = tw["rna_mass_kg"] / 1000.0
    fowt["rna"]["centre_of_mass_from_tower_top"] = [0.0, 0.0, 0.0]
    spec = FowtSpec(**fowt)
    angle = math.radians(tw["hull_angle_deg"])
    steps = tw["steps_per_section"]
    pitched = fb.tower_top_deflection(spec, (0.0, angle, 0.0), steps_per_section=steps)
    rolled = fb.tower_top_deflection(spec, (angle, 0.0, 0.0), steps_per_section=steps)

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValueError as exc:
            return f"ValueError: {exc}"

    def r9(x):
        return round(float(x), 9) + 0.0  # + 0.0 drops -0.0
    return {
        "mass_kg": mass, "centre_m": [r9(x) for x in centre],
        "inertia_kg_m2": [[r9(x) for x in row] for row in inertia],
        "pitched": {k: r9(v) for k, v in pitched.items()},
        "rolled": {k: r9(v) for k, v in rolled.items()},
        "f42_nan_mass": refusal(lambda: fb.combine_mass_properties(
            [(math.nan, (0.0, 0.0, 0.0), np.zeros((3, 3)))])),
        "f42_no_parts": refusal(lambda: fb.combine_mass_properties([])),
        "f43_negative_steps": refusal(lambda: fb.tower_top_deflection(spec, steps_per_section=-3)),
        "f43_boolean_rotation": refusal(lambda: fb.tower_top_deflection(spec, (True, 0.0, 0.0))),
    }


def calculate_mass_basis_disposition():
    """Revision AC: F45, the iea15_mass_basis sentence follows its own flags."""
    import copy

    from digitalmodel.floating_wind.iea15_mass_basis import mass_basis
    from digitalmodel.floating_wind.iea15_orcaflex_spec import build_spec, load_sources

    sources = load_sources()
    spec, basis = build_spec(*sources), sources[0]
    packaged = mass_basis(spec, basis)

    def at(mass):
        moved = copy.deepcopy(spec)
        moved["fowt"]["hull"]["mass"] = mass / 1000
        r = mass_basis(moved, basis)
        return {"system_mass": r["system_mass"], "published_system_mass": r["published_system_mass"],
                "deviation": r["deviation"],
                "draft_at_published_mass_within_tolerance":
                    r["draft_at_published_mass_within_tolerance"],
                "disposition": f"Synthetic model mass {mass / 1000:,.3f} t. " + r["disposition"]}
    kept = {k: packaged[k] for k in (
        "system_mass", "published_system_mass", "deviation", "still_water_heave",
        "still_water_heave_at_published_mass", "draft_tolerance",
        "draft_at_model_mass_within_tolerance",
        "draft_at_published_mass_within_tolerance", "disposition")}
    # The equilibrium solve differs between machines in the last digits; the
    # heaves are kept to 1e-9 m so the rebuild is byte-identical everywhere.
    for key in ("still_water_heave", "still_water_heave_at_published_mass"):
        kept[key] = round(kept[key], 9)
    return {
        "packaged": kept,
        "f45_published_equal_to_model": at(packaged["published_system_mass"]),
        "f45_published_one_percent_above_model": at(packaged["published_system_mass"] / 1.01),
    }


def calculate_platform_builder():
    """Revision AB: F44, the builder names platform_cases.to_modular_spec accepts."""
    import copy

    from digitalmodel.floating_wind import platform_cases as pc

    rows = pc.load_platforms(pc.ROOT / "data" / "floating_wind_platforms")
    built = pc.expand_cases(rows, sea_states=pc.DEFAULT_SEA_STATES, headings_deg=[0.0])
    cases = {c["method"]["builder"]: c for c in built if c["method"]["builder"] is not None}

    def build_with(builder_of_case, name):
        case = copy.deepcopy(cases[builder_of_case])
        case["method"]["builder"] = name
        try:
            pc.to_modular_spec(case)
            return "built"
        except ValueError as exc:
            return f"ValueError: {exc}"
    return {
        "builders": sorted(pc.BUILDERS),
        "known_builds": {b: build_with(b, b) for b in sorted(pc.BUILDERS)},
        "f44_orcaflex_on_oc4": build_with("oc4", "orcaflex"),
        "f44_upper_case_iea15": build_with("iea15", "IEA15"),
    }


def calculate_oc3_spec():
    """Revision AF: the OC3 spar builder, its member drag (H31) and F46, F47."""
    import copy

    from digitalmodel.floating_wind import oc3_orcaflex_spec as oc3

    basis, data = oc3.load_sources()
    spec = oc3.build_oc3_spec(basis, data)
    hull = spec["fowt"]["hull"]

    def refused(call):
        try:
            call()
        except ValueError as exc:
            return f"ValueError: {exc}"
        return "accepted"

    def edited(path_fn, value):
        changed = copy.deepcopy(data)
        path_fn(changed["hydrodynamics"], value)
        return changed

    def set_cd(h, v):
        h["member_simple_coefficients"]["value"]["SimplCd"] = v

    def set_diameter(h, v):
        h["member_property_sets"]["value"][0][1] = v

    def set_damping(h, v):
        h["additional_linear_damping"]["value"][0][0] = v
    return {
        "water_density_te_m3": spec["environment"]["water"]["density"],
        "cd": data["hydrodynamics"]["member_simple_coefficients"]["value"]["SimplCd"],
        "quadratic_damping": hull["other_quadratic_damping"],
        "linear_damping": hull["other_linear_damping"],
        "f46_nan_density": refused(lambda: oc3.member_quadratic_damping(data, math.nan)),
        "f46_negative_cd": refused(
            lambda: oc3.member_quadratic_damping(edited(set_cd, -0.6), 1.025)),
        "f46_zero_diameter": refused(
            lambda: oc3.member_quadratic_damping(edited(set_diameter, 0.0), 1.025)),
        "f47_negative_damping": refused(
            lambda: oc3.build_oc3_spec(basis, edited(set_damping, -1.0e5))),
    }


def calculate_barge_tlp_specs():
    """Revision AI: the ITI barge and MIT/NREL TLP builders and their member drag (H32)."""
    import copy

    from digitalmodel.floating_wind import iti_barge_orcaflex_spec as iti
    from digitalmodel.floating_wind import mit_nrel_tlp_orcaflex_spec as tlp
    from digitalmodel.floating_wind.oc3_orcaflex_spec import member_quadratic_damping

    rows = {}
    for key, module, build in (("iti_barge", iti, iti.build_iti_barge_spec),
                               ("mit_nrel_tlp", tlp, tlp.build_mit_nrel_tlp_spec)):
        basis, data = module.load_sources()
        spec = build(basis, data)
        hull = spec["fowt"]["hull"]
        hydro = data["hydrodynamics"]
        coeff = hydro["member_simple_coefficients"]["value"]
        (_, _, _, z_bottom, *_), (_, _, _, z_top, *_) = hydro["member_joints"]["value"]
        density = spec["environment"]["water"]["density"]
        spring = copy.deepcopy(data)
        spring["hydrodynamics"]["additional_linear_stiffness"]["value"][5][5] = 1.0e5
        try:
            build(basis, spring)
            refusal = "accepted"
        except ValueError as exc:
            refusal = f"ValueError: {exc}"
        rows[key] = {
            "water_density_te_m3": density,
            "cd": coeff["SimplCd"],
            "axial_drag_coefficient": coeff["SimplAxCd"],
            "diameter_m": hydro["member_property_sets"]["value"][0][1],
            "draft_m": z_top - z_bottom,
            "member_drag": member_quadratic_damping(data, density, axial_drag="omit",
                                                    marine_growth_depths=0),
            "quadratic_damping": hull["other_quadratic_damping"],
            "linear_damping": hull["other_linear_damping"],
            "nonzero_addclin": refusal,
        }
    return rows


def calculate_oc4_spec_mass():
    """Revision AJ: the OC4-DeepCwind builder's whole-system mass properties (H33)."""
    from digitalmodel.floating_wind import oc4_orcaflex_spec as oc4

    basis, data = oc4.load_sources()
    hull = oc4.build_oc4_spec(basis, data)["fowt"]["hull"]
    return {
        "components": len(basis["system"]["components"]),
        "mass_te": hull["mass"],
        "centre_of_mass_m": hull["centre_of_mass"],
        "inertia_te_m2": hull["inertia_about_centre_of_mass"],
    }


def _bisect(fn, lo, hi, tol=1e-15):
    f_lo = fn(lo)
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        f_mid = fn(mid)
        if f_lo * f_mid <= 0.0:
            hi = mid
        else:
            lo, f_lo = mid, f_mid
        if hi - lo < tol:
            break
    return 0.5 * (lo + hi)


def calculate_thrust():
    """Revision S: surge equilibrium of the revision P spread under a steady thrust, and F38."""
    import math

    import numpy as np

    from digitalmodel.floating_wind import fowt_static_checks as fs

    ca, cfg, th = INPUTS["catenary"], INPUTS["spread"], INPUTS["thrust"]
    length, w, ea, h, v = ca["length_m"], ca["w_n_per_m"], ca["ea_n"], ca["h_n"], cfg["v_n"]
    span, rise = fs.catenary_endpoint(h, v, length, w, ea)
    rf, zf = cfg["fairlead_radius_m"], cfg["fairlead_z_m"]
    heads = [math.radians(a) for a in cfg["headings_deg"]]
    model = fs.Model(
        mass=1.0e7, cog=np.zeros(3), inertia_cg=np.eye(3), volume=1.0e4, rho=1025.0,
        g=9.80665, k_hydro=np.zeros((3, 3)),
        fairleads=np.array([[rf * math.cos(a), rf * math.sin(a), zf] for a in heads]),
        anchors=np.array([[(rf + span) * math.cos(a), (rf + span) * math.sin(a), zf - rise]
                          for a in heads]),
        length=length, w=w, ea=ea, mbl=None)
    hub = th["hub_m"]
    eq = fs.equilibrium(model, th["thrust_n"], hub, 0.0, free=(0,))
    small = fs.equilibrium(model, th["small_thrust_n"], hub, 0.0, free=(0,))

    def refusal(fn):
        try:
            fn()
            return "accepted"
        except ValueError as exc:
            return f"ValueError: {exc}"

    # Rounded so that solver noise in the last digits does not change the
    # committed report, which must rebuild byte for byte.
    return {
        "surge_m": round(float(eq["position"][0]), 9),
        "mooring_fx_n": round(float(eq["mooring_load"][0]), 3) + 0.0,
        "line_h_n": [round(line["horizontal"], 3) for line in eq["lines"]],
        "small_surge_m": round(float(small["position"][0]), 9),
        "f38_nan_hub": refusal(lambda: fs.equilibrium(
            model, th["thrust_n"], [math.nan, 0.0, 100.0], 0.0, free=(0,))),
        "f38_boolean_hub": refusal(lambda: fs.equilibrium(
            model, th["thrust_n"], [0.0, 0.0, True], 0.0, free=(0,))),
    }


def calculate_tlp():
    """Revision E: the TLP hydrostatics and tendon periods, and the F14 refusals."""
    from pydantic import ValidationError

    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, TLP

    i = INPUTS["tlp"]

    def refused(**change):
        try:
            TLP(**{**i, **change})
        except ValidationError as exc:
            return f"ValidationError: {exc.errors()[0]['msg']}"
        return "accepted"

    return {
        "properties": TLP(**i).properties(IEA_15MW_RNA).model_dump(mode="json"),
        "f14_infinite_ea": refused(tendon_EA_N=float("inf")),
        "f14_boolean_diameter": refused(column_diameter=True),
    }


def calculate_sweep():
    """Revision G: two lever changes on the synthetic project, and the F17-F19 refusals."""
    from digitalmodel.floating_wind import economics as ec
    from digitalmodel.floating_wind.sweep import DriverScenario, LeverChange, apply_change, run_sweep

    econ = ec.ProjectEconomics.from_mapping(INPUTS["synthetic"])

    def refused(**change):
        try:
            apply_change(econ, LeverChange(**change))
        except ValueError as exc:
            errors = getattr(exc, "errors", None)
            return f"ValidationError: {errors()[0]['msg']}" if errors else f"ValueError: {exc}"
        return "accepted"

    rows = run_sweep(econ, [DriverScenario(**s) for s in INPUTS["sweep"]])
    return {
        "rows": [r.model_dump() for r in rows],
        "f17_capacity_factor": refused(path="capacity_factor", value=1.5),
        "f17_zero_discount": refused(path="financial.discount_rate", value=0.0),
        "f17_infinite_scale": refused(path="capex.substructure", scale=float("inf")),
        "f18_boolean_value": refused(path="capex.substructure", value=True),
        "f19_fractional_life": refused(path="financial.design_life_years", scale=1.01),
    }


def tradespace_load_case():
    """Revision AE: the one named load case of the trade space, as a mapping."""
    from digitalmodel.floating_wind.screening import LoadCase

    name = INPUTS["tradespace"].get("load_case")
    if not isinstance(name, str) or not name.strip():
        raise ValueError("tradespace load_case must be a nonempty name")
    cases = [c for c in INPUTS["load_cases"] if c["name"] == name]
    if len(cases) != 1:
        raise ValueError(f"tradespace load_case {name!r} must name exactly one of INPUTS['load_cases']")
    case = cases[0]
    # The JSON record and the screen must use the same numbers without coercion.
    for field in ("hs_m", "tp_s", "steady_load_kN"):
        if type(case.get(field)) not in (int, float):
            raise ValueError(f"tradespace load_case {field} must be a number")
    return LoadCase(**case).model_dump()


def calculate_tradespace():
    """Revision H: Pareto front and correlations of a spar sweep, and the F20-F21 refusals."""
    from digitalmodel.floating_wind import tradespace as ts
    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
    from digitalmodel.floating_wind.screening import LoadCase, ScreeningCriteria, screen_concept
    from digitalmodel.orcaflex.batch_parametric import ParameterSweep

    i, t = INPUTS, INPUTS["tradespace"]
    case = tradespace_load_case()
    results = screen_concept(
        "spar", i["spar"],
        [ParameterSweep(name="steel_mass_t", values=t["steel_mass_t"]),
         ParameterSweep(name="draft", values=t["draft"])],
        IEA_15MW_RNA, [LoadCase(**case)], ScreeningCriteria(**i["criteria"]))
    objectives = [tuple(o) for o in t["objectives"]]

    def refused(call):
        try:
            call()
        except ValueError as exc:
            return f"ValueError: {exc}"
        return "accepted"

    keep = ("case_id", "param_steel_mass_t", "param_draft", "steel_mass_t", "governing_margin", "GM_m")
    return {
        "load_case": case,
        "records": [{k: r[k] for k in keep} for r in ts.metric_records(results)],
        "governing_checks": [v.governing_check for v in results.variants],
        "front": [r["case_id"] for r in ts.pareto_front(results, objectives)],
        "correlation": ts.correlation_map(results, columns=t["columns"]),
        "f20_unknown_objective": refused(lambda: ts.pareto_front(results, [("steel_mas", "min")])),
        "f21_unknown_column": refused(lambda: ts.correlation_map(results, columns=["param_draft", "nope"])),
    }


def calculate_tradespace_economics():
    """Revision I: LCOE per spar variant and the front over LCOE, and the F22-F23 refusals."""
    from digitalmodel.floating_wind import economics as ec
    from digitalmodel.floating_wind import tradespace_economics as te
    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
    from digitalmodel.floating_wind.screening import LoadCase, ScreeningCriteria, screen_concept
    from digitalmodel.orcaflex.batch_parametric import ParameterSweep

    i, t = INPUTS, INPUTS["tradespace"]
    results = screen_concept(
        "spar", i["spar"],
        [ParameterSweep(name="steel_mass_t", values=t["steel_mass_t"]),
         ParameterSweep(name="draft", values=t["draft"])],
        IEA_15MW_RNA, [LoadCase(**tradespace_load_case())], ScreeningCriteria(**i["criteria"]))
    econ = ec.ProjectEconomics.from_mapping(i["synthetic"])
    objectives = [("lcoe_usd_per_mwh", "min"), ("governing_margin", "max")]

    def refused(call):
        try:
            call()
        except ValueError as exc:
            return f"ValueError: {exc}"
        return "accepted"

    keep = ("case_id", "steel_mass_t", "param_draft", "governing_margin", "lcoe_usd_per_mwh")
    return {
        "reference_steel_mass_t": te.mean_steel_mass_t(results.variants),
        "base_lcoe_usd_per_mwh": ec.compute_lcoe(econ).lcoe_usd_per_mwh,
        "records": [{k: r[k] for k in keep} for r in te.lcoe_records(results, econ)],
        "objectives": [list(o) for o in objectives],
        "front": [r["case_id"] for r in te.pareto_front_with_lcoe(results, econ, objectives)],
        "f22_nan_reference": refused(lambda: te.variant_lcoe(results.variants[0], econ,
                                                              reference_steel_mass_t=math.nan)),
        "f22_inf_reference": refused(lambda: te.variant_lcoe(results.variants[0], econ,
                                                              reference_steel_mass_t=math.inf)),
        "f23_unknown_objective": refused(lambda: te.pareto_front_with_lcoe(
            results, econ, [("lcoe_usd_per_mwh", "min"), ("steel_mas", "min")])),
    }


def calculate_economics_report():
    """Revision J: the data sheet cells of the synthetic project, and the F24 refusal."""
    from digitalmodel.floating_wind import economics as ec
    from digitalmodel.floating_wind import economics_report as er

    econ = ec.ProjectEconomics.from_mapping(INPUTS["synthetic"])
    sheet = er.render_lcoe_data_sheet_html(econ, ec.compute_lcoe(econ))

    def cells(anchor):
        section = sheet.split(f'id="{anchor}"')[1].split('<div class="section"')[0]
        found = re.findall(r"<td>(?:<strong>)?([^<]*)", section)
        return [found[k:k + 3] for k in range(0, len(found), 3)]

    try:
        er.lcoe_data_sheet(econ, ec.compute_lcoe(ec.base_case()))
        f24 = "accepted"
    except ValueError as exc:
        f24 = f"ValueError: {exc}"
    return {
        "headline": re.search(r"LCOE <strong>([^<]+)</strong>", sheet).group(1),
        "sections": re.findall(r'<div class="section" id="(\w+)"', sheet),
        "capex_rows": cells("capex"),
        "totex_rows": cells("totex"),
        "f24_other_result": f24,
    }


def calculate_economics_workflow():
    """Revision K: the router summary of the synthetic project, and the F25 and F26 refusals."""
    from pydantic import ValidationError

    from digitalmodel.floating_wind.economics_workflow import FloatingWindEconomicsWorkflow

    def run(extra):
        spec = {"project": json.loads(json.dumps(INPUTS["synthetic"])), **extra}
        return FloatingWindEconomicsWorkflow().router({"floating_wind_economics": spec})

    def refusal(extra):
        try:
            run(extra)
            return "accepted"
        except (ValueError, ValidationError) as exc:
            # Drop pydantic's versioned "For further information" URL.
            text = " ".join(str(exc).split()).split(" For further information")[0]
            return f"{type(exc).__name__}: {text}"

    return {
        "summary": run({})["floating_wind_economics"]["result"],
        "f25_unknown_key": refusal({"reliablity": {"failure_rate_reduction": 0.5}}),
        "f26_empty_reliability": refusal({"reliability": {}}),
        "f26_sensitivities_mapping": refusal({"sensitivities": {}}),
    }


def calculate_barge():
    """Revision F: the barge hydrostatics and periods, and the F14 refusals."""
    from pydantic import ValidationError

    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, Barge, Spar, TurbineTopside

    i = INPUTS["barge"]

    def refused(cls, base, **change):
        try:
            cls(**{**base, **change})
        except ValidationError as exc:
            return f"ValidationError: {exc.errors()[0]['msg']}"
        return "accepted"

    spar = INPUTS["spar"]
    topside = IEA_15MW_RNA.model_dump()
    return {
        "properties": Barge(**i).properties(IEA_15MW_RNA).model_dump(mode="json"),
        "f14_barge_infinite_beam": refused(Barge, i, beam=float("inf")),
        "f14_barge_boolean_draft": refused(Barge, i, draft=True),
        "f14_spar_infinite_diameter": refused(Spar, spar, diameter=float("inf")),
        "f14_spar_boolean_draft": refused(Spar, spar, draft=True),
        "f14_topside_infinite_hub": refused(TurbineTopside, topside, hub_height_m=float("inf")),
        "f14_topside_boolean_rna": refused(TurbineTopside, topside, rna_mass_t=True),
    }


def public_names():
    """Names in the module's __all__."""
    tree = ast.parse((ROOT / PACKAGE / f"{MODULE}.py").read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            return [e.value for e in node.value.elts]
    return []


def inventory_rows():
    """Bind the inventory to the module's __all__."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the module source")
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
    r, b = w["result"], data["base_case"]
    bi, br = b["inputs"], b["result"]
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    capex_rows = "".join(f"<tr><td>{esc(k)}</td><td>{v:.0f}</td><td>{bi['capex'][k]:.0f}</td></tr>"
                         for k, v in i["synthetic"]["capex"].items())
    split_rows = "".join(
        f"<tr><td>{esc(n)}</td><td>{x['capex_per_mwh']:.3f}</td><td>{x['opex_per_mwh']:.3f}</td>"
        f"<td>{x['decomex_per_mwh']:.3f}</td><td>{x['lcoe_usd_per_mwh']:.3f}</td></tr>"
        for n, x in (("Synthetic, 100 MW", r), ("Packaged base case, 495 MW", br)))
    rl, sc, pk = data["reliability"], data["scaling"], data["packaged_calibration"]
    scr = data["screening"]
    sm = data["semi"]
    smp = sm["properties"]
    tl = data["tlp"]
    tlp = tl["properties"]
    bg = data["barge"]
    td = data["tradespace"]
    # The fixed revision C comparison and revision H caption require these cases.
    cases = i["load_cases"]
    if (i["tradespace"].get("load_case") != "operational"
            or td.get("load_case") != OPERATIONAL_CASE
            or len(cases) != 2 or OPERATIONAL_CASE not in cases or SEVERE_CASE not in cases):
        raise ValueError("Revision H requires the operational load case and revision C comparison")
    tdc = td["correlation"]
    te = data["tradespace_economics"]
    te_rows = "".join(
        f"<tr><td>{esc(r['case_id'])}</td><td>{r['steel_mass_t']:,.0f}</td><td>{r['param_draft']:.0f}</td>"
        f"<td>{r['lcoe_usd_per_mwh']:.4f}</td><td>{r['governing_margin']:.4f}</td>"
        f"<td>{'yes' if r['case_id'] in te['front'] else 'no'}</td></tr>" for r in te["records"])
    te_by_mass = {r["steel_mass_t"]: r["lcoe_usd_per_mwh"] for r in te["records"]}
    er = data["economics_report"]
    ew = data["economics_workflow"]
    scp = data["semi_centre"]["properties"]
    qu = data["qualification"]
    sd = data["standardization"]
    ca = data["catenary"]
    ca_in = INPUTS["catenary"]
    ms = data["spread"]
    seq = data["still_water"]
    seq_in = INPUTS["still_water"]
    kr = data["spread_stiffness"]["k_matrix"]
    krs = data["spread_stiffness"]
    th, th_in = data["thrust"], INPUTS["thrust"]
    ft, ft_in = data["free_thrust"], INPUTS["free_thrust"]
    nat, nat_in = data["natural"], INPUTS["natural"]
    nfq, nfq_in = data["natural_frequency"], INPUTS["natural_frequency"]
    fbd, fbt = data["flexible_body"], INPUTS["flexible_body"]["tower"]
    pbd = data["platform_builder"]
    mbd = data["mass_basis_disposition"]
    o3 = data["oc3_spec"]
    bt = data["barge_tlp_specs"]
    ai_barge, ai_tlp = bt["iti_barge"], bt["mit_nrel_tlp"]
    aj = data["oc4_spec_mass"]
    cfg_z = -INPUTS["spread"]["fairlead_z_m"]
    kr_names = ["surge", "sway", "heave", "roll", "pitch", "yaw"]
    kr_rows = "".join(
        f"<tr><td>{name}</td>" + "".join(f"<td>{x:,.1f}</td>" for x in row) + "</tr>"
        for name, row in zip(kr_names, kr)
    )
    ca_kind = ["part on the seabed", "touchdown at the anchor", "fully suspended"]
    ca_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{row['v_n'] / 1e3:,.1f}</td><td>{row['grounded_m']:.3f}</td>"
        f"<td>{row['x_m']:.4f}</td><td>{row['z_m']:.4f}</td></tr>"
        for k, row in zip(ca_kind, ca["rows"])
    )
    sd_in = INPUTS["standardization"]
    sd_lc = sd["learning_curve"]
    sd_base = data["worked"]["result"]["lcoe_usd_per_mwh"]
    sd_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{INPUTS['synthetic']['capex'][k]:,.1f}</td>"
        f"<td>{sd['capex_learning'][k]:,.1f}</td><td>{sd['capex_both'][k]:,.1f}</td></tr>"
        for k in INPUTS["synthetic"]["capex"]
    )
    qu_score = {r["name"]: r["score"] for r in qu["ranked"]}
    qu_rows = "".join(
        f"<tr><td>{esc(r['name'])}</td><td>{INPUTS['qualification'][r['name']][0]}</td>"
        f"<td>{r['score']:.4f}</td><td>{esc(r['verdict'])}</td></tr>"
        for r in qu["ranked"]
    )
    ew_lcoe = ew["summary"]["lcoe"]
    ew_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{ew_lcoe[k]:,.3f}</td></tr>"
        for k in ("capex_per_mwh", "opex_per_mwh", "decomex_per_mwh", "lcoe_usd_per_mwh"))
    er_rows = "".join(
        f"<tr><td>{esc(a)}</td><td>{esc(b)}</td><td>{esc(c)}</td></tr>" for a, b, c in er["totex_rows"])
    trade_rows = "".join(
        f"<tr><td>{esc(r['case_id'])}</td><td>{r['param_steel_mass_t']:,.0f}</td><td>{r['param_draft']:.0f}</td>"
        f"<td>{r['GM_m']:.3f}</td><td>{r['governing_margin']:.4f}</td>"
        f"<td>{'yes' if r['case_id'] in td['front'] else 'no'}</td></tr>" for r in td["records"])
    bgp = bg["properties"]
    sw = data["sweep"]
    swr = {x["name"]: x for x in sw["rows"]}
    sw_sub, sw_cf = swr["substructure -25 %"], swr["capacity factor 0.45"]
    schk = {c["name"]: c for c in sm["checks"]}
    semi_rows = "".join(
        f"<tr><td>{esc(c['name'])}</td><td>{c['value']:.4f}</td><td>{c['limit']:.4f}</td>"
        f"<td>{c['margin']:.4f}</td><td>{'pass' if c['passed'] else 'FAIL'}</td><td>{esc(c['basis'])}</td></tr>"
        for c in sm["checks"])
    sp = scr["properties"]
    chk = {c["name"]: c for c in scr["checks"]}
    check_rows = "".join(
        f"<tr><td>{esc(c['name'])}</td><td>{c['value']:.4f}</td><td>{c['limit']:.4f}</td>"
        f"<td>{c['margin']:.4f}</td><td>{'pass' if c['passed'] else 'FAIL'}</td><td>{esc(c['basis'])}</td></tr>"
        for c in scr["checks"])
    sweep_rows = "".join(
        f"<tr><td>{d * 100:.0f}</td><td>{x['energy_discounted_mwh']:,.0f}</td><td>{x['totex_discounted_usd'] / 1e6:.3f}</td>"
        f"<td>{x['capex_per_mwh']:.3f}</td><td>{x['lcoe_usd_per_mwh']:.3f}</td></tr>"
        for d, x in zip(i["discount_sweep"], data["discount_sweep"]))
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Floating wind module report: LCOE and TOTEX economics</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Floating wind module report: LCOE and TOTEX economics</h1>
<p>Discounted levelised cost of energy from a CAPEX, OPEX and DECOMEX stack; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The synthetic 100 MW project (10 &times; 10 MW, capacity factor 0.40, CAPEX 4,000 $/kW, OPEX 100 $/kW/yr escalating at 2 %, DECOMEX 200 $/kW, 5 % discount rate, 20 years) has an LCOE of {r['lcoe_usd_per_mwh']:.3f} $/MWh [H, S]. CAPEX is {r['capex_per_mwh']:.3f} $/MWh of that, OPEX {r['opex_per_mwh']:.3f} and DECOMEX {r['decomex_per_mwh']:.3f}. The engine agrees with closed-form annuity sums to a relative tolerance of 1e-12 [T]. The packaged base case (15 MW &times; 33) gives {br['lcoe_usd_per_mwh']:.3f} $/MWh. The module states that this reproduces the $184/MWh of its public source; that figure is not checked against the source here [S].</p>
<p>The code review found two defects, now fixed. A boolean was read as a count: <code>design_life_years=True</code> became a one-year life, which gave $1,989.78/MWh for the base case, and <code>turbine_count=True</code> became one turbine. Revision A refused only a Python boolean; a NumPy boolean such as <code>np.True_</code> still gave the one-year life and $1,989.78/MWh until revision W. Infinite inputs were accepted: an infinite turbine rating gave a NaN LCOE, which no ranking can order, and an infinite cost gave an infinite LCOE. Both are now refused with a ValidationError. Three further findings are recorded in section 8.</p>
<p>Revision B adds the reliability and scaling drivers. A 50 % failure-rate reduction with the module's default coefficients (93 % of OPEX failure-driven, 3.3 % energy lost to failures) cuts OPEX to {rl['opex_per_kw_year']:.3f} $/kW/yr and raises the capacity factor to {rl['capacity_factor']:.5f}; the synthetic LCOE falls to {rl['result']['lcoe_usd_per_mwh']:.3f} $/MWh [H8]. Re-costing the synthetic project from 10 MW to 20 MW turbines (10 of them) with synthetic scaling bases gives CAPEX {sc['capex_per_kw']:.0f} $/kW, OPEX {sc['opex_per_kw_year']:.0f} $/kW/yr and an LCOE of {sc['result']['lcoe_usd_per_mwh']:.3f} $/MWh [H9]. Both agree with closed-form annuities to 1e-12 [T]. The review found two defects in the drivers, now fixed: <code>scale_economics</code> did not validate the scaled project, so <code>turbine_count=True</code> gave one turbine and $1,395.62/MWh for the base case (F6), and <code>ReliabilityScenario</code> read <code>failure_rate_reduction=True</code> as a 100 % reduction (F7).</p>
<p>Revision C adds the concept screen. A synthetic spar (diameter 15 m, draft 120 m, 3,000 t of steel) carrying the module's IEA 15 MW reference topside displaces {sp['displacement_t']:,.1f} t, needs {sp['ballast_mass_t']:,.1f} t of ballast and has GM {sp['GM_m']:.3f} m. Its heave and pitch periods are {sp['heave_natural_period_s']:.3f} s and {sp['pitch_natural_period_s']:.3f} s [H10]. Against two synthetic sea states (Tp 10 s and 14 s) and a 100 kN/m mooring with a 30 m allowable offset, every check passes, and the check with the smallest margin is {esc(scr['governing_check'])} ({scr['governing_margin']:.3f}, in the check's own unit) [H10, T]. The review found three defects, now fixed: an infinite peak period passed the motion check (F8), a reversed or NaN modal band passed periods inside it and a half-given mooring skipped the offset check (F9), and an empty load-case list gave no reason (F10).</p>
<p>Revision D adds the semi-submersible floater. A synthetic semi (three columns of 12.5 m diameter on a 40 m radius, draft 20 m, pontoons 7 m high with 10,000 m&sup3;, 4,000 t of steel) carrying the same topside displaces {smp['displacement_t']:,.1f} t, needs {smp['ballast_mass_t']:,.1f} t of ballast and has GM {smp['GM_m']:.3f} m. Its heave and pitch periods are {smp['heave_natural_period_s']:.3f} s and {smp['pitch_natural_period_s']:.3f} s [H11]. Against the same sea states and mooring the variant {'passes every check' if sm['passed'] else 'fails at least one check'}; the check with the smallest margin is {esc(sm['governing_check'])} ({sm['governing_margin']:.3f}, in the check's own unit) [H11, T]. The review found two defects, now fixed: infinite inputs gave a NaN or infinite GM or period while the concept stayed feasible, and a boolean was read as a 1 m column (F12); columns that overlap on their ring were accepted (F13).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>Revision F adds the barge. A synthetic barge (60 m long, 50 m beam, draft 10 m, 3,000 t of steel, module defaults for the block and waterplane coefficients) carrying the same topside displaces {bgp['displacement_t']:,.1f} t, has GM {bgp['GM_m']:.3f} m and heave and pitch periods of {bgp['heave_natural_period_s']:.3f} s and {bgp['pitch_natural_period_s']:.3f} s [H13]. <code>Spar</code>, <code>Barge</code> and <code>TurbineTopside</code> had the F12 defects, now fixed (F14, rest). The barge KB and waterplane inertia hold only for a box (F16).</p>
<p>Revision G adds the cost-driver sweep. On the synthetic project, a 25 % cut in substructure CAPEX moves LCOE by {sw_sub['delta_vs_base']:.3f} $/MWh ({sw_sub['pct_vs_base']:.3f} %), and a capacity factor of 0.45 in place of 0.40 moves it by {sw_cf['delta_vs_base']:.3f} $/MWh ({sw_cf['pct_vs_base']:.3f} %) [H14]. Before this revision a lever change was applied without the model's checks: a capacity factor of 1.5 or a discount rate of 0 was computed, and an infinite scale gave an infinite LCOE (F17). A boolean lever was read as 1 (F18), and an integer field was rounded without a note (F19). All three are now refused.</p>
<p>Revision H adds the trade space. The revision C spar swept over steel mass (2,500, 3,000 and 3,500 t) and draft (110 and 130 m) gives six feasible variants, all governed by the motion check. The margins are for the operational sea state only (Hs {td['load_case']['hs_m']:g} m, Tp {td['load_case']['tp_s']:g} s); revision C also screened the spar at Tp 14 s, and its margin came from that sea state, so the two margins are not comparable. Over minimum steel mass and maximum governing margin, the Pareto front is the three 130 m variants, because at each steel mass the deeper draft has the larger margin [H15]. Across the six variants, draft correlates with GM at r = {tdc['param_draft']['GM_m']:.3f}, and steel mass with GM at r = {tdc['param_steel_mass_t']['GM_m']:.3f} [H15]. The review fixed two defects. F20: an objective key that no record holds (for example a misspelt <code>steel_mas</code>) returned every variant as the front. F21: an unknown correlation column was dropped without a note. Both are now refused.</p>
<p>Revision I adds <code>tradespace_economics</code>. Each variant of the revision H spar sweep takes the synthetic project with its substructure CAPEX scaled by steel mass against the {te['reference_steel_mass_t']:,.0f} t mean, so the 2,500 t and 3,500 t variants have an LCOE of {te_by_mass[2500.0]:.4f} and {te_by_mass[3500.0]:.4f} $/MWh against {te['base_lcoe_usd_per_mwh']:.4f} $/MWh at 3,000 t, a step of {te_by_mass[3000.0] - te_by_mass[2500.0]:.4f} $/MWh per 500 t [H16]. Over minimum LCOE and maximum governing margin, the front is again the three 130 m variants [H16]. The review fixed two defects. F22: a NaN reference steel mass gave a NaN LCOE, and an infinite one dropped the substructure CAPEX without a note. F23: <code>pareto_front_with_lcoe</code> with an objective key that no record holds returned every variant as the front, the defect F20 fixed in <code>tradespace</code>. Both are now refused.</p>
<p>Revision J adds <code>economics_report</code>, the one-page LCOE/TOTEX data sheet. For the synthetic project the sheet shows a headline of {esc(er['headline'])}, and each CAPEX and TOTEX cell equals its closed form at the printed precision [H17]. The review fixed one defect. F24: the sheet printed the inputs from the project and the costs from whatever result it was given, so a result of another project appeared under this project's inputs. It now refuses a result that <code>compute_lcoe</code> does not reproduce.</p>
<p>Revision K adds <code>economics_workflow</code>, the router that runs a case from an <code>input.yml</code>. For the synthetic project its summary gives an LCOE of {ew_lcoe['lcoe_usd_per_mwh']:.3f} $/MWh, equal to the closed form of H1 at the three printed decimals [H18]. The review fixed two defects. F25: a key under <code>floating_wind_economics</code> that no part of the workflow reads was ignored, so a misspelt <code>reliablity</code> block ran the case without the scenario. F26: an empty <code>reliability</code> block, or a <code>sensitivities</code> block that is not a list, was skipped or failed on its keys. Both are now refused.</p>
<p>Revision L adds an optional centre column to the semi-submersible. The revision D semi with a 10 m centre column displaces {scp['displacement_t']:,.1f} t against {smp['displacement_t']:,.1f} t, has a waterplane of {scp['waterplane_area_m2']:.3f} m&sup2; and GM {scp['GM_m']:.3f} m against {smp['GM_m']:.3f} m; its heave and pitch periods are {scp['heave_natural_period_s']:.3f} s and {scp['pitch_natural_period_s']:.3f} s [H19]. Before this revision a <code>centre_column_diameter</code> was dropped without a note, so the semi was screened without its centre column. A centre column that overlaps the ring columns is now refused: <code>{esc(data['semi_centre']['f14_centre_overlap'][:120])}</code>&hellip; [S, T]. Heave plates are still not modelled.</p>
<p>Revision M adds the technology-qualification gate <code>qualification</code>. It scores a concept as the weighted mean of its maturity on the packaged criteria (technology readiness 0.35, track record 0.25, supply-chain readiness 0.20, cost confidence 0.20) and splits the score at {qu['criteria']['qualified_threshold']:.2f} and {qu['criteria']['conditional_threshold']:.2f}. The weights and thresholds are module inputs with no cited calibration [S]. Three synthetic concepts score {qu_score['mature_semi']:.2f} (qualified), {qu_score['pilot_spar']:.2f} (conditional) and {qu_score['novel_tlp']:.2f} (not qualified) [H20]. The review fixed four defects. F27: a boolean, NaN or fractional TRL was taken. F28: an infinite criterion weight gave a NaN score, and a boolean weight was read as 1. F29: a boolean maturity score or threshold was read as 1.0. F30: a score key that no criterion reads was ignored. Each is now refused.</p>
<p>Revision N adds the standardisation lever <code>standardization</code>. A Wright's-law learning curve multiplies the learning components by (n / n<sub>ref</sub>)<sup>log<sub>2</sub> LR</sup>, and a standardisation discount takes a fixed fraction off its own components. The packaged curve has LR {sd_lc['learning_rate']:.2f}, n<sub>ref</sub> {sd_lc['reference_units']:.0f} units, on substructure and installation; the learning rate is a calibration input that the module attributes to IRENA and Wiser et al., not checked here [S]. The synthetic project at {sd_in['cumulative_units']:.0f} units, two doublings, has a learning factor of {sd['factor']:.4f}; with a {sd_in['discount_fraction'] * 100:.0f} % discount on substructure, installation and development its CAPEX falls from {data['worked']['capex_per_kw']:,.1f} to {sd['capex_both_total_per_kw']:,.1f} $/kW and its LCOE from {sd_base:.3f} to {sd['lcoe_both']:.3f} $/MWh [H21]. The review fixed three defects. F31: a NaN, infinite or boolean deployment count was taken. F32: a boolean learning rate, reference count or discount fraction was read as a number, and an infinite reference count failed late. F33: a component named twice in a discount took the discount twice. Each is now refused.</p>
<p>Revision O adds the elastic catenary of <code>fowt_static_checks</code>, the licence-free mooring check of a generated FOWT model. <code>catenary_endpoint</code> gives the horizontal span and vertical rise of a line from its fairlead forces H and V, with a frictionless seabed at the anchor elevation, by the closed forms of Jonkman (2007), NREL/TP-500-41958, Sec. 2.5, which the module cites [S]. A synthetic line of {ca_in['length_m']:.0f} m, {ca_in['w_n_per_m']:,.0f} N/m submerged and EA {ca_in['ea_n']:.1e} N under H = {ca_in['h_n'] / 1e3:,.0f} kN is worked with part of it on the seabed, at touchdown and fully suspended, and checked against an integration of the line equations that uses no closed form [H22]. The review fixed one defect. F34: a boolean was read as 1, and inputs whose spans overflow raised OverflowError or returned NaN spans. Both are now refused. Equilibrium, stiffness and natural periods of the whole model are not covered by this revision.</p>
<p>Revision P adds the mooring stiffness of a whole <code>fowt_static_checks</code> model. <code>mooring_stiffness</code> differentiates the mooring load about the hull origin by central differences [S]. A synthetic spread of three revision O lines 120&deg; apart, each at H = 1,000 kN and V = 500 kN with 300 m on the seabed, has a horizontal stiffness of {ms['k11_n_per_m'] / 1e3:,.3f} kN/m in surge and {ms['k22_n_per_m'] / 1e3:,.3f} kN/m in sway, worked by hand from the closed-form catenary partials [H23]. The review fixed one defect. F35: a zero, negative or boolean step or angle was taken; a zero step gave a NaN stiffness and True was read as 1 m. Each is now refused. Equilibrium and natural periods of the whole model are not covered by this revision.</p>
<p>Revision Q adds the still-water equilibrium of a whole <code>fowt_static_checks</code> model. <code>equilibrium</code> solves the sum of mooring, hydrostatic and weight loads for the free surge, heave and pitch [S]. The revision P spread is placed so that each line carries exactly H = 1,000 kN and V = 500 kN when the hull has heaved to {seq_in['target_heave_m']:.3f} m, and the hull mass of {seq['mass_kg'] / 1e3:,.3f} t follows from the heave balance by hand [H24]. The module returns a heave of {seq['heave_m']:.6f} m, with surge {seq['surge_m']:.6f} m and pitch {seq['pitch_deg']:.6f}&deg;. The review fixed one defect. F36: <code>equilibrium</code> took <code>steps=0</code> and failed with UnboundLocalError, read a boolean steps, thrust or tilt as 1, accepted a repeated or out-of-range degree of freedom, and passed a NaN thrust to the line solver. Each is now refused. Natural periods of the whole model are not covered by this revision.</p>
<p>Revision R adds the full 6&times;6 mooring stiffness of the revision P spread. Every entry of <code>mooring_stiffness</code> is checked against a closed-form linearisation of the three lines that uses no finite differences [H25]: heave K<sub>33</sub> = {kr[2][2]:,.1f} N/m, roll and pitch K<sub>44</sub> = K<sub>55</sub> = {kr[4][4]:,.1f} N&middot;m/rad, yaw K<sub>66</sub> = {kr[5][5]:,.1f} N&middot;m/rad and the surge-pitch coupling K<sub>15</sub> = {kr[0][4]:,.1f} N/rad (Table 5k). The H25 check uses the raw matrix. For display and storage, entries below 1 in absolute value in their respective units are set to zero and the rest are rounded to 0.1. The review fixed one defect. F37: <code>mooring_stiffness</code> took the step in place on <code>q0</code>, so an all-zero integer <code>q0</code> truncated every step to zero and the stiffness came back as all zeros. An integer <code>q0</code> is now taken as floats (heave {krs['int_q0_k33_n_per_m']:,.1f} N/m), and a boolean, misshapen or non-finite <code>q0</code> is refused. Natural periods of the whole model and the equilibrium under thrust are not covered by this revision.</p>
<p>Revision S adds the equilibrium of a whole <code>fowt_static_checks</code> model under a steady thrust. <code>equilibrium</code> applies the thrust at the hub in equal steps and solves the free degrees of freedom [S]. The revision P spread, held in heave and pitch (<code>free=(0,)</code>), is pushed along +x by {th_in['thrust_n'] / 1e3:,.0f} kN at a hub {th_in['hub_m'][2]:.0f} m above the hull origin. It moves {th['surge_m']:.6f} m in surge, and the mooring returns {th['mooring_fx_n'] / 1e3:,.3f} kN in x. The downwind line slackens to H = {th['line_h_n'][0] / 1e3:,.3f} kN and the two upwind lines tighten to {th['line_h_n'][1] / 1e3:,.3f} kN. An independent bisection solve of the surge balance, with its own inversion of the line equations, gives 1.464947 m [H26]. A {th_in['small_thrust_n'] / 1e3:.0f} kN thrust moves the hull {th['small_surge_m'] * 1e3:.4f} mm, against T / K<sub>11</sub> = {th_in['small_thrust_n'] / ms['k11_n_per_m'] * 1e3:.4f} mm with the revision P surge stiffness [H23, H26]. The review fixed one defect. F38: <code>equilibrium</code> took the hub without a check. A NaN, infinite or boolean hub was accepted, and a surge-only solve returned an offset as if the hub were valid; a text or wrong-length hub failed inside NumPy. A list or integer hub is now taken as floats, and the others are refused. Revision T frees heave and pitch; the natural periods of the whole model are not covered.</p>
<p>Revision T adds the equilibrium under the same thrust with heave and pitch free (<code>free=(0, 2, 4)</code>). The revision P spread is placed on a synthetic hull of {ft_in['volume_m3']:,.0f} m<sup>3</sup> with K<sub>33</sub> = {ft_in['k33_n_per_m']:.1e} N/m and K<sub>55</sub> = {ft_in['k55_n_m_per_rad']:.1e} N m/rad. Its mass, {ft['mass_kg']:,.3f} kg, makes the hull float at zero heave with no thrust (m g = &rho; g Vol &minus; 3 V). The thrust turns with the hull, as <code>external</code> applies it [S]. The hull moves {ft['surge_m']:.6f} m in surge, {ft['heave_m'] * 1e3:.3f} mm in heave and {ft['pitch_rad']:.6f} rad ({math.degrees(ft['pitch_rad']):.3f} deg) in pitch. The surge is {(ft['surge_m'] - th['surge_m']) * 1e3:.1f} mm more than with heave and pitch held (revision S), because pitch gives the three fairleads, 15 m below the hull origin, a mean upwind shift of {cfg_z * math.sin(ft['pitch_rad']) * 1e3:.1f} mm, so the origin moves further for the lines to hold the thrust. The mooring returns {ft['mooring_fx_n'] / 1e3:,.3f} kN in x, which is &minus;T cos &theta;. An independent Newton solve of the three balances, with its own rotation, catenary inversion and loads, gives 1.739772 m, &minus;0.006778 m and 0.021725 rad [H27]. No defect was found in this path. Both solvers state the same rigid-body, linear-hydrostatic, quasi-static mooring model, so the agreement checks the implementation, not the model [H27].</p>
<p>Revision U adds the natural periods of a whole <code>fowt_static_checks</code> model. <code>natural_periods</code> solves the coupled surge, heave and pitch eigenproblem and the uncoupled yaw period with the added mass at each mode's own frequency [S]. The revision P spread is placed on a synthetic hull of {nat_in['mass_kg']:,.0f} kg displacing {nat['volume_m3']:,.6f} m<sup>3</sup> to balance its weight and the three vertical line loads at the origin. The hull has its centre of mass at the origin, I<sub>55</sub> = {nat_in['inertia_kg_m2'][1]:.1e} kg&middot;m<sup>2</sup>, I<sub>66</sub> = {nat_in['inertia_kg_m2'][2]:.1e} kg&middot;m<sup>2</sup>, hydrostatic K<sub>33</sub> = {nat_in['k33_n_per_m']:.1e} N/m and K<sub>55</sub> = {nat_in['k55_n_m_per_rad']:.1e} N&middot;m/rad, and an added mass that is the same at every frequency. The module gives surge {nat['periods_s']['surge']:.6f} s, heave {nat['periods_s']['heave']:.6f} s, pitch {nat['periods_s']['pitch']:.6f} s and yaw {nat['periods_s']['yaw']:.6f} s. The closed-form heave and yaw periods and the 2&times;2 surge-pitch eigenvalues, with the revision R closed-form mooring stiffness, give the same four periods within 1e-6 relative [H28]. The review fixed two defects. F39: <code>iterations=0</code> returned the starting guesses (140, 20, 28 and 90 s) as the periods, and a boolean count was taken. F40: each named mode was the eigenvalue nearest a fixed guess, not the mode of that degree of freedom, so a hull with a 16.3 s heave and a {nat['f40_periods_s']['pitch']:.1f} s pitch reported 16.3 s for both. The coupled modes are now assigned one to one to surge, heave and pitch by the largest total mass-weighted share in their degrees of freedom; that hull now reports heave {nat['f40_periods_s']['heave']:.3f} s and pitch {nat['f40_periods_s']['pitch']:.3f} s. A stiffness eigenvalue that is not positive and a period that does not settle in the iteration count are now refused. The frequency dependence of the added mass is not exercised by this case, as the synthetic added mass is constant; revision V exercises it.</p>
<p>Revision V adds the natural periods with an added mass that changes with frequency and a centre of mass off the origin. The revision U hull keeps its mass, inertia and hydrostatics; its centre of mass moves to ({nfq['cog_m'][0]:g}, {nfq['cog_m'][1]:g}, {nfq['cog_m'][2]:g}) m, and its added mass is a table at {', '.join(f"{r[0]:g}" for r in nfq_in['rows'])} s with a zero-frequency matrix below it and a surge-pitch term a<sub>15</sub>, all synthetic [S]. The module gives surge {nfq['periods_s']['surge']:.6f} s, heave {nfq['periods_s']['heave']:.6f} s, pitch {nfq['periods_s']['pitch']:.6f} s and yaw {nfq['periods_s']['yaw']:.6f} s. Independent roots of det(K &minus; &omega;<sup>2</sup>(M + A(&omega;))) = 0, with a mass matrix written out entry by entry, a hand interpolation of the table and the revision R closed-form stiffness, give the same four periods within 1e-6 relative, and each root is named by the degree of freedom with the largest mass-weighted share of its mode shape [H29]. Each mode takes the added mass at its own frequency: surge lies between the periods with the 100 s and 40 s rows held constant, pitch between the 40 s and 15 s rows and yaw between the zero-frequency matrix and the 100 s row [T]. With the infinite-frequency matrix the periods are surge {nfq['infinite_frequency_periods_s']['surge']:.6f} s, heave {nfq['infinite_frequency_periods_s']['heave']:.6f} s, pitch {nfq['infinite_frequency_periods_s']['pitch']:.6f} s and yaw {nfq['infinite_frequency_periods_s']['yaw']:.6f} s, which the same comparator also matches [H29]. No defect was found in this path. The yaw period is the uncoupled one the module documents. It leaves out the m c<sub>x</sub> coupling between sway and yaw, so the sway-roll-yaw mode nearest it is {nfq['yaw_coupled_s']:.6f} s, {nfq['yaw_coupling_gap_pct']:.3f} % longer, on this hull (F41). Trial frequencies above the table use the last row. The frequency-dependent solve refuses a final mode above the highest tabulated frequency. This case has no mode above that frequency.</p>
<p>Revision E adds the tension-leg platform. A synthetic TLP (four columns of 10 m diameter on a 30 m radius, draft 25 m, pontoons 6 m high with 8,000 m&sup3;, 3,000 t of steel, four tendons of EA 5.0 &times; 10<sup>9</sup> N over 175 m) carrying the same topside displaces {tlp['displacement_t']:,.1f} t and has a hydrostatic GM of {tlp['GM_m']:.3f} m; the tendons restrain pitch. The screen still compares hydrostatic GM with the configured minimum. Its tendon heave and pitch periods are {tlp['heave_natural_period_s']:.3f} s and {tlp['pitch_natural_period_s']:.3f} s [H12]. These periods rest on two module factors with no cited source (F15). <code>TLP</code> had the F12 defects, now fixed: an infinite tendon stiffness or a boolean dimension was accepted (F14, TLP part).</p>
<p>Revision AA adds <code>fowt_flexible_body</code>, which builds the rigid-equivalent body of a flexible FOWT spec and the static deflection of its tower [S]. <code>combine_mass_properties</code> joins 2 kg at the origin with a unit inertia and 6 kg at (4, 4, 0) m into {fbd['mass_kg']:g} kg at ({fbd['centre_m'][0]:g}, {fbd['centre_m'][1]:g}, {fbd['centre_m'][2]:g}) m with I<sub>xx</sub> = I<sub>yy</sub> = {fbd['inertia_kg_m2'][0][0]:g}, I<sub>xy</sub> = {fbd['inertia_kg_m2'][0][1]:g} and I<sub>zz</sub> = {fbd['inertia_kg_m2'][2][2]:g} kg&middot;m<sup>2</sup>, equal to the parallel-axis theorem worked by hand [H30]. A synthetic uniform tower ({fbt['length_m']:g} m long, EI {fbt['ei_n_m2']:.1e} N&middot;m<sup>2</sup>, {fbt['mass_per_length_kg_per_m']:,.0f} kg/m, {fbt['rna_mass_kg']:,.0f} kg RNA at the top) on a hull pitched {fbt['hull_angle_deg']:g}&deg; deflects {fbd['pitched']['top_displacement_x']:.6f} m at the top with a rotation of {fbd['pitched']['top_rotation_about_y']:.6e} rad; rolled {fbt['hull_angle_deg']:g}&deg;, it deflects {fbd['rolled']['top_displacement_y']:.6f} m in y. The cantilever formulas for a uniform and a tip load give 0.224736 m and 3.268883e-3 rad, within 1e-3 relative at {fbt['steps_per_section']} steps [H30, T]. The review fixed two defects. F42: <code>combine_mass_properties</code> accepted invalid part masses and centres and raised ZeroDivisionError on no parts. F43: <code>tower_top_deflection</code> returned zero deflection for a negative step count, raised ZeroDivisionError for zero, read <code>True</code> as one step or a 1 rad rotation and returned NaN for a NaN rotation. The deflection is linear and excludes P-delta, as the module states; the hull is rigid and the tower sections are thin-walled tubes [S].</p>
<p>Revision AC fixes F45 in <code>iea15_mass_basis</code>, which repeats the IEA 15 MW still-water equilibrium with only the system mass set to Allen et al. (2020), NREL/TP-5000-76773, Table 1 [S]. On the packaged basis the model mass is {mbd['packaged']['system_mass'] / 1e3:,.1f} t against {mbd['packaged']['published_system_mass'] / 1e3:,.1f} t ({100.0 * mbd['packaged']['deviation']:.2f} %); the still-water heave is {mbd['packaged']['still_water_heave']:.3f} m at the model mass and {mbd['packaged']['still_water_heave_at_published_mass']:.3f} m at the published mass, against the {mbd['packaged']['draft_tolerance']} m draft tolerance [S, T]. The packaged sentence is unchanged; the fix changes only the words of other inputs. This revision adds no hand case, and the equilibrium solver is the one reviewed in revisions Q to S [S, T].</p>
<p>Revision AB records F44 in <code>platform_cases</code>, which writes a catalogue platform case as a modular-generator spec [S]. <code>to_modular_spec</code> builds modular specs only for {' and '.join(pbd['builders'])}. In the catalogue, <code>None</code> marks a neutral-only case and conversion raises <code>ValueError</code>. On the packaged cases the known builders give iea15: {pbd['known_builds']['iea15']}; oc4: {pbd['known_builds']['oc4']}. The fix is #8323; this revision adds no hand case, and the rest of <code>platform_cases</code> is not reviewed here [S, T].</p>
<p>Revision AF adds <code>oc3_orcaflex_spec</code>, which writes the NREL 5 MW OC3-Hywind spar as a modular-generator spec from the OpenFAST r-test inputs held in the repository [S]. Its member drag, written as diagonal quadratic damping about the hull origin at still water level, is {o3['quadratic_damping'][0]:.6f} kN/(m/s)<sup>2</sup> in surge and sway and {o3['quadratic_damping'][4]:,.4f} kN&middot;m/(rad/s)<sup>2</sup> in roll and pitch, at &rho; = {o3['water_density_te_m3']:g} t/m<sup>3</sup> and C<sub>d</sub> = {o3['cd']:g}; a closed-form integral over the three members by hand gives the same values within 1e-12 relative [H31, T]. Dividing the HydroDyn AddBLin diagonal by 1,000 gives the linear damping (kN per m/s for translation, kN&middot;m per rad/s for rotation), {', '.join(f"{b:g}" for b in o3['linear_damping'])} [S]. The review fixed two defects (F46, F47). The rest of the spec, the mass properties and the mooring from <code>build_spec</code>, is checked by the #7307 tests and is not reviewed here [S].</p>
<p>Revision AI adds <code>iti_barge_orcaflex_spec</code> and <code>mit_nrel_tlp_orcaflex_spec</code>, which write the NREL 5 MW ITI Energy barge and MIT/NREL TLP from the same OpenFAST r-test inputs through the OC3 member-drag function [S]. Each HydroDyn input holds one vertical cylinder on the hull axis from the keel to still water level: {ai_barge['diameter_m']:g} m diameter over {ai_barge['draft_m']:g} m with C<sub>d</sub> = {ai_barge['cd']:g} for the barge, and {ai_tlp['diameter_m']:g} m over {ai_tlp['draft_m']:g} m with C<sub>d</sub> = {ai_tlp['cd']:g} for the TLP [S]. The barge's member drag is {ai_barge['member_drag'][0]:.6f} kN/(m/s)<sup>2</sup> in surge and sway and {ai_barge['member_drag'][4]:,.4f} kN&middot;m/(rad/s)<sup>2</sup> in roll and pitch; the TLP's is {ai_tlp['member_drag'][0]:.6f} kN/(m/s)<sup>2</sup> and {ai_tlp['member_drag'][4]:,.4f} kN&middot;m/(rad/s)<sup>2</sup>, at &rho; = {ai_barge['water_density_te_m3']:g} t/m<sup>3</sup>. A closed form by hand gives the same values within 1e-12 relative [H32, T]. AddBLin and AddBQuad are zero in both sources, so the hull quadratic damping equals the member drag and the linear damping is zero [S, T]. The member axial drag (SimplAxCd {ai_barge['axial_drag_coefficient']:g}) is left out, so heave and yaw carry no drag; both source notes state this departure [S]. A non-zero AddCLin yaw spring is refused because the hull spec has no added-stiffness field: <code>{esc(ai_tlp['nonzero_addclin'][:120])}</code> [T]. No defect was found. The rest of each spec, the mass properties and the mooring from <code>build_spec</code>, is checked by the #7307 tests and is not reviewed here [S].</p>
<p>Revision AJ adds <code>oc4_orcaflex_spec</code>, which writes the NREL 5 MW turbine on the OC4-DeepCwind semi-submersible through the same <code>build_spec</code> [S]. The builder treats the system as one rigid hull. Its mass properties aggregate {aj['components']} held components: the platform with ballast from Robertson et al. (2014) Table 3-3, and the tower, nacelle and rotor from the OpenFAST r-test ElastoDyn files [S]. The hull mass is {aj['mass_te']:,.6f} t. The centre of mass is x = {aj['centre_of_mass_m'][0]:.6f} m and z = {aj['centre_of_mass_m'][2]:.6f} m. The inertia about that centre is I<sub>xx</sub> = {aj['inertia_te_m2'][0][0]:,.3f}, I<sub>yy</sub> = {aj['inertia_te_m2'][1][1]:,.3f} and I<sub>zz</sub> = {aj['inertia_te_m2'][2][2]:,.3f} t&middot;m<sup>2</sup>, with the xz element {aj['inertia_te_m2'][0][2]:,.6f} t&middot;m<sup>2</sup>. A hand aggregation gives the same values [H33, T]. The rotor's centre lies upwind of the tower axis and outweighs the nacelle's downwind offset, so the centre of mass is slightly upwind. The xz element is positive because the tensor element is the negative of the product of inertia [H33]. No defect was found. Several component inertias in the held basis are assumptions stated in its source notes: the nacelle's I<sub>xx</sub> and I<sub>yy</sub> are set equal to its I<sub>zz</sub>, the rotor's transverse inertia is half its polar inertia, the tower's torsional inertia is neglected and the rotor tilt is not rotated into the tensor. The hand check reproduces those inputs and does not test them [S]. The OC4 mooring, hydrostatics, member drag and natural periods are not reviewed here; the #7307 tests check them against the report and the OpenFAST linearisation [S].</p>
<p>The package <code>{PACKAGE}</code> holds the floating-wind concept screen (floaters, screening, tradespace), the economics stack (economics, reliability, scaling, sweep, tradespace economics, economics report and workflow), qualification and standardisation records, and FOWT model builders and checks for OpenFAST and OrcaFlex [S]. This report covers the core every economics module builds on, <code>{MODULE}</code>, (revision B) the <code>reliability</code> and <code>scaling</code> drivers that adjust its inputs, and (revision C) the concept screen, <code>floaters</code> and <code>screening</code>, on one spar and (revision D) one semi-submersible, (revisions E and F) a TLP and a barge, and (revision G) the cost-driver <code>sweep</code>, and (revision H) the trade-space analysis <code>tradespace</code>, and (revision I) its LCOE axis <code>tradespace_economics</code>, and (revision J) the data sheet <code>economics_report</code>, and (revision K) its router <code>economics_workflow</code>, and (revision L) a centre column on the semi, and (revision M) the qualification gate <code>qualification</code>, and (revision N) the standardisation lever <code>standardization</code>, and (revision O) the elastic catenary of <code>fowt_static_checks</code>, and (revision P) its mooring stiffness, and (revision Q) its still-water equilibrium, and (revision R) its full mooring stiffness, and (revision S) its surge equilibrium under a steady thrust, and (revision T) that equilibrium with heave and pitch free, and (revision U) its natural periods, and (revision V) those periods with a frequency-dependent added mass and an offset centre of mass, and (revision AA) the rigid-equivalent body and tower deflection of <code>fowt_flexible_body</code>, and (revision AB) the builder check of <code>platform_cases</code>, and (revision AF) the member drag of the OC3 spar builder <code>oc3_orcaflex_spec</code>, and (revision AI) that of the ITI barge and MIT/NREL TLP builders. It includes the module's public names, one synthetic worked example, the packaged base case and a discount-rate sweep. The other sub-modules are not covered by this revision and are listed as follow-up work on issue #7105.</p>
<h2 id="s3">3. Input basis</h2>
<p>The synthetic inputs are chosen for clean hand arithmetic [H]. They are not a cost estimate, a site or a project. The base-case values are the packaged YAML file. The module attributes them to public Wood plc / A. Whooley (2021), NREL 2019 Cost of Wind Energy Review and ORE Catapult (2021) sources; they are not checked against those sources here [S].</p>
<table><thead><tr><th>Number</th><th>Synthetic</th><th>Base case</th><th>Unit</th></tr></thead><tbody>
<tr><td>Turbine rating; count</td><td>10; 10</td><td>{bi['turbine_rating_mw']:.0f}; {bi['turbine_count']}</td><td>MW; -</td></tr>
<tr><td>Capacity factor</td><td>0.40</td><td>{bi['capacity_factor']:.2f}</td><td>-</td></tr>
<tr><td>Discount rate; OPEX escalation; life</td><td>0.05; 0.02; 20</td><td>{bi['financial']['discount_rate']:.2f}; {bi['financial']['inflation_rate']:.2f}; {bi['financial']['design_life_years']}</td><td>-; -; years</td></tr>
<tr><td>OPEX, year 1</td><td>100</td><td>{bi['opex_per_kw_year']:.0f}</td><td>$/kW/yr</td></tr>
<tr><td>DECOMEX</td><td>200</td><td>{bi['decomex_per_kw']:.0f}</td><td>$/kW</td></tr>
<tr><td>Hours per year</td><td colspan="2">8760</td><td>h</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used: synthetic [H] and packaged base case [S].</p>
<table><thead><tr><th>CAPEX component</th><th>Synthetic [$/kW]</th><th>Base case [$/kW]</th></tr></thead><tbody>{capex_rows}</tbody></table>
<p class="caption">Table 3. Overnight CAPEX components.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>LCOE = [CAPEX + &Sigma;<sub>t=1..N</sub> OPEX<sub>0</sub> (1 + g)<sup>t-1</sup> / (1 + d)<sup>t</sup> + DECOMEX / (1 + d)<sup>N</sup>] / &Sigma;<sub>t=1..N</sub> AEP / (1 + d)<sup>t</sup>, with AEP = P 8760 CF constant over the life. CAPEX is at t = 0 and DECOMEX at t = N [S]. The sums have closed forms that the engine does not use, and the test uses them as an independent check: &Sigma; (1 + d)<sup>-t</sup> = (1 - (1 + d)<sup>-N</sup>) / d, and &Sigma; (1 + g)<sup>t-1</sup> (1 + d)<sup>-t</sup> = (1 - ((1 + g)/(1 + d))<sup>N</sup>) / (d - g) for d &ne; g [H].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public names of <code>{MODULE}</code> (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Capacity 100 MW = 100,000 kW. AEP = 100 &times; 8760 &times; 0.40 = {r['aep_mwh']:,.0f} MWh/yr. Annuity factor (1 - 1.05<sup>-20</sup>) / 0.05 = 12.46221, so discounted energy is {r['energy_discounted_mwh']:,.1f} MWh. CAPEX = 4,000 &times; 100,000 = {r['capex_usd'] / 1e6:.3f} M$. Escalating OPEX: 10.000 M$ &times; (1 - (1.02 / 1.05)<sup>20</sup>) / 0.03 = {r['opex_discounted_usd'] / 1e6:.3f} M$. In year 20 the OPEX is 10.000 &times; 1.02<sup>19</sup> = {w['opex_year_20_usd'] / 1e6:.4f} M$. DECOMEX: 20.000 M$ &times; 1.05<sup>-20</sup> = {r['decomex_discounted_usd'] / 1e6:.3f} M$. Discounted TOTEX {r['totex_discounted_usd'] / 1e6:.3f} M$; LCOE = {r['totex_discounted_usd'] / 1e6:.3f} M$ / {r['energy_discounted_mwh']:,.1f} MWh = {r['lcoe_usd_per_mwh']:.3f} $/MWh [H].</p>
<p>[H8] Reliability, r = 0.5: OPEX = 100 &times; (1 - 0.93 &times; 0.5) = {rl['opex_per_kw_year']:.3f} $/kW/yr; CF = 0.40 &times; (1 + 0.033 &times; 0.5 / 0.967) = {rl['capacity_factor']:.5f}. The closed forms above with these two values give discounted energy {rl['result']['energy_discounted_mwh']:,.1f} MWh, discounted OPEX {rl['result']['opex_discounted_usd'] / 1e6:.3f} M$ and LCOE {rl['result']['lcoe_usd_per_mwh']:.3f} $/MWh.</p>
<p>[H9] Scaling, synthetic bases: reference 10 MW turbine and 100 MW farm; substructure 50 % per turbine, installation 60 % per farm, OPEX 40 % per turbine, the rest per MW. Target 20 MW &times; 10 = 200 MW, so both ratios are 0.5. Substructure 1,000 &times; (0.5 + 0.5 &times; 0.5) = 750 $/kW; installation 500 &times; (0.4 + 0.6 &times; 0.5) = 350 $/kW; CAPEX 4,000 - 250 - 150 = {sc['capex_per_kw']:.0f} $/kW; OPEX 100 &times; (0.6 + 0.4 &times; 0.5) = {sc['opex_per_kw_year']:.0f} $/kW/yr. LCOE = {sc['result']['lcoe_usd_per_mwh']:.3f} $/MWh. At the reference scale the call returns {sc['identity_lcoe']:.3f} $/MWh, the unscaled value.</p>
<p>[H10] Spar, &rho; = 1025 kg/m&sup3;, g = 9.80665 m/s&sup2; [S]. A<sub>wp</sub> = &pi;/4 &times; 15&sup2; = {sp['waterplane_area_m2']:.4f} m&sup2;; V = A<sub>wp</sub> &times; 120; &Delta; = &rho; V = {sp['displacement_t']:,.3f} t. KB = T/2 = 60 m; BM = D&sup2;/(16 T) = 225/1920 = {sp['BM_m']:.7f} m. Topside CG above the waterline = (1017 &times; 150 + 1263 &times; (15 + 150)/2) / 2280 = {scr['topside_cg_above_swl_m']:.4f} m. Ballast = &Delta; - 3000 - 2280 = {sp['ballast_mass_t']:,.3f} t at 0.05 T = 6 m above the keel; steel at 0.55 T = 66 m. KG = (3000 &times; 66 + ballast &times; 6 + 2280 &times; (120 + {scr['topside_cg_above_swl_m']:.4f})) / &Delta; = {sp['KG_m']:.4f} m, so GM = 60 + {sp['BM_m']:.4f} - {sp['KG_m']:.4f} = {sp['GM_m']:.4f} m. Heave, with &Delta; in kg and 1.9 = 1 + the default heave added-mass ratio 0.9: T<sub>3</sub> = 2&pi; &radic;(1.9 &Delta; / (&rho; g A<sub>wp</sub>)) = {sp['heave_natural_period_s']:.4f} s. Pitch: I<sub>55</sub> = &Sigma; m (z - KG)&sup2; + &Delta; (D/4)&sup2;, k<sub>yy</sub> = {sp['pitch_radius_gyration_m']:.4f} m; with 1.25 = 1 + the default pitch added-inertia ratio 0.25, T<sub>5</sub> = 2&pi; &radic;(1.25 I<sub>55</sub> / (&rho; g V GM)) = {sp['pitch_natural_period_s']:.4f} s. Motion: DAF = 1/&radic;((1 - r&sup2;)&sup2; + (2 &times; 0.05 r)&sup2;) with r = T<sub>n</sub>/T<sub>p</sub>; the largest of heave and pitch over both sea states is {chk['motion']['value']:.4f}, against the default limit 2.0. Modal: both periods lie above the default 5-16 s band; the nearest is {chk['modal']['value']:.4f} s, {chk['modal']['margin']:.4f} s clear. Mooring: 2000 kN / 100 kN/m = {chk['mooring']['value']:.1f} m against 30 m.</p>
<table><thead><tr><th>Check</th><th>Value</th><th>Limit</th><th>Margin</th><th>Verdict</th><th>Basis</th></tr></thead><tbody>{check_rows}</tbody></table>
<p class="caption">Table 5a. Screening checks of the synthetic spar from the public API (values in m, s or -, as the basis states).</p>
<p>[H11] Semi-submersible, n = 3, D = 12.5 m, R = 40 m, T = 20 m, pontoon height 7 m and volume 10,000 m&sup3; [S]. Column area a = &pi;/4 &times; 12.5&sup2; = 122.7185 m&sup2;; A<sub>wp</sub> = 3a = {smp['waterplane_area_m2']:.4f} m&sup2;. Submerged columns V<sub>c</sub> = 3a &times; (20 - 7); V = V<sub>c</sub> + 10,000; &Delta; = &rho; V = {smp['displacement_t']:,.3f} t. KB = (10,000 &times; 3.5 + V<sub>c</sub> &times; (7 + 13/2)) / V = {smp['KB_m']:.4f} m. I<sub>wp</sub> = 3 &pi; D<sup>4</sup>/64 + a R&sup2; &times; 3/2 (columns evenly spread on the ring, mean of r&sup2;sin&sup2;&theta; = R&sup2;/2); BM = I<sub>wp</sub>/V = {smp['BM_m']:.4f} m. Ballast = &Delta; - 4000 - 2280 = {smp['ballast_mass_t']:,.3f} t at 0.05 T = 1 m; steel at 0.45 T = 9 m; topside at 20 + {scr['topside_cg_above_swl_m']:.4f} m. KG = {smp['KG_m']:.4f} m, so GM = {smp['KB_m']:.4f} + {smp['BM_m']:.4f} - {smp['KG_m']:.4f} = {smp['GM_m']:.4f} m. Heave, with 2.0 = 1 + the default heave added-mass ratio 1.0: T<sub>3</sub> = 2&pi; &radic;(2.0 &Delta; / (&rho; g A<sub>wp</sub>)) = {smp['heave_natural_period_s']:.4f} s. Pitch: I<sub>55</sub> = &Sigma; m (z - KG)&sup2; + &Delta; (R/&radic;2)&sup2;, k<sub>yy</sub> = {smp['pitch_radius_gyration_m']:.4f} m; with 1.4 = 1 + the default pitch added-inertia ratio 0.4, T<sub>5</sub> = 2&pi; &radic;(1.4 I<sub>55</sub> / (&rho; g V GM)) = {smp['pitch_natural_period_s']:.4f} s. Motion: the largest DAF over heave and pitch and both sea states is {schk['motion']['value']:.4f}, against the default limit 2.0. Mooring: 2000 kN / 100 kN/m = {schk['mooring']['value']:.1f} m against 30 m.</p>
<table><thead><tr><th>Check</th><th>Value</th><th>Limit</th><th>Margin</th><th>Verdict</th><th>Basis</th></tr></thead><tbody>{semi_rows}</tbody></table>
<p class="caption">Table 5b. Screening checks of the synthetic semi-submersible from the public API (values in m, s or -, as the basis states).</p>
<p>[H12] TLP, n = 4, D = 10 m, R = 30 m, T = 25 m, pontoon height 6 m and volume 8,000 m&sup3; [S]. Column area a = &pi;/4 &times; 10&sup2; = 78.5398 m&sup2;; A<sub>wp</sub> = 4a = {tlp['waterplane_area_m2']:.4f} m&sup2;. V<sub>c</sub> = 4a &times; (25 - 6); V = V<sub>c</sub> + 8,000; &Delta; = &rho; V = {tlp['displacement_t']:,.3f} t. KB = (8,000 &times; 3 + V<sub>c</sub> &times; (6 + 19/2)) / V = {tlp['KB_m']:.4f} m. I<sub>wp</sub> = 4 &pi; D<sup>4</sup>/64 + a R&sup2; &times; 4/2; BM = I<sub>wp</sub>/V = {tlp['BM_m']:.4f} m. The moving mass m = 3000 + 2280 = 5280 t carries zero ballast. Total pretension = (&Delta; &minus; m) g = {tlp['tendon_pretension_kN']:,.3f} kN. Steel lies at 0.45 T and the topside at T + {scr['topside_cg_above_swl_m']:.4f} m. KG = {tlp['KG_m']:.4f} m, so GM = {tlp['GM_m']:.4f} m. The tendons set the vertical-plane periods: k = 4 EA / L = 4 &times; 5.0 &times; 10<sup>9</sup> / 175 N/m; with the module's mass 1.3 &times; (3000 + 2280) t, T<sub>3</sub> = 2&pi; &radic;(1.3 m / k) = {tlp['heave_natural_period_s']:.4f} s. Pitch: k<sub>5</sub> = k R&sup2; / 2; the assumed horizontal radius is 0.45 &times; 2R = 27 m. Adding the vertical mass moments gives k<sub>yy</sub>&sup2; = 27&sup2; + &Sigma; m<sub>i</sub> (z<sub>i</sub> &minus; KG)&sup2; / m. T<sub>5</sub> = 2&pi; &radic;(1.3 m k<sub>yy</sub>&sup2; / k<sub>5</sub>) = {tlp['pitch_natural_period_s']:.4f} s. The combined pitch radius is {tlp['pitch_radius_gyration_m']:.4f} m.</p>
<p>[H13] Barge, L = 60 m, B = 50 m, T = 10 m, module defaults C<sub>B</sub> = 0.95 and C<sub>WP</sub> = 1.0 [S]. V = L B T C<sub>B</sub> = 28,500 m&sup3;; &Delta; = &rho; V = {bgp['displacement_t']:,.3f} t. A<sub>wp</sub> = C<sub>WP</sub> L B = {bgp['waterplane_area_m2']:.4f} m&sup2;. KB = T/2 = {bgp['KB_m']:.4f} m. The module takes the transverse (beam) inertia I<sub>wp</sub> = C<sub>WP</sub> L B&sup3;/12 as the smaller one; BM = I<sub>wp</sub>/V = {bgp['BM_m']:.4f} m. Ballast = &Delta; - 3000 - 2280 = {bgp['ballast_mass_t']:,.3f} t at 0.05 T = 0.5 m; steel at 0.50 T = 5 m; topside at 10 + {scr['topside_cg_above_swl_m']:.4f} m. KG = {bgp['KG_m']:.4f} m, so GM = {bgp['GM_m']:.4f} m. Heave, with 1.8 = 1 + the default heave added-mass ratio 0.8: T<sub>3</sub> = 2&pi; &radic;(1.8 &Delta; / (&rho; g A<sub>wp</sub>)) = {bgp['heave_natural_period_s']:.4f} s. Pitch: I<sub>55</sub> = &Sigma; m (z - KG)&sup2; + &Delta; L&sup2;/12, k<sub>yy</sub> = {bgp['pitch_radius_gyration_m']:.4f} m; with 1.3 = 1 + the default pitch added-inertia ratio 0.3, T<sub>5</sub> = 2&pi; &radic;(1.3 I<sub>55</sub> / (&rho; g V GM<sub>L</sub>)) = {bgp['pitch_natural_period_s']:.4f} s. Longitudinal GM<sub>L</sub> = KB + C<sub>WP</sub> B L&sup3; / (12 V) &minus; KG. Roll keeps the beam spread: I<sub>44</sub> = &Sigma; m (z - KG)&sup2; + &Delta; B&sup2;/12, so k<sub>xx</sub>&sup2; = k<sub>yy</sub>&sup2; &minus; (L&sup2; &minus; B&sup2;)/12 = k<sub>yy</sub>&sup2; &minus; 91.6667 m&sup2; and k<sub>xx</sub> = {bgp['roll_radius_gyration_m']:.4f} m. The OrcaWave input from <code>solver_tier</code> takes k<sub>xx</sub> for roll and k<sub>yy</sub> for pitch and yaw.</p>
<p>[H14] Sweep on the synthetic project of [H]. CAPEX enters LCOE linearly, so a change &delta;C [$/kW] moves LCOE by &delta;C P / E<sub>disc</sub>, with P = 100,000 kW and E<sub>disc</sub> = AEP (1 - 1.05<sup>-20</sup>) / 0.05 = 350,400 &times; 12.46221 = {r['energy_discounted_mwh']:,.3f} MWh. Substructure 1,000 $/kW &times; 0.75: &delta;C = -250 $/kW, &delta;LCOE = -250 &times; 100,000 / {r['energy_discounted_mwh']:,.3f} = {sw_sub['delta_vs_base']:.4f} $/MWh. Every cost is independent of the capacity factor and energy is proportional to it, so a capacity factor of 0.45 gives LCOE = {r['lcoe_usd_per_mwh']:.4f} &times; 0.40 / 0.45 = {sw_cf['lcoe_usd_per_mwh']:.4f} $/MWh, &delta;LCOE = {sw_cf['delta_vs_base']:.4f} $/MWh.</p>
<p>[H15] Trade space. The six records come from the public API (Table 5d), screened against the operational load case only (Hs {td['load_case']['hs_m']:g} m, Tp {td['load_case']['tp_s']:g} s, recorded in <code>inputs.tradespace.load_case</code>); revision C screened the same spar at Tp 10 s and Tp 14 s, so a margin here is not comparable with the revision C margin. The front is checked by a second, brute-force non-dominated filter in the test: a record is on the front unless another record is no worse on both objectives and strictly better on one. At each steel mass the 130 m draft has the larger margin and the same steel mass, so it dominates the 110 m variant. Among the 130 m variants, more steel gives more margin, so none dominates another. The front is therefore {esc(', '.join(td['front']))}. The correlations are checked against <code>statistics.correlation</code>. In the full-factorial grid the two swept parameters are uncorrelated by construction, and r(steel mass, draft) = {tdc['param_steel_mass_t']['param_draft']:.3f}.</p>
<table><thead><tr><th>Variant</th><th>Steel mass [t]</th><th>Draft [m]</th><th>GM [m]</th><th>Governing margin [-]</th><th>On the front</th></tr></thead><tbody>{trade_rows}</tbody></table>
<p class="caption">Table 5d. Spar sweep of revision H from the public API, against the operational sea state only (Hs {td['load_case']['hs_m']:g} m, Tp {td['load_case']['tp_s']:g} s; revision C also used Tp 14 s); the front is taken over minimum steel mass and maximum governing margin.</p>
<p>[H16] Trade-space LCOE. A variant keeps every cost of the synthetic project except the substructure, 1,000 $/kW &times; m / m<sub>ref</sub>, with m<sub>ref</sub> = (2 &times; 2,500 + 2 &times; 3,000 + 2 &times; 3,500) / 6 = {te['reference_steel_mass_t']:,.0f} t, the module default. CAPEX enters LCOE linearly (H14), so &delta;LCOE = 1,000 &times; (m / m<sub>ref</sub> - 1) &times; 100,000 / E<sub>disc</sub>. For 2,500 t: 1,000 &times; (-1/6) &times; 100,000 / {data['worked']['result']['energy_discounted_mwh']:,.3f} = {te_by_mass[2500.0] - te['base_lcoe_usd_per_mwh']:.4f} $/MWh; 3,500 t gives the same step upward [H]. LCOE therefore ranks the variants as steel mass does, and at each steel mass the 130 m draft has the larger margin, so the front over LCOE and governing margin is {esc(', '.join(te['front']))}, as in H15.</p>
<table><thead><tr><th>Variant</th><th>Steel mass [t]</th><th>Draft [m]</th><th>LCOE [$/MWh]</th><th>Governing margin [-]</th><th>On the front</th></tr></thead><tbody>{te_rows}</tbody></table>
<p class="caption">Table 5e. LCOE of the revision H spar variants from the public API, substructure CAPEX scaled by steel mass against the 3,000 t mean; the front is taken over minimum LCOE and maximum governing margin.</p>
<p>[H17] Data sheet. CAPEX = 4,000 $/kW &times; 100,000 kW = 0.400 $ billion, and each component row is its $/kW &times; 100,000 kW. OPEX, 10 M$ in year 1 escalated at 2 % and discounted at 5 %, is 10 M$ / 1.05 &times; (1 - q<sup>20</sup>) / (1 - q) with q = 1.02 / 1.05; DECOMEX is 20 M$ / 1.05<sup>20</sup>. Each is divided by the discounted energy E<sub>disc</sub> = {data['worked']['result']['energy_discounted_mwh']:,.3f} MWh of H1. The test recomputes these closed forms, formats them as the sheet does, and compares them with the rendered cells (Table 5f) [H, T].</p>
<table><thead><tr><th>Component</th><th>$ billion (disc.)</th><th>$/MWh</th></tr></thead><tbody>{er_rows}</tbody></table>
<p class="caption">Table 5f. TOTEX cells of the rendered data sheet of the synthetic project, as printed by <code>render_lcoe_data_sheet_html</code>.</p>
<p>[H18] Workflow summary. The router builds the synthetic project from its <code>project</code> block and rounds each per-MWh term to three decimals. The closed forms of H17 divided by E<sub>disc</sub> give the same values at that precision (Table 5g); the test compares them within 5 &times; 10<sup>-4</sup> $/MWh [H, T].</p>
<p>[H19] Semi with a centre column, D<sub>c</sub> = 10 m, otherwise the H11 semi [H]. a<sub>c</sub> = &pi;/4 &times; 10&sup2; = 78.5398 m&sup2;; A<sub>wp</sub> = 3a + a<sub>c</sub> = {scp['waterplane_area_m2']:.4f} m&sup2;. V = (3a + a<sub>c</sub>) &times; 13 + 10,000; &Delta; = &rho; V = {scp['displacement_t']:,.3f} t. KB = (10,000 &times; 3.5 + (3a + a<sub>c</sub>) &times; 13 &times; 13.5) / V = {scp['KB_m']:.4f} m. I<sub>wp</sub> adds only &pi; D<sub>c</sub><sup>4</sup>/64 = 490.874 m<sup>4</sup> to H11 (the column is on the axis); BM = I<sub>wp</sub>/V = {scp['BM_m']:.4f} m. The ballast takes up the added displacement at the same 1 m VCG, so KG = {scp['KG_m']:.4f} m and GM = {scp['GM_m']:.4f} m. The horizontal mass spread stays R/&radic;2 as in H11; the periods follow the H11 formulas: heave {scp['heave_natural_period_s']:.4f} s, pitch {scp['pitch_natural_period_s']:.4f} s. <code>tests/floating_wind/test_semi_centre_column_7105.py</code> checks A<sub>wp</sub>, &Delta;, KB and BM against these closed forms within 1e-12 relative [T].</p>
<p>[H20] Qualification gate on the packaged criteria (weights sum to 1.00) [H, S]. The TRL criterion is TRL/7. mature_semi: 0.35 &times; 7/7 + 0.25 &times; 0.8 + 0.20 &times; 0.7 + 0.20 &times; 0.6 = 0.35 + 0.20 + 0.14 + 0.12 = 0.81 &ge; 0.70, qualified. pilot_spar: 0.35 &times; 5/7 + 0.25 &times; 0.6 + 0.20 &times; 0.8 + 0.20 &times; 0.5 = 0.25 + 0.15 + 0.16 + 0.10 = 0.66, between 0.50 and 0.70, conditional. novel_tlp: 0.35 &times; 2/7 + 0.25 &times; 0.4 + 0.20 &times; 0.5 + 0.20 &times; 0.4 = 0.10 + 0.10 + 0.10 + 0.08 = 0.38 &lt; 0.50, not qualified. <code>tests/floating_wind/test_qualification_inputs_7105.py</code> checks the three scores within 1e-12 relative, the ranking and the verdicts (Table 5h) [T].</p>
<table><thead><tr><th>Concept</th><th>TRL</th><th>Score</th><th>Verdict</th></tr></thead><tbody>{qu_rows}</tbody></table>
<p class="caption">Table 5h. Synthetic concepts ranked by <code>rank_concepts</code> on the packaged qualification criteria.</p>
<p>[H21] Standardisation lever on the synthetic project [H, S]. n / n<sub>ref</sub> = 400 / 100 = 4 = 2<sup>2</sup>, so the factor is 0.90<sup>2</sup> = 0.81. Learning only: substructure 1,000 &times; 0.81 = 810.0 and installation 500 &times; 0.81 = 405.0 $/kW. With the 10 % discount: substructure 810 &times; 0.90 = 729.0, installation 405 &times; 0.90 = 364.5 and development 200 &times; 0.90 = 180.0 $/kW; the CAPEX total falls from 4,000.0 to 3,573.5 $/kW. OPEX and DECOMEX do not change, so the LCOE falls by &Delta;CAPEX &times; P / E<sub>disc</sub> = 426.5 &times; 100,000 / E<sub>disc</sub> = {sd_base - sd['lcoe_both']:.3f} $/MWh, with E<sub>disc</sub> from H14. <code>tests/floating_wind/test_standardization_inputs_7105.py</code> checks the factor, each component (Table 5i) and the LCOE drop within 1e-12 relative [T].</p>
<table><thead><tr><th>CAPEX component</th><th>Synthetic [$/kW]</th><th>Learning at 400 units [$/kW]</th><th>Learning and 10 % discount [$/kW]</th></tr></thead><tbody>{sd_rows}</tbody></table>
<p class="caption">Table 5i. Synthetic project CAPEX from <code>apply_standardization</code> on the packaged learning curve.</p>
<p>[H22] Elastic catenary of the synthetic line [H, S]. With H constant along the line and V(s) = V<sub>A</sub> + w s on the unstretched arc length s, T = (H<sup>2</sup> + V<sup>2</sup>)<sup>1/2</sup>, the line equations are dx/ds = H / T + H / EA and dz/ds = V / T + V / EA. A line with V &lt; w L rests on the seabed over L<sub>B</sub> = L &minus; V / w, where the tension is H, so that part adds L<sub>B</sub> (1 + H / EA) to x and nothing to z. For V = 500 kN: L<sub>B</sub> = 800 &minus; 500 = 300 m, (H / w) asinh(V / H) = 1,000 &times; asinh(0.5) = 481.2118 m and H L / EA = 1.6 m, so x = 782.8118 m; z = 1,000 &times; (1.25<sup>1/2</sup> &minus; 1) + V<sup>2</sup> / (2 EA w) = 118.0340 + 0.2500 = 118.2840 m. <code>tests/floating_wind/test_fowt_static_checks_inputs_7105.py</code> integrates the equations by Simpson's rule (20,000 intervals) for the three cases and matches the module within 1e-10 relative (Table 5j). <code>solve_catenary</code> returns H = {ca['round_trip']['h_n'] / 1e3:,.3f} kN and V = {ca['round_trip']['v_n'] / 1e3:,.3f} kN for the suspended span and rise, within 1e-8 relative of the inputs [T].</p>
<table><thead><tr><th>Case</th><th>V [kN]</th><th>On seabed [m]</th><th>Span x [m]</th><th>Rise z [m]</th></tr></thead><tbody>{ca_rows}</tbody></table>
<p class="caption">Table 5j. Endpoint of the synthetic line from <code>catenary_endpoint</code>, H = 1,000 kN, L = 800 m, w = 1,000 N/m, EA = 5.0e8 N.</p>
<p>[H23] Horizontal mooring stiffness of the synthetic spread [H, S]. A body offset d shortens each line's span by u &middot; d, where u is the unit vector from fairlead to anchor, and turns u by &minus;(I &minus; u u<sup>T</sup>) d / s, so K<sub>h</sub> = &Sigma; [k<sub>t</sub> u u<sup>T</sup> + (H / s)(I &minus; u u<sup>T</sup>)], with k<sub>t</sub> = dH/ds at a fixed rise. For three equal lines 120&deg; apart, K<sub>11</sub> = K<sub>22</sub> = 1.5 (k<sub>t</sub> + H / s) and K<sub>12</sub> = 0. With r = V / H = 0.5 the grounded closed forms of H22 give &part;x/&part;H = asinh(r) / w &minus; r / (w (1 + r<sup>2</sup>)<sup>1/2</sup>) + L / EA, &part;x/&part;V = (1 / w)((1 + r<sup>2</sup>)<sup>&minus;1/2</sup> &minus; 1), &part;z/&part;H = ((1 + r<sup>2</sup>)<sup>1/2</sup> &minus; 1 &minus; r<sup>2</sup> (1 + r<sup>2</sup>)<sup>&minus;1/2</sup>) / w and &part;z/&part;V = r / (w (1 + r<sup>2</sup>)<sup>1/2</sup>) + V / (EA w); k<sub>t</sub> = (&part;z/&part;V) / det J = 93,183.85 N/m. The span is s = {ms['span_m']:.4f} m, so H / s = 1,277.446 N/m and K<sub>11</sub> = 1.5 &times; (93,183.85 + 1,277.45) = 141,691.94 N/m. <code>tests/floating_wind/test_fowt_mooring_stiffness_7105.py</code> matches the module within 1e-6 relative, checks K<sub>12</sub> = 0 (module {ms['k12_n_per_m']:.2f} N/m) and checks the hand partials against central differences of <code>catenary_endpoint</code> [T].</p>
<p>[H24] Still-water equilibrium of the synthetic moored hull [H, S]. With the anchors set from <code>catenary_endpoint</code> for fairleads at &minus;15 m + z* and z* = {seq_in['target_heave_m']:.1f} m, each line carries H = 1,000 kN and V = 500 kN at z*. The heave balance &rho; g Vol &minus; m g &minus; 3 V &minus; k<sub>33</sub> z* = 0 gives m g = 1,025 &times; 9.80665 &times; 10,000 &minus; 1,500,000 + 3.0 &times; 10<sup>6</sup> &times; 2.0 = 105,018,162.5 N, so m = {seq['mass_kg']:,.2f} kg. The fairlead x coordinates sum to zero and the horizontal line forces cancel, so surge and pitch are zero. <code>tests/floating_wind/test_fowt_equilibrium_7105.py</code> matches the module heave within 1e-8 m and each line's H and V within 1e-8 relative [T].</p>
<p>[H25] Full mooring stiffness of the synthetic spread [H, S]. Each line pulls the hull at its fairlead r with F = H u &minus; V e<sub>z</sub>, u the horizontal unit vector from fairlead to anchor. A fairlead displacement d changes the span by &minus;u &middot; d<sub>h</sub> and the rise by d<sub>z</sub>, so with G = J<sup>&minus;1</sup>, the inverse of the H23 catenary partials, dH = &minus;G<sub>HH</sub> u &middot; d<sub>h</sub> + G<sub>HV</sub> d<sub>z</sub>, dV = &minus;G<sub>VH</sub> u &middot; d<sub>h</sub> + G<sub>VV</sub> d<sub>z</sub> and dF = dH u &minus; (H / s)(I &minus; u u<sup>T</sup>) d<sub>h</sub> &minus; dV e<sub>z</sub> = &minus;K<sub>l</sub> d. A rigid motion (t, &omega;) moves the fairlead by t + &omega; &times; r and turns the arm, so K<sub>tt</sub> = &Sigma; K<sub>l</sub>, K<sub>t&omega;</sub> = &minus;&Sigma; K<sub>l</sub> [r]<sub>&times;</sub>, K<sub>&omega;t</sub> = &Sigma; [r]<sub>&times;</sub> K<sub>l</sub> and K<sub>&omega;&omega;</sub> = &minus;&Sigma; ([r]<sub>&times;</sub> K<sub>l</sub> [r]<sub>&times;</sub> + [F]<sub>&times;</sub> [r]<sub>&times;</sub>). Two entries close by hand: heave K<sub>33</sub> = 3 G<sub>VV</sub> = 3 &times; 7,400.891 = 22,202.673 N/m, and yaw, where each fairlead moves r<sub>f</sub> &theta; across a line of span s, K<sub>66</sub> = 3 H r<sub>f</sub> (r<sub>f</sub> + s) / s = 3 &times; 10<sup>6</sup> &times; 10 &times; 792.8118 / 782.8118 = 30,383,233.863 N&middot;m/rad. <code>tests/floating_wind/test_fowt_spread_stiffness_7105.py</code> matches every module entry within 1e-6 of its block's diagonal scale, and K<sub>33</sub> and K<sub>66</sub> within 1e-6 relative [T].</p>
<p>[H26] Surge equilibrium of the synthetic spread under a steady thrust [H, S]. With the hull moved x in surge and heave and pitch held at zero, each fairlead moves x along +x, each line keeps its rise and takes the span s<sub>i</sub>(x) from fairlead to anchor. The test inverts the grounded elastic catenary of H22 for (H<sub>i</sub>, V<sub>i</sub>) by nested bisection, written in the test, and solves T + &Sigma; H<sub>i</sub> u<sub>i,x</sub> = 0 for x by bisection, u<sub>i</sub> the horizontal unit vector from fairlead to anchor. At x = 0 the inversion returns H = 1,000 kN and V = 500 kN to 1e-9 relative. For T = 200 kN it gives x = 1.464947 m, and <code>tests/floating_wind/test_fowt_thrust_equilibrium_7105.py</code> matches the module within 1e-5 m and the mooring x force to &minus;T within 1e-6 relative. For T = 1 kN the offset matches T / K<sub>11</sub> of H23 within 0.2 % [T].</p>
<p>[H27] Equilibrium of the synthetic spread under a steady thrust with heave and pitch free [H, S]. With the hull at surge x, heave z and pitch &theta;, each fairlead sits at (x, 0, z) + r<sub>i</sub>, where r<sub>i</sub> = R<sub>y</sub>(&theta;) f<sub>i</sub> is the rotated arm in m and f<sub>i</sub> is the fairlead position in hull coordinates. The test inverts the H22 line equations for (H<sub>i</sub>, V<sub>i</sub>) by nested bisection, as H26 does. The line force in N is F<sub>i</sub> = (H<sub>i</sub> u<sub>i,x</sub>, H<sub>i</sub> u<sub>i,y</sub>, &minus;V<sub>i</sub>). The test solves F<sub>x</sub> = &Sigma; H<sub>i</sub> u<sub>i,x</sub> + T cos &theta; = 0, F<sub>z</sub> = &rho; g Vol &minus; m g &minus; K<sub>33</sub> z &minus; &Sigma; V<sub>i</sub> &minus; T sin &theta; = 0 and M<sub>y</sub> = &Sigma; (r<sub>i</sub> &times; F<sub>i</sub>)<sub>y</sub> &minus; K<sub>55</sub> &theta; + T h = 0 using full Newton steps with a central-difference Jacobian. A follower thrust at hub height h has the moment T h about the hull origin at any pitch. For T = 200 kN and h = 100 m it gives x = 1.739772 m, z = &minus;0.006778 m and &theta; = 0.021725 rad. <code>tests/floating_wind/test_fowt_free_thrust_equilibrium_7105.py</code> matches the module within 1e-6 m and 1e-8 rad, and also with the shaft tilted 6 deg. The module's position closes the hand balances to within 1 N and 100 N m [T].</p>
<p>[H28] Natural periods of the synthetic moored hull [H, S]. The centre of mass is at the origin and a<sub>15</sub> = 0, so the mass matrix is diagonal with M<sub>1</sub> = m + &rho; a<sub>11</sub>, M<sub>3</sub> = m + &rho; a<sub>33</sub>, M<sub>5</sub> = I<sub>55</sub> + &rho; a<sub>55</sub> and M<sub>6</sub> = I<sub>66</sub> + &rho; a<sub>66</sub>. The mooring stiffness is the H25 closed-form linearisation. The symmetric three-line spread has K<sub>13</sub> = K<sub>35</sub> = 0, so heave is uncoupled: T<sub>3</sub> = 2&pi; &radic;(M<sub>3</sub> / (K<sub>33,h</sub> + 3 G<sub>VV</sub>)), with 3 G<sub>VV</sub> = 22,202.673 N/m. Surge and pitch couple through K<sub>15</sub>; with a = K<sub>11</sub> / M<sub>1</sub> and b = K<sub>55</sub> / M<sub>5</sub>, &lambda; = (a + b)/2 &#8723; &radic;(((a &minus; b)/2)<sup>2</sup> + K<sub>15</sub><sup>2</sup> / (M<sub>1</sub> M<sub>5</sub>)) and T = 2&pi; / &radic;&lambda;, the smaller &lambda; being surge. Yaw: T<sub>6</sub> = 2&pi; &radic;(M<sub>6</sub> / K<sub>66</sub>), with K<sub>66</sub> = 30,383,233.863 N&middot;m/rad. <code>tests/floating_wind/test_fowt_natural_periods_7105.py</code> matches the module within 1e-6 relative, with the frequency-dependent and the infinite-frequency added-mass options [T].</p>
<p>[H29] Natural periods with a frequency-dependent added mass and an offset centre of mass [H, S]. With c = (c<sub>x</sub>, c<sub>y</sub>, c<sub>z</sub>) the rigid mass matrix about the origin has M<sub>15</sub> = m c<sub>z</sub>, M<sub>35</sub> = &minus;m c<sub>x</sub>, M<sub>26</sub> = m c<sub>x</sub>, M<sub>24</sub> = &minus;m c<sub>z</sub> and M<sub>55</sub> = I<sub>55</sub> + m (c<sub>x</sub><sup>2</sup> + c<sub>z</sub><sup>2</sup>), M<sub>66</sub> = I<sub>66</sub> + m (c<sub>x</sub><sup>2</sup> + c<sub>y</sub><sup>2</sup>). A(&omega;) is linear in &omega; between the zero-frequency matrix and the rows at &omega; = 2&pi;/T, and held at the 15 s row above it. The stiffness is the H25 closed form plus the hydrostatic K<sub>33</sub> and K<sub>55</sub>. Each surge, heave and pitch frequency is a root of det(K &minus; &omega;<sup>2</sup>(M + A(&omega;))) = 0 over those three degrees of freedom, bracketed on a grid of 10,000 points from 0.01 to 1 rad/s and refined by Brent's method; yaw is the root of K<sub>66</sub> = &omega;<sup>2</sup>(M<sub>66</sub> + A<sub>66</sub>(&omega;)). <code>tests/floating_wind/test_fowt_natural_periods_frequency_7105.py</code> matches the module within 1e-6 relative, with the frequency-dependent and the infinite-frequency added-mass options, and gives the coupled sway-roll-yaw root for F41 [T].</p>
<p>[H30] Flexible body of revision AA [H, S]. Parallel axes: the centre is (2 &times; 0 + 6 &times; 4) / 8 = 3 m in x and in y; with d<sub>1</sub> = (&minus;3, &minus;3, 0) m and d<sub>2</sub> = (1, 1, 0) m, I = I<sub>1</sub> + &Sigma; m<sub>i</sub> (|d<sub>i</sub>|<sup>2</sup> E &minus; d<sub>i</sub> d<sub>i</sub><sup>T</sup>) gives I<sub>xx</sub> = 1 + 2 &times; 9 + 6 &times; 1 = 25, I<sub>xy</sub> = &minus;(2 &times; 9 + 6 &times; 1) = &minus;24 and I<sub>zz</sub> = 1 + 2 &times; 18 + 6 &times; 2 = 49 kg&middot;m<sup>2</sup>. Tower: with the hull pitched 30&deg;, gravity in hull axes has the lateral part g sin 30&deg;, so q = 1,000 &times; 9.80665 / 2 = 4,903.325 N/m and P = 100,000 &times; 9.80665 / 2 = 490,332.5 N. The Euler-Bernoulli cantilever gives &delta; = q L<sup>4</sup> / (8 EI) + P L<sup>3</sup> / (3 EI) = 0.061292 + 0.163444 = 0.224736 m and &theta; = q L<sup>3</sup> / (6 EI) + P L<sup>2</sup> / (2 EI) = 3.268883e-3 rad (EI w&Prime; = M(z) integrated twice with w = w&prime; = 0 at the base). Rolled 30&deg;, the lateral part is &minus;g sin 30&deg; in y, so the deflection is &minus;&delta; and the rotation about x is +&theta;. <code>tests/floating_wind/test_fowt_flexible_body_7105.py</code> checks both within 1e-3 relative at 400 steps per section [T].</p>
<p>[H31] OC3 member drag of revision AF [H, S]. OpenFAST v4.1.0, <code>Morison.f90</code> lines 3940 and 4300, gives radial drag with radius D/2. For pure pitch in calm water the speed is |z| times the angular speed. Squaring the speed and multiplying by the moment arm gives the |z|<sup>3</sup> weight. The HydroDyn input (OpenFAST r-test dd5feaaa) holds three vertical members on the hull axis, 9.4 m diameter from z = &minus;120 to &minus;12 m, a linear taper to 6.5 m at &minus;4 m and 6.5 m up to +10 m, of which only the part below z = 0 counts. With s = &minus;z, the taper is D(s) = 5.05 + 0.3625 s on 4 &le; s &le; 12 m. Then &int;D dz = 9.4 &times; 108 + 8 &times; (9.4 + 6.5) / 2 + 6.5 &times; 4 = 1,104.8 m<sup>2</sup> and &int;D |z|<sup>3</sup> dz = 9.4 (120<sup>4</sup> &minus; 12<sup>4</sup>) / 4 + 5.05 (12<sup>4</sup> &minus; 4<sup>4</sup>) / 4 + 0.3625 (12<sup>5</sup> &minus; 4<sup>5</sup>) / 5 + 6.5 &times; 4<sup>4</sup> / 4 = 487,291,508.48 m<sup>5</sup>. With 0.5 &rho; C<sub>d</sub> = 0.5 &times; 1.025 &times; 0.6 = 0.3075 t/m<sup>3</sup>, surge is 339.726 kN/(m/s)<sup>2</sup> and pitch 149,842,138.8576 kN&middot;m/(rad/s)<sup>2</sup>. <code>tests/reporting/test_floating_wind_module_report.py</code> checks both within 1e-12 relative; the #7307 test checks the same terms with a midpoint sum over the taper [T].</p>
<p>[H32] Barge and TLP member drag of revision AI [H, S]. With one vertical cylinder of diameter D from z = &minus;h to 0, the H31 integrals reduce to &int;D dz = D h and &int;D |z|<sup>3</sup> dz = D h<sup>4</sup> / 4. Barge: 0.5 &rho; C<sub>d</sub> = 0.5 &times; 1.025 &times; 1.0 = 0.5125 t/m<sup>3</sup>; surge 0.5125 &times; 45.1352 &times; 4 = 92.527160 kN/(m/s)<sup>2</sup>; pitch 0.5125 &times; 45.1352 &times; 4<sup>4</sup> / 4 = 1,480.434560 kN&middot;m/(rad/s)<sup>2</sup>. TLP: 0.5 &times; 1.025 &times; 0.6 = 0.3075 t/m<sup>3</sup>; surge 0.3075 &times; 18 &times; 47.89 = 265.071150 kN/(m/s)<sup>2</sup>; pitch 0.3075 &times; 18 &times; 47.89<sup>4</sup> / 4 = 7,278,417.8078 kN&middot;m/(rad/s)<sup>2</sup>. <code>tests/reporting/test_floating_wind_module_report.py</code> checks all four within 1e-12 relative; <code>tests/floating_wind/test_barge_tlp_member_drag_7307.py</code> checks the builders' terms [T].</p>
<p>[H33] OC4 mass properties of revision AJ [H, S]. With component masses m<sub>i</sub> (kg), centres r<sub>i</sub> and inertias I<sub>i</sub> about their own centres: M = &Sigma;m<sub>i</sub> = 13,473,000 + 249,718.003 + 240,000 + 109,606.490 = 14,072,324.493 kg (14,072.324493 t). x<sub>G</sub> = (240,000 &times; 1.9 &minus; 109,606.490 &times; 5.460899) / M = (456,000 &minus; 598,550.009) / M = &minus;0.010130 m. z<sub>G</sub> = (&minus;181,346,580 + 10,797,521.021 + 21,444,000 + 9,869,004.170) / M = &minus;139,236,054.809 / M = &minus;9.894318 m. About the system centre, I = &Sigma;[I<sub>i</sub> + m<sub>i</sub>((d&middot;d) E &minus; d d<sup>T</sup>)] with d = r<sub>i</sub> &minus; r<sub>G</sub> and E the identity, so the xz element is &minus;&Sigma;m<sub>i</sub> d<sub>x</sub> d<sub>z</sub>. The platform term dominates I<sub>xx</sub> and I<sub>yy</sub>: 6.827e9 + 13,473,000 &times; 3.565682<sup>2</sup> = 6.998e9 kg&middot;m<sup>2</sup> of the 11.32e9 total. <code>tests/reporting/test_floating_wind_module_report.py</code> recomputes the mass, the centre and all nine tensor elements from the four components within 1e-12 and 1e-9 relative; <code>tests/floating_wind/test_fowt_oc4.py</code> checks that the components sum to the held system values [T].</p>
<table><thead><tr><th>Row</th><th>surge</th><th>sway</th><th>heave</th><th>roll</th><th>pitch</th><th>yaw</th></tr></thead><tbody>{kr_rows}</tbody></table>
<p class="caption">Table 5k. Mooring stiffness of the revision P spread about the hull origin from <code>mooring_stiffness</code> (N/m, N/rad, N&middot;m/m or N&middot;m/rad by row and column).</p>
<table><thead><tr><th>Summary field</th><th>Value [$/MWh]</th></tr></thead><tbody>{ew_rows}</tbody></table>
<p class="caption">Table 5g. LCOE summary of the synthetic project from <code>FloatingWindEconomicsWorkflow.router</code>.</p>
<table><thead><tr><th>Case</th><th>CAPEX [$/MWh]</th><th>OPEX [$/MWh]</th><th>DECOMEX [$/MWh]</th><th>LCOE [$/MWh]</th></tr></thead><tbody>{split_rows}</tbody></table>
<p class="caption">Table 5. Levelised cost split from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/floating_wind/test_economics_inputs_7105.py</code> checks the refusals; <code>tests/floating_wind/test_sweep_inputs_7105.py</code> checks the sweep refusals and H14 on the packaged base case. <code>tests/reporting/test_floating_wind_module_report.py</code> recomputes the synthetic case and every sweep row from the closed-form annuities, and checks that the per-MWh split sums to the LCOE. It does this on the committed <a href="results.json">results.json</a> and on a fresh API call. It also rebuilds the report byte for byte and checks the manifest digests [T]. The comparator is hand arithmetic with closed forms that the engine does not use. The base-case figure is a regression value of the module, not an independent comparison [S]. Revision H: <code>tests/floating_wind/test_tradespace_report_7105.py</code> checks the front against a brute-force filter, checks the correlations against the statistics module, and checks the F20 and F21 refusals. The two refusal tests failed on the unfixed code (2 failed, 2 passed). Revision I: <code>tests/floating_wind/test_tradespace_economics_report_7105.py</code> recomputes the LCOE step from the closed-form annuity, checks the front over LCOE and margin, and checks the F22 and F23 refusals; it failed on the unfixed code (3 failed, 2 passed). Revision J: <code>tests/floating_wind/test_economics_report_7105.py</code> compares every CAPEX and TOTEX cell of the rendered sheet with its closed form and checks the F24 refusal; it failed on the unfixed code (1 failed, 2 passed). Revision K: <code>tests/floating_wind/test_economics_workflow_report_7105.py</code> compares the router summary with the closed forms, runs the engine-merged shape (base-case fields beside <code>project</code>) and checks the F25 and F26 refusals; it failed on the unfixed code (6 failed, 2 passed). Revision M: <code>tests/floating_wind/test_qualification_inputs_7105.py</code> checks H20 and the F27 to F30 refusals; it failed on the unfixed code (9 failed, 2 passed). Revision N: <code>tests/floating_wind/test_standardization_inputs_7105.py</code> checks H21 and the F31 to F33 refusals; it failed on the unfixed code (9 failed, 4 passed). Revision O: <code>tests/floating_wind/test_fowt_static_checks_inputs_7105.py</code> checks H22 and the F34 refusals; it failed on the unfixed code (8 failed, 5 passed). Revision P: <code>tests/floating_wind/test_fowt_mooring_stiffness_7105.py</code> checks H23 and the F35 refusals; it failed on the unfixed code (5 failed, 5 passed); the NaN and infinite steps were already refused, by <code>solve_catenary</code> with a message about the line, not the step. Revision Q: <code>tests/floating_wind/test_fowt_equilibrium_7105.py</code> checks H24 and the F36 refusals; it failed on the unfixed code (10 failed, 5 passed). Revision R: <code>tests/floating_wind/test_fowt_spread_stiffness_7105.py</code> checks H25 and the F37 refusals; it failed on the unfixed code (7 failed, 3 passed). Revision S: <code>tests/floating_wind/test_fowt_thrust_equilibrium_7105.py</code> checks H26 and the F38 refusals; it failed on the unfixed code (7 failed, 7 passed). Revision T: <code>tests/floating_wind/test_fowt_free_thrust_equilibrium_7105.py</code> checks H27; it passed on the unfixed module (5 passed), as no defect was found, and the revision T report checks failed on the unfixed builder (4 failed). Revision U: <code>tests/floating_wind/test_fowt_natural_periods_7105.py</code> checks H28 and the F39 and F40 refusals; it failed on the unfixed code (11 failed, 1 passed), and its one-to-one assignment cases with a centre of mass off the origin failed on the first F40 fix (3 failed, 12 passed). Revision V: <code>tests/floating_wind/test_fowt_natural_periods_frequency_7105.py</code> checks H29 and F41; it passed on the unfixed module (6 passed), as no defect was found, and the revision V report checks failed on the unfixed builder (4 failed). Revision X: <code>tests/floating_wind/test_fowt_yaw_coupling_note_7105.py</code> checks the F41 note on the H29 hull and its absence with the centre of mass on the yaw axis; it failed on the unfixed code (2 failed, 1 passed). Revision Y: <code>tests/floating_wind/test_fowt_sway_roll_yaw_coupled_7105.py</code> checks the coupled sway, roll and yaw periods against the H29 determinant roots, the coupled yaw against the uncoupled yaw with the centre on the axis and sway-roll against surge-pitch on the symmetric hull; it failed on the unfixed code (4 failed). Revision Z: <code>tests/floating_wind/test_fowt_six_dof_coupled_7105.py</code> checks the six coupled periods against determinant roots over all six degrees of freedom on a hull with the centre of mass off both axes, the block periods on the H29 hull, and the symmetric hull with equal surge and sway periods; it failed on the unfixed code (3 failed). Revision AA: <code>tests/floating_wind/test_fowt_flexible_body_7105.py</code> checks H30 and the F42 and F43 refusals; it failed on the unfixed code (17 failed, 7 passed), and the hand cases passed before the fix. Revision AB: <code>tests/floating_wind/test_platform_cases_builder_7105.py</code> checks the F44 refusals and that both known builders still build (#8323); the revision AB report check failed on the unfixed builder (1 failed). Revision AC: <code>tests/floating_wind/test_iea15_mass_basis_disposition_7105.py</code> checks the F45 sentence at the packaged mass, with model mass equal to the published sum and with that sum 1 % above the model mass. Revision AF: <code>tests/floating_wind/test_oc3_spec_inputs_7105.py</code> checks the F46 and F47 refusals and the packaged OC3 inputs. The report test compares the member drag with H31. Revision AI: the report test compares the barge and TLP member drag with H32 and checks the AddCLin refusal; it failed on the unfixed builder (1 failed), and no module change was needed. Revision AJ: the report test compares the OC4 mass, centre and inertia with H33; it failed on the unfixed builder (3 failed), and no module change was needed.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Discount rate [%]</th><th>Discounted energy [MWh]</th><th>Discounted TOTEX [M$]</th><th>CAPEX share [$/MWh]</th><th>LCOE [$/MWh]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Synthetic project against discount rate, other inputs unchanged.</p>
<table><thead><tr><th>Packaged case</th><th>Source value quoted in the module docstring [$/MWh]</th><th>Engine [$/MWh]</th></tr></thead><tbody>
<tr><td>20 MW &times; 33 (660 MW)</td><td>161</td><td>{pk['scale_20mw_x33']:.3f}</td></tr>
<tr><td>20 MW &times; 25 (500 MW)</td><td>172</td><td>{pk['scale_20mw_x25']:.3f}</td></tr>
<tr><td>Failure-rate reduction 25 %</td><td>173</td><td>{pk['reliability_25']:.3f}</td></tr>
<tr><td>Failure-rate reduction 50 %</td><td>162</td><td>{pk['reliability_50']:.3f}</td></tr>
<tr><td>Failure-rate reduction 100 %</td><td>139</td><td>{pk['reliability_100']:.3f}</td></tr>
</tbody></table>
<p class="caption">Table 7. Packaged calibration points: regression values of the module, not compared with its public source here [S].</p>
<p>The discount rate acts mainly through CAPEX. CAPEX is spent at t = 0, while the energy is discounted over the life, so the CAPEX share of LCOE rises with the rate. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A boolean was accepted as an integer count. <code>design_life_years=True</code> gave a one-year life ($1,989.78/MWh for the base case), and <code>turbine_count=True</code> gave one turbine. Both now raise <code>{esc(data['f1_boolean_life'])}</code> [S, T]. Revision A tested only for a Python <code>bool</code>, so <code>np.True_</code>, <code>np.array(True)</code> and <code>np.array(True, dtype=object)</code> still gave the one-year life and one turbine, and a boolean in a float field (capacity factor, rating, a cost) was read as 1 or 0. Revision W checks every numeric field with <code>digitalmodel.common.validate</code> before pydantic reads it: <code>design_life_years=np.True_</code> raises <code>{esc(data['f1_numpy_boolean_life'])}</code>, <code>turbine_count=np.array(True, dtype=object)</code> raises <code>{esc(data['f1_numpy_boolean_count'])}</code> and <code>capacity_factor=np.True_</code> raises <code>{esc(data['f1_numpy_boolean_capacity_factor'])}</code> [S, T]. <code>opex_year_usd</code> refuses a boolean or fractional year the same way.</li>
<li><b>F2, fixed.</b> Infinite inputs passed the range constraints. An infinite turbine rating gave a NaN LCOE, and an infinite CAPEX component or OPEX gave an infinite LCOE. The three input models now refuse non-finite numbers [S, T].</li>
<li><b>F3, open.</b> CAPEX is overnight at t = 0. There is no construction-period spend profile or interest during construction, so the LCOE of a multi-year build is understated relative to a phased-spend model [S].</li>
<li><b>F4, open.</b> AEP is constant over the life: there is no degradation, wake loss beyond the capacity factor, or ramp-up year [S].</li>
<li><b>F5, open.</b> <code>water_depth_m</code>, <code>distance_to_shore_km</code> and <code>fabrication_region</code> are carried for provenance only and do not change any cost. A user who changes them sees the same LCOE [S].</li>
<li><b>F6, fixed (revision B).</b> <code>scale_economics</code> updated the project with <code>model_copy</code>, which does not validate. <code>turbine_count=True</code> gave one turbine and $1,395.62/MWh for the base case, 33.5 turbines were accepted, an infinite rating gave a NaN LCOE and a zero rating raised ZeroDivisionError. The scaled project is now validated and these raise <code>{esc(data['f6_boolean_count'])}</code> or the matching range error [S, T].</li>
<li><b>F7, fixed (revisions B and AD).</b> Revision B refused Python booleans in <code>ReliabilityScenario</code>. On the packaged base case, <code>failure_rate_reduction=np.True_</code> still gave a 100 % reduction (${data['packaged_calibration']['reliability_100']:.2f}/MWh). With a 50 % reduction, <code>failure_related_opex_fraction=np.array(True)</code> treated all OPEX as failure-related (${data['f7_all_opex_half_reduction']:.2f}/MWh). Revision AD checks all three coefficients with <code>digitalmodel.common.validate</code> before pydantic reads them, so every boolean kind is refused: <code>failure_rate_reduction=True</code> raises <code>{esc(data['f7_boolean_reduction'])}</code>, <code>failure_rate_reduction=np.True_</code> raises <code>{esc(data['f7_numpy_boolean_reduction'])}</code> and <code>failure_related_opex_fraction=np.array(True)</code> raises <code>{esc(data['f7_numpy_boolean_opex_fraction'])}</code> [S, T].</li>
<li><b>F8, fixed (revision C).</b> <code>LoadCase</code> accepted an infinite peak period. The DAF then has r = 0 and equals 1.0, so the motion check passed without a sea state; <code>tp_s=True</code> was read as 1 s. Non-finite values and booleans are now refused: <code>{esc(scr['f8_infinite_tp'])}</code> [S, T].</li>
<li><b>F9, fixed (revision C).</b> <code>ScreeningCriteria</code> accepted a reversed band (16, 5) or a NaN band, and then no period could fall inside it: the spar of H10 passed a 40-5 s band although its periods lie in 5-40 s. Infinite limits made a check vacuous, and a mooring stiffness without an allowable offset skipped the offset check without a note. These are now refused: <code>{esc(scr['f9_reversed_band'])}</code>; <code>{esc(scr['f9_half_mooring'])}</code> [S, T].</li>
<li><b>F10, fixed (revision C).</b> <code>screen_concept</code> with no load case raised a bare <code>min()</code> error; it now raises <code>{esc(scr['f10_no_load_case'])}</code> [S, T].</li>
<li><b>F11, open.</b> The motion check is a one-degree-of-freedom proxy at the peak period only, with a caller-set damping ratio (default 0.05). It ignores the spectral width and the coupling of surge and pitch. The H10 spar has a maximum DAF of {chk['motion']['value']:.4f} across its two sea states. Periods above the band alone do not guarantee a DAF below 1 [S].</li>
<li><b>F12, fixed (revision D).</b> <code>SemiSubmersible</code> accepted an infinite diameter, radius, draft, pontoon volume, steel mass or added-mass ratio. The properties then held a NaN or infinite GM or period while <code>feasible</code> stayed True, and <code>column_diameter=True</code> was read as a 1 m column, which gave GM -29.6 m for the H11 semi. Non-finite values and booleans are now refused: <code>{esc(sm['f12_infinite_diameter'])}</code>; <code>{esc(sm['f12_boolean_diameter'])}</code> [S, T].</li>
<li><b>F13, fixed (revision D).</b> Columns closer than their diameter on the ring (spacing 2 R sin(&pi;/n)) were accepted; their waterplane and volume were counted twice. They are now refused: <code>{esc(sm['f13_overlapping_columns'])}</code> [S, T].</li>
<li><b>F14, partly fixed.</b> The semi model had no centre column and no heave plates; a design with either (OC4-DeepCwind, VolturnUS-S) was not represented by these inputs. Revision L adds the centre column (H19); heave plates are still not modelled. <code>TLP</code> was reviewed in revision E: it accepted an infinite tendon stiffness and read a boolean dimension as 1, and both are now refused: <code>{esc(tl['f14_infinite_ea'])}</code>; <code>{esc(tl['f14_boolean_diameter'])}</code> [S, T]. <code>Spar</code>, <code>Barge</code> and <code>TurbineTopside</code> were reviewed in revision F: each accepted infinite dimensions, masses or coefficients and read a boolean as 1, and both are now refused: <code>{esc(bg['f14_barge_infinite_beam'])}</code>; <code>{esc(bg['f14_spar_boolean_draft'])}</code>; <code>{esc(bg['f14_topside_infinite_hub'])}</code> [S, T]. The open part of F14 is the semi model's missing heave plates [S].</li>
<li><b>F15, open.</b> <code>TLP.properties</code> uses a fixed 1.3 factor on the light-ship mass for heave added mass and pitch added inertia, and an assumed horizontal pitch radius of 0.45 &times; 2R. The module cites no source for either, so the tendon periods are not established beyond the module's own assumptions. The tendon pitch stiffness k R&sup2; / 2 assumes tendons evenly spread on the column ring [S].</li>
<li><b>F16, open.</b> <code>Barge.properties</code> takes KB = T/2 and I<sub>wp</sub> = C<sub>WP</sub> L B&sup3;/12 for every block and waterplane coefficient. Both hold for a box (C<sub>B</sub> = C<sub>WP</sub> = 1); for the default C<sub>B</sub> = 0.95 the module's KB and BM are not established beyond its own assumption, and the scaling of the second moment by C<sub>WP</sub> is not cited. Pitch now uses longitudinal waterplane inertia [S].</li>
<li><b>F17, fixed (revision G).</b> <code>apply_change</code> copied the project with <code>model_copy</code>, which does not validate. A capacity factor of 1.5 gave $61.33/MWh for the base case, a discount rate of 0 gave $120.62/MWh, and an infinite or NaN scale gave an infinite or NaN LCOE. The changed project is now validated, and a non-finite lever or a text field is refused: <code>{esc(sw['f17_capacity_factor'])}</code>; <code>{esc(sw['f17_zero_discount'])}</code>; <code>{esc(sw['f17_infinite_scale'])}</code> [S, T].</li>
<li><b>F18, fixed (revision G).</b> <code>LeverChange</code> read a boolean as 1: <code>value=True</code> set the substructure to $1/kW, which gave $143.33/MWh for the base case. Booleans are now refused: <code>{esc(sw['f18_boolean_value'])}</code> [S, T].</li>
<li><b>F19, fixed (revision G).</b> An integer field took <code>round(current &times; scale)</code>, so design life 25 &times; 1.01 stayed 25 years and the row repeated the base LCOE without a note. A change that does not land on a whole number is now refused; 25 &times; 1.2 is still 30 years: <code>{esc(sw['f19_fractional_life'])}</code> [S, T].</li>
<li><b>F20, fixed (revision H).</b> <code>pareto_front</code> treated a record without the objective key as one that cannot dominate. With a misspelt key, no record dominated another, so every variant was returned as the front. Now: <code>{esc(td['f20_unknown_objective'][:120])}</code>&hellip; [S, T].</li>
<li><b>F21, fixed (revision H).</b> <code>correlation_map</code> dropped a requested column that no record holds and returned the rest without a note. Now: <code>{esc(td['f21_unknown_column'][:120])}</code>&hellip;. A column with a missing value in any record is still dropped, and the docstring now says so [S, T].</li>
<li><b>F22, fixed (revision I).</b> <code>variant_lcoe</code> refused only a reference steel mass at or below zero. A NaN reference gave a NaN LCOE, and an infinite one scaled the substructure CAPEX to zero, so every variant read {data['worked']['result']['lcoe_usd_per_mwh'] - 1000.0 * 100000.0 / data['worked']['result']['energy_discounted_mwh']:.3f} $/MWh with no note. Now: <code>{esc(te['f22_nan_reference'])}</code> [S, T].</li>
<li><b>F23, fixed (revision I).</b> <code>pareto_front_with_lcoe</code> has its own dominance loop and did not take the F20 check of <code>tradespace.pareto_front</code>, so a misspelt objective key returned all six variants as the front. It now applies the same check. Now: <code>{esc(te['f23_unknown_objective'][:120])}</code>&hellip; [S, T].</li>
<li><b>F24, fixed (revision J).</b> <code>lcoe_data_sheet</code> took the project and its result as two separate arguments and never checked that they belong together. The packaged base-case result rendered under the synthetic project's inputs with a headline of $184.0/MWh, against the project's own 126.9 $/MWh. Now: <code>{esc(er['f24_other_result'][:120])}</code>&hellip; [S, T].</li>
<li><b>F25, fixed (revision K).</b> <code>FloatingWindEconomicsWorkflow.router</code> read flat project fields or the <code>project</code> block and ignored unknown keys, so a misspelt <code>reliablity</code> block gave the base LCOE with no scenario and no note. A key that is neither a <code>ProjectEconomics</code> field (the engine merges the packaged base case beside <code>project</code>) nor a workflow block is refused. Now: <code>{esc(ew['f25_unknown_key'][:120])}</code>&hellip; [S, T].</li>
<li><b>F26, fixed (revision K).</b> The router tested the <code>reliability</code> and <code>sensitivities</code> blocks for truth, so an empty reliability block was skipped, an empty sensitivities mapping was skipped and a non-empty one failed with a TypeError on its keys. Now: <code>{esc(ew['f26_empty_reliability'][:120])}</code>&hellip; and <code>{esc(ew['f26_sensitivities_mapping'][:120])}</code> [S, T].</li>
<li><b>F27, fixed (revision M).</b> <code>trl_to_maturity</code> read True as TRL 1, returned NaN for a NaN TRL and took a fractional TRL such as 3.5. Now: <code>{esc(qu['f27_boolean_trl'][:120])}</code>; <code>{esc(qu['f27_fractional_trl'][:120])}</code> [S, T].</li>
<li><b>F28, fixed (revision M).</b> A criterion weight of inf gave a NaN score with a not_qualified verdict, and a boolean weight was read as 1. Now: <code>{esc(qu['f28_infinite_weight'][:120])}</code> [S, T].</li>
<li><b>F29, fixed (revision M).</b> A boolean maturity score or threshold was read as 1.0, so <code>True</code> counted as full maturity. Now: <code>{esc(qu['f29_boolean_score'][:120])}</code> [S, T].</li>
<li><b>F30, fixed (revision M).</b> A score key that no criterion reads was ignored, so a misspelt <code>technology_readines</code> scored 0 without a note (0.65, conditional, for a concept at full maturity). Now: <code>{esc(qu['f30_unknown_key'][:120])}</code>&hellip; [S, T].</li>
<li><b>F31, fixed (revision N).</b> <code>LearningCurve.factor</code> took a NaN count (NaN CAPEX on the learning components), an infinite count (zero CAPEX) and True as one unit (factor 2.01 at the packaged curve). Now: <code>{esc(sd['f31_nan_units'][:120])}</code>; <code>{esc(sd['f31_boolean_units'][:120])}</code> [S, T].</li>
<li><b>F32, fixed (revision N).</b> A boolean learning rate (True read as LR 1.0, no learning), reference count or discount fraction was read as a number, and an infinite reference count passed construction and failed at the first call with a ZeroDivisionError. Now: <code>{esc(sd['f32_boolean_rate'][:120])}</code>; <code>{esc(sd['f32_infinite_reference'][:120])}</code> [S, T].</li>
<li><b>F33, fixed (revision N).</b> A component named twice in a discount took the discount twice: the packaged base-case substructure of 2,278 $/kW at 10 % became 1,845.18 $/kW, a 19 % cut. Now: <code>{esc(sd['f33_repeated_component'][:120])}</code> [S, T].</li>
<li><b>F34, fixed (revision O).</b> <code>catenary_endpoint</code> and <code>solve_catenary</code> read a boolean as 1: True as H gave a span of 300.014 m for a 1 N tension. A fairlead force whose square overflows a float raised OverflowError, and V = 1e300 N over H = 1e-300 N returned NaN spans. Now: <code>{esc(ca['f34_boolean_tension'][:120])}</code>; <code>{esc(ca['f34_overflow'][:120])}</code>&hellip; [S, T].</li>
<li><b>F35, fixed (revision P).</b> <code>mooring_stiffness</code> took a zero, negative or boolean finite-difference step or angle: a zero step gave a NaN stiffness, and True was read as 1 m or 1 rad. A NaN or infinite step failed inside <code>solve_catenary</code> with a message about the line. Now: <code>{esc(ms['f35_zero_step'][:120])}</code>; <code>{esc(ms['f35_boolean_angle'][:120])}</code> [S, T].</li>
<li><b>F36, fixed (revision Q).</b> <code>equilibrium</code> took <code>steps=0</code> and failed with UnboundLocalError, read True as one load step, a 1 N thrust or a 1&deg; tilt, accepted a repeated degree of freedom in <code>free</code> and failed with IndexError for one above 5, and passed a NaN thrust to the line solver, whose message named the line tension. Now: <code>{esc(seq['f36_zero_steps'][:120])}</code>; <code>{esc(seq['f36_repeated_free'][:120])}</code> [S, T].</li>
<li><b>F37, fixed (revision R).</b> <code>mooring_stiffness</code> took the finite-difference step in place on <code>q0</code>: an all-zero integer array truncated each step to zero and returned an all-zero stiffness, a boolean array was read as numbers, a wrong shape raised IndexError or TypeError, and a NaN position failed inside the line solver with a message about the line tension. An integer position is now taken as floats. Now: <code>{esc(krs['f37_boolean_q0'][:120])}</code>; <code>{esc(krs['f37_nan_q0'][:120])}</code> [S, T].</li>
<li><b>F38, fixed (revision S).</b> <code>equilibrium</code> took the hub position without a check. A NaN, infinite or boolean hub was accepted, and with <code>free=(0,)</code> the H26 thrust case returned a surge of 1.465 m as if the hub were valid, because the hub enters only the moments; a text or wrong-length hub failed inside NumPy. A list or integer hub is now taken as floats. Now: <code>{esc(th['f38_nan_hub'][:120])}</code>; <code>{esc(th['f38_boolean_hub'][:120])}</code> [S, T].</li>
<li><b>F39, fixed (revision U).</b> <code>natural_periods</code> took <code>iterations=0</code>, skipped the period iteration and returned the starting guesses, 140, 20, 28 and 90 s, as the periods; a boolean count was read as 1. Now: <code>{esc(nat['f39_zero_iterations'][:120])}</code> [S, T].</li>
<li><b>F40, fixed (revision U).</b> <code>natural_periods</code> named each coupled mode by the eigenvalue nearest a fixed guess (surge 140 s, heave 20 s, pitch 28 s). A hull with a 16.3 s heave and a {nat['f40_periods_s']['pitch']:.1f} s pitch reported 16.3 s for both. The coupled modes are now assigned one to one by the largest total mass-weighted share, so a centre of mass off the origin that couples heave and pitch cannot put one mode under two names; two names that still resolve to the same period are refused. A stiffness eigenvalue that is not positive failed inside SciPy with an unrelated message, and a period that did not settle was returned without a note; both are now refused. Now: <code>{esc(nat['f40_negative_pitch'][:120])}</code> [S, T].</li>
<li><b>F41, fixed (revision X).</b> <code>natural_periods</code> reports an uncoupled yaw period from M<sub>66</sub> and K<sub>66</sub>. With the centre of mass off the yaw axis, m c<sub>x</sub> couples sway and yaw, and the coupled sway-roll-yaw mode on the H29 hull is {nfq['yaw_coupling_gap_pct']:.3f} % longer ({nfq['yaw_coupled_s']:.6f} s against {nfq['periods_s']['yaw']:.6f} s). Until revision X the docstring stated that the yaw is uncoupled and the result did not. The result now carries <code>yaw_coupling</code>: the yaw column of M + A(&omega;) and of K at the yaw frequency, the terms that couple ({esc(', '.join(nfq['yaw_coupled_terms']))} on this hull) and the note <q>{esc(nfq['yaw_coupling_note'])}</q> [S, T]. Revision Y solves the coupled modes in the module: <code>yaw_coupling["coupled_periods"]</code> gives sway {nfq['coupled_periods_s']['sway']:.6f} s, roll {nfq['coupled_periods_s']['roll']:.6f} s and yaw {nfq['coupled_periods_s']['yaw']:.6f} s, each within 1e-6 relative of an independent determinant root [H29, T]. The reported <code>periods["yaw"]</code> stays the uncoupled value. Revision Z adds <code>coupled_periods_6dof</code>, the full 6x6 coupling of surge-heave-pitch with sway-roll-yaw. On this hull its basis is <q>{esc(nfq['coupled_6dof_basis'])}</q>: no term of K or of M + A(&omega;) joins the two blocks, so the six periods are the block periods [H29, T].</li>
<li><b>F42, fixed (revision AA).</b> <code>combine_mass_properties</code> took each part without a check. For parts at the origin with zero inertia, an infinite mass returned infinite total mass. Two masses of 1 kg and −1 kg returned zero total mass. Both cases gave NaN centre and inertia. A NaN part mass gave NaN total mass. The function read <code>True</code> as 1 kg and accepted negative masses. An infinite centre gave NaN inertia. No parts raised ZeroDivisionError. Each part mass is now a finite real &ge; 0, each centre a finite 3-vector and each inertia a finite 3&times;3 matrix, with a positive total; a zero-mass part is kept. Now: <code>{esc(fbd['f42_nan_mass'][:120])}</code>; <code>{esc(fbd['f42_no_parts'][:120])}</code> [S, T].</li>
<li><b>F43, fixed (revision AA).</b> <code>tower_top_deflection</code> took the step count and the hull rotation without a check. A negative <code>steps_per_section</code> built no elements and returned zero deflection, zero raised ZeroDivisionError, and <code>True</code> was read as one step; a NaN rotation returned NaN and a boolean rotation was read as 1 rad. The step count is now a whole number &ge; 1 and the rotation three finite angles. Now: <code>{esc(fbd['f43_negative_steps'][:120])}</code>; <code>{esc(fbd['f43_boolean_rotation'][:120])}</code> [S, T].</li>
<li><b>F45, fixed (revision AC).</b> <code>iea15_mass_basis.mass_basis</code> wrote "outside the draft tolerance", "inside it", "above" and "sinks" whatever the computed flags and signs were. The two synthetic model masses keep Allen Table 1 fixed at 20,093 t. At equal mass both heaves lie inside the tolerance. Dividing that mass by 1.01 gives {mbd['f45_published_one_percent_above_model']['system_mass']/1000:,.3f} t, 0.99 % below Table 1. [S, T].</li>
<li><b>F44, fixed (revision AB).</b> <code>platform_cases.to_modular_spec</code> sent any builder name other than "iea15" to the OC4 builder: "orcaflex" on an OC4 case built an OC4 model without a word, and "IEA15" on the IEA case failed with a bare KeyError. Conversion requires a builder named {' or '.join(pbd['builders'])}. Now: <code>{esc(pbd['f44_orcaflex_on_oc4'][:120])}</code> [S, T].</li>
<li><b>F46, fixed (revision AF).</b> <code>oc3_orcaflex_spec.member_quadratic_damping</code> multiplied its inputs without a check. A NaN or infinite water density, <code>SimplCd</code>, member diameter or joint elevation gave NaN or infinite damping; a negative density, coefficient or diameter could give negative damping, which adds energy; a zero density gave zero damping; and <code>True</code> was read as a density of 1 t/m<sup>3</sup> or a C<sub>d</sub> of 1. The density is now a finite number &gt; 0, <code>SimplCd</code> a finite number &ge; 0, each diameter a finite number &gt; 0 and each joint coordinate finite. The check precedes density conversion and rejects empty member tables, invalid references, zero spans and unrepresentable damping. Examples include <code>{esc(o3['f46_nan_density'][:120])}</code>; <code>{esc(o3['f46_zero_diameter'][:120])}</code> [S, T].</li>
<li><b>F47, fixed (revision AF).</b> <code>oc3_orcaflex_spec._linear_terms</code>, which the OC3, ITI barge and MIT/NREL TLP builders share, checked only that AddBLin is diagonal and AddCLin holds yaw alone. A negative or NaN diagonal damping entry went into the hull spec, and a NaN yaw spring into its source note. Each diagonal entry is now a finite number &ge; 0 and the yaw spring a finite number. Both matrices require six rows and six numeric entries per row. The check rejects loss of positive damping in unit conversion. One example is <code>{esc(o3['f47_negative_damping'][:120])}</code> [S, T].</li>
<li>Flexible-body limits as the module states: the tower deflection is linear Euler-Bernoulli bending of a cantilever fixed to a rigid hull, with P-delta excluded; the tower inertia treats each section as a thin-walled tube on the hull z axis [S].</li>
<li>Catenary limits as the module states: one line type, equal line lengths, zero seabed friction, the seabed at the anchor elevation; the line equations neglect current and line dynamics [S].</li>
<li>Standardisation limits: the learning rate, the reference count and the discount fraction are module inputs; the packaged LR 0.90 and reference 100 units have no cited calibration in this report, and the lever applies the same factor to every learning component [S].</li>
<li>Qualification limits: the packaged weights and thresholds, and the mapping of TRL 0 to 7 onto a linear 0 to 1 scale, are module inputs with no cited calibration; the gate is a ranking aid, not a DNV-RP-A203 qualification [S].</li>
<li>Trade-space LCOE limits as the module states: a variant differs from the base project only in substructure CAPEX, scaled linearly with hull steel mass; mooring, installation and OPEX do not change with the floater; the mean-mass reference makes the LCOE relative to the variant set, not to a known design [S].</li>
<li>NOT_EVALUATED: taxes, subsidies and revenue; financing structure; currency year of the cost bases; the reliability and scaling calibration (Table 7) against the Wood plc / A. Whooley (2021) slides the module cites, which this run did not read; the barge KB and BM for a hull that is not a box (F16); the calibration of the qualification weights and thresholds; the calibration of the learning rate and reference count; the natural periods of a mode above the highest tabulated frequency, which the frequency-dependent solve refuses (revision V has none); and the FOWT model builders.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F5 is recommended as a note in the result, or as a refusal of site fields that do not affect cost. F3 and F4 need a decision before results change. The calibration in Table 7 should be checked against the cited slides by a reader who holds them. A cited basis for the F15 factors and the F16 barge assumptions, a coupled sway-roll-yaw solve beside the F41 note, and the FOWT model builders, should be the next report revisions.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in sections 4 and 5; [H8] and [H9] are the revision B hand calculations, [H10] the revision C spar, [H11] the revision D semi-submersible, [H12] the revision E TLP, [H13] the revision F barge, [H14] the revision G sweep, [H15] the revision H trade space, [H16] the revision I trade-space LCOE, [H17] the revision J data sheet, [H18] the revision K workflow summary, [H19] the revision L semi with a centre column, [H20] the revision M qualification gate, [H21] the revision N standardisation lever, [H22] the revision O elastic catenary, [H23] the revision P mooring stiffness, [H24] the revision Q still-water equilibrium, [H25] the revision R full mooring stiffness, [H26] the revision S surge equilibrium under thrust, [H27] the revision T equilibrium under thrust with heave and pitch free, [H28] the revision U natural periods, [H29] the revision V natural periods with a frequency-dependent added mass, [H30] the revision AA flexible body, [H31] the revision AF OC3 member drag, [H32] the revision AI barge and TLP member drag, [H33] the revision AJ OC4 mass properties.</li>
<li>[S] Module source, docstrings and the packaged base-case YAML; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Floating wind module report: LCOE and TOTEX economics

The [module report](index.html) reviews `{MODULE}` in `{PACKAGE}`. It works
a synthetic 100 MW project by closed-form annuities, reports the packaged
base case and sweeps the discount rate. It records two fixed defects (a
boolean count was accepted; infinite inputs were accepted) and three open
findings. Revision B adds the `reliability` and `scaling` drivers, worked by
hand, and two more fixed defects (F6, F7). Revision C adds the concept
screen (`floaters`, `screening`) on a synthetic spar, worked by hand, and
three more fixed defects (F8 to F10). Revision D adds a synthetic
semi-submersible, worked by hand, and two more fixed defects (F12, F13).
Revision E adds a synthetic TLP, worked by hand, one more fixed defect
(F14, TLP part) and one open finding on its period factors (F15).
Revision F adds a synthetic barge, worked by hand, the rest of F14 (Spar,
Barge and TurbineTopside) and one open finding on the barge KB and BM (F16).
Revision G adds the cost-driver `sweep`, worked by hand, and three more
fixed defects (F17 to F19). Revision H adds the `tradespace` Pareto front and
correlations, checked against independent implementations, and two more
fixed defects (F20, F21). The `tradespace_economics` LCOE per variant,
worked by hand, and two more fixed defects (F22, F23) are in revision I.
Revision J adds the `economics_report` data sheet, each cell checked
against its closed form, and one more fixed defect (F24). Revision K adds
the `economics_workflow` router summary, checked against the same closed
forms, and two more fixed defects (F25, F26). Revision L adds an optional
centre column to the semi-submersible, worked by hand (F14, centre column).
Revision M adds the `qualification` gate, worked by hand, and four more
fixed defects (F27 to F30). Revision N adds the `standardization` lever,
worked by hand, and three more fixed defects (F31 to F33). Revision O adds
the elastic catenary of `fowt_static_checks`, checked against an integration
of the line equations, and one more fixed defect (F34). Revision P adds
the horizontal mooring stiffness of a three-line spread, worked by hand,
and one more fixed defect (F35). Revision Q adds
the still-water equilibrium of the moored spread, worked by hand, and one
more fixed defect (F36). Revision R adds the full 6x6 mooring stiffness of
the spread, checked against a closed-form linearisation, and one more fixed
defect (F37). Revision S adds the surge equilibrium of the spread under a
steady thrust, checked against an independent bisection solve, and one more
fixed defect (F38). Revision T frees heave and pitch under the same thrust,
checked against an independent Newton solve; no defect was found. Revision U
adds the natural periods of the moored hull, checked against closed forms,
and two more fixed defects (F39, F40). Revision V adds those periods with an
added mass that changes with frequency and a centre of mass off the origin,
checked against independent determinant roots; no defect was found, and one
open finding records that the uncoupled yaw leaves out the sway-yaw coupling
(F41). Revision W completes F1: a NumPy boolean, or a boolean in any
float field, is now refused too. Revision X fixes F41 with a note in the
result that names the terms coupling yaw to the other degrees of freedom.
Revision Y solves the coupled sway-roll-yaw modes beside that note.
Revision Z adds the full 6x6 coupling of the two blocks.
Revision AA adds `fowt_flexible_body`, worked by hand, and two more fixed
defects (F42, F43).
Revision AB records F44, the unknown-builder refusal of `platform_cases`.
Revision AC fixes F45, the `iea15_mass_basis` disposition sentence.
Revision AD completes F7: a NumPy boolean in `ReliabilityScenario` is now
refused too.
Revision AE states that the revision H margins are for the operational
sea state only.
Revision AF adds the OC3 spar builder `oc3_orcaflex_spec`: its member drag
worked by hand (H31) and two more fixed defects (F46, F47).
Revision AG updates TLP and barge pitch, uses the exact section integrals for
tower bending and holds the Table 1 mass fixed for the comparison cases.
It keeps a separate beam-based barge roll radius of gyration (H13) and marks
the 1.0 m GM screening default as assumed.
Revision AH checks boolean inputs and named modal bands and limits the
reported motion result to the H10 spar.
Revision AI adds the ITI barge and MIT/NREL TLP builders: their member drag
worked by hand (H32); no defect was found.
Revision AJ adds the OC4-DeepCwind builder: its whole-system mass, centre of
mass and inertia aggregated by hand from four components (H33); no defect was found.
Revision AK identifies the synthetic model masses in F45 and rejects
unknown cost inputs. The workflow accepts project fields directly or in
a `project` block, which takes precedence. In both forms the router handles
`reliability` and `sensitivities` separately and replaces `result` on rerun.
The other floating_wind sub-modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_floating_wind_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_floating_wind_module_report.py` checks the hand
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
