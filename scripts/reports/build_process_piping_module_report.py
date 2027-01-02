# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the process_piping module report (#7112) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run on synthetic inputs; no licensed text is used.
"""
import hashlib
import json
import math
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/process_piping"
MODULES = ("__init__", "_basis", "hydraulics", "npsh", "pressure", "line_sizing", "reverse_osmosis",
           "b31_wall_thickness", "flange_rating", "bolting", "pipe_flexibility",
           "flexibility_screen", "floater_screen")
SPEC = kit.ReportSpec(
    slug="process_piping",
    title="Process piping module analysis",
    subtitle="Pipe head loss, friction factor, minor loss, NPSH available and margin, "
             "pump total dynamic head, pressure wall thickness, hydrostatic test pressure "
             "line sizing, a reverse-osmosis stage screen, a four-code B31 wall comparison, "
             "flange class selection and shell test, a bolt-up screen, and a looped "
             "Hazen-Williams network checked against EPANET, and a two-anchor pipe "
             "flexibility screen by guided cantilever, and one floater line pressure drop",
    package=PACKAGE,
    reviewed_revision="57a051936feb79f0002e276e265b0e1eae996193",
    builder="scripts/reports/build_process_piping_module_report.py",
    report_test="tests/reporting/test_process_piping_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in MODULES],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7112: public API inventory of the hydraulics and "
              "pump-suction core, a synthetic worked example checked against hand "
              "calculations, fix F1 (ZeroDivisionError at an underflowing Hazen-Williams "
              "flow), NOT_EVALUATED limits."},
             {"revision": "B", "date": "2026-12-25", "change":
              "Adds pressure.py: the B31.3 304.1.2(a) eq. (3a) wall thickness with corrosion "
              "allowance and mill tolerance, the 304.1.2(b) refusal and the 345.4.2 eq. (24) "
              "hydrostatic test target with its elastic yield screen, two synthetic walls "
              "checked against hand calculations (H6, H7). The review found no defect."},
             {"revision": "C", "date": "2026-12-25", "change":
              "Adds line_sizing.py: the ASHRAE water velocity bound, continuity and "
              "Darcy-Weisbach head loss with Swamee-Jain friction, smallest-NPS selection, "
              "the API RP 14E eq. (2.14) two-phase erosional velocity and the horizontal "
              "isothermal gas outlet, checked against hand calculations (H8 to H12). Fix F2: "
              "size_line refuses a bare string schedule, which iterated as single "
              "characters and reported no candidate without a reason."},
             {"revision": "D", "date": "2026-12-25", "change":
              "Adds reverse_osmosis.py: recovery, the concentrate salt balance, ideal van 't Hoff "
              "osmotic pressures, the mid-stage and exit driving pressures and the flux of one "
              "synthetic stage, checked against hand calculations (H13). Fix F3: an integer too "
              "large for a float raised OverflowError, not ValueError. Fix F4: finite inputs "
              "that overflow returned inf osmotic pressures with driving pressures of exactly "
              "0.0, or an inf flux with feasible=True; both are now refused."},
             {"revision": "E", "date": "2026-12-25", "change":
              "Adds b31_wall_thickness.py: one synthetic pipe compared under B31.1, B31.3, "
              "B31.4 and B31.8, checked against hand calculations (H14), with the tie rule for "
              "the governing code. Fix F5: an integer too large for a float raised "
              "OverflowError in every scalar check of _basis, so in every module of the "
              "package; it is now ValueError. Fix F6: a code block of the wrong type, such as "
              "a tuple for b31_4, raised AttributeError; it is now refused with ValueError "
              "naming the block."},
             {"revision": "F", "date": "2026-12-25", "change":
              "Adds flange_rating.py and bolting.py: a synthetic two-class rating table worked "
              "by hand through interpolation, class selection and the shell test with its 25 psi "
              "round-up (H15), and one bolted joint through bolt load, torque, the PCC-1 "
              "Appendix O gasket stresses and the BPVC VIII-1 Appendix 2 Wm1 and Wm2 screens, "
              "with the 8-bolt tightening passes (H16). Fix F7: a rating-table class key of "
              "150.5, True or -150 was truncated or kept, so a typing error relabelled a rating; "
              "it is now refused. Fix F8: a temperature or table value of 10**400 raised "
              "OverflowError; it is now ValueError. Fix F9: a class row that is not a mapping "
              "raised AttributeError; it is now ValueError. The review of bolting.py found no "
              "defect."},
             {"revision": "G", "date": "2026-12-25", "change":
              "Adds the Hardy Cross network solver solve_network on the published EPANET Example "
              "Network 1 pipe loops (eleven Hazen-Williams pipes, three loops), with the pump, "
              "tank and tank pipe replaced by a fixed-head node; flows and heads are compared "
              "with an EPANET 2.2 solution of the same network (H17). The review found no defect "
              "in solve_network."},
             {"revision": "H", "date": "2026-12-25", "change":
              "F1 completed after the second reading: the guard on the Hazen-Williams equivalent "
              "Darcy factor now tests the divisor (L/D) x V^2/(2g) as well as the velocity head, "
              "and needs it finite. A pipe shorter than its diameter no longer raises "
              "ZeroDivisionError, a subnormal divisor gives NaN instead of a wrong factor, and an "
              "overflowing divisor gives NaN instead of 0.0. Flows of NumPy timedelta64 or NaT, "
              "and integers too large for a float, now raise ValueError. No reported value "
              "changes."},
             {"revision": "I", "date": "2026-12-25", "change":
              "Fix F10: network_system_curve built a curve from an empty pipe list, a non-Pipe "
              "item, a source or sink that no pipe connects, an unhashable node, fluid=None or an "
              "unknown friction method, and the error came only from head(), for some inputs as "
              "TypeError or AttributeError. Each is now refused with ValueError when the curve is "
              "built. No reported value changes."},
             {"revision": "J", "date": "2026-12-25", "change":
              "Fix F11: npsh_available, check_suction and total_dynamic_head raised "
              "OverflowError for an integer too large for a float (an elevation, height or "
              "pressure of 10**400), a velocity of 1e200 or an infinite NPSHa, and returned "
              "inf heads for a subnormal density. Each is now refused with ValueError. No "
              "reported value changes."},
             {"revision": "K", "date": "2026-12-25", "change":
              "Rebinds the reviewed source revision to main commit c0011916 (the merge of "
              "#7950), which holds the bound bytes. Revision J named branch commit 6452089, "
              "which the squash merge dropped, so the ancestry test failed on main. No "
              "reported value changes."},
             {"revision": "L", "date": "2026-12-25", "change":
              "Fix F12: check_bolt_up raised OverflowError for a bolt count of 10**400 and "
              "returned an infinite gasket stress or Appendix 2 load Wm1 for finite inputs "
              "that overflow (a subnormal gasket area, 1e300 Pa over 10**10 bolts, a 1e300 Pa "
              "pressure with m = 1e11), judging the infinite value against its limit. Each is "
              "now refused with ValueError. No reported value changes."},
             {"revision": "M", "date": "2026-12-25", "change":
              "Rebinds the reviewed source revision to main commit 8b7b8cac (the merge of "
              "#7975), which holds the bound bytes. Revision L named branch commit 931a135e, "
              "which the squash merge dropped, so the ancestry test failed on main. No "
              "reported value changes."},
             {"revision": "N", "date": "2026-12-25", "change":
              "Fix F13: evaluate_line returned an infinite or NaN pressure drop for finite "
              "inputs that overflow (L = 1e308 m, K = 1e308, dz = 1e308 m, Q = 1e-308 m3/s), "
              "a NaN gas outlet velocity for a density of 1e-308 kg/m3 and an infinite "
              "erosional velocity for C = 1e308, and size_line could select such a candidate. "
              "Each is now refused with ValueError. No reported value changes."},
             {"revision": "O", "date": "2026-12-25", "change":
              "Rebinds the reviewed source revision to main commit d88b06c4 (the merge of "
              "#8026), which holds the bound bytes. Revision N named branch commit 5dbc986f, "
              "which the squash merge dropped, so the ancestry test failed on main. No "
              "reported value changes."},
             {"revision": "P", "date": "2026-12-26", "change":
              "Fix F14: hydrotest_pressure returned a NaN yield pressure limit for finite "
              "inputs that overflow (D = 1e200 m, wall 1e199 m), and min() passed over the "
              "NaN, so the full 1.5P target was reported as not reduced for yield. An "
              "underflowing inner radius squared raised ZeroDivisionError, a subnormal one "
              "lost precision, and St/S = 138e6/1e-320 returned an infinite required "
              "pressure. pressure_thickness raised ZeroDivisionError when S*E underflowed. "
              "Each is now refused with ValueError. No reported value changes."},
             {"revision": "Q", "date": "2026-12-26", "change":
              "Rebinds the reviewed source revision to main commit a1d934d7 (the merge of "
              "#8053), which holds the bound bytes. Revision P named branch commit 817d97a9, "
              "which the squash merge dropped, so the ancestry test failed on main. No "
              "reported value changes."},
             {"revision": "R", "date": "2026-12-26", "change":
              "Adds pipe_flexibility.py: one synthetic NPS 6 run of developed length 30 m, "
              "worked by hand through the B31.3 eq. (3a) wall and its inverse MAWP, free thermal "
              "growth, the 302.3.5(d) eq. (1a) allowable stress range, the guided-cantilever "
              "stress, required leg and anchor force of a 6 m and a 3 m leg, and the 319.4.1 "
              "criterion with a caller K1 (H18). Binds main commit e7a6106e, which holds every "
              "bound byte. The review left F15 to F17 open. A leg of 1e-200 m is a normal "
              "float whose square rounds to zero, causing ZeroDivisionError. Squaring "
              "a 1e300 m leg raises OverflowError. A string or bool leg list is accepted. "
              "No earlier reported value changes."},
             {"revision": "S", "date": "2026-12-26", "change":
              "Fixes F15 to F17. In guided_cantilever_leg the square of 1e-200 m rounded "
              "to zero and caused ZeroDivisionError. The square of 1e-160 m was subnormal. "
              "A leg of 1e300 m overflowed L² in the stress calculation. A separate leg of "
              "1e110 m overflowed L³ in the anchor force. Both raised OverflowError. "
              "screen_flexibility iterated the string \"6\" into one 6 m leg and read [True] "
              "as a 1 m leg. Each is now refused with ValueError. Binds branch commit "
              "4580f74a, which holds the new pipe_flexibility.py. No reported value changes."},
             {"revision": "T", "date": "2026-12-26", "change":
              "Rebinds the reviewed source revision to main commit ade6f5f5 (the merge of "
              "#8171), which holds the bound bytes. Revision S named branch commit 4580f74a, "
              "which the squash merge dropped, so the ancestry test failed on main. No "
              "reported value changes."},
             {"revision": "U", "date": "2026-12-26", "change":
              "The general NOT_EVALUATED list still named the Net1 loop check of the "
              "network solver, which H17 has made since revision G. It now names "
              "the network solver against published loop results, since Net1 publishes "
              "inputs only and is checked against an EPANET 2.2 run. No reported value "
              "changes."},
             {"revision": "V", "date": "2026-12-26", "change":
              "Re-exports the pipe flexibility screen from the package __init__: every "
              "name in pipe_flexibility.__all__ is now importable from "
              "digitalmodel.process_piping and is the same object. The package-level "
              "pipe_flexibility_screen is the pipe_flexibility function, not the one of "
              "the same name in flexibility_screen.py (#8064), which this report does "
              "not cover. The inverse pressure check now applies the forward factor limits. "
              "The screen rejects Boolean inputs before unit conversion and refuses "
              "unrepresentable results. Binds branch commit e9a498b3. No reported value changes."},
             {"revision": "W", "date": "2026-12-26", "change":
              "Rebuilt for #6243. Hydrotest, suction and line calculations convert NumPy "
              "scalars before arithmetic. The checks preserve integer differences and "
              "velocity limits and reject unrepresentable intermediate values. "
              "No reported calculation result changed."},
             {"revision": "X", "date": "2026-12-26", "change":
              "Adds flexibility_screen.py (#8064), the second pipe_flexibility_screen, as a "
              "bound source: one symmetric expansion loop (legs 6 m and 6 m) on the "
              "revision R pipe is checked against hand calculation H19. Rebinds the reviewed "
              "source revision to main commit 428b2eb2, since branch commit 0fa774aa of "
              "revision W was dropped by the squash merge. No earlier reported value changes."},
             {"revision": "Y", "date": "2026-12-27", "change":
              "Adds floater_screen.py (#7720) as a bound source. Its line_pressure_drop "
              "runs one synthetic seawater line (200 m3/h, 0.2 m bore, 50 m, K = 3.5, "
              "4 m rise), checked against hand calculation H20: Colebrook-White by bisection "
              "and Swamee-Jain in closed form. ballast_time, ballast_list_trim, "
              "ring_main_network, ring_main_mesh and fire_water_demand stay outside the "
              "report. Rebinds the reviewed source revision to main commit 5ade34a4. "
              "No earlier reported value changes."},
             {"revision": "Z", "date": "2026-12-27", "change":
              "Adds ballast_time of floater_screen.py: 1200 m3 with two pumps at "
              "200 m3/h, with the suction check on the revision Y line, and the same "
              "volume in a 4 h target time, checked against hand calculation H21. "
              "ballast_list_trim, ring_main_network, ring_main_mesh and fire_water_demand "
              "stay outside the report. floater_screen.py is unchanged since 5ade34a4. "
              "No earlier reported value changes."},
             {"revision": "AA", "date": "2026-12-27", "change":
              "Adds fire_water_demand of floater_screen.py: two synthetic deluge zones and "
              "two hydrants on a symmetric two-path ring main, with the pump discharge "
              "pressure and head for a 700 kPa remote requirement, checked against hand "
              "calculation H22. The pump redundancy check, ballast_list_trim, "
              "ring_main_network and ring_main_mesh stay outside the report. "
              "floater_screen.py is unchanged since 5ade34a4. "
              "No earlier reported value changes."},
             {"revision": "AB", "date": "2026-12-27", "change":
              "H19 now requires formal analysis because the displacement factor is assumed. "
              "The screen caps displacement allowables, checks inverse pressure limits, "
              "preserves contraction and withholds the exemption for a straight run."},
             {"revision": "AC", "date": "2026-12-28", "change":
              "Rebinds floater_screen.py after #7720 adds service_line_pressure_drop, "
              "fitting K and service velocity checks. The ballast suction line and both "
              "fire-water paths now report K, its basis, velocity checks and warnings. "
              "Each velocity check returns 'not established' because neither duty supplies a limit. "
              "No earlier reported value changes."},
             {"revision": "AD", "date": "2026-12-28", "change":
              "H18 uses the 24 m straight distance for resultant movement. The criterion "
              "falls from 218.790 to 175.032 mm²/m². The 3 m leg still fails under the "
              "full 30 m run growth. The screen rejects legs that consume the developed "
              "length or leave too little pipe to reach the specified anchor separation. "
              "B31.3-2024 clause references and applicability are assumed. "
              "No floater_screen.py reported value changes."},
             {"revision": "AE", "date": "2026-12-31", "change":
              "H18 gives 3 E D δ in N rather than N/m, groups the required-leg "
              "quotient as √[4.725864 × 10⁹ / (205 × 10⁶)] and labels the growth row "
              "with its temperature rise ΔT = 130 °C. No reported value changes."},
             {"revision": "AF", "date": "2027-01-01", "change":
              "Records the floater input checks for pump supply categories, node "
              "elevations and malformed ring or pump inputs. The manifest lists "
              "the changes to floater_screen.py and the report test since the "
              "reviewed revision. The worked results are unchanged."},
             {"revision": "AG", "date": "2027-01-01", "change":
              "Corrects the H18 method to use fixed-anchor movement for the assumed "
              "criterion and developed growth for leg loads. At three decimal places "
              "the ordered wall must be at least 3.101 mm and the leg at least 4.802 m. "
              "The screen note now rounds the leg up. The 3 m leg still fails. "
              "Clarifies the first failing powers in F15 and F16."}],
    readme_intro=("inventories the hydraulics and pump-suction API of\n"
                  "`src/digitalmodel/process_piping`, works one synthetic example against\n"
                  "independent hand calculations and records fix F1. Revision B adds the\n"
                  "pressure wall thickness and hydrostatic test target; revision C adds\n"
                  "line sizing and fix F2; revision D adds the reverse-osmosis stage\n"
                  "screen and fixes F3 and F4; revision E adds the four-code B31\n"
                  "wall comparison and fixes F5 and F6; revision F adds flange\n"
                  "rating and bolting and fixes F7 to F9; revision G checks the\n"
                  "network solver against EPANET on the Net1 loops; revision H\n"
                  "completes the F1 guard; the following revision fixes F10 in the\n"
                  "network system curve; revision J fixes F11 in the pump-suction\n"
                  "and TDH overflow checks; revision L fixes F12 in the bolt-up\n"
                  "overflow checks; revision N fixes F13 in the line-sizing\n"
                  "overflow checks; revision P fixes F14 in the pressure-design\n"
                  "overflow checks; revision R adds the pipe flexibility\n"
                  "screen and records findings F15 to F17; revision S fixes\n"
                  "them in the leg-length checks; revision U clears a\n"
                  "network-solver contradiction in `NOT_EVALUATED`; revision V\n"
                  "re-exports the flexibility screen from the package. Revision W checks\n"
                  "NumPy scalar arithmetic and numerical limits. Revision X adds\n"
                  "`flexibility_screen.py` with a symmetric loop (H19). Revision Y adds\n"
                  "`line_pressure_drop` of `floater_screen.py` (H20). Revision Z adds\n"
                  "`ballast_time` (H21). Revision AA adds `fire_water_demand` (H22).\n"
                  "Revision AB withholds the H19 exemption without an edition-confirmed\n"
                  "factor. Revision AD uses fixed-anchor movement in H18 and rejects\n"
                  "anchor distances shorter than the longest leg minus the remaining pipe.\n"
                  "Revision AE corrects the H18 force units and leg-length grouping.\n"
                  "Revision AF records the floater input checks and the report test changes.\n"
                  "Revision AG corrects the H18 method, rounds minimum sizes up and\n"
                  "distinguishes the square and cube failures in the leg checks.\n"
                  "Rebuilding requires Git history for the reviewed revision. The manifest\n"
                  "compares `reviewed_sources` at that revision with `sources` in this build\n"
                  "and lists the differing files in `changed_since_review`.\n"
                  "All inputs are synthetic. Code values and physical validation are\n"
                  "`NOT_EVALUATED`."),
)
INPUTS = {
    "laminar_friction": {"reynolds": 1000.0, "relative_roughness": 0.0},
    "minor_loss": {"velocity_m_s": 2.0, "k": 0.5},
    "fixed_f_pipe": {"length_m": 100.0, "diameter_m": 0.1, "friction_factor": 0.02,
                     "minor_loss_k": 2.0, "flow_m3_s": 0.01},
    "npsh": {"surface_pressure_pa_abs": 101325.0, "vapour_pressure_pa_abs": 2339.0,
             "density_kg_m3": 998.0, "surface_height_m": 2.0, "suction_loss_m": 0.5,
             "npshr_m": 3.0, "required_ratio": 1.1},
    "tdh": {"source_pressure_pa": 0.0, "destination_pressure_pa": 500000.0,
            "density_kg_m3": 1000.0, "source_elevation_m": 0.0,
            "destination_elevation_m": 20.0, "suction_loss_m": 1.0, "discharge_loss_m": 3.0},
    "f1_probe": {"length_m": 100.0, "diameter_m": 0.1, "hazen_williams_c": 130.0,
                 "flow_m3_s": 1e-170},
    # Revision B, pressure.py. S, E, W, Y, c and mill tolerance are synthetic
    # inputs, not values read from B31.3 tables.
    "pressure_design": {"pressure_pa": 5e6, "outside_diameter_m": 0.1683,
                        "allowable_stress_pa": 138e6, "quality_factor": 1.0,
                        "weld_strength_factor": 1.0, "y": 0.4,
                        "corrosion_allowance_m": 1.5e-3, "mechanical_allowance_m": 0.0,
                        "mill_tolerance_fraction": 0.125},
    "special_pressure_pa": 55.2e6,
    "hydrotest": {"design_pressure_pa": 5e6, "design_allowable_pa": 115e6,
                  "test_allowable_pa": 138e6, "design_temperature_k": 450.0,
                  "test_temperature_k": 293.15, "outside_diameter_m": 0.1683,
                  "test_yield_pa": 241e6, "other_longitudinal_stress_pa": 0.0,
                  "component_test_limit_pa": 10e6},
    "hydrotest_walls_m": {"thick_wall": 5e-3, "thin_wall": 2e-3},
    # Revision C, line_sizing.py. Fluid properties, roughness and C are synthetic.
    "water_line": {"phase": "liquid", "flow_m3_s": 0.02, "density_kg_m3": 998.0,
                   "viscosity_pa_s": 1.0e-3, "length_m": 100.0, "roughness_m": 4.5e-5,
                   "fittings_k": 2.0, "elevation_change_m": 5.0},
    "water_candidate_nps": [3.0, 3.5, 4.0, 6.0],
    "two_phase_line": {"phase": "two_phase", "flow_m3_s": 0.05, "density_kg_m3": 100.0,
                       "viscosity_pa_s": None, "length_m": 100.0, "roughness_m": 4.5e-5,
                       "erosional_c_us": 100.0,
                       "erosional_c_basis": "synthetic report input C = 100"},
    "two_phase_limit_m_s": 20.0,
    "gas_line": {"phase": "gas", "density_kg_m3": 50.0, "viscosity_pa_s": 1.2e-5,
                 "length_m": 1000.0, "roughness_m": 4.5e-5, "inlet_pressure_pa_abs": 5e6},
    "gas_flows_m3_s": {"gas_low_drop": 0.05, "gas_isothermal": 0.1},
    "gas_limit_m_s": 60.0,
    # Revision D, reverse_osmosis.py. Flows, concentration, salt passage, pressures and
    # area are synthetic; i = 2 is the ideal full dissociation of a 1:1 salt such as NaCl.
    "ro_stage": {"feed_flow_m3_h": 100.0, "permeate_flow_m3_h": 40.0,
                 "feed_concentration_mol_m3": 600.0, "salt_passage": 0.005,
                 "van_t_hoff_factor": 2.0, "temperature_c": 25.0, "feed_pressure_bar": 60.0,
                 "feed_channel_drop_bar": 1.0, "permeate_pressure_bar": 0.5,
                 "membrane_area_m2": 2000.0},
    # Revision E, b31_wall_thickness.py. Every stress and factor is a synthetic input,
    # not a value read from a code table or a location-class table.
    "b31_wall": {"pressure_pa": 10e6, "outside_diameter_m": 0.27305, "corrosion_allowance_m": 3e-3,
                 "mill_tolerance_fraction": 0.125, "smys_pa": 358e6, "smts_pa": 455e6},
    "b31_1": {"allowable_stress_pa": 130e6, "joint_efficiency": 1.0, "weld_strength_factor": 1.0,
              "y": 0.4},
    "b31_3": {"allowable_stress_pa": 130e6, "quality_factor": 1.0, "weld_strength_factor": 1.0,
              "y": 0.4},
    "b31_4": {"design_factor": 0.72, "joint_factor": 1.0},
    "b31_8": {"design_factor": 0.60, "joint_factor": 1.0, "temperature_derating_factor": 1.0},
    # Revision F, flange_rating.py. A synthetic two-class table, not ASME B16.5 values:
    # the module ships no ratings, and none are read from the standard here.
    "flange_table": {"edition": "synthetic report table (not ASME B16.5 values)",
                     "lowest_row": "-20 to 100 F", "group": "S1",
                     "source": "synthetic table, process_piping report revision F",
                     "classes": {150: {"temperatures_f": [100.0, 200.0, 300.0, 400.0],
                                       "pressures_psig": [300.0, 260.0, 220.0, 180.0]},
                                 300: {"temperatures_f": [100.0, 200.0, 300.0, 400.0],
                                       "pressures_psig": [710.0, 640.0, 600.0, 560.0]}}},
    "flange_design": {"design_pressure_psig": 250.0, "design_temperature_f": 250.0},
    # Revision F, bolting.py. Every value is synthetic, not a gasket maker's m, y or
    # stress limit, a bolt strength or a PCC-1 target.
    "bolt_up": {"facing": "rf_spiral_wound", "bolt_count": 8, "bolt_area_m2": 1.0e-4,
                "bolt_diameter_m": 0.016, "target_bolt_stress_pa": 300e6,
                "maximum_bolt_stress_pa": 400e6, "minimum_bolt_stress_pa": 200e6,
                "nut_factor": 0.2, "gasket_contact_area_m2": 4.0e-3,
                "gasket_seating_min_pa": 40e6, "gasket_operating_min_pa": 20e6,
                "gasket_max_pa": 100e6, "retained_load_fraction": 0.8,
                "flange_load_limit_n": 300e3, "pressure_pa": 2e6,
                "gasket_inside_diameter_m": 0.1, "effective_gasket_width_m": 0.008,
                "gasket_reaction_diameter_m": 0.12, "gasket_m": 3.0, "gasket_y_pa": 20e6},
    "bolt_up_low_retained_fraction": 0.1,
    # Revision G, hydraulics.solve_network. EPANET Example Network 1 (Net1.inp), pipes
    # (id, node 1, node 2, length ft, diameter in, C) and junction base demands (gpm) as
    # published; pump 9, tank 2 and pipe 110 removed, node 10 a 1000 ft fixed-head node.
    "net1": {"pipes": [["10", "10", "11", 10530, 18], ["11", "11", "12", 5280, 14],
                       ["12", "12", "13", 5280, 10], ["21", "21", "22", 5280, 10],
                       ["22", "22", "23", 5280, 12], ["31", "31", "32", 5280, 6],
                       ["111", "11", "21", 5280, 10], ["112", "12", "22", 5280, 12],
                       ["113", "13", "23", 5280, 8], ["121", "21", "31", 5280, 8],
                       ["122", "22", "32", 5280, 6]],
             "hazen_williams_c": 100.0,
             "demands_gpm": {"11": 150, "12": 150, "13": 100, "21": 150, "22": 200,
                             "23": 150, "31": 100, "32": 100},
             "source_node": "10", "source_head_ft": 1000.0},
    # Revision R, pipe_flexibility.py. Allowables, modulus, expansion coefficient, E, W, Y,
    # f and K1 are synthetic inputs, not values read from B31.3 tables.
    "flexibility": {"outside_diameter_mm": 168.3, "wall_thickness_mm": 7.11,
                    "design_pressure_barg": 20.0, "design_temp_c": 150.0,
                    "install_temp_c": 20.0, "leg_lengths_m": [6.0, 3.0],
                    "anchor_spacing_m": 30.0, "corrosion_allowance_mm": 1.5,
                    "mill_tolerance_fraction": 0.125, "allowable_stress_mpa": 138.0,
                    "cold_allowable_stress_mpa": 138.0, "hot_allowable_stress_mpa": 130.0,
                    "elastic_modulus_gpa": 200.0,
                    "thermal_expansion_coefficient_per_c": 1.2e-5, "quality_factor": 1.0,
                    "weld_strength_factor": 1.0, "y": 0.4, "stress_range_factor": 1.0,
                    "simplified_criterion_constant": 213.2, "straight_line_distance_m": 24.0},
    # Revision X, flexibility_screen.py (#8064): the revision R pipe with a symmetric loop.
    # Allowables, modulus, expansion coefficient, E, W and Y are synthetic inputs.
    "flexibility_screen": {"outside_diameter_mm": 168.3, "wall_thickness_mm": 7.11,
                           "material": {"allowable_stress_hot_mpa": 130.0,
                                        "allowable_stress_cold_mpa": 138.0,
                                        "elastic_modulus_mpa": 200000.0,
                                        "expansion_coefficient_per_c": 1.2e-5,
                                        "quality_factor": 1.0, "weld_strength_factor": 1.0,
                                        "y": 0.4},
                           "design_pressure_barg": 20.0, "design_temp_c": 150.0,
                           "install_temp_c": 20.0, "leg_lengths_m": [6.0, 6.0],
                           "anchor_spacing_m": 30.0, "corrosion_allowance_mm": 1.5,
                           "mill_tolerance_fraction": 0.125},
    # Revision Y, floater_screen.py (#7720): one seawater line. Flow, bore, roughness,
    # density, viscosity, K, rise and the velocity limit are synthetic inputs.
    "floater_line": {"flow_m3_h": 200.0, "inner_diameter_m": 0.2, "length_m": 50.0,
                     "roughness_m": 4.6e-5, "density_kg_m3": 1025.0,
                     "kinematic_viscosity_m2_s": 1.19e-6, "minor_loss_k": 3.5,
                     "elevation_change_m": 4.0, "velocity_limit_m_s": 3.0},
    # Revision Z, floater_screen.py: ballast duty by pump flow and by target time. Volume,
    # pump count and flow, pressures, height and NPSHr are synthetic inputs; the suction
    # line is the revision Y line without its rise.
    "ballast_rate": {"volume_m3": 1200.0, "number_of_pumps": 2, "pump_flow_m3_h": 200.0,
                     "density_kg_m3": 1025.0, "surface_pressure_pa_abs": 101325.0,
                     "vapour_pressure_pa_abs": 2000.0, "surface_height_m": 1.5,
                     "suction_line": {"inner_diameter_m": 0.2, "length_m": 50.0,
                                      "roughness_m": 4.6e-5,
                                      "kinematic_viscosity_m2_s": 1.19e-6,
                                      "minor_loss_k": 3.5},
                     "npshr_m": 3.0},
    "ballast_target": {"volume_m3": 1200.0, "number_of_pumps": 2, "target_time_h": 4.0},
    # Revision AA, floater_screen.py: one design fire area. Areas, application rates,
    # hydrant count and flow, the ring and the remote pressure are synthetic; the basis
    # records say so and cite no standard clause.
    "fire_water": {
        "deluge_zones": [
            {"name": "zone A", "area_m2": 500.0, "application_rate_lpm_m2": 10.0},
            {"name": "zone B", "area_m2": 200.0, "application_rate_lpm_m2": 12.5}],
        "rate_basis": {"standard": "SYNTHETIC", "edition": "none", "clause": "none",
                       "note": "report input, not a code rate"},
        "hydrant_count": 2, "hydrant_flow_m3_h": 50.0,
        "hydrant_basis": {"standard": "SYNTHETIC", "edition": "none", "clause": "none",
                          "note": "report input, not a code allowance"},
        "ring_main": {"inner_diameter_m": 0.3, "roughness_m": 4.6e-5, "density_kg_m3": 1025.0,
                      "kinematic_viscosity_m2_s": 1.19e-6, "path_a_length_m": 150.0,
                      "path_b_length_m": 150.0, "minor_loss_k_a": 2.0, "minor_loss_k_b": 2.0,
                      "elevation_change_m": 20.0},
        "remote_pressure_required_kpa": 700.0},
}
NET1_REFERENCE = (Path(__file__).resolve().parents[2] / "tests" / "process_piping" / "data"
                  / "epanet_net1_reference.json")


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.process_piping.hydraulics import (
        Pipe, friction_factor, minor_loss_head, pipe_head_loss,
    )
    from digitalmodel.process_piping.npsh import check_suction, total_dynamic_head

    p = INPUTS["fixed_f_pipe"]
    pipe = Pipe("A", "B", p["length_m"], p["diameter_m"], minor_loss_k=p["minor_loss_k"],
                friction_factor=p["friction_factor"])
    flow = pipe_head_loss(pipe, p["flow_m3_s"])
    n = dict(INPUTS["npsh"])
    suction = check_suction(**n, required_ratio_basis="synthetic report input")
    tdh = total_dynamic_head(**INPUTS["tdh"])
    f11 = {
        "npsha_huge_height": _refusal(lambda: check_suction(
            **{**n, "surface_height_m": 10**400}, required_ratio_basis="synthetic report input")),
        "tdh_huge_velocity": _refusal(lambda: total_dynamic_head(
            **INPUTS["tdh"], destination_velocity_m_s=1e200)),
    }
    probe = INPUTS["f1_probe"]
    hw = Pipe("A", "B", probe["length_m"], probe["diameter_m"],
              hazen_williams_c=probe["hazen_williams_c"])
    tiny = pipe_head_loss(hw, probe["flow_m3_s"])
    return kit.canonical({
        **calculate_pressure(),
        **calculate_line_sizing(),
        **calculate_reverse_osmosis(),
        **calculate_b31_wall(),
        **calculate_flange_bolting(),
        **calculate_network(),
        **calculate_flexibility(),
        **calculate_flexibility_screen(),
        **calculate_floater_line(),
        **calculate_ballast_time(),
        **calculate_fire_water(),
        "inputs": INPUTS,
        "laminar_friction_factor": friction_factor(**INPUTS["laminar_friction"]),
        "minor_loss_head_m": minor_loss_head(**INPUTS["minor_loss"]),
        "fixed_f_pipe": {"velocity_m_s": flow.velocity_m_s, "friction_head_m": flow.friction_head_m,
                         "minor_head_m": flow.minor_head_m, "head_loss_m": flow.head_loss_m,
                         "slope_s_m2": flow.slope_s_m2},
        "npsh": {"npsha_m": suction.npsha_m, "margin_m": suction.margin_m,
                 "margin_ratio": suction.margin_ratio, "acceptable": suction.acceptable},
        "tdh": {"pressure_head_m": tdh.pressure_head_m, "static_head_m": tdh.static_head_m,
                "loss_head_m": tdh.loss_head_m, "tdh_m": tdh.tdh_m},
        "f11_refusals": f11,
        "f1_probe": {"equivalent_factor_is_nan": math.isnan(tiny.friction_factor),
                     "slope_finite": math.isfinite(tiny.slope_s_m2)},
    })


def calculate_pressure():
    """Revision B: wall thickness, the special-consideration refusal and two test walls."""
    from digitalmodel.process_piping.pressure import (
        PressureDesign, hydrotest_pressure, pressure_thickness,
    )

    design = INPUTS["pressure_design"]
    t = pressure_thickness(PressureDesign(**design))
    try:
        pressure_thickness(PressureDesign(**{**design, "pressure_pa": INPUTS["special_pressure_pa"]}))
        refused = False
    except ValueError as error:
        refused = "304.1.2(b)" in str(error)
    tests = {}
    for name, wall in INPUTS["hydrotest_walls_m"].items():
        h = hydrotest_pressure(**INPUTS["hydrotest"], minimum_test_wall_m=wall)
        tests[name] = {"required_pressure_pa": h.required_pressure_pa,
                       "yield_pressure_limit_pa": h.yield_pressure_limit_pa,
                       "target_pressure_pa": h.target_pressure_pa,
                       "reduced_for_yield": h.reduced_for_yield,
                       "component_limit_satisfied": h.component_limit_satisfied}
    hydro = {**INPUTS["hydrotest"], "minimum_test_wall_m": INPUTS["hydrotest_walls_m"]["thick_wall"]}
    f14 = {
        "huge_pipe": _refusal(lambda: hydrotest_pressure(
            **{**hydro, "outside_diameter_m": 1e200, "minimum_test_wall_m": 1e199})),
        "tiny_pipe": _refusal(lambda: hydrotest_pressure(
            **{**hydro, "outside_diameter_m": 1e-300, "minimum_test_wall_m": 1e-301})),
        "tiny_design_allowable": _refusal(lambda: hydrotest_pressure(
            **{**hydro, "design_allowable_pa": 1e-320})),
        "underflowing_se": _refusal(lambda: pressure_thickness(PressureDesign(
            **{**design, "pressure_pa": 1e-320, "allowable_stress_pa": 5e-324,
               "quality_factor": 0.5}))),
    }
    return {"pressure": {
        "thickness": {"pressure_thickness_m": t.pressure_thickness_m,
                      "minimum_finished_thickness_m": t.minimum_finished_thickness_m,
                      "minimum_nominal_thickness_m": t.minimum_nominal_thickness_m},
        "special_consideration_refused": refused,
        "hydrotest": tests,
        "f14_refusals": f14}}


def calculate_line_sizing():
    """Revision C: water line, NPS selection, two-phase screen, two gas branches, F2."""
    from digitalmodel.process_piping.line_sizing import (
        Flow, evaluate_line, service_velocity_limit, size_line,
    )

    limit = service_velocity_limit("general_water").value
    water = Flow(**INPUTS["water_line"])
    w = evaluate_line(water, nps=4.0, schedule="40", velocity_limit_m_s=limit)
    chosen = size_line(water, velocity_limit_m_s=limit,
                       candidate_nps=tuple(INPUTS["water_candidate_nps"]))
    rejected = {name: evaluate_line(water, nps=nps, schedule="40",
                                    velocity_limit_m_s=limit).velocity_m_s
                for name, nps in (("nps3", 3.0), ("nps3_5", 3.5))}
    tp = evaluate_line(Flow(**INPUTS["two_phase_line"]), nps=4.0, schedule="40",
                       velocity_limit_m_s=INPUTS["two_phase_limit_m_s"])
    gas = {}
    for name, q in INPUTS["gas_flows_m3_s"].items():
        g = evaluate_line(Flow(**INPUTS["gas_line"], flow_m3_s=q), nps=4.0, schedule="40",
                          velocity_limit_m_s=INPUTS["gas_limit_m_s"])
        gas[name] = {"method": g.method, "velocity_m_s": g.velocity_m_s,
                     "pressure_drop_pa": g.pressure_drop_pa,
                     "outlet_pressure_pa_abs": g.outlet_pressure_pa_abs,
                     "friction_factor": g.friction_factor, "reynolds": g.reynolds}
    try:
        size_line(water, velocity_limit_m_s=limit, schedules="40")
        refused = False
    except ValueError as error:
        refused = "schedules must be a tuple" in str(error)
    f13 = {
        "long_line": _refusal(lambda: evaluate_line(
            Flow(**{**INPUTS["water_line"], "length_m": 1e308}), nps=4.0, schedule="40",
            velocity_limit_m_s=limit)),
        "tiny_flow": _refusal(lambda: evaluate_line(
            Flow(**{**INPUTS["water_line"], "flow_m3_s": 1e-308}), nps=4.0, schedule="40",
            velocity_limit_m_s=limit)),
    }
    return {"line_sizing": {
        "general_water_limit_m_s": limit,
        "water_nps4": {"inner_diameter_m": w.inner_diameter_m, "velocity_m_s": w.velocity_m_s,
                       "reynolds": w.reynolds, "friction_factor": w.friction_factor,
                       "pressure_drop_pa": w.pressure_drop_pa,
                       "within_velocity_limit": w.within_velocity_limit},
        "rejected_velocity_m_s": rejected,
        "selected_nps": chosen.nps,
        "two_phase_nps4": {"velocity_m_s": tp.velocity_m_s,
                           "erosional_velocity_m_s": tp.erosional_velocity_m_s,
                           "within_velocity_limit": tp.within_velocity_limit},
        **gas,
        "bare_string_schedule_refused": refused,
        "f13_refusals": f13}}


def _escape(text):
    """Escape a refusal message for an element body."""
    return text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def _refusal(call):
    try:
        call()
    except ValueError as error:
        return f"ValueError: {error}"
    return "accepted"


def calculate_reverse_osmosis():
    """Revision D: one synthetic stage, and the F3 and F4 refusals."""
    from dataclasses import asdict

    from digitalmodel.process_piping.reverse_osmosis import ro_stage

    base = INPUTS["ro_stage"]
    return {"reverse_osmosis": {
        "stage": asdict(ro_stage(**base)),
        "f3_huge_integer": _refusal(lambda: ro_stage(**{**base, "feed_flow_m3_h": 10**400})),
        "f4_osmotic_overflow": _refusal(lambda: ro_stage(
            **{**base, "feed_concentration_mol_m3": 1e306})),
        "f4_flux_overflow": _refusal(lambda: ro_stage(**{**base, "membrane_area_m2": 1e-320})),
    }}


def calculate_b31_wall():
    """Revision E: one pipe under four codes, and the F5 and F6 refusals."""
    from digitalmodel.process_piping import b31_wall_thickness as b31

    i = INPUTS

    def case(**extra):
        return b31.B31WallCase(**{**i["b31_wall"], **extra})

    blocks = {"b31_1": b31.PowerPiping(**i["b31_1"]), "b31_3": b31.ProcessPiping(**i["b31_3"]),
              "b31_4": b31.LiquidPipeline(**i["b31_4"]), "b31_8": b31.GasPipeline(**i["b31_8"])}
    r = b31.compare_b31_wall_thickness(case(**blocks))
    return {"b31_wall": {
        "results": [{"code": x.code, "pressure_design_thickness_m": x.pressure_design_thickness_m,
                     "minimum_thickness_m": x.minimum_thickness_m,
                     "nominal_thickness_m": x.nominal_thickness_m,
                     "mill_tolerance_applied": x.mill_tolerance_applied,
                     "stress_basis_pa": x.stress_basis_pa} for x in r.results],
        "governing_code": r.governing_code,
        "governing_nominal_thickness_m": r.governing_nominal_thickness_m,
        "thinnest_nominal_thickness_m": r.thinnest_nominal_thickness_m,
        "f5_huge_integer": _refusal(lambda: b31.compare_b31_wall_thickness(
            case(smys_pa=10**400, b31_8=blocks["b31_8"]))),
        "f6_wrong_block": _refusal(lambda: b31.compare_b31_wall_thickness(case(b31_4=(0.72, 1.0)))),
    }}


def calculate_flange_bolting():
    """Revision F: the synthetic rating table, its refusals, and one bolted joint."""
    from dataclasses import asdict

    from digitalmodel.process_piping import bolting as bo
    from digitalmodel.process_piping import flange_rating as fr

    i = INPUTS
    table = fr.rating_table_from_mapping(i["flange_table"])
    selection = fr.select_class(table, **i["flange_design"])
    row = i["flange_table"]["classes"][150]

    def shell(pressure_class):
        r = fr.shell_test_pressure(table, pressure_class)
        return {"rating_100f_psig": r.rating_100f_psig, "unrounded_psig": r.unrounded_psig,
                "shell_test_psig": r.shell_test_psig, "shell_test_pa": r.shell_test_pa}

    def joint(fraction):
        r = bo.check_bolt_up(bo.BoltUp(**{**i["bolt_up"], "retained_load_fraction": fraction}))
        return {k: v for k, v in asdict(r).items() if k != "citations"}

    return {"flange": {
        "rated_150_250f_psig": fr.rated_pressure(table, 150, 250.0).rated_pressure_psig,
        "selection": {"lowest_passing_class": selection.lowest_passing_class,
                      "checks": [asdict(c) for c in selection.checks]},
        "shell_150": shell(150), "shell_300": shell(300),
        "refusals": {
            "above_top": _refusal(lambda: fr.rated_pressure(table, 150, 450.0)),
            "below_minus_20": _refusal(lambda: fr.rated_pressure(table, 150, -30.0)),
            "missing_class": _refusal(lambda: fr.rated_pressure(table, 600, 250.0)),
            "f7_fractional_class": _refusal(lambda: fr.rating_table_from_mapping(
                {**i["flange_table"], "classes": {150.5: row}})),
            "f8_huge_integer": _refusal(lambda: fr.rated_pressure(table, 150, 10**400)),
            "f9_row_not_mapping": _refusal(lambda: fr.rating_table_from_mapping(
                {**i["flange_table"], "classes": {150: [300.0]}})),
        }},
        "bolting": {
            "retained_0_8": joint(i["bolt_up"]["retained_load_fraction"]),
            "retained_0_1": joint(i["bolt_up_low_retained_fraction"]),
            "passes_8_bolts": [{"target_fraction": p.target_fraction, "bolt_order": list(p.bolt_order),
                                "repeat_until_stable": p.repeat_until_stable}
                               for p in bo.tightening_passes(8)],
            "bolt_count_6": _refusal(lambda: bo.tightening_passes(6)),
            "f12_huge_bolt_count": _refusal(lambda: bo.check_bolt_up(
                bo.BoltUp(**{**i["bolt_up"], "bolt_count": 10**400}))),
            "f12_subnormal_gasket_area": _refusal(lambda: bo.check_bolt_up(
                bo.BoltUp(**{**i["bolt_up"], "gasket_contact_area_m2": 5e-324}))),
        }}


def calculate_network():
    """Revision G: solve_network on the Net1 loops against the EPANET 2.2 reference."""
    import json

    from digitalmodel.process_piping.hydraulics import Pipe, solve_network

    ft, inch, gpm = 0.3048, 0.0254, 0.003785411784 / 60.0
    n = INPUTS["net1"]
    pipes = [Pipe(a, b, length * ft, diameter * inch, hazen_williams_c=n["hazen_williams_c"],
                  name=name) for name, a, b, length, diameter in n["pipes"]]
    demands = {node: q * gpm for node, q in n["demands_gpm"].items()}
    demands[n["source_node"]] = -math.fsum(demands.values())
    r = solve_network(pipes, demands, reference_node=n["source_node"],
                      reference_head_m=n["source_head_ft"] * ft)
    ref = json.loads(NET1_REFERENCE.read_text(encoding="utf-8"))
    flows = {p.name: q for p, q in zip(r.pipes, r.flows_m3_s)}
    flow_rel = {k: abs(flows[k] / ref["flows_m3_s"][k] - 1.0) for k in flows}
    head_abs = {k: abs(r.node_heads_m[k] - ref["heads_m"][k]) for k in n["demands_gpm"]}
    from digitalmodel.process_piping.hydraulics import network_system_curve

    f10 = _refusal(lambda: network_system_curve(pipes, n["source_node"], "99"))
    return {"network": {
        "f10_unknown_sink": f10,
        "loops": len(r.loops), "iterations": r.iterations,
        "max_loop_residual_m": r.max_loop_residual_m,
        "inflow_m3_s": -demands[n["source_node"]],
        "flows_m3_s": flows, "heads_m": dict(r.node_heads_m),
        "reference": ref,
        "max_flow_rel_diff": max(flow_rel.values()),
        "max_flow_rel_diff_pipe": max(flow_rel, key=flow_rel.get),
        "max_head_abs_diff_m": max(head_abs.values()),
        "max_head_abs_diff_node": max(head_abs, key=head_abs.get),
        "lowest_head_node": min(head_abs, key=lambda k: r.node_heads_m[k]),
    }}


def _observed(call):
    """What a call does today: 'accepted' or the exception type and message."""
    try:
        call()
    except Exception as error:  # noqa: BLE001 - the report records any exception type
        return f"{type(error).__name__}: {error}"
    return "accepted"


def calculate_flexibility():
    """Run the fixed synthetic H18 case and F15 to F17 probes. No arguments."""
    from digitalmodel.process_piping.pipe_flexibility import pipe_flexibility_screen

    f = INPUTS["flexibility"]
    screen = pipe_flexibility_screen(**f)
    screen = {k: v for k, v in screen.items() if k != "citations"}
    return {"flexibility": {
        "screen": screen,
        "findings": {
            "f15_subnormal_leg": _observed(lambda: pipe_flexibility_screen(
                **{**f, "leg_lengths_m": [1e-200]})),
            "f16_huge_leg": _observed(lambda: pipe_flexibility_screen(
                **{**f, "leg_lengths_m": [1e300]})),
            "f16_cube_overflow": _observed(lambda: pipe_flexibility_screen(
                **{**f, "leg_lengths_m": [1e110]})),
            "f17_string_legs": _observed(lambda: pipe_flexibility_screen(
                **{**f, "leg_lengths_m": "6"})),
            "f17_bool_leg": _observed(lambda: pipe_flexibility_screen(
                **{**f, "leg_lengths_m": [True]})),
        }}}


def calculate_flexibility_screen():
    """Revision X: one symmetric loop through flexibility_screen.pipe_flexibility_screen."""
    from digitalmodel.process_piping.flexibility_screen import pipe_flexibility_screen

    screen = pipe_flexibility_screen(**INPUTS["flexibility_screen"])
    return {"flexibility_screen": {"screen": screen}}


def calculate_fire_water():
    """Revision AA: one design fire area through floater_screen.fire_water_demand."""
    from digitalmodel.process_piping.floater_screen import fire_water_demand

    return {"fire_water": fire_water_demand(**INPUTS["fire_water"])}


def calculate_ballast_time():
    """Revision Z: ballast duty by pump flow and by target time through floater_screen.ballast_time."""
    from digitalmodel.process_piping.floater_screen import ballast_time

    return {"ballast_rate": ballast_time(**INPUTS["ballast_rate"]),
            "ballast_target": ballast_time(**INPUTS["ballast_target"])}


def calculate_floater_line():
    """Revision Y: one seawater line through floater_screen.line_pressure_drop."""
    from digitalmodel.process_piping.floater_screen import line_pressure_drop

    return {"floater_line": line_pressure_drop(**INPUTS["floater_line"])}


def sections(data):
    """Render the complete canonical result mapping returned by calculate.

    H18 requires the printed synthetic inputs, including K1 and the ordered
    vector of 6 m and 3 m legs. Its reported dimensions, pressures, growth,
    stresses, forces and utilisations are finite positive real scalars. Both
    legs take the same growth and share one required length.
    """
    from digitalmodel.common import validate

    pf, npsh, tdh = data["fixed_f_pipe"], data["npsh"], data["tdh"]
    pr = data["pressure"]
    th, thick, thin = pr["thickness"], pr["hydrotest"]["thick_wall"], pr["hydrotest"]["thin_wall"]
    ro = data["reverse_osmosis"]
    st = ro["stage"]
    bw = data["b31_wall"]
    bwr = {x["code"]: x for x in bw["results"]}
    fl, bo = data["flange"], data["bolting"]
    fs, b8, b1 = fl["selection"]["checks"], bo["retained_0_8"], bo["retained_0_1"]
    nw = data["network"]
    ls = data["line_sizing"]
    # The worked substitutions below apply only to the printed H18 inputs.
    inputs = data["inputs"]["flexibility"]
    for key, expected in INPUTS["flexibility"].items():
        if key == "leg_lengths_m":
            value = validate.finite_values(key, inputs[key]).tolist()
        else:
            value = validate.positive(key, inputs[key])
        if value != expected:
            raise ValueError(f"H18 requires {key} = {expected}")
    screen = data["flexibility"]["screen"]
    fx = {key: validate.positive(key, screen[key]) for key in (
        "pressure_design_thickness_mm", "minimum_nominal_thickness_mm", "mawp_barg",
        "free_thermal_growth_mm", "allowable_stress_range_mpa", "simplified_criterion_value",
    )}
    fx6, fx3 = (
        {key: validate.positive(key, leg[key]) for key in (
            "leg_length_m", "required_leg_length_m", "bending_stress_range_mpa",
            "utilisation", "anchor_force_kn",
        )}
        for leg in screen["legs"]
    )
    if (fx6["leg_length_m"], fx3["leg_length_m"]) != (6, 3):
        raise ValueError("H18 requires the 6 m leg followed by the 3 m leg")
    wall_limit = fx["minimum_nominal_thickness_mm"]
    leg_limit = fx6["required_leg_length_m"]
    if leg_limit != fx3["required_leg_length_m"]:
        raise ValueError("H18 legs must share one required_leg_length_m")
    # Round up from the calculated limits, never from their displayed approximations.
    wall_min = math.ceil(wall_limit * 1000) / 1000
    leg_min = math.ceil(leg_limit * 1000) / 1000
    # P/(SE) as pressure_thickness tests it, with P in MPa (1 bar = 0.1 MPa).
    pse = (inputs["design_pressure_barg"] / 10) / (
        inputs["allowable_stress_mpa"] * inputs["quality_factor"])
    ofx = data["flexibility"]["findings"]
    fq = data["flexibility_screen"]["screen"]
    fw = data["floater_line"]
    br, bt = data["ballast_rate"], data["ballast_target"]
    fwd = data["fire_water"]
    fr = fwd["ring_main"]
    bs = br["suction"]
    wl, tp, g1, g2 = ls["water_nps4"], ls["two_phase_nps4"], ls["gas_low_drop"], ls["gas_isothermal"]
    mm = 1e3
    mpa = 1e-6
    numbers = kit.number_rows([
        ("Laminar Darcy f at Re = 1000", format(data["laminar_friction_factor"], ".9g"), "-", "[H, H1]"),
        ("Minor loss K = 0.5 at 2 m/s", data["minor_loss_head_m"], "m", "[H, H2]"),
        ("Pipe velocity at 0.01 m³/s", pf["velocity_m_s"], "m/s", "[H, H3]"),
        ("Pipe friction head", pf["friction_head_m"], "m", "[H, H3]"),
        ("Pipe minor head", pf["minor_head_m"], "m", "[H, H3]"),
        ("Pipe head loss", pf["head_loss_m"], "m", "[H, H3]"),
        ("NPSH available", npsh["npsha_m"], "m", "[N, H4]"),
        ("NPSH margin over NPSHr", npsh["margin_m"], "m", "[N, H4]"),
        ("NPSHa / NPSHr", npsh["margin_ratio"], "-", "[N, H4]"),
        ("TDH pressure head", tdh["pressure_head_m"], "m", "[N, H5]"),
        ("Total dynamic head", tdh["tdh_m"], "m", "[N, H5]"),
        ("Pressure design thickness t", th["pressure_thickness_m"] * mm, "mm", "[P, H6]"),
        ("Minimum finished thickness t + c", th["minimum_finished_thickness_m"] * mm, "mm", "[P, H6]"),
        ("Minimum ordered nominal thickness", th["minimum_nominal_thickness_m"] * mm, "mm", "[P, H6]"),
        ("Hydrostatic test required pressure", thick["required_pressure_pa"] * mpa, "MPa", "[P, H7]"),
        ("Yield screen limit, 5.000 mm test wall", thick["yield_pressure_limit_pa"] * mpa, "MPa", "[P, H7]"),
        ("Test target, 5.000 mm test wall", thick["target_pressure_pa"] * mpa, "MPa", "[P, H7]"),
        ("Yield screen limit, 2.000 mm test wall", thin["yield_pressure_limit_pa"] * mpa, "MPa", "[P, H7]"),
        ("Test target, 2.000 mm test wall", thin["target_pressure_pa"] * mpa, "MPa", "[P, H7]"),
        ("General water velocity bound", ls["general_water_limit_m_s"], "m/s", "[L, H8]"),
        ("Water velocity, NPS 4 Sch 40", wl["velocity_m_s"], "m/s", "[L, H8]"),
        ("Water Reynolds number", wl["reynolds"], "-", "[L, H8]"),
        ("Water Darcy f, Swamee-Jain", format(wl["friction_factor"], ".9g"), "-", "[L, H8]"),
        ("Water pressure drop with 5 m rise", wl["pressure_drop_pa"] * 1e-3, "kPa", "[L, H8]"),
        ("Water velocity, NPS 3 Sch 40", ls["rejected_velocity_m_s"]["nps3"], "m/s", "[L, H9]"),
        ("Water velocity, NPS 3-1/2 Sch 40", ls["rejected_velocity_m_s"]["nps3_5"], "m/s", "[L, H9]"),
        ("Selected NPS", ls["selected_nps"], "in", "[L, H9]"),
        ("Two-phase velocity, NPS 4 Sch 40", tp["velocity_m_s"], "m/s", "[L, H10]"),
        ("Erosional velocity, C = 100, 100 kg/m³", tp["erosional_velocity_m_s"], "m/s", "[L, H10]"),
        ("Gas pressure drop, 0.05 m³/s", g1["pressure_drop_pa"] * 1e-3, "kPa", "[L, H11]"),
        ("Gas outlet velocity, 0.05 m³/s", g1["velocity_m_s"], "m/s", "[L, H11]"),
        ("Gas outlet pressure, 0.1 m³/s, isothermal", g2["outlet_pressure_pa_abs"] * mpa, "MPa abs", "[L, H12]"),
        ("Gas outlet velocity, 0.1 m³/s", g2["velocity_m_s"], "m/s", "[L, H12]"),
        ("RO recovery Qp/Qf", st["recovery"], "-", "[R, H13]"),
        ("RO concentrate concentration", st["concentrate_concentration_mol_m3"], "mol/m³", "[R, H13]"),
        ("RO feed osmotic pressure", st["feed_osmotic_bar"], "bar", "[R, H13]"),
        ("RO concentrate osmotic pressure", st["concentrate_osmotic_bar"], "bar", "[R, H13]"),
        ("RO permeate osmotic pressure", st["permeate_osmotic_bar"], "bar", "[R, H13]"),
        ("RO net driving pressure, mid-stage", st["net_driving_pressure_bar"], "bar", "[R, H13]"),
        ("RO exit driving pressure", st["exit_driving_pressure_bar"], "bar", "[R, H13]"),
        ("RO flux", st["flux_lmh"], "L/(m² h)", "[R, H13]"),
        ("RO specific flux", st["specific_flux_lmh_bar"], "L/(m² h bar)", "[R, H13]"),
        *[(f"{code} pressure design thickness", x["pressure_design_thickness_m"] * mm, "mm", "[B, H14]")
          for code, x in bwr.items()],
        *[(f"{code} nominal wall", x["nominal_thickness_m"] * mm, "mm", "[B, H14]")
          for code, x in bwr.items()],
        ("Class 150 rating at 250 F, synthetic table", fl["rated_150_250f_psig"], "psig", "[F, H15]"),
        ("Class 150 utilisation at 250 psig, 250 F", fs[0]["utilisation"], "-", "[F, H15]"),
        ("Class 300 rating at 250 F, synthetic table", fs[1]["rated_pressure_psig"], "psig", "[F, H15]"),
        ("Class 300 utilisation at 250 psig, 250 F", fs[1]["utilisation"], "-", "[F, H15]"),
        ("Class 300 shell test, 1.5 x 710 psig rounded up", fl["shell_300"]["shell_test_psig"], "psig", "[F, H15]"),
        ("Bolt assembly load", b8["assembly_load_n"] * 1e-3, "kN", "[J, H16]"),
        ("Torque per bolt", b8["torque_per_bolt_nm"], "N m", "[J, H16]"),
        ("Assembly gasket stress", b8["assembly_gasket_stress_pa"] * mpa, "MPa", "[J, H16]"),
        ("Retained gasket stress, retained fraction 0.8", b8["residual_gasket_stress_pa"] * mpa, "MPa", "[J, H16]"),
        ("Retained gasket stress, retained fraction 0.1", b1["residual_gasket_stress_pa"] * mpa, "MPa", "[J, H16]"),
        ("Appendix 2 seating load Wm2", b8["seating_design_load_n"] * 1e-3, "kN", "[J, H16]"),
        ("Appendix 2 operating load Wm1", b8["operating_design_load_n"] * 1e-3, "kN", "[J, H16]"),
        ("Net1 inflow at node 10, 1100 gpm", format(nw["inflow_m3_s"], ".9g"), "m³/s", "[E, H17]"),
        ("Net1 flow, pipe 11", format(nw["flows_m3_s"]["11"], ".9g"), "m³/s", "[H, H17]"),
        ("Net1 flow, pipe 11, EPANET 2.2", format(nw["reference"]["flows_m3_s"]["11"], ".9g"), "m³/s", "[E, H17]"),
        ("Net1 head, node 32", format(nw["heads_m"]["32"], ".9g"), "m", "[H, H17]"),
        ("Net1 head, node 32, EPANET 2.2", format(nw["reference"]["heads_m"]["32"], ".9g"), "m", "[E, H17]"),
        ("Net1 largest relative flow difference", format(nw["max_flow_rel_diff"], ".9g"), "-", "[H, E, H17]"),
        ("Net1 largest head difference", format(nw["max_head_abs_diff_m"], ".9g"), "m", "[H, E, H17]"),
        ("Flexibility pressure design thickness", fx["pressure_design_thickness_mm"], "mm", "[X, H18]"),
        ("Calculated ordered wall limit", f"≈ {wall_limit:.3f}", "mm", "[X, H18]"),
        ("Flexibility minimum ordered wall", wall_min, "mm", "[X, H18]"),
        ("MAWP at the 7.110 mm ordered wall", fx["mawp_barg"], "bar g", "[X, H18]"),
        ("Free thermal growth, 30 m at ΔT = 130 °C", fx["free_thermal_growth_mm"], "mm", "[X, H18]"),
        ("Allowable displacement stress range S_A", fx["allowable_stress_range_mpa"], "MPa", "[X, H18]"),
        ("Calculated guided-cantilever leg limit", f"≈ {leg_limit:.3f}", "m", "[X, H18]"),
        ("Required guided-cantilever leg", leg_min, "m", "[X, H18]"),
        ("Bending stress range, 6 m leg", fx6["bending_stress_range_mpa"], "MPa", "[X, H18]"),
        ("Utilisation, 6 m leg", fx6["utilisation"], "-", "[X, H18]"),
        ("Anchor force, 6 m leg", fx6["anchor_force_kn"], "kN", "[X, H18]"),
        ("Bending stress range, 3 m leg", fx3["bending_stress_range_mpa"], "MPa", "[X, H18]"),
        ("Utilisation, 3 m leg", fx3["utilisation"], "-", "[X, H18]"),
        ("Anchor force, 3 m leg", fx3["anchor_force_kn"], "kN", "[X, H18]"),
        ("319.4.1 criterion value D y/(L - U)²", fx["simplified_criterion_value"], "mm²/m²", "[X, H18]"),
        ("Loop screen pressure design thickness", fq["pressure_thickness_mm"], "mm", "[Y, H19]"),
        ("Loop screen minimum ordered wall", fq["required_nominal_thickness_mm"], "mm", "[Y, H19]"),
        ("Loop screen MAWP", fq["mawp_barg"], "bar g", "[Y, H19]"),
        ("Loop screen free thermal growth", fq["thermal_growth_mm"], "mm", "[Y, H19]"),
        ("Loop screen S_A", fq["allowable_displacement_stress_range_mpa"], "MPa", "[Y, H19]"),
        ("Loop screen required leg, two equal legs", fq["required_leg_length_m"], "m", "[Y, H19]"),
        ("Loop screen bending stress range, 6 m legs", fq["leg_bending_stress_mpa"], "MPa", "[Y, H19]"),
        ("Loop screen utilisation", fq["displacement_stress_utilisation"], "-", "[Y, H19]"),
        ("Loop screen anchor force", fq["anchor_force_kn"], "kN", "[Y, H19]"),
        ("Loop screen fully restrained force", fq["fully_restrained_force_kn"], "kN", "[Y, H19]"),
        ("Loop screen eq. (16) value", fq["eq16_value"], "mm²/m²", "[Y, H19]"),
        ("Loop screen eq. (16) limit K1", fq["eq16_limit"], "mm²/m²", "[Y, H19]"),
        ("Floater line velocity", fw["velocity_m_s"], "m/s", "[Z, H20]"),
        ("Floater line Reynolds number", fw["reynolds"], "-", "[Z, H20]"),
        ("Floater line Colebrook-White Darcy f", format(fw["friction_factor"], ".9g"), "-", "[Z, H20]"),
        ("Floater line Swamee-Jain Darcy f", format(fw["swamee_jain_friction_factor"], ".9g"), "-", "[Z, H20]"),
        ("Floater line friction head", fw["friction_head_m"], "m", "[Z, H20]"),
        ("Floater line minor head", fw["minor_head_m"], "m", "[Z, H20]"),
        ("Floater line total head with rise", fw["total_head_m"], "m", "[Z, H20]"),
        ("Floater line total pressure drop", fw["total_pressure_drop_kpa"], "kPa", "[Z, H20]"),
        ("Ballast time, two pumps at 200 m³/h", br["time_h"], "h", "[Z, H21]"),
        ("Ballast suction loss", bs["suction_loss_m"], "m", "[Z, H21]"),
        ("Ballast suction NPSHa", bs["npsha_m"], "m", "[Z, H21]"),
        ("Ballast NPSHa margin over NPSHr", bs["margin_m"], "m", "[Z, H21]"),
        ("Ballast flow per pump for a 4 h target", bt["pump_flow_m3_h"], "m³/h", "[Z, H21]"),
        ("Fire-water deluge demand", fwd["deluge_flow_m3_h"], "m³/h", "[Z, H22]"),
        ("Fire-water total demand with hydrants", fwd["demand_m3_h"], "m³/h", "[Z, H22]"),
        ("Fire-water ring path flow", fr["path_a_flow_m3_h"], "m³/h", "[Z, H22]"),
        ("Fire-water ring head loss", fr["head_loss_m"], "m", "[Z, H22]"),
        ("Fire-water pump discharge pressure", fwd["pump_discharge_pressure_kpa"], "kPa", "[Z, H22]"),
        ("Fire-water pump head", fwd["pump_head_m"], "m", "[Z, H22]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("_basis", "public citation register and scalar checks"),
        ("hydraulics", "Re, k/D → Darcy f; pipe L, D m, flow m³/s → head loss m; network → flows m³/s, heads m"),
        ("npsh", "pressures Pa abs, density kg/m³, heights m → NPSHa m and margin; pressures, elevations, losses → TDH m"),
        ("pressure", "P Pa, D m, S Pa, E, W, Y, c m, mill fraction → t, t + c and ordered wall m; P, S, St Pa, temperatures K, D m, test wall m, yield Pa → test target Pa"),
        ("line_sizing", "actual Q m³/s, ρ kg/m³, μ Pa·s, L m, ε m, K, Δz m, p1 Pa abs, NPS, schedule, velocity bound m/s → velocity, Re, Darcy f, Δp Pa, outlet Pa abs; smallest feasible NPS"),
        ("flange_rating", "user rating table (edition, lowest row, group, source, classes of psig at deg F); class, shell temperature deg F, design pressure psig → rated pressure psig, lowest passing class with utilisation per class, shell test psig and Pa"),
        ("bolting", "facing, bolt count, tensile area m², diameter m, bolt stresses Pa, nut factor, gasket area m², gasket stresses Pa, retained fraction, flange load limit N, pressure Pa, gasket diameters and effective width m, m, y Pa → bolt load N, torque N m, gasket stresses Pa, Wm1 and Wm2 N, eight pass/fail checks; tightening passes for 4 to 32 bolts"),
        ("b31_wall_thickness", "P Pa, D m, c m, mill fraction, SMYS and SMTS Pa, per code S Pa or F, E, W, y, T → pressure design, minimum and nominal wall m per code; governing and thinnest nominal wall"),
        ("pipe_flexibility", "D, wall, c mm, mill fraction, P bar g, design and install °C, anchor spacing and legs m, S, Sc, Sh MPa, E GPa, α /°C, E, W, Y, f, optional S_L MPa, K1 and U m → wall and MAWP, free growth mm, S_A MPa, per-leg stress MPa, utilisation, required leg m, anchor force kN, 319.4.1 value and formal-analysis flag"),
        ("flexibility_screen", "D, wall, c mm, mill fraction, P bar g, design and install °C, legs and anchor spacing m, material Sh, Sc, Ea MPa, α /°C, E, W, Y, optional edition_confirmed_f and cycles N → wall and MAWP where established, signed growth mm, f, S_A MPa, required leg m, largest leg stress MPa, utilisation, anchor and fully restrained force kN, eq. (16) value and K1, formal-analysis flag"),
        ("floater_screen", "line_pressure_drop: Q m³/h, bore, L, ε m, ρ kg/m³, ν m²/s, K, Δz m, optional velocity limit m/s → velocity m/s, Re, regime, Colebrook-White and Swamee-Jain f, heads m, Δp kPa, velocity check; ballast_time: volume m³, pump count, flow per pump m³/h or target time h, optional suction inputs → time h or flow per pump, NPSHa m and margin; fire_water_demand: zone areas m² and rates L/(min m²), hydrant count and flow m³/h, cited bases, two-path ring main, remote pressure kPa → deluge, hydrant and total demand m³/h, path split, head loss m, pump discharge kPa and head m. Its pump redundancy check, ballast_list_trim, ring_main_network and ring_main_mesh are not covered by this report"),
        ("reverse_osmosis", "Qf, Qp m³/h, Cf mol/m³, salt passage, i, T °C, Pf, ΔP, Pp bar, A m² → recovery, Cp, Cc mol/m³, osmotic and driving pressures bar, flux L/(m² h), feasible flag"),
    ])
    return [
        f"<p>The hydraulics and pump-suction functions of <code>process_piping</code> reproduce independent hand values for every number in this report: the laminar Darcy factor 64/Re [H1], the minor loss K V²/(2g) [H2], a fixed-f pipe head loss of {pf['head_loss_m']:.3f} m at 0.01 m³/s [H3], an NPSHa of {npsh['npsha_m']:.3f} m against 1.1 × 3.000 m NPSHr [H4] and a total dynamic head of {tdh['tdh_m']:.3f} m [H5]. The code review found one defect, fixed here (F1, section 8): a Hazen-Williams pipe raised <code>ZeroDivisionError</code> at a flow whose velocity head underflows to zero.</p>"
        f"<p>Revision B adds <code>pressure.py</code>. For a synthetic 0.1683 m pipe at 5 MPa with S = 138 MPa, E = W = 1 and Y = 0.4, the B31.3 304.1.2(a) eq. (3a) pressure thickness is {th['pressure_thickness_m'] * mm:.3f} mm; with a 1.500 mm corrosion allowance and a 12.5 % mill tolerance the minimum ordered wall is {th['minimum_nominal_thickness_m'] * mm:.3f} mm [H6]. The 345.4.2 eq. (24) test pressure is 1.5 × 5 × 138/115 = {thick['required_pressure_pa'] * mpa:.3f} MPa; a 5.000 mm test wall holds it inside the elastic yield screen, and a 2.000 mm wall reduces the target to {thin['target_pressure_pa'] * mpa:.3f} MPa [H7]. The review of <code>pressure.py</code> found no defect. </p>"
        f"<p>Revision C adds <code>line_sizing.py</code>. A synthetic water line of 0.02 m³/s in NPS 4 Sch 40 runs at {wl['velocity_m_s']:.3f} m/s against the 3.048 m/s (10 ft/s) general-water bound, with a Swamee-Jain Darcy factor of {wl['friction_factor']:.5f} and a pressure drop of {wl['pressure_drop_pa'] * 1e-3:.3f} kPa over 100 m with a 5 m rise [H8]. NPS 3 and 3-1/2 exceed the bound, so <code>size_line</code> selects NPS 4 [H9]. The API RP 14E eq. (2.14) erosional velocity at C = 100 and 100 kg/m³ is {tp['erosional_velocity_m_s']:.3f} m/s [H10]. A 5 MPa gas line keeps the inlet-density drop at 0.05 m³/s [H11] and switches to the isothermal outlet at 0.1 m³/s, where the outlet pressure {g2['outlet_pressure_pa_abs'] * mpa:.3f} MPa abs satisfies the momentum equation [H12]. The review found one defect, fixed here (F2, section 8): <code>size_line(schedules=\"40\")</code> read the string as the schedules \"4\" and \"0\" and reported no candidate without a reason. B31 wall comparison, flange rating and bolting are not exercised here.</p>"
        f"<p>Revision D adds <code>reverse_osmosis.py</code>; the defects below were found in its version last changed on main at <code>af818ca7031b77e18afd6bfec8c23de2ac9a3131</code>. A synthetic stage with 100 m³/h feed at 600 mol/m³, 40 m³/h permeate and 0.5 % salt passage has a recovery of {st['recovery']:.3f}, a concentrate of {st['concentrate_concentration_mol_m3']:.3f} mol/m³, an ideal mid-stage net driving pressure of {st['net_driving_pressure_bar']:.3f} bar and an exit driving pressure of {st['exit_driving_pressure_bar']:.3f} bar at 60 bar feed, so it is screened feasible; the flux is {st['flux_lmh']:.3f} L/(m² h) [H13]. The review found two defects, fixed here (section 8): an integer too large for a float raised <code>OverflowError</code> (F3), and finite inputs that overflow returned inf osmotic pressures with driving pressures of exactly 0.0, or an inf flux with <code>feasible=True</code> (F4). The van 't Hoff relation is ideal; for strong brines it is not a bound in either direction, as the module docstring records.</p>",
        f"<p>Revision E adds <code>b31_wall_thickness.py</code>. One synthetic 0.27305 m pipe at 10 MPa with a 3.000 mm allowance and a 12.5 % mill tolerance needs a nominal wall of {bwr['ASME B31.1']['nominal_thickness_m'] * mm:.3f} mm under B31.1 and B31.3 (S = 130 MPa, E = W = 1, y = 0.4), {bwr['ASME B31.8']['nominal_thickness_m'] * mm:.3f} mm under B31.8 (F = 0.60, E = T = 1) and {bwr['ASME B31.4']['nominal_thickness_m'] * mm:.3f} mm under B31.4 (F = 0.72, E = 1) [H14]. B31.1 and B31.3 tie, and the comparison names the first in code order, {_escape(bw['governing_code'])}, as governing. The difference between the codes comes mainly from the stress basis and the mill tolerance: with the same inputs the four codes differ by a factor of {bw['governing_nominal_thickness_m'] / bw['thinnest_nominal_thickness_m']:.3f} in nominal wall. The code review found two defects, fixed here (F5, F6, section 8).</p>"
        f"<p>Revision F adds <code>flange_rating.py</code> and <code>bolting.py</code>. On a synthetic two-class rating table (not ASME B16.5 values; the module ships none), Class 150 rates {fs[0]['rated_pressure_psig']:.3f} psig at 250 F, so a 250 psig design gives utilisation {fs[0]['utilisation']:.3f} and fails; Class 300 rates {fs[1]['rated_pressure_psig']:.3f} psig (utilisation {fs[1]['utilisation']:.3f}), so <code>select_class</code> returns Class {fl['selection']['lowest_passing_class']}. The Class 300 shell test is 1.5 × 710 = 1065 psig, rounded up to {fl['shell_300']['shell_test_psig']:.0f} psig [H15]. A synthetic 8-bolt joint at 300 MPa bolt stress gives {b8['assembly_load_n'] * 1e-3:.3f} kN and {b8['torque_per_bolt_nm']:.3f} N m per bolt; with 80 % of the load retained at 2 MPa every check passes, and with 10 % retained the operating gasket stress and the Appendix 2 operating load Wm1 fail [H16]. The review found three defects in <code>flange_rating.py</code>, fixed here (F7 to F9, section 8), and none in <code>bolting.py</code>.</p>"
        f"<p>Revision G checks the Hardy Cross solver <code>solve_network</code> on the published EPANET Example Network 1 pipe loops: eleven Hazen-Williams pipes with C = 100, three loops and 1100 gpm ({nw['inflow_m3_s']:.6f} m³/s) of base demand fed from node 10. Against an EPANET 2.2 solution of the same network the largest flow difference is {nw['max_flow_rel_diff'] * 100:.3f} % (pipe {nw['max_flow_rel_diff_pipe']}) and the largest head difference is {nw['max_head_abs_diff_m'] * 1e3:.1f} mm (node {nw['max_head_abs_diff_node']}) [H17]. This is a cross-solver check of the same equations; it is not physical validation. The review found no defect in <code>solve_network</code>.</p>"
        "<p>Revision R adds <code>pipe_flexibility.py</code>. The 3 m leg governs and fails in H18. "
        "The synthetic NPS 6 run (168.3 mm × 7.110 mm, 1.500 mm corrosion allowance, "
        "12.5 % mill tolerance) at 20 bar g has a B31.3 eq. (3a) pressure thickness of "
        f"{fx['pressure_design_thickness_mm']:.3f} mm. The calculated ordered wall limit is "
        f"≈ {wall_limit:.3f} mm. At three decimal places order at least {wall_min:.3f} mm. "
        f"The 7.110 mm wall holds pressure with a MAWP of {fx['mawp_barg']:.2f} bar g. "
        "Heated from 20 °C to 150 °C, the 30 m developed run grows "
        f"{fx['free_thermal_growth_mm']:.3f} mm. Against S_A = {fx['allowable_stress_range_mpa']:.3f} MPa "
        f"(eq. (1a), f = 1), the calculated guided-cantilever leg limit is ≈ {leg_limit:.3f} m. "
        f"At three decimal places use at least {leg_min:.3f} m. The 6 m leg passes at utilisation "
        f"{fx6['utilisation']:.4f}. The 3 m leg reaches {fx3['utilisation']:.4f} and needs redesign "
        "or further analysis. The assumed 319.4.1 criterion passes at "
        f"{fx['simplified_criterion_value']:.3f} mm²/m² against the caller's K1 = 213.2 mm²/m². "
        "A code exemption is not established. Revision S fixed the leg-length checks "
        "(F15 to F17, section 8).</p>"
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The source register records the current build. Changes to ring mesh convergence, node elevations, pump and ring inputs and report tests postdate this review. Revision AF recorded changes to <code>floater_screen.py</code> and the report test. Revision AG also changes the minimum length in the <code>pipe_flexibility.py</code> note. The package covers process piping screening: B31 wall thickness, flange class, bolt-up, line sizing, Darcy-Weisbach and Hazen-Williams hydraulics with a Hardy Cross network solver, pump suction and head, and reverse-osmosis pressure. Report scope is the hydraulics and pump-suction core, pressure design, line sizing, the reverse-osmosis stage screen, the B31 wall comparison, flange rating and bolting below; the network solver on the Net1 loops; and the two pipe flexibility screens, <code>pipe_flexibility.py</code> and <code>flexibility_screen.py</code>. The package-level <code>pipe_flexibility_screen</code> is the <code>pipe_flexibility</code> function. Of <code>floater_screen.py</code>, <code>line_pressure_drop</code>, <code>ballast_time</code> without its list-and-trim option and <code>fire_water_demand</code> with a two-path ring main and no pump redundancy check are in this report; <code>ballast_list_trim</code>, <code>ring_main_network</code> and <code>ring_main_mesh</code> are outside it.</p>"
        f"<p>Revision X adds <code>flexibility_screen.py</code> (#8064), which defines a second <code>pipe_flexibility_screen</code> with a material mapping and an optional edition-confirmed factor. The revision R pipe at 20 bar g, 20 °C to 150 °C and anchors 30 m apart takes a symmetric loop of two 6 m legs. The ordered wall needed is {fq['required_nominal_thickness_mm']:.3f} mm against 7.110 mm and the MAWP is {fq['mawp_barg']:.2f} bar g. The leg stress range is {fq['leg_bending_stress_mpa']:.3f} MPa against S_A = {fq['allowable_displacement_stress_range_mpa']:.3f} MPa (utilisation {fq['displacement_stress_utilisation']:.4f}). The eq. (16) value {fq['eq16_value']:.3f} is below K1 = {fq['eq16_limit']:.3f}. Revision AB requires formal stress analysis because the factor f = 1 is assumed (H19).</p>"
        f"<p>Revision Y adds <code>line_pressure_drop</code> from <code>floater_screen.py</code> (#7720). A synthetic seawater line carries 200 m³/h through a 0.2 m bore over 50 m, with K = 3.5 and a 4 m rise. It runs at {fw['velocity_m_s']:.3f} m/s (Re = {fw['reynolds']:.0f}, {fw['regime']}). The Colebrook-White Darcy factor is {fw['friction_factor']:.6f}; the Swamee-Jain check gives {fw['swamee_jain_friction_factor']:.6f} ({fw['swamee_jain_spread_percent']:.3f} %). The head loss is {fw['head_loss_m']:.3f} m, or {fw['total_head_m']:.3f} m with the rise, and the total pressure drop is {fw['total_pressure_drop_kpa']:.3f} kPa. The velocity is {fw['velocity_check']['status']} the 3 m/s synthetic limit (utilisation {fw['velocity_check']['utilisation']:.4f}) (H20). The module holds no K-factor table and no velocity limit by service; both are caller inputs.</p>"
        f"<p>Revision Z adds <code>ballast_time</code>. Moving 1200 m³ with two pumps at 200 m³/h each takes {br['time_h']:.3f} h; for a 4 h target the same volume needs {bt['pump_flow_m3_h']:.3f} m³/h per pump. The suction check runs on the revision Y line without its rise: a loss of {bs['suction_loss_m']:.3f} m at {bs['suction_velocity_m_s']:.3f} m/s gives an NPSHa of {bs['npsha_m']:.3f} m, a margin of {bs['margin_m']:.3f} m over the 3 m synthetic NPSHr (ratio {bs['margin_ratio']:.3f}) (H21). The required margin is <code>not established</code> in the module, and the time assumes a constant flow per pump with no pump curve, tank venting or head change.</p>"
        f"<p>Revision AA adds <code>fire_water_demand</code>. Two synthetic deluge zones, 500 m² at 10 L/(min m²) and 200 m² at 12.5 L/(min m²), discharge {fwd['deluge_flow_m3_h']:.3f} m³/h; two hydrants at 50 m³/h bring the demand to {fwd['demand_m3_h']:.3f} m³/h. On a ring main of 0.3 m bore with two equal 150 m paths (K = 2 each), each path carries {fr['path_a_flow_m3_h']:.3f} m³/h at {fr['path_a_velocity_m_s']:.3f} m/s with a head loss of {fr['head_loss_m']:.3f} m. With 700 kPa required at the remote node and a 20 m rise, the pump discharge is {fwd['pump_discharge_pressure_kpa']:.3f} kPa, a head of {fwd['pump_head_m']:.3f} m (H22). The rates, hydrant allowance and remote pressure are synthetic and cite no standard; the module holds no rate table, and its basis records here say SYNTHETIC.</p>{inventory}",
        "<p>All inputs are synthetic and chosen so every result is a short closed form.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Laminar friction", "Re = 1000, k/D = 0", "Synthetic"),
            ("Minor loss", "V = 2.0 m/s, K = 0.5", "Synthetic"),
            ("Pipe", "L = 100 m, D = 0.1 m, fixed f = 0.02, K = 2.0, Q = 0.01 m³/s", "Synthetic"),
            ("Pump suction", "101 325 Pa abs surface, 2339 Pa abs vapour, 998 kg/m³, surface 2.0 m above datum, loss 0.5 m, NPSHr 3.0 m, required ratio 1.1", "Synthetic"),
            ("Pump head", "0 Pa to 500 000 Pa gauge, 1000 kg/m³, 0 m to 20 m, losses 1.0 m and 3.0 m", "Synthetic"),
            ("F1 probe", "Hazen-Williams C = 130, L = 100 m, D = 0.1 m, Q = 10⁻¹⁷⁰ m³/s", "Synthetic"),
            ("Pressure design", "P = 5 MPa gauge, D = 0.1683 m, S = 138 MPa, E = 1, W = 1, Y = 0.4, c = 1.500 mm, mechanical allowance 0.000 mm, mill tolerance 12.5 %", "Synthetic; not values read from B31.3 tables"),
            ("Special-consideration probe", "P = 55.2 MPa, other inputs as above (P/(SE) = 0.4)", "Synthetic"),
            ("Hydrostatic test", "P = 5 MPa, S = 115 MPa at 450 K, St = 138 MPa at 293.15 K, D = 0.1683 m, test walls 5.000 mm and 2.000 mm, test yield 241 MPa, no other longitudinal stress, component test limit 10 MPa", "Synthetic"),
            ("Water line", "Q = 0.02 m³/s, ρ = 998 kg/m³, μ = 1.0 × 10⁻³ Pa·s, L = 100 m, ε = 0.045 mm, K = 2.0, Δz = +5 m, Sch 40, candidates NPS 3, 3-1/2, 4 and 6", "Synthetic; general-water bound from the module's ASHRAE locator"),
            ("Two-phase line", "Q = 0.05 m³/s, ρ_m = 100 kg/m³, C = 100, NPS 4 Sch 40, velocity bound 20 m/s", "Synthetic; C is a caller choice"),
            ("Reverse-osmosis stage", "Qf = 100 m³/h, Qp = 40 m³/h, Cf = 600 mol/m³, salt passage 0.005, i = 2, T = 25 °C, Pf = 60 bar g, feed-channel drop 1.0 bar, Pp = 0.5 bar g, A = 2000 m²", "Synthetic; i = 2 is ideal full dissociation of a 1:1 salt"),
            ("B31 wall comparison", "P = 10 MPa gauge, D = 0.27305 m, c = 3.000 mm, mill tolerance 12.5 %, SMYS 358 MPa, SMTS 455 MPa; B31.1 and B31.3 S = 130 MPa, E = W = 1, y = 0.4; B31.4 F = 0.72, E = 1; B31.8 F = 0.60, E = T = 1", "Synthetic; not values read from code, material or location-class tables"),
            ("Flange rating table", "group S1, lowest row -20 to 100 F; Class 150: 300, 260, 220, 180 psig and Class 300: 710, 640, 600, 560 psig at 100, 200, 300, 400 F; design 250 psig at 250 F", "Synthetic; not ASME B16.5 values"),
            ("Bolted joint", "RF spiral wound, 8 bolts, tensile area 1.0 × 10⁻⁴ m², d = 0.016 m, target 300 MPa (200 to 400 MPa), K = 0.2, gasket area 4.0 × 10⁻³ m², seating min 40 MPa, operating min 20 MPa, max 100 MPa, retained fraction 0.8 and 0.1, flange limit 300 kN, P = 2 MPa, Gi = 0.1 m, b = 0.008 m, G = 0.12 m, m = 3.0, y = 20 MPa", "Synthetic; not gasket-maker, bolt or PCC-1 values"),
            ("Pipe flexibility run", "D = 168.3 mm, wall 7.110 mm, c = 1.500 mm, mill tolerance 12.5 %, P = 20 bar g, S = Sc = 138 MPa, Sh = 130 MPa, E = W = 1, Y = 0.4, f = 1, E = 200 GPa, α = 1.2 × 10⁻⁵ /°C, 20 °C to 150 °C, developed length 30 m, legs 6 m and 3 m, K1 = 213.2 mm²/m², fixed anchors 24 m apart", "Synthetic; not values read from B31.3 or material tables; K1 is caller input"),
            ("Fire area", "deluge zones 500 m² at 10 L/(min m²) and 200 m² at 12.5 L/(min m²); 2 hydrants at 50 m³/h; ring main 0.3 m bore, ε = 0.046 mm, ρ = 1025 kg/m³, ν = 1.19 × 10⁻⁶ m²/s, two 150 m paths with K = 2, rise 20 m; 700 kPa at the remote node", "Synthetic; not code rates, hydrant allowances or a remote-pressure requirement"),
            ("Ballast duty", "1200 m³, 2 pumps at 200 m³/h or a 4 h target; ρ = 1025 kg/m³, surface 101 325 Pa abs, vapour 2000 Pa abs, surface 1.5 m above the pump datum, NPSHr 3 m; suction line as the floater line, Δz not used", "Synthetic; vapour pressure and NPSHr are not property or pump data"),
            ("Floater line", "Q = 200 m³/h, bore 0.2 m, L = 50 m, ε = 0.046 mm, ρ = 1025 kg/m³, ν = 1.19 × 10⁻⁶ m²/s, K = 3.5, Δz = +4 m, velocity limit 3 m/s", "Synthetic; K and the limit are caller inputs, not table values"),
            ("Gas line", "Q = 0.05 and 0.1 m³/s actual at inlet, p1 = 5 MPa abs, ρ1 = 50 kg/m³, μ = 1.2 × 10⁻⁵ Pa·s, L = 1000 m, ε = 0.045 mm, K = 0, horizontal, NPS 4 Sch 40, velocity bound 60 m/s", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[H] Darcy-Weisbach h_f = f (L/D) V²/(2g); laminar f = 64/Re below Re = 2300, else Colebrook-White or Swamee-Jain; minor loss h_m = K V²/(2g); g = 9.80665 m/s². [N] NPSHa = (p_surface − p_vapour)/(ρ g) + z_surface − h_loss, accepted when NPSHa ≥ ratio × NPSHr. TDH = (p_dest − p_src)/(ρ g) + (z_dest − z_src) + (v_dest² − v_src²)/(2g) + h_suction + h_discharge. [P] Wall: t = P D/[2(S E W + P Y)], t_m = t + c, ordered wall t_m/(1 − mill fraction); P/(S E) &gt; 0.385 is refused for 304.1.2(b) special consideration, and an ordered wall ≥ D/6 is refused as a project rule. Test: P_T = 1.5 P × max(1, S_T/S) when the design temperature exceeds the test temperature, else 1.5 P; the elastic screen limits the inner-surface Lamé hoop stress P (r_o² + r_i²)/(r_o² − r_i²) and the closed-end longitudinal stress P r_i²/(r_o² − r_i²) plus any other longitudinal stress to the test yield, and the target is the lower of P_T and that limit. [L] V = 4Q/(π D²) with D the B36.10M catalog bore; Re = ρ V D/μ; Swamee-Jain f = 0.25/[log10(ε/(3.7 D) + 5.74/Re^0.9)]² for Re ≥ 2300; Δp = (f L/D + K) ρ V²/2 + ρ g Δz for liquid; general-water bound 10 ft/s × 0.3048; two-phase V_e = 0.3048 C/√(ρ_m/16.01846337396); gas uses the inlet-density Δp when Δp/p1 ≤ 0.10, else the root of p1² − p2² = G² (p1/ρ1)(R + 2 ln(p1/p2)), R = f L/D + K, G = ρ1 V1, and reports the outlet velocity V1 p1/p2. [R] r = Qp/Qf; Cp = SP Cf; Cc = Cp + Cf (1 − SP) Qf/(Qf − Qp); π = i C R T with R = 8.314462618 J/(mol K) and T in K; NDP = Pf − ΔP/2 − Pp − (π of the mean feed-side minus permeate concentration); exit = Pf − ΔP − Pp − π(Cc − Cp); flux = 1000 Qp/A; feasible when the exit value is positive. [B] B31.1: t_m = P D/[2(S E W + P y)] + A, ordered wall t_m/(1 − mill); B31.3 through <code>pressure_thickness</code> with the same form; B31.4: t = P D/(2 S), S = F E SMYS, nominal t + A without mill deduction; B31.8: t = P D/(2 SMYS F E T), nominal t + A without mill deduction. S is refused above SMTS/3.5 (B31.1) or SMTS/3 (B31.3), F above 0.72 (B31.4) or 0.80 (B31.8); an ordered wall ≥ D/6 is refused; the governing code has the largest nominal wall, the first in the order B31.1, B31.3, B31.4, B31.8 on a tie.</p>"
        "<p>[X] Wall by eq. (3a) through <code>pressure_thickness</code>. "
        "MAWP P = 2 S E W t_a/(D − 2 Y t_a) at t_a = T(1 − mill) − c. "
        "For uniform heating between fixed anchors, L is the developed length and U is "
        "the straight distance between anchors, both in metres. Use resultant movement "
        "y = U α ΔT for the assumed 319.4.1 criterion D[mm] y[mm]/(L − U)² ≤ K1. "
        "Each guided leg of length ℓ takes the full developed growth δ = L α ΔT. "
        "With S_A = f (1.25 Sc + 0.25 Sh), the bending stress range is S = 3 E D δ/ℓ², "
        "the required length is L_req = √(3 E D δ/S_A) and the anchor force is "
        "12 E I δ/ℓ³ with I from the nominal wall. Round minimum sizes up at the stated precision.</p>",
        "<p>[H1] f = 64/1000 = 0.064.</p>"
        "<p>[H2] h_m = 0.5 × 2.0²/(2 × 9.80665) = 0.102 m.</p>"
        "<p>[H3] A = π × 0.1²/4 = 7.854 × 10⁻³ m²; V = 0.01/A = 1.273 m/s; V²/(2g) = 0.08265 m; h_f = 0.02 × 1000 × 0.08265 = 1.653 m; h_m = 2.0 × 0.08265 = 0.165 m; total 1.818 m. The Hardy Cross slope with f fixed is 2 h/Q = 363.7 s/m².</p>"
        "<p>[H4] ρ g = 998 × 9.80665 = 9787.0 Pa/m; NPSHa = (101 325 − 2339)/9787.0 + 2.0 − 0.5 = 11.614 m. Required 1.1 × 3.0 = 3.3 m, so the suction is accepted; margin 8.614 m.</p>"
        "<p>[H5] Pressure head 500 000/9806.65 = 50.986 m; static 20.000 m; losses 4.000 m; TDH = 74.986 m.</p>"
        "<p>[H6] t = 5 × 0.1683/[2(138 + 5 × 0.4)] m = 0.8415/280 m = 3.005 mm; t_m = 3.005 + 1.500 = 4.505 mm; ordered wall 4.505/0.875 = 5.149 mm, below D/6 = 28.050 mm. At P = 55.2 MPa, P/(SE) = 0.4 &gt; 0.385 and the call is refused.</p>"
        "<p>[H7] Required P_T = 1.5 × 5 × 138/115 = 9.000 MPa. Test wall 5.000 mm: r_o = 84.150 mm, r_i = 79.150 mm, hoop limit 241 × (r_o² − r_i²)/(r_o² + r_i²) = 14.744 MPa, longitudinal limit 241 × (r_o² − r_i²)/r_i² = 31.410 MPa, so the target stays 9.000 MPa. Test wall 2.000 mm: r_i = 82.150 mm, hoop limit 5.796 MPa, so the target is reduced to 5.796 MPa. Both are within the 10 MPa component limit.</p>"
        f"<p>[H8] D = (4.500 − 2 × 0.237) in × 0.0254 = 0.1022604 m; V = 0.02/(π D²/4) = {wl['velocity_m_s']:.3f} m/s ≤ 3.048 m/s; Re = 998 × V × D/0.001 = {wl['reynolds']:.0f}; ε/D = 4.40 × 10⁻⁴; f = {wl['friction_factor']:.5f}; Δp = (f × 100/D + 2.0) × 998 V²/2 + 998 × 9.80665 × 5 = {wl['pressure_drop_pa'] * 1e-3:.3f} kPa.</p>"
        f"<p>[H9] NPS 3 Sch 40 bore (3.500 − 0.432) in = 0.0779272 m gives {ls['rejected_velocity_m_s']['nps3']:.3f} m/s; NPS 3-1/2 bore (4.000 − 0.452) in = 0.0901192 m gives {ls['rejected_velocity_m_s']['nps3_5']:.3f} m/s; both exceed 3.048 m/s, so NPS 4 is the smallest feasible size.</p>"
        f"<p>[H10] V = 0.05/(π D²/4) = {tp['velocity_m_s']:.3f} m/s; ρ_m = 100/16.01846337396 = 6.2428 lb/ft³; V_e = 100/√6.2428 = 40.023 ft/s = {tp['erosional_velocity_m_s']:.3f} m/s; V is below both V_e and the 20 m/s bound.</p>"
        f"<p>[H11] V1 = 0.05/(π D²/4) = 6.088 m/s; Re = 50 × V1 × D/1.2 × 10⁻⁵ = {g1['reynolds']:.0f}; f = {g1['friction_factor']:.5f}; Δp = f × 1000/D × 50 V1²/2 = {g1['pressure_drop_pa'] * 1e-3:.3f} kPa, Δp/p1 = {g1['pressure_drop_pa'] / 5e6:.4f} ≤ 0.10; outlet velocity V1 × 5/(5 − Δp/10⁶) = {g1['velocity_m_s']:.3f} m/s.</p>"
        f"<p>[H12] V1 = 12.176 m/s; the inlet-density Δp would be {g2['friction_factor'] * 1000 / 0.1022604 * 50 * (0.1 / (math.pi * 0.1022604 ** 2 / 4)) ** 2 / 2 / 5e6:.4f} p1 &gt; 0.10, so the isothermal root is used. With R = f L/D = {g2['friction_factor'] * 1000 / 0.1022604:.3f}, p2 = {g2['outlet_pressure_pa_abs'] * mpa:.3f} MPa abs makes both sides of the momentum equation equal at relative tolerance 1e-9; outlet velocity V1 p1/p2 = {g2['velocity_m_s']:.3f} m/s.</p>"
        f"<p>[H13] r = 40/100 = 0.4; Qc = 60 m³/h; Cp = 0.005 × 600 = 3 mol/m³; Cc − Cp = 600 × 0.995 × 100/60 = 995 mol/m³, Cc = {st['concentrate_concentration_mol_m3']:.3f} mol/m³. R T = 8.314462618 × 298.15 = 2478.957 J/mol, so π = 2 × C × 2478.957/10⁵ bar per mol/m³ = 0.04957914 C bar: π_f = {st['feed_osmotic_bar']:.3f} bar, π_c = {st['concentrate_osmotic_bar']:.3f} bar, π_p = {st['permeate_osmotic_bar']:.3f} bar. Mean feed-side difference (597 + 995)/2 = 796 mol/m³ gives 39.465 bar; NDP = 60 − 0.5 − 0.5 − 39.465 = {st['net_driving_pressure_bar']:.3f} bar. Exit: 60 − 1.0 − 0.5 − 0.04957914 × 995 = {st['exit_driving_pressure_bar']:.3f} bar &gt; 0, feasible. Flux 40 × 1000/2000 = {st['flux_lmh']:.3f} L/(m² h); specific flux {st['specific_flux_lmh_bar']:.4f} L/(m² h bar).</p>"
        f"<p>[H14] P D = 10 × 0.27305 = 2.7305 MN/m. B31.1 and B31.3: t = 2.7305/[2(130 + 10 × 0.4)] m = 2.7305/268 m = {bwr['ASME B31.1']['pressure_design_thickness_m'] * mm:.3f} mm; t + 3.000 = {bwr['ASME B31.1']['minimum_thickness_m'] * mm:.3f} mm; ordered wall /0.875 = {bwr['ASME B31.1']['nominal_thickness_m'] * mm:.3f} mm; P/(S E) = 10/130 = 0.077 ≤ 0.385; S = 130 MPa = SMTS/3.5 is at the B31.1 limit and accepted. B31.4: S = 0.72 × 358 = 257.76 MPa; t = 2.7305/515.52 m = {bwr['ASME B31.4']['pressure_design_thickness_m'] * mm:.3f} mm; nominal {bwr['ASME B31.4']['nominal_thickness_m'] * mm:.3f} mm. B31.8: S = 358 × 0.60 = 214.8 MPa; t = 2.7305/429.6 m = {bwr['ASME B31.8']['pressure_design_thickness_m'] * mm:.3f} mm; nominal {bwr['ASME B31.8']['nominal_thickness_m'] * mm:.3f} mm. Every ordered wall is below D/6 = 45.508 mm.</p>"
        f"<p>[H15] Class 150 at 250 F: 260 + (220 − 260) × (250 − 200)/(300 − 200) = {fl['rated_150_250f_psig']:.3f} psig; 250/240 = {fs[0]['utilisation']:.4f} &gt; 1, fails. Class 300 at 250 F: 640 + (600 − 640) × 0.5 = {fs[1]['rated_pressure_psig']:.3f} psig; 250/620 = {fs[1]['utilisation']:.4f} ≤ 1, passes, so the lowest passing class is 300; no interpolation between classes. Shell test: Class 150, 1.5 × 300 = 450 psig, an exact multiple of 25 psi, kept; Class 300, 1.5 × 710 = 1065 psig, rounded up to 43 × 25 = 1075 psig = 1075 × 6894.757 Pa = {fl['shell_300']['shell_test_pa'] * mpa:.3f} MPa. Refused: 450 F above the 400 F top row, −30 F below the −20 F lowest row of a '-20 to 100 F' table, and Class 600, which the table does not hold.</p>"
        f"<p>[H16] F = n A_b S_b = 8 × 1.0 × 10⁻⁴ × 300 × 10⁶ = {b8['assembly_load_n'] * 1e-3:.3f} kN, at most the 300 kN flange limit, with 200 ≤ 300 ≤ 400 MPa; torque K (F/n) d = 0.2 × 30 000 × 0.016 = {b8['torque_per_bolt_nm']:.3f} N m. Assembly gasket stress F/A_g = 240 000/0.004 = {b8['assembly_gasket_stress_pa'] * mpa:.3f} MPa, between 40 and 100 MPa. End force P π G_i²/4 = 2 × 10⁶ × π × 0.1²/4 = 15 707.963 N. Retained 0.8: (192 000 − 15 707.963)/0.004 = {b8['residual_gasket_stress_pa'] * mpa:.3f} MPa ≥ 20 MPa. Appendix 2: Wm2 = π b G y = π × 0.008 × 0.12 × 20 × 10⁶ = {b8['seating_design_load_n'] * 1e-3:.3f} kN ≤ 240 kN; Wm1 = π G² P/4 + 2 π b G m P = 22.619 + 36.191 = {b8['operating_design_load_n'] * 1e-3:.3f} kN ≤ 192 kN. Every check passes. Retained 0.1: (24 000 − 15 707.963)/0.004 = {b1['residual_gasket_stress_pa'] * mpa:.3f} MPa &lt; 20 MPa, and Wm1 {b1['operating_design_load_n'] * 1e-3:.3f} kN &gt; 24 kN, so those two checks fail. Tightening passes for 8 bolts (quarter 2): cross order 1, 5, 3, 7, 2, 6, 4, 8 at 0, 30, 60 and 100 %, then a circular pass 1 to 8 repeated until no nut turns; 6 bolts is refused.</p>"
        f"<p>[H17] Net1.inp gives the eleven pipes in ft and in with C = 100 and the junction base demands in gpm; 1 ft = 0.3048 m, 1 in = 0.0254 m, 1 gpm = 6.30902 × 10⁻⁵ m³/s, so the inflow is 1100 × 6.30902 × 10⁻⁵ = {nw['inflow_m3_s']:.6f} m³/s. Eleven pipes and nine nodes give 11 − 9 + 1 = {nw['loops']} loops. The pump 9, reservoir 9, tank 2 and pipe 110 are removed and node 10 is held at 1000 ft = 304.800 m. <code>solve_network</code> converges in {nw['iterations']} sweeps to a largest loop residual of {nw['max_loop_residual_m']:.1e} m. EPANET 2.2 (through wntr, accuracy 10⁻⁸; script <code>tests/process_piping/data/epanet_net1_reference.py</code>) gives pipe 11 {nw['reference']['flows_m3_s']['11']:.6f} m³/s against {nw['flows_m3_s']['11']:.6f} m³/s here, and node 32 {nw['reference']['heads_m']['32']:.4f} m against {nw['heads_m']['32']:.4f} m. EPANET writes Hazen-Williams as 4.727 C⁻¹·⁸⁵² d⁻⁴·⁸⁷¹ L q¹·⁸⁵² in US units; the package uses 10.67 and D⁴·⁸⁷⁰⁴ in SI. The two forms differ by under 0.1 % in head loss, which bounds the differences above. The regression test <code>tests/process_piping/test_network_epanet_net1_7112.py</code> holds every flow to 0.1 % and every head to 5 mm; with C = 101 in place of 100 all eight head checks fail.</p>"
        "<p>[H18] t = 2 × 0.1683/[2(138 + 2 × 0.4)] m = 0.3366/277.6 m "
        f"≈ {fx['pressure_design_thickness_mm']:.3f} mm. With unrounded t in mm, the ordered wall "
        f"limit (t + 1.500)/0.875 ≈ {wall_limit:.3f} mm. Order at least {wall_min:.3f} mm. "
        "The 7.110 mm wall gives t_a = 7.110 × 0.875 − 1.500 ≈ 4.721 mm. "
        f"MAWP = 2 × 138 × 4.72125/(168.3 − 0.8 × 4.72125) MPa = {fx['mawp_barg']:.2f} bar g, "
        f"with t_a below D/6 = 28.050 mm and P/(SE) = 2.0/(138 × 1.0) = {pse:.3f} ≤ 0.385. "
        f"δ = 30,000 × 1.2 × 10⁻⁵ × 130 = {fx['free_thermal_growth_mm']:.3f} mm. "
        f"S_A = 1.25 × 138 + 0.25 × 130 = {fx['allowable_stress_range_mpa']:.3f} MPa. "
        "3 E D δ = 3 × 200 × 10⁹ × 0.1683 × 0.0468 = 4.725864 × 10⁹ N; "
        f"L_req = √[4.725864 × 10⁹ / (205 × 10⁶)] ≈ {leg_limit:.6f} m. "
        f"Use at least {leg_min:.3f} m. "
        f"6 m leg: S = 4.725864 × 10⁹/36 = {fx6['bending_stress_range_mpa']:.3f} MPa, "
        f"utilisation {fx6['utilisation']:.4f}. "
        f"3 m leg: S = 4.725864 × 10⁹/9 = {fx3['bending_stress_range_mpa']:.3f} MPa, "
        f"utilisation {fx3['utilisation']:.4f} &gt; 1. "
        "d = 168.3 − 2 × 7.110 = 154.08 mm, I = π(0.1683⁴ − 0.15408⁴)/64 m⁴. "
        f"The anchor force 12 E I δ/ℓ³ is {fx6['anchor_force_kn']:.3f} kN on the 6 m leg "
        f"and {fx3['anchor_force_kn']:.3f} kN on the 3 m leg. Under uniform heating, "
        "resultant movement y = 24,000 × 1.2 × 10⁻⁵ × 130 = 37.44 mm. "
        f"The assumed criterion gives 168.3 × 37.44/(30 − 24)² = {fx['simplified_criterion_value']:.3f} "
        "&lt; 213.2 mm²/m². The formal-analysis flag reflects this criterion alone. "
        "The 3 m leg still fails at δ = 46.8 mm.</p>"
        f"<p>[H19] Wall with Sh = 130 MPa: t = 2 × 168.3/[2(130 + 2 × 0.4)] mm = {fq['pressure_thickness_mm']:.3f} mm; ordered (t + 1.500)/0.875 = {fq['required_nominal_thickness_mm']:.3f} mm. t_a = 4.721 mm; MAWP = 2 × 130 × 4.72125/(168.3 − 0.8 × 4.72125) MPa = {fq['mawp_barg']:.2f} bar g. Growth 30 × 1.2 × 10⁻⁵ × 130 m = {fq['thermal_growth_mm']:.3f} mm; S_A = 1.25 × 138 + 0.25 × 130 = {fq['allowable_displacement_stress_range_mpa']:.3f} MPa (f = 1 assumed, cycles not given). Two equal 6 m legs carry one force: S_max = 3 Ea D δ L/(2L³) = 3 × 200 000 × 168.3 × 46.8/(2 × 6000²) MPa = {fq['leg_bending_stress_mpa']:.3f} MPa, utilisation {fq['displacement_stress_utilisation']:.4f}; required leg √(3 Ea D δ/(2 S_A)) = {fq['required_leg_length_m']:.3f} m; anchor force 12 Ea I δ/(2L³) = {fq['anchor_force_kn']:.3f} kN with I = π(168.3⁴ − 154.08⁴)/64 mm⁴; fully restrained Ea A α ΔT = {fq['fully_restrained_force_kn']:.3f} kN. The loop returns the run to the anchor line, so U = 30 m and L − U = 12 m: eq. (16) 168.3 × 46.8/12² = {fq['eq16_value']:.3f} ≤ K1 = 208 000 × 205/200 000 = {fq['eq16_limit']:.3f}.</p>"
        f"<p>[H20] Seawater line: A = π × 0.2²/4 = 0.0314159 m², Q = 200/3600 m³/s, V = Q/A = {fw['velocity_m_s']:.4f} m/s; Re = V D/ν = {fw['velocity_m_s']:.4f} × 0.2/1.19 × 10⁻⁶ = {fw['reynolds']:.0f}; ε/D = 2.3 × 10⁻⁴. Colebrook-White 1/√f = −2 log₁₀(ε/(3.7D) + 2.51/(Re √f)), solved by bisection: f = {fw['friction_factor']:.6f}. Swamee-Jain f = 0.25/[log₁₀(ε/(3.7D) + 5.74/Re⁰·⁹)]² = {fw['swamee_jain_friction_factor']:.6f}. Velocity head V²/(2g) with g = 9.80665 m/s²; friction head f L/D × V²/(2g) = {fw['friction_head_m']:.4f} m, minor head 3.5 × V²/(2g) = {fw['minor_head_m']:.4f} m, total with the 4 m rise {fw['total_head_m']:.4f} m; Δp = ρ g h = 1025 × 9.80665 × {fw['total_head_m']:.4f}/1000 = {fw['total_pressure_drop_kpa']:.3f} kPa.</p>"
        f"<p>[H21] Ballast duty: time = 1200/(2 × 200) = {br['time_h']:.3f} h, and flow per pump for 4 h = 1200/(2 × 4) = {bt['pump_flow_m3_h']:.3f} m³/h. Suction: the H20 line at 200 m³/h gives V = {bs['suction_velocity_m_s']:.4f} m/s and a loss (f L/D + K) V²/(2g) = {bs['suction_loss_m']:.4f} m. NPSHa = (101 325 − 2000)/(1025 × 9.80665) + 1.5 − {bs['suction_loss_m']:.4f} = {bs['npsha_m']:.4f} m; margin {bs['npsha_m']:.4f} − 3 = {bs['margin_m']:.4f} m.</p>"
        f"<p>[H22] Fire area: deluge 500 × 10 × 60/1000 + 200 × 12.5 × 60/1000 = 300 + 150 = {fwd['deluge_flow_m3_h']:.3f} m³/h; hydrants 2 × 50 = {fwd['hydrant_flow_m3_h']:.3f} m³/h; demand {fwd['demand_m3_h']:.3f} m³/h. Equal paths carry equal flow, {fwd['demand_m3_h']:.3f}/2 = {fr['path_a_flow_m3_h']:.3f} m³/h: A = π × 0.3²/4 = 0.0706858 m², V = {fr['path_a_velocity_m_s']:.4f} m/s, Re = V × 0.3/1.19 × 10⁻⁶, ε/D = 1.533 × 10⁻⁴, Colebrook-White f by bisection, loss (f × 150/0.3 + 2) V²/(2g) = {fr['head_loss_m']:.4f} m. Pump discharge 700 + 1025 × 9.80665 × ({fr['head_loss_m']:.4f} + 20)/1000 = {fwd['pump_discharge_pressure_kpa']:.3f} kPa; head {fwd['pump_discharge_pressure_kpa']:.3f} × 1000/(1025 × 9.80665) = {fwd['pump_head_m']:.3f} m.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H12 at relative tolerance 1e-9, and checks the F1 probe, the 304.1.2(b) refusal and the F2 refusal. A negative control regenerates a consistent report with a wrong TDH and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back. The F1 regression is in <code>tests/process_piping/test_hazen_williams_tiny_flow_7112.py</code>; the F2 regression is in <code>tests/process_piping/test_line_sizing_string_schedules_7112.py</code>; the F3 and F4 regressions are in <code>tests/process_piping/test_reverse_osmosis_overflow_7112.py</code>. H13 and the F3 and F4 refusals are checked by the same report test. The F5 and F6 regressions are in <code>tests/process_piping/test_b31_wall_inputs_7112.py</code>; H14 and the F5 and F6 refusals are checked by the report test. The F7 to F9 regressions are in <code>tests/process_piping/test_flange_rating_inputs_7112.py</code>; H15, H16 and the F7 to F9 refusals are checked by the report test, and H17 by the same test and the Net1 regression. The F11 regression is in <code>tests/process_piping/test_npsh_overflow_7112.py</code>; the F11 refusals are checked by the report test. The F12 regression is in <code>tests/process_piping/test_bolting_overflow_7112.py</code>; the F12 refusals are checked by the report test. The F13 regression is in <code>tests/process_piping/test_line_sizing_overflow_7112.py</code>; the F13 refusals are checked by the report test. The F14 regression is in <code>tests/process_piping/test_pressure_overflow_7112.py</code>; the F14 refusals are checked by the report test. H18 and the F15 to F17 refusals are checked by <code>tests/reporting/test_process_piping_flexibility_report_7112.py</code>, kept apart from the report test because that file is a bound source; the F15 to F17 regressions are in <code>tests/process_piping/test_pipe_flexibility_legs_7112.py</code>. H19 is checked by <code>tests/reporting/test_process_piping_flexibility_screen_report_7112.py</code>, H20 by <code>tests/reporting/test_process_piping_floater_line_report_7112.py</code>, and H22 by <code>tests/reporting/test_process_piping_fire_water_report_7112.py</code>.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed). <code>pipe_head_loss</code> on a Hazen-Williams pipe divides the friction head by L/D × V²/(2g) to report an equivalent Darcy factor. At Q = 10⁻¹⁷⁰ m³/s the velocity head underflows to zero and the call raised <code>ZeroDivisionError</code>. The factor is now NaN in that case, as the docstring already states for zero flow; the head loss and slope are unchanged. Revision H: the guard first tested only the velocity head, but the divisor is L/D × V²/(2g). For a pipe shorter than its diameter (L = 0.05 m, D = 0.1 m, Q = 7 × 10⁻¹⁶⁴ m³/s) a subnormal velocity head times L/D rounded to zero and still raised <code>ZeroDivisionError</code>. For L/D = 1000 and Q = 10⁻¹⁶³ m³/s the subnormal divisor gave f 16.4 % below the closed form. At the top of the range, Q = 10¹⁵² m³/s with L/D = 1000 gives a velocity head of 8.27 × 10³⁰⁶ m and an infinite divisor, and f was 0.0. The factor is now NaN unless the velocity head and the divisor are both finite and at least the smallest normal float, 2.2 × 10⁻³⁰⁸.</p>"
        "<p>F2 (fixed). <code>size_line</code> accepted <code>schedules=\"40\"</code> because a string is a sequence of one-character strings. The schedules \"4\" and \"0\" are not in the catalog, every NPS was skipped and the call raised \"no candidate meets supplied criteria; \" with no reason, which reads as a velocity or pressure-budget failure. A bare string is now refused with a message that names the tuple form; tuples are unchanged.</p>"
        f"<p>F3 (fixed). Every input of <code>ro_stage</code> and <code>osmotic_pressure_pa</code> raised <code>OverflowError: int too large to convert to float</code> for an integer of 10⁴⁰⁰, so a caller that catches <code>ValueError</code> missed it. Now: <code>{_escape(ro['f3_huge_integer'])}</code>.</p>"
        f"<p>F4 (fixed). Finite inputs that overflow were returned as results: a feed concentration of 10³⁰⁶ mol/m³ gave infinite feed and concentrate osmotic pressures, and the roundoff rule then reported the net and exit driving pressures as exactly 0.0 instead of refusing; a 10⁻³²⁰ m² membrane gave an infinite flux and specific flux with <code>feasible=True</code>. Now: <code>{_escape(ro['f4_osmotic_overflow'])}</code>; <code>{_escape(ro['f4_flux_overflow'])}</code>.</p>"
        f"<p>F5 (fixed). The shared scalar checks <code>positive</code> and <code>nonnegative</code> in <code>_basis</code> called <code>math.isfinite</code> on the raw input, which raised <code>OverflowError: int too large to convert to float</code> for an integer of 10⁴⁰⁰. Every module of the package that uses them, <code>b31_wall_thickness</code> among them, therefore raised an exception a caller catching <code>ValueError</code> missed. Now: <code>{_escape(bw['f5_huge_integer'])}</code>.</p>"
        f"<p>F6 (fixed). <code>compare_b31_wall_thickness</code> read the fields of each supplied code block without checking its type, so a tuple for <code>b31_4</code> or a string for <code>b31_1</code> raised <code>AttributeError</code>. Now: <code>{_escape(bw['f6_wrong_block'])}</code>.</p>"
        f"<p>F7 (fixed). <code>rating_table_from_mapping</code> converted each class key with <code>int()</code>, so a key of 150.5 became Class 150, True became Class 1 and −150 was kept: a typing error in a user table relabelled a rating without a message. Keys are now positive integers, given as 150, 150.0 or \"150\"; a class given twice is refused. Now: <code>{_escape(fl['refusals']['f7_fractional_class'])}</code>.</p>"
        f"<p>F8 (fixed). The module's own finite check called <code>math.isfinite</code> on the raw input, so a temperature or table value of 10⁴⁰⁰ raised <code>OverflowError</code>, as F5 did in <code>_basis</code>. Now: <code>{_escape(fl['refusals']['f8_huge_integer'])}</code>.</p>"
        f"<p>F9 (fixed). A class row given as a list or None raised <code>AttributeError</code>. Now: <code>{_escape(fl['refusals']['f9_row_not_mapping'])}</code>.</p>"
        f"<p>F10 (fixed). <code>network_system_curve</code> built a curve from an empty pipe list, a non-<code>Pipe</code> item, a source or sink that no pipe connects, an unhashable node, <code>fluid=None</code> or an unknown friction method; the error came only from <code>head()</code>, as <code>TypeError</code> for an unhashable node and <code>AttributeError</code> for <code>fluid=None</code>. Each is now refused with <code>ValueError</code> when the curve is built. On the Net1 pipes with sink node 99: <code>{_escape(nw['f10_unknown_sink'])}</code>.</p>"
        f"<p>F11 (fixed). <code>npsh_available</code>, <code>check_suction</code> and <code>total_dynamic_head</code> raised <code>OverflowError</code> for an integer too large for a float (a height, elevation or pressure of 10⁴⁰⁰), for a velocity of 10²⁰⁰ (<code>float ** 2</code>) and in <code>check_suction</code> for an infinite NPSHa (<code>Fraction(inf)</code>); a density of 10⁻³⁰⁵ or 10⁻³²⁰ kg/m³ returned an infinite NPSHa or TDH. Each is now refused with <code>ValueError</code>; a head that overflows is never returned. Surface height 10⁴⁰⁰ m: <code>{_escape(data['f11_refusals']['npsha_huge_height'])}</code>. Destination velocity 10²⁰⁰ m/s: <code>{_escape(data['f11_refusals']['tdh_huge_velocity'])}</code>.</p>"
        f"<p>F12 (fixed). <code>check_bolt_up</code> multiplied the integer bolt count into the assembly load, so a bolt count of 10⁴⁰⁰ raised <code>OverflowError</code>. Finite inputs whose results overflow returned infinite values and judged them against their limits: a subnormal gasket contact area of 5 × 10⁻³²⁴ m² gave an infinite assembly and residual gasket stress (the seating check passed on it), 10¹⁰ bolts at 10³⁰⁰ Pa gave a finite load but an infinite gasket stress, and a pressure of 10³⁰⁰ Pa with m = 10¹¹ gave an infinite Wm1. Each is now refused with <code>ValueError</code>; the H16 joint is unchanged. Bolt count 10⁴⁰⁰: <code>{_escape(bo['f12_huge_bolt_count'])}</code>. Gasket area 5 × 10⁻³²⁴ m²: <code>{_escape(bo['f12_subnormal_gasket_area'])}</code>.</p>"
        f"<p>F13 (fixed). <code>evaluate_line</code> returned non-finite results for finite inputs that overflow and judged the velocity check on them. On the H8 water line, L = 10³⁰⁸ m, K = 10³⁰⁸ or Δz = 10³⁰⁸ m gave an infinite pressure drop, and Q = 10⁻³⁰⁸ m³/s gave 64/Re = 5.1 × 10³⁰² with V² underflowing to zero, so the pressure drop was ∞ × 0 = NaN. A gas density of 10⁻³⁰⁸ kg/m³ overflowed p₁/ρ and gave a NaN outlet velocity, and C = 10³⁰⁸ gave an infinite erosional velocity. <code>size_line</code> passed the infinite pressure drop through when no pressure budget was set and selected NPS 4. Each is now refused with <code>ValueError</code>, so <code>size_line</code> rejects the candidate with that reason; H8 to H12 are unchanged. L = 10³⁰⁸ m: <code>{_escape(data['line_sizing']['f13_refusals']['long_line'])}</code>. Q = 10⁻³⁰⁸ m³/s: <code>{_escape(data['line_sizing']['f13_refusals']['tiny_flow'])}</code>.</p>"
        f"<p>F14 (fixed). <code>hydrotest_pressure</code> squared the outer and inner radii for the elastic yield screen without a range check. A 10²⁰⁰ m pipe with a 10¹⁹⁹ m wall overflowed r<sub>o</sub>², so both yield pressure limits were NaN; <code>min()</code> passed over the NaN and the full 1.5P target was reported with <code>reduced_for_yield</code> false, so the yield screen was skipped. A 10⁻³⁰⁰ m pipe underflowed r<sub>i</sub>² to zero and raised <code>ZeroDivisionError</code>, and a 10⁻¹⁶⁰ m pipe gave a subnormal square and a limit 0.1 % low. A design allowable of 10⁻³²⁰ Pa overflowed S<sub>t</sub>/S and returned an infinite required pressure. <code>pressure_thickness</code> raised <code>ZeroDivisionError</code> when S × E underflowed to zero. Each is now refused with <code>ValueError</code>; the revision B wall and both test walls are unchanged. D = 10²⁰⁰ m: <code>{_escape(data['pressure']['f14_refusals']['huge_pipe'])}</code>. S × E underflow: <code>{_escape(data['pressure']['f14_refusals']['underflowing_se'])}</code>.</p>"
        "<p>F15 (fixed). A leg length of 10⁻²⁰⁰ m is a normal float. Its square L² rounded "
        "to zero and <code>guided_cantilever_leg</code> raised <code>ZeroDivisionError</code> "
        "in the bending stress. A length of 10⁻¹⁶⁰ m gave a subnormal L² and lost precision. "
        f"Both now give <code>{_escape(ofx['f15_subnormal_leg'])}</code>.</p>"
        "<p>F16 (fixed). A leg of 10³⁰⁰ m overflowed L² in the bending stress before the "
        "anchor force calculation. A separate leg of 10¹¹⁰ m overflowed L³ in the anchor "
        "force after L² remained finite. Both raised <code>OverflowError</code>. "
        f"The respective refusals are now <code>{_escape(ofx['f16_huge_leg'])}</code> "
        f"and <code>{_escape(ofx['f16_cube_overflow'])}</code>.</p>"
        f"<p>F17 (fixed). <code>screen_flexibility</code> converted each item of <code>leg_lengths_m</code> with <code>float()</code> before the positive check, so the string \"6\" was iterated into one 6 m leg, \"60\" would have been read as legs of 6 m and 0 m, and <code>[True]</code> became a 1 m leg. F2 refused the same string form in <code>size_line</code>. A string is now refused whole and each leg is checked before conversion: <code>{_escape(ofx['f17_string_legs'])}</code>; <code>{_escape(ofx['f17_bool_leg'])}</code>. The H18 run is unchanged.</p>"
        "<p>NOT_EVALUATED: real ASME B16.5 ratings (the module takes them as user input, and the synthetic table here is not one), the B16.5-2013 paragraph numbers and the 'Min. to 100 F' lowest-row rule of later editions against publisher copies; gasket m, y and stress limits, bolt strengths, nut factors, retained-load fractions and the PCC-1-2019 and BPVC VIII-1 Appendix 2 clause numbers against publisher copies or a gasket maker's data; flange rotation, operating bolt stress and joint fatigue, which <code>check_bolt_up</code> does not evaluate. The B31.1, B31.4 and B31.8 equation forms, design-factor limits and the SMTS/3.5 and SMTS/3 stress bases against publisher copies of a named edition (the module records 'edition not checked'); the omission of the mill tolerance for B31.4 and B31.8 against those codes; the Colebrook-White and Swamee-Jain factors against a published Moody chart point (covered by the module tests, not repeated here); NPSHr and the required ratio against a pump maker's data or a Hydraulic Institute edition; the B31.3 clause numbers, the 0.385 boundary and the removal of the S_T/S cap of 6.5 in the 2024 edition against the publisher copy (the module records the cap removal as an assumption); allowable stresses, quality factors and Y for a real material; the ASHRAE 2017 Table 22 bounds and the API RP 14E eq. (2.14) constant against the publisher copies (the module records their locators); constant-viscosity, constant-Z gas flow against a compressible-flow reference; noise, solids and two-phase pressure drop, which the module does not model; the network solver against published loop results (Net1 is checked against an EPANET 2.2 run, H17); physical validation against measured head loss; the ideal van 't Hoff osmotic pressure against measured seawater or brine values, concentration polarisation, the temperature correction of permeability, scaling limits and multi-stage arrays (the module does not model these). For the pipe flexibility screen: the B31.3 302.3.5(d) and 319.4.1 clause numbers, eq. (1a) to (1c) and the K1 constant against the publisher copy; the guided-cantilever form against a published piping-flexibility example; bend flexibility and stress intensification factors, growth shared between legs, the sustained stress S_L and the 1.2 maximum of f, which the screen does not evaluate or takes from a secondary source; allowables, modulus and expansion coefficient for a real material; and any stress-analysis program result.</p>",
        "<p>NOT_EVALUATED for the network solver: Net1 with its pump curve and tank (the solver has no pumps, tanks or fixed-head nodes other than the reference node), extended-period runs, Darcy-Weisbach networks against a published Colebrook loop example, and any measured network data.</p>",
        f"<ul><li>[H] {kit.source_link(PACKAGE + '/hydraulics.py')}: Darcy-Weisbach, Colebrook-White, Swamee-Jain, Hazen-Williams and Hardy Cross.</li>"
        f"<li>[N] {kit.source_link(PACKAGE + '/npsh.py')}: pump suction energy balance and total dynamic head.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/pressure.py')}: ASME B31.3-2024 304.1.1, 304.1.2(a) eq. (3a), 304.1.2(b), 345.4.2 eq. (24) and 345.2.1(a), as the module cites them; public corroboration LANL VAR-2010-001 section 3.3 (B31.3-2008).</li>"
        f"<li>[L] {kit.source_link(PACKAGE + '/line_sizing.py')}: continuity, Darcy-Weisbach, Swamee and Jain (1976) ASCE 102(5) 657-664, ASHRAE Fundamentals 2017 Ch. 22 Table 22 (water bounds), API RP 14E 1991 2.5(a) eq. (2.14), isothermal momentum per fluids 1.3.1, as the module cites them; B36.10M catalog dimensions from <code>materials.line_pipe</code>.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/reverse_osmosis.py')}: recovery, salt balance, ideal van 't Hoff osmotic pressure and the mid-stage and exit driving pressures, as the module docstring states.</li>"
        f"<li>[B] {kit.source_link(PACKAGE + '/b31_wall_thickness.py')}: the B31.1, B31.3, B31.4 and B31.8 straight-pipe internal-pressure forms as the module docstring states them; B31.1, B31.4 and B31.8 editions not checked.</li>"
        f"<li>[F] {kit.source_link(PACKAGE + '/flange_rating.py')}: ASME B16.5-2013 2.1 and 2.4, p. 2; 2.6, pp. 2-3; 8.2.2, p. 14, as the module cites them (rules only; ratings are user input).</li>"
        f"<li>[J] {kit.source_link(PACKAGE + '/bolting.py')}: ASME PCC-1-2019 sections 8, 11 and 12 and Appendix O (O-7 to O-9); ASME BPVC VIII-1-2023 Appendix 2, 2-5(c); ESA/FSA 009/98 (1998) 6.7, as the module cites them.</li>"
        "<li>[E] EPANET Example Network 1, <code>example-networks/Net1.inp</code>, OpenWaterAnalytics/EPANET on GitHub (branch dev, retrieved 2026-12-25), sections [JUNCTIONS] and [PIPES]; EPANET 2.2 solution through wntr 1.5.0 in <code>tests/process_piping/data/epanet_net1_reference.json</code>, regenerated by <code>tests/process_piping/data/epanet_net1_reference.py</code>.</li>"
        f"<li>[X] {kit.source_link(PACKAGE + '/pipe_flexibility.py')}: ASME B31.3-2024 clause references and applicability assumed pending edition verification (304.1.2(a) eq. (3a), 302.3.5(d) eq. (1a) and (1b), 319.2.3 and 319.4.1). Fixed-guided beam M = 6 E I δ/L², as the module cites them (K1 is caller input).</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/_basis.py')}: public citation register and scalar checks.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        f"<li>[Y] {kit.source_link(PACKAGE + '/flexibility_screen.py')}: ASME B31.3-2024 304.1.2(a) eq. (3a) through pressure_thickness, 302.3.5(d) eq. (1a) and 319.4.1(c) eq. (16) (edition not checked, U and SI limit, cycle curve and 138 MPa displacement cap assumed), and the Kellogg (1956) guided cantilever, as the module cites them.</li>"
        f"<li>[Z] {kit.source_link(PACKAGE + '/floater_screen.py')}: Darcy-Weisbach through process_piping.hydraulics with Colebrook-White, and Swamee and Jain (1976), J. Hydraulics Div. 102(5), 657-664, as the module cites them (K and the velocity limit are caller inputs).</li>"
        "<li>[H1] to [H22]: hand calculations and the cross-solver check in section 5.</li></ul>"
        "<h3>Continual improvement</h3><p>Extend the printed-size checks to the other worked "
        "cases and verify each screening assumption against the applicable edition.</p>",
    ]


def build(scratch, output_dir):
    """Build into a directory path using a scratch path outside the checkout.

    Git must hold every bound file at the reviewed revision.
    """
    reviewed = {}
    for source in kit.all_sources(SPEC):
        shown = kit._git("show", f"{SPEC.reviewed_revision}:{source}")
        if shown.returncode:
            raise RuntimeError(f"Cannot read reviewed source {source} at {SPEC.reviewed_revision}")
        reviewed[source] = hashlib.sha256(shown.stdout).hexdigest()

    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)

    # Keep the reviewed main baseline separate from the current source digests.
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    manifest["reviewed_sources"] = reviewed
    manifest["changed_since_review"] = sorted(
        p for p, digest in reviewed.items() if manifest["sources"][p] != digest
    )
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
