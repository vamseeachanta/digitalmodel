# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the power module report (#7106): microgrid droop control core
(revisions A and B), analysis/load_flow (revision C) and
microgrid/bess_controller (revisions D and E); revision G adds the droop
no-load setting (F7); revision H completes F7 with isochronous saturation;
revision I reviews protection/fault_current against a published example;
revision J fixes F14 (the rating check uses within_limit); revision K
completes F10 with PV reactive limits in the load flow; revision L reviews
microgrid/island_detector and fixes F15 and F16; revision M reviews
protection/relay_coordination and fixes F17 and F18; revision N reports
the 30,000 A rating as unresolved between the fault estimate and the
infinite-bus bound (FIX 028); revision O reviews protection/arc_flash
(Lee path by hand) and records F19; revision P reviews
commissioning/test_sequence_validator and records F20; revision Q reviews
microgrid/microgrid_ems, fixes F21 and records F22; revision R reviews
protocols/iec61850_goose, fixes F24 and records F23; revision S reviews
datacenter/topology and datacenter/validator and fixes F25; revision T
reviews datacenter/critical_power_capacity. Revision U closes F20 and F22;
revision V reviews npv, irr and payback_year of datacenter/campus_economics
and records F26; revision W reviews its cash_flows and breakeven_revenue;
revision X reviews its sensitivity and the delay and later-generation paths of
cash_flows and records F27 and F28; revision Y reviews its load_inputs, base_case,
run and main on a synthetic table, checks the arithmetic stated in the cited
table copy, and fixes F29."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/power"
MODULE = "microgrid/droop_control"
MODULE_C = "analysis/load_flow"
MODULE_D = "microgrid/bess_controller"
MODULE_I = "protection/fault_current"
MODULE_L = "microgrid/island_detector"
MODULE_M = "protection/relay_coordination"
MODULE_O = "protection/arc_flash"
MODULE_P = "commissioning/test_sequence_validator"
MODULE_Q = "microgrid/microgrid_ems"
MODULE_R = "protocols/iec61850_goose"
MODULE_S = "datacenter/topology"
MODULE_S2 = "datacenter/validator"
MODULE_T = "datacenter/critical_power_capacity"
MODULE_V = "datacenter/campus_economics"
FAULT_SOURCE = "https://iaeimagazine.org/magazine/topics/short-circuit-calculations"
OUT = "docs/reports/modules/power"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the power package core, microgrid droop "
        "control: code review, hand-calculated worked example and a load sweep. "
        "Four fail-opens are fixed. A NaN load returned 0 kW served with 0 kW "
        "unserved. A non-isochronous 0 % droop generator carried nothing while "
        "its rating counted as capacity (1500 kW load, 1000 kW served, 0 kW "
        "unserved). The droop-only solver returned the midpoint of the next "
        "interval instead of the converged point (1500 kW capacity served "
        "1492.45 kW at full load). A NaN target split gave a 10 % droop, and "
        "splits not summing to 1 were accepted."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Independent review corrected the positive infinity history and the "
        "zero-droop replay. The solver rejects invalid records, inconsistent "
        "nominal frequencies, negative loads and unconverged balances. "
        "Recommendations preserve the split or raise an error. The sweep "
        "adds 1450 kW to check operation with only B below rating."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": (
        "Adds analysis/load_flow: public API inventory and a lossless two-bus "
        "case solved in closed form, swept from 1 pu to past the 5 pu transfer "
        "limit. A branch to a bus not in the network was accepted and the solve "
        "raised KeyError, and a branch with both ends on one bus was accepted "
        "and reported a flow (F8). NaN and infinite bus and branch numbers "
        "passed the existing checks, so the solve ran on NaN (F9). Both are "
        "now refused with ValueError."
    ),
}, {
    "revision": "D", "date": "2026-12-26",
    "change": (
        "Adds microgrid/bess_controller: public API inventory, the SOC "
        "derating limits worked by hand at ten SOC values and a clamp-then-step "
        "example. A NaN SOC passed both range checks, and zero capacity, "
        "negative or infinite power and SOC limits outside 0 to 1 were accepted "
        "(F11). A NaN request returned a NaN setpoint, a NaN step set SOC to "
        "soc_max and a negative time step was accepted (F12). Both are now "
        "refused with ValueError. update_soc clamps SOC without reporting the "
        "energy beyond the limit (F13, open)."
    ),
}, {
    "revision": "E", "date": "2026-12-26",
    "change": (
        "Fixes F13: update_soc clamped SOC to its limits and returned nothing, "
        "so the energy beyond soc_min or soc_max was lost without a report. It "
        "now returns the energy actually delivered in kWh (positive = "
        "discharge); 50 kW for 2 h from 0.50 SOC returns 40 kWh against the "
        "100 kWh asked."
    ),
}, {
    "revision": "F", "date": "2026-12-27",
    "change": (
        "Fixes F10 in part: a non-converged load flow returned the last iterate "
        "as bus and branch values; it now returns none. Each bus result now "
        "compares the solved voltage with v_min_pu and v_max_pu (inclusive) and "
        "reports v_status low, high or ok, and the result lists the violating "
        "buses; at 3 pu the 0.948683 pu load bus is low against a 0.95 pu "
        "floor. PV reactive limits are still not applied (F10, open)."
    ),
}, {
    "revision": "G", "date": "2026-12-27",
    "change": (
        "Fixes F7 in part: GovernorDroop takes an optional no_load_freq_hz that "
        "shifts the droop line, P = rated (f_nl - f) / (f_nom droop/100). Unset, "
        "it is the nominal frequency and every earlier result is unchanged. A "
        "1000 kW, 5 % unit set to 61.5 Hz carries 500 kW at 60 Hz; with an "
        "isochronous unit it carries 500 kW of a 1200 kW load, and at 300 kW the "
        "isochronous unit unloads to 0 kW and the island runs at 60.6 Hz. Demand "
        "above isochronous capacity in a mixed group is still unserved (F7, open)."
    ),
}, {
    "revision": "H", "date": "2026-12-27",
    "change": (
        "Completes F7: isochronous saturation. A mixed group reported demand "
        "above the isochronous rating as unserved at nominal frequency, with "
        "droop capacity to spare (500 kW isochronous and a 1000 kW, 5 % droop "
        "unit at 1200 kW: 700 kW unserved). The isochronous units now run at "
        "their ratings and the droop units carry the excess at a lower "
        "frequency: 700 kW at 60 - 3 x 0.7 = 57.9 Hz, or 59.4 Hz with the droop "
        "unit set to 61.5 Hz. Load within the isochronous rating is unchanged."
    ),
}, {
    "revision": "I", "date": "2026-12-27",
    "change": (
        "Adds protection/fault_current: public API inventory and the IAEI July/August "
        "2018 worked example by hand (1500 kVA, 5.75 %, 480 V on a 13.2 kV, 6740 A "
        "source): 1804.220 A full load, 0.973 % source impedance and 26,835 A at the "
        "bus, against 26,845 A published from rounded intermediates; 31,378 A on an "
        "infinite bus. No code change; one open finding (F14)."
    ),
}, {
    "revision": "J", "date": "2026-12-27",
    "change": (
        "Fixes F14: fault_current_point_to_point set rating_satisfied from "
        "margin >= 0, so a rating one floating-point step below the computed "
        "26,834.880 A read as failing. The check now uses common.limits.within_limit "
        "(equality to 1e-9 relative), as other code checks in the repository do; a "
        "rating 1e-6 relative below the current still fails. The reported margin "
        "is unchanged."
    ),
}, {
    "revision": "K", "date": "2026-12-27",
    "change": (
        "Completes F10: PV reactive limits. A Bus takes optional q_min_pu and "
        "q_max_pu; a PV bus whose generator would leave them is held at the "
        "limit as a PQ bus and the load flow is solved again (MATPOWER "
        "pf.enforce_q_lims). A PV bus held at 1 pu through x = 0.1 pu with a "
        "0.5 pu reactive load and q_max 0.3 pu now solves to 0.979583 pu, "
        "(1 + 0.92^0.5) / 2 by hand, with 0.3 pu from its generator. Bus results "
        "add q_gen_pu and q_limit, and the result lists the held buses. Without "
        "limits every earlier result is unchanged."
    ),
}, {
    "revision": "L", "date": "2026-12-27",
    "change": (
        "Adds microgrid/island_detector: public API inventory, a four-sample "
        "least-squares ROCOF of -0.95 Hz/s and a 350 to 10 degree vector shift of "
        "20 degrees by hand. compute_rocof counted every timestamp but zip paired "
        "only as many as the shorter list, so unequal lists gave a wrong slope "
        "(F15: three times against two frequencies). A NaN frequency or angle "
        "gave a NaN ROCOF or shift, which never reaches a threshold, and equal "
        "timestamps returned 0 Hz/s, so a bad record read as no trip (F16). "
        "Each is now refused with ValueError. The slope is now taken on centred "
        "samples, so distinct times near 1e9 s no longer divide by zero. Other valid inputs "
        "give the same results to rounding."
    ),
}, {
    "revision": "M", "date": "2026-12-27",
    "change": (
        "Adds protection/relay_coordination: public API inventory and a very-inverse "
        "grading case by hand on the module's equation, 0.689081 s downstream "
        "(M = 10, TDS 1) and 2.616167 s upstream (M = 5, TDS 2) at 2000 A, a "
        "margin of 1.927086 s. coordination_check accepted a negative or NaN "
        "min_margin_s, so with -2 s a pair whose upstream relay trips 1.5 s "
        "before the downstream relay passed (F17). DifferentialRelay accepted a "
        "NaN or infinite minimum operate current and a negative or NaN restraint "
        "current, and OvercurrentRelay a zero, negative or NaN instantaneous "
        "pickup (F18). Each is now refused with ValueError. Valid inputs give "
        "the same results."
    ),
}, {
    "revision": "N", "date": "2026-12-27",
    "change": (
        "fault_current_point_to_point no longer passes a rating that lies between "
        "the equal-angle estimate and the infinite-bus bound, because the unknown "
        "utility angle could raise the current above the estimate (FIX 028). The "
        "assumed 30,000 A rating lies between 26,834.880 A and 31,377.732 A, so "
        "rating_satisfied is now null (unresolved) with a warning. The margin of "
        "3,165.120 A and every current are unchanged."
    ),
}, {
    "revision": "O", "date": "2026-12-27",
    "change": (
        "Adds protection/arc_flash: public API inventory and the Ralph Lee (1982) case "
        "by hand, 34.5 kV, 20 kA, 0.1 s at 914.4 mm: 176.765 J/cm2 (42.248 cal/cm2) and "
        "a 5425.60 mm boundary at 1.2 cal/cm2, within 1e-4 of the Inshaw and Wilson "
        "(2004) cal/cm2 form. The open-air dispatcher above 15 kV returns the same "
        "value. F19 is recorded open: the Lee interface accepts a working distance "
        "below the dispatcher's 305 mm floor. The IEEE 1584-2018 VCB path is not "
        "evaluated. No code change and no published value change."
    ),
}, {
    "revision": "P", "date": "2026-12-27",
    "change": (
        "Adds commissioning/test_sequence_validator: public API inventory, the FAT "
        "sequence with one subsystem worked by hand (six steps, each depending on the "
        "one before) and the inclusive resistance criterion of FAT-001, R >= 100 MOhm: "
        "0.1 GOhm (1e8 ohm) passes at the limit, and a stated pass at 99.9 MOhm is "
        "judged a fail with a critical punch item. F20 is recorded open: two results "
        "for one step are both counted with no error (1 passed, 1 failed and 5 not run "
        "for 6 steps). The template criteria are not traced to a cited standard. No "
        "code change and no published value change."
    ),
}, {
    "revision": "Q", "date": "2026-12-28",
    "change": (
        "Adds microgrid/microgrid_ems: public API inventory and the merit-order dispatch "
        "worked by hand on a PV, BESS and diesel fleet at 600 kW (300, 50 and 250 kW "
        "grid-connected; 300, 20 and 280 kW islanded, where the 0.30 SOC floor leaves "
        "the BESS 20 kW at 0.32 SOC), and one islanded cycle at 900 kW with 180 kW "
        "unserved. Fixes F21: a NaN, infinite, negative, boolean or non-numeric load "
        "is refused with ValueError; a NaN load had dispatched NaN to every asset. "
        "F22 is recorded open: the BESS asset's capacity_kw is not used, so the "
        "controller's power limit governs. No published value change."
    ),
}, {
    "revision": "R", "date": "2026-12-28",
    "change": (
        "Adds protocols/iec61850_goose: public API inventory, the SCL structure of one "
        "publisher worked by hand (appID 0x1, two FCDA entries) and three binding cases. "
        "Fixes F24: validate_binding did not read the subscriber's inputs, so an input "
        "the dataset does not carry passed; each missing input is now listed once as an "
        "issue. F23 is recorded open: a control block with min_time_ms above max_time_ms, "
        "or with a zero or negative time, is accepted, and the module states no rule. "
        "No published value change."
    ),
}, {
    "revision": "S", "date": "2026-12-28",
    "change": (
        "Adds datacenter/topology and datacenter/validator: public API inventory, the "
        "cascaded efficiency and effective capacity of a three-component path worked by "
        "hand (30 kVA against a propagated 80 kVA), SPOF cases and the local tier levels. "
        "Fixes F25: find_spofs counted every listing of a component, so one listed twice "
        "in one path of two was reported as a single point of failure shared by both "
        "paths; each path now counts a component once. No published value change."
    ),
}, {
    "revision": "T", "date": "2026-12-29",
    "change": (
        "Adds datacenter/critical_power_capacity: public API inventory, an N+1 screen of "
        "four 500 kW modules derated 0.8 worked by hand (one lost leaves 1200 kW: 1200 kW "
        "carried, 1300 kW leaves 100 kW short) and the capacity-outage table of three 500 kW "
        "units at q 0.02 (binomial 0.941192, 0.057624, 0.001176, 8e-6; LOLP 0.001184 at "
        "900 kW, 10.372 h a year). No defect found; no published value change."
    ),
}, {
    "revision": "U", "date": "2026-12-29",
    "change": (
        "F20 and F22 fixed. Commissioning rejects duplicate results and checks prerequisite "
        "order. Each battery respects its rating and shares the controller limit. The "
        "30 kW asset now supplies 30 kW instead of 50 kW. Relay grading includes ideal "
        "instantaneous operation. GOOSE checks integer identifiers and dataset references."
    ),
}, {
    "revision": "V", "date": "2026-12-30",
    "change": (
        "Adds npv, irr and payback_year of datacenter/campus_economics: public API inventory "
        "and the flows -100, 60, 60 (USD million) worked by hand (mid-year NPV at 10 % "
        "3.939928, IRR 0.130662 from 60 x^2 + 60 x - 100 = 0, payback 2.667 years). Records "
        "F26 (open): payback_year gives None, not 0, when cumulative cash is never negative. "
        "No module change; no published value change."
    ),
}, {
    "revision": "W", "date": "2027-01-01",
    "change": (
        "Adds cash_flows and breakeven_revenue of datacenter/campus_economics worked by hand for one "
        "synthetic 10 MW block: facility 100 and IT 50 USD million, revenue 40, power 4.38 and other cost "
        "5 a year over a 2-year IT life; tax -17.6, -9.4, 5.224 and 4.024 with 85 % expensed and the rest "
        "over 5 years, the open part taken in the last year; break-even revenue at 10 % 10.206476 USD "
        "million per MW a year from the linear closed form. No module change; no published value change."
    ),
}, {
    "revision": "X", "date": "2027-01-01",
    "change": (
        "Adds sensitivity and the delay and later-generation paths of cash_flows of "
        "datacenter/campus_economics worked by hand on the revision W block: a second IT generation at 0.75 "
        "of the revenue rate (tax -17.6, -9.4, 5.224, -3.576, 2.924, 2.924 USD million), power one year late "
        "(IT in index 2, net 0.6 in index 1) and one year late with the IT already bought (one of two earning "
        "years lost); the six sensitivity rows checked field by field and by NPV at 10 %. Records F27 (open): "
        "with one IT generation the later-contracts row equals the base case. Records F28 (open): a valid "
        "one-year IT life makes sensitivity refuse the whole case. No module change; no published value change."
    ),
}, {
    "revision": "Y", "date": "2027-01-02",
    "change": (
        "Adds load_inputs, base_case, run and main of datacenter/campus_economics, worked by hand on a "
        "synthetic table of the revision W block with comparison inputs: landlord net flows -82.4, 0.6, 11 and "
        "11.6 USD million (NPV at 10 % -61.068), LNG terminal -82.4, 20.6 and 21.8 (-43.531), late-2026 prices "
        "-98.88, -48.72, 33.576 and 35.016 (-84.967, break-even 12.060 USD million per MW a year) and a zero "
        "IRR at a revenue rate of 8.438. Checks the arithmetic stated in ten rows of the cited table copy and "
        "the LNG pre-tax NPV at 8 % of that copy against an annuity closed form. Fixes F29: a non-numeric "
        "value or a list given for a single-valued input raised an error that named no input. No published "
        "value change."
    ),
}]
SOURCES = [
    f"{PACKAGE}/microgrid/droop_control.py",
    f"{PACKAGE}/{MODULE_C}.py",
    f"{PACKAGE}/{MODULE_D}.py",
    f"{PACKAGE}/{MODULE_I}.py",
    "tests/power/protection/test_fault_current_8056.py",
    f"{PACKAGE}/{MODULE_L}.py",
    "tests/power/microgrid/test_island_detector.py",
    "tests/power/microgrid/test_island_inputs_7106.py",
    f"{PACKAGE}/{MODULE_M}.py",
    "tests/power/protection/test_relay_coordination.py",
    "tests/power/protection/test_relay_inputs_7106.py",
    f"{PACKAGE}/{MODULE_O}.py",
    "tests/power/protection/test_arc_flash_lee_8056.py",
    f"{PACKAGE}/{MODULE_P}.py",
    "tests/power/commissioning/test_commissioning_resistance_criterion.py",
    f"{PACKAGE}/{MODULE_Q}.py",
    "tests/power/microgrid/test_microgrid_ems.py",
    "tests/power/microgrid/test_microgrid_ems_inputs_7106.py",
    f"{PACKAGE}/{MODULE_R}.py",
    "tests/power/protocols/test_iec61850_goose.py",
    "tests/power/protocols/test_goose_binding_inputs_7106.py",
    f"{PACKAGE}/{MODULE_S}.py",
    f"{PACKAGE}/{MODULE_S2}.py",
    "tests/power/datacenter/test_topology.py",
    "tests/power/datacenter/test_validator.py",
    "tests/power/datacenter/test_validator_spof_paths_7106.py",
    f"{PACKAGE}/{MODULE_T}.py",
    f"{PACKAGE}/{MODULE_V}.py",
    "tests/power/datacenter/test_campus_inputs_7106.py",
    "tests/power/datacenter/data/ai_campus_economics_inputs.csv",
    "scripts/reports/build_power_module_report.py",
    "tests/reporting/test_power_module_report.py",
    "tests/power/microgrid/test_droop_control.py",
    "tests/power/microgrid/test_droop_inputs_7106.py",
    "tests/power/microgrid/test_droop_no_load_7106.py",
    "tests/power/microgrid/test_droop_iso_saturation_7106.py",
    "tests/power/analysis/test_load_flow.py",
    "tests/power/analysis/test_load_flow_inputs_7106.py",
    "tests/power/analysis/test_load_flow_q_limits_7106.py",
    "tests/power/microgrid/test_bess_controller.py",
    "tests/power/microgrid/test_bess_inputs_7106.py",
    f"{PACKAGE}/analysis/docs/reference-cases.md",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "GovernorDroop": ("Rated power [kW]; droop [%] in [0, 10]; nominal frequency [Hz].", "Settings record; ValueError outside the ranges."),
    "AVRDroop": ("Rated reactive power [kVAR]; droop [%] in [0, 10]; nominal voltage [V].", "Settings record; ValueError outside the ranges."),
    "Generator": ("Identifier; GovernorDroop; AVRDroop; isochronous flag.", "Generator record."),
    "power_at_frequency": ("GovernorDroop; frequency [Hz].", "P = P_r (f_nom - f) / (f_nom d) [kW], clipped to [0, P_r]."),
    "reactive_at_voltage": ("AVRDroop; voltage [V].", "Q = Q_r (V_nom - V) / (V_nom d) [kVAR], clipped to [0, Q_r]."),
    "parallel_load_sharing": ("Generators; load [kW]; nominal frequency [Hz].", "Frequency [Hz], output per generator [kW, % rated], unserved load [kW]."),
    "recommend_droop_settings": ("Generators; target load fractions summing to 1.", "Droop [%] per generator, average 5 %, refused outside [0.01, 10]."),
}
INVENTORY_C = {
    "BusType": ("-", "SLACK, PV or PQ."),
    "Bus": ("Identifier; type; V [pu]; angle [rad]; P, Q generation and load [pu]; V limits [pu].", "Bus record; ValueError on non-finite numbers or bad limits."),
    "Branch": ("End buses; r, x, total charging b [pu]; off-nominal tap.", "Branch record; ValueError on non-finite numbers, zero impedance, tap <= 0 or one bus at both ends."),
    "Network": ("Buses; branches; base [MVA].", "Network record; ValueError on duplicate buses, not one slack or a branch end not in the network."),
    "PowerFlowResult": ("-", "Converged flag, iterations, per-bus V [pu], angle [deg], P, Q injection [pu], per-branch sending P, Q and loss [pu]."),
    "build_ybus": ("Network.", "Complex bus admittance matrix [pu]."),
    "solve_power_flow": ("Network; mismatch tolerance [pu]; iteration cap.", "PowerFlowResult from full Newton-Raphson in polar form."),
}
INVENTORY_D = {
    "BESSController": (
        "Capacity [kWh]; power rating [kW]; initial SOC and SOC limits [0-1].",
        "Controller; max_discharge_kw, max_charge_kw [kW] derated linearly in the 0.05 SOC band, "
        "compute_power_setpoint [kW, + discharge], update_soc. ValueError on invalid numbers."),
}
INVENTORY_I = {
    "FaultCurrentResult": ("-", "Full-load and fault currents [A], source and total impedance [%], source kVA, X/R, rating margin [A], references and warnings."),
    "full_load_current": ("Transformer rating [kVA]; secondary line-to-line voltage [V].", "I_FL = 1000 kVA / (sqrt(3) V_LL) [A], V_LL in volts."),
    "source_percent_impedance": ("Transformer rating [kVA]; primary voltage [V]; utility short-circuit current [A].", "Source impedance on the transformer base [%] and source short-circuit kVA."),
    "fault_current_point_to_point": ("Rating [kVA], %Z, secondary voltage [V]; optional source pair, %R and %X pair, equipment rating [A].", "FaultCurrentResult at the secondary bus; ValueError on half a pair or invalid numbers."),
    "as_dict": ("FaultCurrentResult.", "JSON-serialisable dict for a Deckhand tool port."),
}
INVENTORY_L = {
    "DetectionResult": ("-", "Trip flag, ROCOF [Hz/s], vector shift [deg] and the trip flag of each method."),
    "IslandDetector": (
        "ROCOF threshold [Hz/s], positive; vector shift threshold [deg] in (0, 180].",
        "Detector; compute_rocof (least-squares slope [Hz/s]), compute_vector_shift (smaller angle "
        "[deg], 0 to 180) and detect (trip at or above either threshold). ValueError on invalid numbers."),
}
INVENTORY_M = {
    "RelayType": ("-", "ANSI function: 50, 51 or 87. Stored only; the time functions do not read it."),
    "CurveType": ("-", "Moderately, very or extremely inverse, or definite time."),
    "OvercurrentRelay": (
        "Pickup [A] and time dial, positive and finite; instantaneous pickup [A], positive and finite or None.",
        "Settings; the instantaneous pickup is used only by coordination_check, as an ideal 0 s element. ValueError on invalid numbers."),
    "DifferentialRelay": (
        "Slope [%] in (0, 100]; minimum operate current [A], positive and finite; restraint current [A], "
        "finite and not negative.",
        "Settings only; no operating criterion is computed. ValueError on invalid numbers."),
    "inverse_time_curve": (
        "Fault current and pickup [A], time dial, curve type; fault current above pickup.",
        "Operating time [s], t = TDS (A / ((I / Ip)^p - 1) + B); the time dial in s for definite time."),
    "coordination_check": (
        "Upstream and downstream relays, fault current [A], required margin [s], finite and not negative.",
        "Pass flag, margin, upstream and downstream times [s]."),
    "time_current_intersection": (
        "Two relays, two finite nonnegative bounds [A], finite positive tolerance [A], "
        "nonnegative integer iteration limit.",
        "First detected timed crossing [A, s] by ascending scan and bisection, or None."),
}
INVENTORY_O = {
    "ArcFlashResult": ("-", "Lee result: incident energy [J/cm2 and cal/cm2], boundary [mm], boundary "
                            "energy [J/cm2], IEEE 1584 voltage flag, equation, references, warnings, "
                            "empty review block; ppe_category is None."),
    "arc_flash_incident_energy_lee": (
        "System voltage [kV, line to line], bolted fault current [kA], clearing time [s], working "
        "distance [mm], boundary energy [cal/cm2, default 1.2]; each real, finite and > 0.",
        "E = 2.142e6 V I_bf t / D^2 [J/cm2] and D_B = sqrt(2.142e6 V I_bf t / E_B) [mm]."),
    "as_dict": ("ArcFlashResult.", "JSON-ready dictionary for a Deckhand tool port."),
    "arc_flash_incident_energy": (
        "Bolted fault current [kA], voltage [kV], gap [mm], electrode code, working distance "
        "[mm, >= 305], clearing time [s, or normal and reduced], enclosure [mm, VCB only].",
        "Above 15 kV: the Lee value for VOA or HOA. From 0.208 to 15 kV: the IEEE 1584-2018 VCB "
        "model (not evaluated in this report)."),
}
INVENTORY_Q = {
    "MicrogridEMS": (
        "DER assets (id, type, capacity [kW], marginal cost [$/kWh], priority >= 1, "
        "available); BESSController; IslandDetector.",
        "merit_order_dispatch: kW per asset in (priority, cost) order, the BESS limited by "
        "its rating and the shared controller budget. The update method reports grid "
        "import or unserved load [kW]. Black start needs SOC >= 0.30. "
        "Requires a finite nonnegative real load, SOC within the configured limits "
        "and finite nonnegative discharge."),
}
INVENTORY_R = {
    "LogicalNodeType": ("-", "Seven logical node classes: XCBR, XSWI, CSWI, PTOC, PDIF, MMXU, CILO."),
    "DAType": ("-", "BOOLEAN, INT32, FLOAT32, VISIBLE_STRING, QUALITY or TIMESTAMP."),
    "GOOSEDataAttribute": ("Name; DAType; value.", "One dataset member."),
    "GOOSEDataset": ("Dataset reference; attributes.", "ValueError when there is no attribute."),
    "GOOSEControlBlock": ("Control block and dataset references; app_id; conf_rev; "
                          "max_time_ms and min_time_ms [ms].",
                          "ValueError unless app_id is a Python integer from 0x0000 to 0x3FFF; times not checked."),
    "GOOSEPublisher": ("IED name; access point; logical device; control block; dataset.",
                       "Publisher record."),
    "GOOSESubscriber": ("IED name; subscribed app_id and dataset reference; input names.",
                        "Subscriber record."),
    "LogicalNode": ("LogicalNodeType; instance; description.", "Logical node record."),
    "validate_dataset": ("GOOSEDataset.", "Reports duplicate names and invalid typed values."),
    "validate_binding": ("GOOSEPublisher; GOOSESubscriber.",
                         "Reports missing dataset references, identifier or reference mismatches, and each input "
                         "the dataset does not carry."),
    "generate_scl_structure": ("GOOSEPublisher.",
                               "Nested dict IED > AccessPoint > Server > LDevice > LN0 with "
                               "GOOSEControl (appID as Python hex) and DataSet FCDA list."),
}
INVENTORY_S = {
    "DataCenterPowerPath": ("Path name; components ordered source to load (rated_kva [kVA], efficiency).",
                            "cascaded_efficiency (product of efficiencies); bottleneck_kva (minimum "
                            "rating [kVA]); effective_capacity_kva (bottleneck times cascaded "
                            "efficiency, a local lower bound [kVA]); has_ups; has_sts."),
}
INVENTORY_S2 = {
    "TopologyValidator": ("Paths; optional declared redundancy scheme.",
                          "find_spofs (one path: every component; several paths: each component "
                          "instance in every path); classify_local_tier (local levels 1 to 4, not "
                          "a certified Uptime tier)."),
}
_NOT_REVIEWED_V = " Not reviewed in revision V."
INVENTORY_V = {
    "CampusEconomics": ("IT load [MW]; facility, IT and revenue rates [USD million per MW]; PUE; utilisation; "
                        "power price [USD/MWh]; phasing, blocks, IT life, tax and delay terms.",
                        "One validated case; refuses negative, non-finite or inconsistent inputs." + _NOT_REVIEWED_V),
    "CashFlows": ("-", "Yearly capital, revenue, power, other cost and tax [USD million], with pre-tax and net "
                  "flows." + _NOT_REVIEWED_V),
    "cash_flows": ("One CampusEconomics case.", "Yearly flows until the last IT equipment retires; "
                   "reviewed in revision W, its delay and later-generation paths in revision X."),
    "breakeven_revenue": ("One case; discount rate.", "Revenue rate [USD million per MW a year] with zero "
                          "after-tax NPV, by bisection; reviewed in revision W."),
    "sensitivity": ("One case.", "One change at a time, unfavourable then favourable; reviewed in revision X "
                    "(see F27 and F28)."),
    "load_inputs": ("Path of the cited input table (CSV).", "Values by key; a list is split on ';'; a duplicate "
                    "key or a non-numeric value is refused by name (F29); reviewed in revision Y."),
    "base_case": ("Values from load_inputs.", "The central case of the table: the first 16 fields, whole "
                  "numbers for the year and count inputs, a list for a single-valued input refused by name; "
                  "reviewed in revision Y."),
    "run": ("Values from load_inputs.", "Base case, sensitivities, revenue scan and comparison cases (late-2026 "
            "prices, landlord, LNG terminal); reviewed in revision Y."),
    "main": ("Command-line arguments.", "Prints the run as JSON; reviewed in revision Y."),
    "npv": ("Annual cash flows [USD million], year 1 first; rate > -1.",
            "Present value at the decision date with each flow at mid-year: sum of x_i / (1 + r)^(i + 0.5)."),
    "irr": ("Annual cash flows; search bounds low < high (default -0.5 to 5).",
            "Rate with zero NPV, found on a 0.01 grid and refined by bisection; None without a sign change; "
            "an error when there is more than one root."),
    "payback_year": ("Annual cash flows.",
                     "Years from the decision until cumulative cash turns positive for good, with uniform flow "
                     "inside the year; None when it does not (see F26)."),
}
INVENTORY_T = {
    "critical_power_capacity_screen": (
        "Design IT load [kW]; topology N, N+k, 2N or block_redundant; path or module ratings [kW]; "
        "derating factors in (0, 1]; maintenance mode.",
        "Usable capacity, load per unit, worst single failure and its shortfall [kW]; capacity-view "
        "concurrent maintainability and fault tolerance; single points of failure; warnings."),
    "capacity_outage_table": (
        "Unit ratings [kW]; forced outage probability q in [0, 1] per unit.",
        "Exact table of independent two-state units: capacity out, its probability and the "
        "cumulative probability of that outage or more."),
    "power_path_availability": (
        "Unit ratings [kW]; q per unit; load [kW]; optional reserve count k.",
        "LOLP, availability 1 - LOLP, loss-of-load hours a year (LOLP x 8760), N and whether "
        "N + k serviceable units exist."),
}
INVENTORY_P = {
    "CommissioningPhase": ("-", "FAT, SAT or IST."),
    "TestStep": ("Step id; phase; description; preconditions; action; acceptance criterion; "
                 "step ids it depends on.", "Step record."),
    "TestResult": ("Step id; status pass, fail or not_run; reading as text; notes; timestamp.",
                   "Result record."),
    "PunchItem": ("Step id; description; phase; severity critical, major or minor; action.",
                  "Punch record; ValueError on another severity."),
    "CommissioningSequenceGenerator": (
        "System configuration with an optional list of subsystems.",
        "generate_sequence: five template steps per phase, then one step per subsystem, each "
        "depending on the step before; generate_all_phases; validate_dependencies (unknown ids)."),
    "TestResultsValidator": (
        "Expected sequence; results as records or a CSV file.",
        "validate returns counts and errors. Duplicate step ids raise ValueError. "
        "A pass that misses an inclusive "
        "R >= or R <= limit in Ohm, kOhm, MOhm or GOhm is judged a fail. generate_punch_list: one "
        "critical item per fail; CSV and Markdown export."),
}
# [H] synthetic commissioning case: one subsystem, FAT phase; not a real project.
COMMISSIONING = {"subsystems": ["UPS"], "at_limit": "0.1 GOhm", "below_limit": "99.9 MOhm"}
# [H] synthetic fleet of tests/power/microgrid/test_microgrid_ems_inputs_7106.py; not a real site.
EMS = {"assets": [["diesel", "genset", 400.0, 0.25, 2], ["bess", "bess", 50.0, 0.05, 1],
                  ["pv", "pv", 300.0, 0.0, 1]],
       "bess": {"capacity_kwh": 100.0, "max_power_kw": 50.0, "soc": 0.32, "soc_min": 0.10,
                "soc_max": 0.90},
       "dispatch_load_kw": 600.0, "update_load_kw": 900.0, "f22_bess_asset_kw": 30.0}
# [H] synthetic publisher of tests/power/protocols/test_goose_binding_inputs_7106.py; not a real IED.
GOOSE = {"ied": "IED1", "access_point": "AP1", "logical_device": "LD0", "cb_ref": "IED1/LLN0$GO$gcb01",
         "app_id": 1, "conf_rev": 1, "dataset_ref": "IED1/LLN0$DS_GOOSE1", "max_time_ms": 1000,
         "min_time_ms": 4, "attributes": [["stVal", "BOOLEAN", True], ["q", "QUALITY", "good"]],
         "f23_times_ms": [2000, 0]}
# [H] synthetic path of tests/power/datacenter/test_validator_spof_paths_7106.py; not a real site.
# [H] synthetic modules and units; not a site on file.
# [H] synthetic flows; not a campus on file.
# [H] synthetic one-block campus; not a campus on file.
CAMPUS_W = {"it_mw": 10.0, "facility_rate_mm_per_mw": 10.0, "it_rate_mm_per_mw": 5.0,
            "revenue_mm_per_mw_year": 4.0, "pue": 1.25, "utilisation": 0.8, "power_usd_per_mwh": 50.0,
            "other_opex_mm_per_mw_year": 0.5, "facility_phasing": [1.0], "block_shares": [1.0],
            "block_start_years": [2], "it_life_years": 2, "it_generations": 1, "tax_rate": 0.2,
            "expensed_fraction": 0.85, "amortisation_years": 5, "rate": 0.10}
# [H] synthetic later-generation factor for the revision W block; not a contract on file.
CAMPUS_X = {"later_revenue_factor": 0.75}
# [H] synthetic comparison inputs for the revision W block; not a campus, lease or terminal on file.
CAMPUS_Y = {"discount_rates": [0.08, 0.10], "facility_rate_2026_mm_per_mw": 12.0, "it_rate_2026_mm_per_mw": 6.0,
            "revenue_2026_mm_per_mw_year": 5.0, "rent_usd_per_kw_month": 150.0, "lng_capex_mm": 100.0,
            "lng_fee_revenue_mm_per_year": 30.0, "lng_om_mm_per_year": 5.0, "lng_contract_years": 2}
CITED_TABLE = "tests/power/datacenter/data/ai_campus_economics_inputs.csv"
# Arithmetic stated in the NOTE column of the cited table copy: key, operands as the note prints them, the
# expression and its value. The sources behind the operands are not re-read here.
CITED_ARITHMETIC = [
    ("facility_rate_mm_per_mw", ("14", "16"), "(14 + 16) / 2 USD per W", (14 + 16) / 2),
    ("it_rate_mm_per_mw", ("5.8", "200", "29"), "5,800 / 200", 5800 / 200),
    ("revenue_mm_per_mw_year", ("9.7", "five years", "200"), "9,700 / 5 / 200", 9700 / 5 / 200),
    ("power_usd_per_mwh", ("8.51",), "8.51 cents per kWh x 10", 8.51 * 10),
    ("other_opex_mm_per_mw_year", ("143", "120", "40", "6", "1 GW"), "(143 + 120 + 40 + 6) / 1,000",
     (143 + 120 + 40 + 6) / 1000),
    ("block_start_years", ("128", "28", "156"), "(128 + 28) / 52 weeks", (128 + 28) / 52),
    ("facility_rate_2026_mm_per_mw", ("60", "One third"), "60 / 3", 60 / 3),
    ("it_rate_2026_mm_per_mw", ("60", "Two thirds"), "60 x 2 / 3", 60 * 2 / 3),
    ("lng_fee_revenue_mm_per_year", ("468", "2.75"), "468 x 2.75", 468 * 2.75),
    ("lng_om_mm_per_year", ("0.81", "520"), "0.81 x 520", 0.81 * 520),
]
CAMPUS = {"flows_mm": [-100.0, 60.0, 60.0], "rate": 0.10, "late_loss_flows_mm": [-100.0, 60.0, 60.0, -50.0],
          "f26_flows_mm": [10.0, -5.0, 20.0]}
CRITICAL = {"module_kw": [500.0, 500.0, 500.0, 500.0], "derating": 0.8, "load_at_limit_kw": 1200.0,
            "load_over_limit_kw": 1300.0, "unit_kw": [500.0, 500.0, 500.0],
            "forced_outage_rates": [0.02, 0.02, 0.02], "availability_load_kw": 900.0}
DC = {"ratings_kva": [400.0, 200.0, 100.0], "efficiencies": [0.5, 0.75, 0.8], "ups_kva": 500.0,
      "sts_kva": 500.0, "switchgear_kva": 2000.0}
# [H] synthetic case of tests/power/protection/test_arc_flash_lee_8056.py; not a real bus.
ARC = {"system_voltage_kv": 34.5, "bolted_fault_current_ka": 20.0, "clearing_time_s": 0.1,
       "working_distance_mm": 914.4}
# [H] synthetic settings, chosen for whole-number current multiples; not a real scheme.
GRADING = {"fault_current_a": 2000.0,
           "downstream": {"pickup_a": 200.0, "tds": 1.0}, "upstream": {"pickup_a": 400.0, "tds": 2.0}}
# [H] synthetic samples, chosen for clean hand arithmetic; not a measured record.
ISLAND = {"timestamps_s": [0.0, 0.1, 0.2, 0.3], "frequencies_hz": [60.0, 59.9, 59.85, 59.7],
          "angle_prev_deg": 350.0, "angle_curr_deg": 10.0}
# [P] IAEI Magazine, July/August 2018 worked example; the rating is [H].
FAULT = {"transformer_kva": 1500.0, "transformer_percent_z": 5.75, "secondary_volts_ll": 480.0,
         "primary_volts_ll": 13200.0, "primary_short_circuit_a": 6740.0}
FAULT_RATING_A = 30000.0


def calculate_fault():
    """Revision I: the published example with and without the source, and a rating check."""
    from digitalmodel.power.protection.fault_current import as_dict, fault_current_point_to_point

    keys = ("full_load_current_a", "source_percent_impedance", "total_percent_impedance",
            "fault_current_a", "fault_current_infinite_source_a", "short_circuit_kva",
            "x_over_r", "rating_margin_a", "rating_satisfied")
    rated = as_dict(fault_current_point_to_point(**FAULT, equipment_rating_a=FAULT_RATING_A))
    infinite = {k: v for k, v in FAULT.items() if not k.startswith("primary")}
    bus = as_dict(fault_current_point_to_point(**infinite))
    return {"inputs": {**FAULT, "equipment_rating_a": FAULT_RATING_A},
            "with_source": {k: rated[k] for k in keys},
            "infinite_bus": {k: bus[k] for k in keys}}


# [H] synthetic battery, chosen for clean hand arithmetic; not a product data sheet.
BESS = {"capacity_kwh": 100.0, "max_power_kw": 50.0, "soc_min": 0.10, "soc_max": 0.90,
        "soc_sweep": [0.10, 0.12, 0.15, 0.30, 0.32, 0.35, 0.50, 0.85, 0.87, 0.90],
        "start_soc": 0.5, "request_kw": 80.0, "dt_hours": 0.5}
# [H] lossless two-bus case: slack 1 pu at 0 rad, x = 0.1 pu, PQ load P at unity power factor.
LOAD_FLOW = {"x_pu": 0.1, "base_mva": 100.0, "p_load_pu": [1.0, 2.0, 3.0, 4.0, 4.9, 5.5]}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "a": {"rated_kw": 1000.0, "droop_pct": 4.0}, "b": {"rated_kw": 500.0, "droop_pct": 5.0},
    "nominal_freq_hz": 60.0, "load_kw": 900.0, "curve_freq_hz": 59.0,
    "avr": {"rated_kvar": 600.0, "droop_pct": 4.0, "nominal_v": 480.0, "voltage_v": 470.4},
    "splits": [0.6, 0.4],
    "load_sweep_kw": [300.0, 600.0, 900.0, 1200.0, 1400.0, 1450.0, 1500.0, 1800.0],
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
    """Call the public API on the synthetic inputs."""
    from digitalmodel.power.microgrid import droop_control as dc

    i = INPUTS

    def gen(name, iso=False, rated=None, droop=None):
        g = i[name]
        kw = g["rated_kw"] if rated is None else rated
        pct = g["droop_pct"] if droop is None else droop
        return dc.Generator(name, dc.GovernorDroop(kw, pct, i["nominal_freq_hz"]),
                            dc.AVRDroop(0.6 * kw, 4.0, 480.0), iso)

    pair = [gen("a"), gen("b")]
    av = i["avr"]
    try:
        dc.parallel_load_sharing([gen("a", droop=0.0), gen("b", rated=1000.0)], 1500.0)
        f2 = "accepted"
    except ValueError as exc:
        f2 = f"ValueError: {exc}"
    return {
        "inputs": i,
        "worked": {
            "curve_a_kw": dc.power_at_frequency(pair[0].governor, i["curve_freq_hz"]),
            "reactive_kvar": dc.reactive_at_voltage(dc.AVRDroop(av["rated_kvar"], av["droop_pct"], av["nominal_v"]),
                                                    av["voltage_v"]),
            "droop_only": dc.parallel_load_sharing(pair, i["load_kw"], i["nominal_freq_hz"]),
            "isochronous_a": dc.parallel_load_sharing([gen("a", iso=True), gen("b")], i["load_kw"],
                                                      i["nominal_freq_hz"]),
            "recommended_droop_pct": dc.recommend_droop_settings(
                [gen("a", rated=1000.0), gen("b", rated=1000.0)], i["splits"]),
            "f2_zero_droop": f2,
        },
        "load_sweep": [dc.parallel_load_sharing(pair, load, i["nominal_freq_hz"]) for load in i["load_sweep_kw"]],
        "load_flow": calculate_load_flow(),
        "fault": calculate_fault(),
        "bess": calculate_bess(),
        "island": calculate_island(),
        "grading": calculate_grading(),
        "arc_flash": calculate_arc_flash(),
        "commissioning": calculate_commissioning(),
        "ems": calculate_ems(),
        "goose": calculate_goose(),
        "datacenter": calculate_datacenter(),
        "critical_power": calculate_critical_power(),
        "campus_economics": calculate_campus_economics(),
        "campus_cash_flows": calculate_campus_cash_flows(),
        "campus_sensitivity": calculate_campus_sensitivity(),
        "campus_run": calculate_campus_run(),
    }


def refused(make):
    """Return the ValueError text of a refused call, or 'accepted'."""
    try:
        make()
    except ValueError as exc:
        return f"ValueError: {exc}"
    return "accepted"


def stem(make):
    """A refusal without the echoed value, whose repr depends on the NumPy version."""
    return refused(make).split(", got")[0]


def calculate_island():
    """Revision L: ROCOF and vector shift by hand, the default trip, and F15 and F16."""
    from digitalmodel.power.microgrid.island_detector import IslandDetector

    i = ISLAND
    det = IslandDetector()
    result = det.detect(i["timestamps_s"], i["frequencies_hz"], i["angle_prev_deg"], i["angle_curr_deg"])
    nan = float("nan")
    return {
        "inputs": i,
        "thresholds": {"rocof_hz_per_s": det.rocof_threshold, "vector_shift_deg": det.vector_shift_threshold},
        "rocof_hz_per_s": result.rocof_value,
        "vector_shift_deg": result.vector_shift_value,
        "rocof_tripped": result.rocof_tripped,
        "vector_shift_tripped": result.vector_shift_tripped,
        "tripped": result.tripped,
        "f15_unequal_lengths": stem(lambda: det.compute_rocof([0.0, 0.5, 1.0], [60.0, 59.0])),
        "f16_nan_frequency": stem(lambda: det.compute_rocof([0.0, 0.5, 1.0], [60.0, nan, 58.0])),
        "f16_equal_times": stem(lambda: det.compute_rocof([1.0, 1.0, 1.0], [60.0, 59.0, 58.0])),
        "f16_nan_angle": stem(lambda: det.detect([0.0, 1.0], [60.0, 60.0], nan, 0.0)),
    }


def calculate_grading():
    """Revision M: very-inverse grading by hand, and the refusals of F17 and F18."""
    from digitalmodel.power.protection import relay_coordination as rc

    g = GRADING

    def relay(name, curve=rc.CurveType.VERY_INVERSE, inst=None):
        return rc.OvercurrentRelay(name, rc.RelayType.OVERCURRENT_51, curve,
                                   g[name]["pickup_a"], g[name]["tds"], inst)

    result = rc.coordination_check(relay("upstream"), relay("downstream"), g["fault_current_a"])
    fast_up = rc.OvercurrentRelay("up", rc.RelayType.OVERCURRENT_51, rc.CurveType.DEFINITE_TIME, 100.0, 0.5)
    slow_down = rc.OvercurrentRelay("down", rc.RelayType.OVERCURRENT_51, rc.CurveType.DEFINITE_TIME, 100.0, 2.0)
    nan = float("nan")
    return {
        "inputs": g,
        "downstream_time_s": result["downstream_time_s"],
        "upstream_time_s": result["upstream_time_s"],
        "margin_s": result["margin_s"],
        "min_margin_s": 0.3,
        "pass": result["pass"],
        "f17_negative_margin": stem(lambda: rc.coordination_check(fast_up, slow_down, 500.0, -2.0)),
        "f17_nan_margin": stem(lambda: rc.coordination_check(fast_up, slow_down, 500.0, nan)),
        "f18_nan_minimum_operate": stem(lambda: rc.DifferentialRelay("87", 20.0, nan, 100.0)),
        "f18_negative_restraint": stem(lambda: rc.DifferentialRelay("87", 20.0, 10.0, -1.0)),
        "f18_zero_instantaneous": stem(lambda: relay("downstream", inst=0.0)),
    }


def calculate_arc_flash():
    """Revision O: Lee energy and boundary by hand, the open-air dispatcher, and F19."""
    from digitalmodel.power.protection import arc_flash as af

    lee = af.arc_flash_incident_energy_lee(**ARC)
    voa = af.arc_flash_incident_energy(ARC["bolted_fault_current_ka"], ARC["system_voltage_kv"], 153.0,
                                       "VOA", ARC["working_distance_mm"], ARC["clearing_time_s"])
    near = dict(ARC, working_distance_mm=100.0)
    return {
        "inputs": ARC,
        "lee": {k: v for k, v in af.as_dict(lee).items()
                if k in ("incident_energy_j_per_cm2", "incident_energy_cal_per_cm2", "arc_flash_boundary_mm",
                         "boundary_energy_j_per_cm2", "within_ieee_1584_voltage_range", "ppe_category")},
        "dispatcher_voa": {"incident_energy_j_per_cm2": voa["incident_energy_j_per_cm2"],
                           "arcing_current_ka": voa["arcing_current_ka"]},
        "f19_lee_100_mm_j_per_cm2": af.arc_flash_incident_energy_lee(**near).incident_energy_j_per_cm2,
        "f19_dispatcher_100_mm": refused(lambda: af.arc_flash_incident_energy(
            ARC["bolted_fault_current_ka"], ARC["system_voltage_kv"], 153.0, "VOA", 100.0,
            ARC["clearing_time_s"])),
    }


def calculate_commissioning():
    """Revision P: the FAT sequence, the resistance criterion at and below its limit, and F20."""
    from digitalmodel.power.commissioning import test_sequence_validator as tv

    steps = tv.CommissioningSequenceGenerator({"subsystems": COMMISSIONING["subsystems"]}).generate_sequence(
        tv.CommissioningPhase.FAT)
    validator = tv.TestResultsValidator(steps)

    def result(status, reading):
        return tv.TestResult("FAT-001", status, reading, "", "")

    below = [result("pass", COMMISSIONING["below_limit"])]
    return {
        "inputs": COMMISSIONING,
        "fat_step_ids": [s.step_id for s in steps],
        "fat_dependencies": [s.dependencies for s in steps],
        "fat_001_criterion": steps[0].acceptance_criteria,
        "at_limit": validator.validate([result("pass", COMMISSIONING["at_limit"])]),
        "below_limit": validator.validate(below),
        "below_limit_punch": [f"{p.step_id} {p.severity}: {p.description}"
                              for p in validator.generate_punch_list(below)],
        "f20_duplicate": refused(lambda: validator.validate([
            result("pass", COMMISSIONING["at_limit"]), result("fail", ""),
        ])),
    }


def calculate_ems():
    """Revision Q: merit-order dispatch by hand, one islanded cycle, F21 and F22."""
    from digitalmodel.power.microgrid.bess_controller import BESSController
    from digitalmodel.power.microgrid.island_detector import IslandDetector
    from digitalmodel.power.microgrid.microgrid_ems import MicrogridEMS
    from digitalmodel.power.microgrid.models import DERAsset, DERType

    e = EMS

    def make(bess_kw=None):
        assets = [DERAsset(a, DERType(t), bess_kw if (t == "bess" and bess_kw) else kw, c, p)
                  for a, t, kw, c, p in e["assets"]]
        return MicrogridEMS(assets, BESSController(**e["bess"]), IslandDetector())

    i = ISLAND
    state = make().update(e["update_load_kw"], i["timestamps_s"], i["frequencies_hz"],
                          i["angle_prev_deg"], i["angle_curr_deg"])
    return {
        "inputs": e,
        "grid_dispatch_kw": make().merit_order_dispatch(e["dispatch_load_kw"]),
        "island_dispatch_kw": make().merit_order_dispatch(e["dispatch_load_kw"], island_mode=True),
        "island_update": {"mode": state.mode.value, "generation_kw": state.total_generation_kw,
                          "unserved_kw": state.unserved_load_kw, "grid_import_kw": state.grid_import_kw,
                          "frequency_hz": state.frequency_hz},
        "f21_nan_load": stem(lambda: make().merit_order_dispatch(float("nan"))),
        "f21_negative_load": stem(lambda: make().merit_order_dispatch(-1.0)),
        "f21_boolean_load": stem(lambda: make().merit_order_dispatch(True)),
        "f22_bess_dispatch_kw": make(e["f22_bess_asset_kw"]).merit_order_dispatch(
            e["dispatch_load_kw"])["bess"],
    }


def calculate_goose():
    """Revision R: SCL structure by hand, three binding cases, F23 and F24."""
    from digitalmodel.power.protocols import iec61850_goose as g

    c = GOOSE

    def block(max_ms=c["max_time_ms"], min_ms=c["min_time_ms"]):
        return g.GOOSEControlBlock(c["cb_ref"], c["app_id"], c["conf_rev"], c["dataset_ref"],
                                   max_ms, min_ms)

    ds = g.GOOSEDataset(c["dataset_ref"], [g.GOOSEDataAttribute(n, g.DAType(t), v)
                                           for n, t, v in c["attributes"]])
    pub = g.GOOSEPublisher(c["ied"], c["access_point"], c["logical_device"], block(), ds)

    def bind(inputs, app_id=c["app_id"]):
        return g.validate_binding(pub, g.GOOSESubscriber("IED2", app_id, c["dataset_ref"], inputs))

    ln0 = g.generate_scl_structure(pub)["IED"]["AccessPoint"]["Server"]["LDevice"]["LN0"]
    f23_max, f23_min = c["f23_times_ms"]
    return {
        "inputs": c,
        "scl_goose_control": ln0["GOOSEControl"],
        "scl_fcda": ln0["DataSet"]["FCDA"],
        "bind_carried": bind(["stVal", "q"]),
        "bind_missing": bind(["stVal", "mag"]),
        "bind_app_id_and_missing": bind(["mag", "t", "mag"], app_id=0x99),
        "f23_min_above_max": refused(lambda: block(min_ms=f23_max)),
        "f23_zero_min": refused(lambda: block(min_ms=f23_min)),
        "app_id_above_range": refused(lambda: g.GOOSEControlBlock(
            c["cb_ref"], 0x4000, 1, c["dataset_ref"], 1000, 4)),
    }


def calculate_datacenter():
    """Revision S: path capacity by hand, SPOF cases with F25 and the local tier levels."""
    from digitalmodel.power.datacenter.models import PowerComponent, STSModule, UPSModule
    from digitalmodel.power.datacenter.topology import DataCenterPowerPath
    from digitalmodel.power.datacenter.validator import TopologyValidator

    c = DC
    chain = DataCenterPowerPath("A", [
        PowerComponent("x", k, e, n) for k, e, n in zip(c["ratings_kva"], c["efficiencies"], "abc")])

    def side(tag, shared=None):
        parts = [shared] if shared else []
        return DataCenterPowerPath(tag, parts + [UPSModule(rated_kva=c["ups_kva"], name=f"ups_{tag}"),
                                                 STSModule(rated_kva=c["sts_kva"], name=f"sts_{tag}")])

    def spofs(paths):
        return [x.name for x in TopologyValidator(paths).find_spofs()]

    gear = PowerComponent("switchgear", c["switchgear_kva"], 1.0, "switchgear")
    breaker = PowerComponent("breaker", c["switchgear_kva"], 1.0, "breaker")
    independent = [side("A"), side("B")]
    shared = [side("A", gear), side("B", gear)]
    repeated = [DataCenterPowerPath("A", [breaker, breaker]), side("B")]
    return {
        "inputs": c,
        "cascaded_efficiency": chain.cascaded_efficiency,
        "bottleneck_kva": chain.bottleneck_kva,
        "effective_capacity_kva": chain.effective_capacity_kva,
        "spofs_independent": spofs(independent),
        "spofs_shared": spofs(shared),
        "f25_spofs_repeated_in_one_path": spofs(repeated),
        "tier_independent": TopologyValidator(independent).classify_local_tier(),
        "tier_shared": TopologyValidator(shared).classify_local_tier(),
        "tier_empty": TopologyValidator([]).classify_local_tier(),
    }


def calculate_campus_economics():
    """Revision V: mid-year NPV, IRR and payback of a three-year flow, and F26."""
    from digitalmodel.power.datacenter import campus_economics as ce

    c = CAMPUS
    cumulative, total = [], 0.0
    for flow in c["flows_mm"]:
        total += flow
        cumulative.append(total)
    return {
        "inputs": c,
        "npv_10pct_mm": ce.npv(c["flows_mm"], c["rate"]),
        "irr": ce.irr(c["flows_mm"]),
        "payback_years": ce.payback_year(c["flows_mm"]),
        "cumulative_mm": cumulative,
        "discount_factors": [1 / (1 + c["rate"]) ** (i + 0.5) for i in range(len(c["flows_mm"]))],
        "payback_years_late_loss": ce.payback_year(c["late_loss_flows_mm"]),
        "f26_payback_never_negative": ce.payback_year(c["f26_flows_mm"]),
    }


def calculate_campus_cash_flows():
    """Revision W: yearly flows and break-even revenue of one synthetic campus block."""
    from dataclasses import replace

    from digitalmodel.power.datacenter import campus_economics as ce

    x = dict(CAMPUS_W)
    rate = x.pop("rate")
    case = ce.CampusEconomics(**{k: tuple(v) if isinstance(v, list) else v for k, v in x.items()})
    f = ce.cash_flows(case)
    breakeven = ce.breakeven_revenue(case, rate)
    return {
        "inputs": CAMPUS_W,
        "facility_capex_mm": f.facility_capex,
        "it_capex_mm": f.it_capex,
        "revenue_mm": f.revenue,
        "power_mm": f.power,
        "other_opex_mm": f.other_opex,
        "tax_mm": f.tax,
        "pre_tax_mm": f.pre_tax,
        "net_mm": f.net,
        "npv_10pct_mm": ce.npv(f.net, rate),
        "breakeven_revenue_10pct": breakeven,
        "npv_at_breakeven_mm": ce.npv(ce.cash_flows(replace(case, revenue_mm_per_mw_year=breakeven)).net, rate),
    }


def calculate_campus_sensitivity():
    """Revision X: delay and later-generation flows, the sensitivity rows, and F27 and F28."""
    from dataclasses import fields, replace

    from digitalmodel.power.datacenter import campus_economics as ce

    x = dict(CAMPUS_W)
    rate = x.pop("rate")
    base = ce.CampusEconomics(**{k: tuple(v) if isinstance(v, list) else v for k, v in x.items()})
    keys = ("facility_capex", "it_capex", "revenue", "power", "other_opex", "tax", "net")

    def flows(case):
        f = ce.cash_flows(case)
        return {f"{k}_mm": getattr(f, k) for k in keys}

    def row(case):
        changed = {f.name: getattr(case, f.name) for f in fields(case)
                   if getattr(case, f.name) != getattr(base, f.name)}
        return {"changed": changed, "npv_10pct_mm": ce.npv(ce.cash_flows(case).net, rate)}

    return {
        "inputs": {**CAMPUS_W, **CAMPUS_X},
        "later_generation": flows(replace(base, it_generations=2,
                                          later_revenue_factor=CAMPUS_X["later_revenue_factor"])),
        "delay": flows(replace(base, delay_years=1)),
        "delay_bought": flows(replace(base, delay_years=1, delay_it_already_bought=True)),
        "base_npv_10pct_mm": ce.npv(ce.cash_flows(base).net, rate),
        "sensitivity": {name: [row(c) for c in cases] for name, cases in ce.sensitivity(base).items()},
        # results.json sorts keys, so the module's row order is kept as a list.
        "sensitivity_order": list(ce.sensitivity(base)),
        "f28_one_year_life": refused(lambda: ce.sensitivity(replace(base, it_life_years=1))),
    }


def _campus_table(path, values):
    """Write a KEY,VALUE table; a list is joined with ';'."""
    lines = "".join(
        f"{k},{';'.join((v if isinstance(v, str) else format(v, 'g')) for v in (val if isinstance(val, list) else [val]))}\n"
        for k, val in values.items())
    Path(path).write_text("KEY,VALUE\n" + lines, encoding="utf-8", newline="\n")
    return path


def calculate_campus_run():
    """Revision Y: load_inputs, base_case, run and main on a synthetic table; the cited copy; F29."""
    import contextlib
    import csv
    import io
    import tempfile
    from dataclasses import fields, replace

    from digitalmodel.power.datacenter import campus_economics as ce

    x = {**CAMPUS_W, **CAMPUS_Y}
    x.pop("rate")
    with tempfile.TemporaryDirectory() as tmp:
        path = _campus_table(Path(tmp) / "inputs.csv", x)
        loaded = ce.load_inputs(path)
        base = ce.base_case(loaded)
        result = ce.run(loaded)
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            ce.main([str(path)])
        main_matches = json.loads(out.getvalue()) == json.loads(json.dumps(result))

        def bad(**changes):
            table = _campus_table(Path(tmp) / "bad.csv", {**x, **changes})
            return refused(lambda: ce.run(ce.load_inputs(table)))

        f29 = {"text_pue": bad(pue="abc"), "list_it_mw": bad(it_mw=[10.0, 20.0]),
               "list_lng_capex": bad(lng_capex_mm=[100.0, 200.0])}
    zero_revenue = (82.4 + 40.6 + 12.008) / 16  # [H] sum of net flows is zero at rate 0
    cited_path = ROOT / CITED_TABLE
    cited = ce.load_inputs(cited_path)
    with cited_path.open(newline="", encoding="utf-8") as handle:
        notes = {row["KEY"]: row["NOTE"] for row in csv.DictReader(handle)}
    cited_run = ce.run(cited)
    keep = ("npv_usd_bn", "npv_pre_tax_usd_bn", "irr")
    return {
        "inputs": {**CAMPUS_W, **CAMPUS_Y},
        "loaded": loaded,
        "base_case": {f.name: getattr(base, f.name) for f in fields(base)},
        "main_matches_run": main_matches,
        "base": {k: result["base"][k] for k in keep},
        "cash_flow_usd_bn": result["cash_flow_usd_bn"],
        "landlord": {k: result["landlord"][k] for k in keep},
        "lng_terminal": {k: result["lng_terminal"][k] for k in keep},
        "late_2026_prices": {k: result["late_2026_prices"][k] for k in (*keep, "breakeven_revenue_mm_per_mw_year")},
        "breakeven_revenue_mm_per_mw_year": result["breakeven_revenue_mm_per_mw_year"],
        "irr_by_revenue": {k: result["irr_by_revenue"][k] for k in ("8", "8.5")},
        "scan_points": len(result["irr_by_revenue"]),
        "sensitivity_rows": list(result["sensitivity"]),
        "zero_irr_revenue": zero_revenue,
        "irr_at_zero_irr_revenue": ce.irr(ce.cash_flows(replace(base, revenue_mm_per_mw_year=zero_revenue)).net),
        "f29": f29,
        "cited": {
            "arithmetic": [
                {"key": key, "operands": list(ops), "expression": expr, "value": value,
                 "table": cited[key][0] if isinstance(cited[key], tuple) else cited[key],
                 "operands_in_note": all(op in notes[key] for op in ops)}
                for key, ops, expr, value in CITED_ARITHMETIC],
            "lng_terminal": {k: cited_run["lng_terminal"][k] for k in keep},
            "lng_inputs": {k: cited[k] for k in ("lng_capex_mm", "lng_fee_revenue_mm_per_year", "lng_om_mm_per_year",
                                                 "lng_contract_years", "facility_phasing")},
        },
    }


def calculate_critical_power():
    """Revision T: an N+1 screen at and over its limit, and a three-unit outage table."""
    from digitalmodel.power.datacenter import critical_power_capacity as cp

    c = CRITICAL
    screen = {f"screen_{tag}": cp.critical_power_capacity_screen(
        load, "N+1", c["module_kw"], {"continuous": c["derating"]})
        for tag, load in (("at_limit", c["load_at_limit_kw"]), ("over_limit", c["load_over_limit_kw"]))}
    for result in screen.values():
        result.pop("references", None)
        result.pop("notice", None)
    availability = cp.power_path_availability(c["unit_kw"], c["forced_outage_rates"], c["availability_load_kw"],
                                              n_plus_k=1)
    availability.pop("references", None)
    availability.pop("notice", None)
    return {"inputs": c, **screen, "availability": availability}


def calculate_bess():
    """SOC limits over the sweep, the clamp-then-step example and F11 to F13."""
    from digitalmodel.power.microgrid.bess_controller import BESSController

    b = BESS

    def ctrl(soc):
        return BESSController(b["capacity_kwh"], b["max_power_kw"], soc, b["soc_min"], b["soc_max"])

    sweep = [{"soc": soc, "max_discharge_kw": ctrl(soc).max_discharge_kw(),
              "max_discharge_island_kw": ctrl(soc).max_discharge_kw(island_mode=True),
              "max_charge_kw": ctrl(soc).max_charge_kw()} for soc in b["soc_sweep"]]
    c = ctrl(b["start_soc"])
    setpoint = c.compute_power_setpoint(b["request_kw"])
    c.update_soc(setpoint, b["dt_hours"])
    f13 = ctrl(b["start_soc"])
    f13_delivered = f13.update_soc(b["max_power_kw"], 2.0)
    return {
        "inputs": b,
        "soc_sweep": sweep,
        "worked": {
            "setpoint_kw": setpoint,
            "soc_after": c.soc,
            "island_discharge_after_kw": c.compute_power_setpoint(b["request_kw"], island_mode=True),
            "discharge_after_kw": c.compute_power_setpoint(b["request_kw"]),
            "charge_request_kw": ctrl(0.87).compute_power_setpoint(-b["request_kw"]),
            "f13_energy_asked_kwh": b["max_power_kw"] * 2.0,
            "f13_energy_available_kwh": (b["start_soc"] - b["soc_min"]) * b["capacity_kwh"],
            "f13_soc_after": f13.soc,
            "f13_energy_delivered_kwh": f13_delivered,
        },
        "f11_nan_soc": refused(lambda: BESSController(100.0, 50.0, soc=float("nan"))),
        "f11_zero_capacity": refused(lambda: BESSController(0.0, 50.0)),
        "f12_nan_request": refused(lambda: ctrl(0.5).compute_power_setpoint(float("nan"))),
        "f12_negative_dt": refused(lambda: ctrl(0.5).update_soc(10.0, -1.0)),
    }


def calculate_load_flow():
    """Solve the two-bus case at each load and record the refusals F8 and F9."""
    from dataclasses import asdict

    from digitalmodel.power.analysis import load_flow as lf

    def network(p):
        return lf.Network([lf.Bus(1, lf.BusType.SLACK), lf.Bus(2, lf.BusType.PQ, p_load_pu=p)],
                          [lf.Branch(1, 2, 0.0, LOAD_FLOW["x_pu"])], LOAD_FLOW["base_mva"])

    cases = []
    for p in LOAD_FLOW["p_load_pu"]:
        r = asdict(lf.solve_power_flow(network(p)))
        if not r["converged"]:  # the last iterate is not a solution; keep the flag only
            r = {"converged": False, "iterations": r["iterations"]}
        cases.append({"p_load_pu": p, **r})
    low = lf.Network([lf.Bus(1, lf.BusType.SLACK),
                      lf.Bus(2, lf.BusType.PQ, p_load_pu=3.0, v_min_pu=0.95)],
                     [lf.Branch(1, 2, 0.0, LOAD_FLOW["x_pu"])], LOAD_FLOW["base_mva"])
    r_low = lf.solve_power_flow(low)
    r_past = lf.solve_power_flow(network(6.0))
    held = lf.Network([lf.Bus(1, lf.BusType.SLACK),
                       lf.Bus(2, lf.BusType.PV, voltage_pu=1.0, q_load_pu=0.5,
                              q_min_pu=-0.3, q_max_pu=0.3)],
                      [lf.Branch(1, 2, 0.0, LOAD_FLOW["x_pu"])], LOAD_FLOW["base_mva"])
    r_held = lf.solve_power_flow(held, tol=1e-12)
    return {
        "inputs": LOAD_FLOW,
        "cases": cases,
        "f10_low_voltage": {
            "p_load_pu": 3.0, "v_min_pu": 0.95,
            "v_pu": r_low.bus_results[1]["v_pu"],
            "v_status": r_low.bus_results[1]["v_status"],
            "voltage_violations": r_low.voltage_violations,
        },
        "f10_not_converged": {
            "p_load_pu": 6.0, "converged": r_past.converged,
            "bus_results": r_past.bus_results, "branch_results": r_past.branch_results,
        },
        "f10_q_limit": {
            "v_set_pu": 1.0, "q_load_pu": 0.5, "q_min_pu": -0.3, "q_max_pu": 0.3,
            "v_pu": r_held.bus_results[1]["v_pu"],
            "q_gen_pu": r_held.bus_results[1]["q_gen_pu"],
            "q_limit": r_held.bus_results[1]["q_limit"],
            "slack_q_pu": r_held.bus_results[0]["q_net_pu"],
            "q_limited_buses": r_held.q_limited_buses,
        },
        "f8_unknown_bus": refused(lambda: lf.Network(
            [lf.Bus(1, lf.BusType.SLACK)], [lf.Branch(1, 9, 0.0, 0.1)], 100.0)),
        "f8_self_loop": refused(lambda: lf.Branch(2, 2, 0.0, 0.1, tap_ratio=0.9)),
        "f9_nan_tap": refused(lambda: lf.Branch(1, 2, 0.0, 0.1, tap_ratio=float("nan"))),
    }


def public_names(module=MODULE):
    """Module-level public names of a module, read from the source."""
    tree = ast.parse((ROOT / PACKAGE / f"{module}.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)) and not node.name.startswith("_"):
            names.append(node.name)
    return names


def inventory_rows(module=MODULE, inventory=INVENTORY):
    """Bind the inventory to the module's public names."""
    names = public_names(module)
    if set(names) != set(inventory):
        raise ValueError("Public API inventory has drifted from the module source")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(inventory[n][0])}</td>"
        f"<td>{html.escape(inventory[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    d, iso = w["droop_only"], w["isochronous_a"]
    pa, pb = (o["power_kw"] for o in d["gen_outputs"])
    fs, fi = data["fault"]["with_source"], data["fault"]["infinite_bus"]
    fault_rows = "".join(
        f"<tr><td>{label}</td><td>{value:,.3f}</td><td>{hand}</td></tr>" for label, value, hand in (
            ("Full-load current [A]", fs["full_load_current_a"], "1,500,000 / (√3 × 480) [H17]; 1,804 published [P]"),
            ("Source short-circuit [kVA]", fs["short_circuit_kva"], "√3 × 13,200 × 6740 / 1000 [H17]; 154,097 published [P]"),
            ("Source impedance [%]", fs["source_percent_impedance"], f"100 × 1500 / {fs['short_circuit_kva']:,.1f} [H17]; 0.97 published [P]"),
            ("Fault current with source [A]", fs["fault_current_a"], "100 × 1804.220 / 6.723 [H17]; 26,845 published [P]"),
            ("Fault current, infinite bus [A]", fi["fault_current_a"], "100 × 1804.220 / 5.75 [H17]; 31,374 published [P]"),
            ("Margin to a 30,000 A rating [A]", fs["rating_margin_a"], "30,000 − 26,835 [H17]"),
        ))
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{load:.0f}</td><td>{r['frequency_hz']:.4f}</td><td>{r['gen_outputs'][0]['power_kw']:.2f}</td>"
        f"<td>{r['gen_outputs'][1]['power_kw']:.2f}</td><td>{r['unserved_kw']:.2f}</td></tr>"
        for load, r in zip(i["load_sweep_kw"], data["load_sweep"], strict=True))
    lfd = data["load_flow"]
    lf_cases = {c["p_load_pu"]: c for c in lfd["cases"]}
    lfq = lfd["f10_q_limit"]
    c3 = lf_cases[3.0]

    def lf_row(c):
        if not c["converged"]:
            return (f"<tr><td>{c['p_load_pu']:.1f}</td><td>no</td><td>{c['iterations']}</td>"
                    "<td>-</td><td>-</td><td>-</td><td>no real solution above 5 pu</td></tr>")
        b2, b1 = c["bus_results"][1], c["bus_results"][0]
        return (f"<tr><td>{c['p_load_pu']:.1f}</td><td>yes</td><td>{c['iterations']}</td>"
                f"<td>{b2['v_pu']:.6f}</td><td>{b2['angle_deg']:.4f}</td><td>{b1['q_net_pu']:.6f}</td>"
                f"<td>V = ((1 + C) / 2)<sup>0.5</sup>, Q = 5 (1 − C), C = (1 − (P/5)²)<sup>0.5</sup></td></tr>")
    lf_rows = "".join(lf_row(c) for c in lfd["cases"])
    bd = data["bess"]
    bw = bd["worked"]
    il = data["island"]
    gr = data["grading"]
    ar = data["arc_flash"]
    al = ar["lee"]
    cm = data["commissioning"]
    em = data["ems"]
    go = data["goose"]
    dc = data["datacenter"]
    cpw = data["critical_power"]
    cpa, cpo, cpv = cpw["screen_at_limit"], cpw["screen_over_limit"], cpw["availability"]
    ce = data["campus_economics"]
    cw = data["campus_cash_flows"]
    flow_keys = ("facility_capex_mm", "it_capex_mm", "revenue_mm", "power_mm", "other_opex_mm", "tax_mm", "net_mm")
    campus_w_rows = "".join(
        f"<tr><td>{i}</td>" + "".join(f"<td>{cw[k][i]:.3f}</td>" for k in flow_keys) + "</tr>"
        for i in range(len(cw["net_mm"])))
    cx = data["campus_sensitivity"]
    def changed_text(changed):
        return ", ".join(f"{f} = {v if isinstance(v, bool) else format(v, 'g')}" for f, v in changed.items())

    campus_x_rows = "".join(
        f"<tr><td>{name}</td><td>{k + 1}</td><td>{changed_text(r['changed'])}</td>"
        f"<td>{r['npv_10pct_mm']:.3f}</td><td>{r['npv_10pct_mm'] - cx['base_npv_10pct_mm']:+.3f}</td></tr>"
        for name, rows in cx["sensitivity"].items() for k, r in enumerate(rows))
    cy = data["campus_run"]
    campus_y_rows = "".join(
        f"<tr><td>{esc(label)}</td><td>{hand}</td><td>{case['npv_usd_bn']['10%'] * 1e3:.3f}</td>"
        f"<td>{case['npv_usd_bn']['8%'] * 1e3:.3f}</td></tr>"
        for label, hand, case in (
            ("Base (revision W block)", "&minus;82.4, &minus;40.6, 25.396, 26.596", cy["base"]),
            ("Late-2026 prices", "&minus;98.88, &minus;48.72, 33.576, 35.016", cy["late_2026_prices"]),
            ("Landlord", "&minus;82.4, 0.6, 11, 11.6", cy["landlord"]),
            ("LNG terminal", "&minus;82.4, 20.6, 21.8", cy["lng_terminal"]),
        ))
    cited_rows = "".join(
        f"<tr><td><code>{esc(r['key'])}</code></td><td>{esc(r['expression'])}</td><td>{r['value']:g}</td>"
        f"<td>{r['table']:g}</td><td>{'yes' if r['operands_in_note'] else 'no'}</td></tr>"
        for r in cy["cited"]["arithmetic"])
    campus_rows = "".join(
        f"<tr><td>{i}</td><td>{flow:g}</td><td>{i + 0.5:g}</td><td>{factor:.6f}</td><td>{flow * factor:.6f}</td>"
        f"<td>{cum:g}</td></tr>"
        for i, (flow, factor, cum) in enumerate(zip(ce["inputs"]["flows_mm"], ce["discount_factors"],
                                                    ce["cumulative_mm"])))
    copt_hand = ("(1 &minus; q)<sup>3</sup>", "3 q (1 &minus; q)<sup>2</sup>", "3 q<sup>2</sup> (1 &minus; q)",
                 "q<sup>3</sup>")
    copt_rows = "".join(
        f"<tr><td>{r['capacity_out']:g}</td><td>{1500.0 - r['capacity_out']:g}</td><td>{hand}</td>"
        f"<td>{r['probability']:.6g}</td><td>{r['cumulative_probability']:.6g}</td>"
        f"<td>{'yes' if 1500.0 - r['capacity_out'] >= cpv['load_kw'] else 'no'}</td></tr>"
        for r, hand in zip(cpv["capacity_outage_table"], copt_hand))
    bess_rows = "".join(
        f"<tr><td>{r['soc']:.2f}</td><td>{r['max_discharge_kw']:.3f}</td>"
        f"<td>{r['max_discharge_island_kw']:.3f}</td><td>{r['max_charge_kw']:.3f}</td></tr>"
        for r in bd["soc_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Power module report: microgrid droop control</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Power module report: microgrid droop control</h1>
<p>Governor and AVR droop curves, parallel load sharing of islanded generators and recommended droop settings (revisions A and B), and the Newton-Raphson AC load flow (revision C); draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For two synthetic droop generators on a 60 Hz island (1000 kW at 4 % droop and 500 kW at 5 %) carrying 900 kW, the public API gives a frequency of {d['frequency_hz']:.4f} Hz with {pa:.2f} kW and {pb:.2f} kW, and no unserved load [H, S]. The hand solution is 58.4571 Hz, 642.86 kW and 257.14 kW; the solver stops within 0.01 kW of the load, and the test holds it to that tolerance [T]. With the 1000 kW machine isochronous, it carries all 900 kW at 60 Hz, because in this module a droop machine produces nothing at nominal frequency [S].</p>
<p>Revision A addressed four faults. A NaN load returned 0 kW served and 0 kW unserved. A non-isochronous 0 % droop machine carried nothing while its rating counted as capacity, so a 1500 kW load on two 1000 kW machines served 1000 kW and reported 0 kW unserved. The droop-only solver returned the midpoint of the next interval instead of the converged point: at full load, 1500 kW of capacity served 1492.45 kW and reported 0 kW unserved. A NaN target split gave a 10 % droop recommendation. The solver now rejects invalid inputs and returns the converged point at full load. Revision B also rejects distorted splits and negative loads. Section 8 gives the limits.</p>
<p>Revision C reviews <code>{MODULE_C}</code>. For a lossless two-bus case, a 1 pu slack feeding a 3 pu unity power factor load through x = 0.1 pu, <code>solve_power_flow</code> gives {c3['bus_results'][1]['v_pu']:.6f} pu at {c3['bus_results'][1]['angle_deg']:.4f}° and a slack reactive output of {c3['bus_results'][0]['q_net_pu']:.6f} pu. The closed form gives 0.9<sup>0.5</sup> = 0.948683 pu, −0.5 asin(0.6) = −18.4349° and 1 pu [H, S, T]. Above the 5 pu transfer limit the solver reports no convergence. Two input faults are fixed: a branch to a bus not in the network gave a KeyError, and a branch with both ends on one bus was accepted (F8); NaN and infinite numbers passed the checks (F9).</p>
<p>Revision D reviews <code>{MODULE_D}</code>. For a synthetic 100 kWh, 50 kW battery held between 0.10 and 0.90 SOC, an 80 kW discharge request at 0.50 SOC is clamped to {bw['setpoint_kw']:.1f} kW, and half an hour of it leaves {bw['soc_after']:.2f} SOC. That is below the 0.30 island floor, so the island discharge limit is then {bw['island_discharge_after_kw']:.1f} kW, while the grid-connected limit stays {bw['discharge_after_kw']:.1f} kW [H, S, T]. Two input faults are fixed: a NaN SOC, zero capacity, negative or infinite power and SOC limits outside 0 to 1 were accepted (F11); a NaN request gave a NaN setpoint, a NaN step set SOC to soc_max, and a negative time step was accepted (F12). <code>update_soc</code> still clamps SOC without reporting the energy beyond the limit (F13, open).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds load flow, protection relay coordination, IEC 61850 GOOSE messages, commissioning sequences, a data-centre campus topology and cost model, and microgrid energy management [S]. This report covers its core calculation for islanded generation, <code>{MODULE}</code>. It includes the module's public names, one worked example and a load sweep. The other sub-packages are not covered by this revision and are listed as follow-up work on issue #7106. <code>protection/relay_coordination</code> already has a knowledge pack with retained diagnostic probes. Revision C covers <code>{MODULE_C}</code>, the AC power flow of a bus-branch network in per unit; its tap and charging convention is qualified in <code>{PACKAGE}/analysis/docs/reference-cases.md</code> [S]. Revision D covers <code>{MODULE_D}</code>, the state-of-charge limits of a battery used by the microgrid energy manager [S].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a generator data sheet or a design case.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Generator A rating; droop</td><td>1000; 4</td><td>kW; %</td><td>[H]</td></tr>
<tr><td>Generator B rating; droop</td><td>500; 5</td><td>kW; %</td><td>[H]</td></tr>
<tr><td>Nominal frequency; island load</td><td>60; 900</td><td>Hz; kW</td><td>[H]</td></tr>
<tr><td>AVR: rating; droop; nominal voltage; voltage</td><td>600; 4; 480; 470.4</td><td>kVAR; %; V; V</td><td>[H]</td></tr>
<tr><td>Target split for two 1000 kW machines</td><td>0.6; 0.4</td><td>-</td><td>[H]</td></tr>
<tr><td>Average droop of recommendations</td><td>5</td><td>%</td><td>[S] module choice, a normalization choice with no design criterion established</td></tr>
<tr><td>Solver power tolerance</td><td>0.01</td><td>kW</td><td>[S] upper bound, also limited to 0.1 % of the load within capacity</td></tr>
<tr><td>Load flow: slack voltage; line r; line x; charging; tap</td><td>1 at 0 rad; 0; 0.1; 0; 1</td><td>pu</td><td>[H] revision C</td></tr>
<tr><td>Load flow: PQ load at unity power factor</td><td>1, 2, 3, 4, 4.9, 5.5</td><td>pu on 100 MVA</td><td>[H] revision C</td></tr>
<tr><td>Load flow: mismatch tolerance; iteration cap</td><td>1e-6; 50</td><td>pu; -</td><td>[S] module defaults</td></tr>
<tr><td>Battery: capacity; power rating; SOC limits</td><td>100; 50; 0.10 to 0.90</td><td>kWh; kW; -</td><td>[H] revision D</td></tr>
<tr><td>Battery: start SOC; request; time step</td><td>0.50; 80 discharge; 0.5</td><td>-; kW; h</td><td>[H] revision D</td></tr>
<tr><td>Battery: derating band; island reserve</td><td>0.05; 0.20</td><td>SOC fraction</td><td>[S] module constants; no design criterion is established for either value</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For positive fractional droop d [D], P = P<sub>r</sub> (f<sub>nom</sub> - f) / (f<sub>nom</sub> d), clipped to [0, P<sub>r</sub>]. Zero output is therefore at nominal frequency, and rated output at f<sub>nom</sub> (1 - d). With droop machines only, the solver bisects on frequency until &Sigma;P is within the tolerance of the load capped at total rating. Failure to converge raises ValueError. Load above the total rating is reported as unserved. Isochronous machines hold nominal frequency and share the remainder in proportion to rating. Below saturation, output shares depend on rating divided by droop. For positive fractions summing to one within 1e-9, recommended droop is d<sub>i</sub> &prop; P<sub>r,i</sub> / s<sub>i</sub>, scaled to an average of 5 % [S]. Applicability of IEEE 1547.4-2011 section 5 is not established because the publisher text was unavailable. The clipping limits, zero output at zero droop in the standalone curves and isochronous dispatch are model choices [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>{MODULE}</code>.</p>
<p><code>{MODULE_C}</code> builds Y from each branch as a pi section with a real ideal tap at the sending end, then solves the polar power balance P<sub>i</sub> = V<sub>i</sub> &Sigma; V<sub>j</sub> (G<sub>ij</sub> cos &theta;<sub>ij</sub> + B<sub>ij</sub> sin &theta;<sub>ij</sub>) and Q<sub>i</sub> = V<sub>i</sub> &Sigma; V<sub>j</sub> (G<sub>ij</sub> sin &theta;<sub>ij</sub> − B<sub>ij</sub> cos &theta;<sub>ij</sub>) by full Newton-Raphson. Unknowns are the angles of PV and PQ buses and the magnitudes of PQ buses. It stops when the largest mismatch is below the tolerance and returns the flag, the iteration count and the bus and branch results [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_C, INVENTORY_C)}</tbody></table>
<p class="caption">Table 4. Module-level public names of <code>{MODULE_C}</code>.</p>
<p><code>{MODULE_D}</code> limits discharge to P<sub>r</sub> min(1, (SOC − SOC<sub>floor</sub>) / 0.05), and zero at or below the floor. The floor is soc_min, or soc_min + 0.20 in island mode. Charge is limited to P<sub>r</sub> min(1, (soc_max − SOC) / 0.05); the island reserve does not change it. A setpoint is the request clamped to the limit of its sign, positive for discharge. <code>update_soc</code> subtracts P &Delta;t / E from SOC and clamps the result to [soc_min, soc_max] [S]. The module cites IEEE 1547.4-2011 section 6; whether that clause sets the band or the reserve is not established because the publisher text was unavailable.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_D, INVENTORY_D)}</tbody></table>
<p class="caption">Table 5. Module-level public names of <code>{MODULE_D}</code>.</p>
<p><code>{MODULE_I}</code> (revision I) puts the transformer and the utility source in series on the transformer base: I<sub>FL</sub> = 1000 kVA / (√3 V<sub>LL</sub>), %Z<sub>source</sub> = 100 kVA / kVA<sub>SC</sub> with kVA<sub>SC</sub> = √3 V<sub>LL,primary</sub> I<sub>SC,primary</sub> / 1000, and I<sub>SC</sub> = 100 I<sub>FL</sub> / (%Z + %Z<sub>source</sub>), or 100 I<sub>FL</sub> / %Z on an infinite bus [S, P]. The margin is the caller's equipment rating less I<sub>SC</sub>. X/R, conductor runs, motor contribution and asymmetrical current are not established by the module [S]. Inputs: the published 1500 kVA, 5.75 %, 480 V transformer on a 13.2 kV source of 6740 A [P], and an assumed 30,000 A rating [H].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_I, INVENTORY_I)}</tbody></table>
<p class="caption">Table 5a. Module-level public names of <code>{MODULE_I}</code>.</p>
<p><code>{MODULE_L}</code> (revision L) fits f(t) = a + b t to the samples by least squares and reports ROCOF = b = S<sub>tf</sub> / S<sub>tt</sub>, with S<sub>tt</sub> = &Sigma;(t − t̄)² and S<sub>tf</sub> = &Sigma;(t − t̄)(f − f̄) on centred samples, so that times with a large offset (near 10<sup>9</sup> s) do not cancel the denominator to zero. The vector shift is the smaller angle between two voltage phasor angles, (&theta;<sub>2</sub> − &theta;<sub>1</sub>) mod 360 folded into 0 to 180°. A trip occurs when |ROCOF| or the shift is at or above its threshold. The defaults, 1.0 Hz/s and 10°, are assumed values; a basis in IEEE 1547.4-2011 §6.4 is not established [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_L, INVENTORY_L)}</tbody></table>
<p class="caption">Table 5b. Module-level public names of <code>{MODULE_L}</code>.</p>
<p><code>{MODULE_M}</code> (revision M) gives the operating time t = TDS (A / ((I / I<sub>p</sub>)<sup>p</sup> − 1) + B) with the module's moderately, very and extremely inverse constants, named after IEEE C37.112; the constants were not checked against the standard, which is not held [S]. Definite time returns the time dial in seconds. <code>coordination_check</code> passes when the upstream time less the downstream time is at least the required margin, 0.3 s by default; no source for the default is cited [S]. <code>coordination_check</code> treats a relay whose instantaneous pickup is at or below the fault current as an ideal instantaneous element operating in 0 s, without breaker opening time; the timed-curve functions ignore the instantaneous pickup. The differential settings are stored only: no differential trip is computed.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_M, INVENTORY_M)}</tbody></table>
<p class="caption">Table 5c. Module-level public names of <code>{MODULE_M}</code>.</p>
<p><code>{MODULE_O}</code> (revision O) gives the Ralph Lee (1982) incident energy E = 2.142 × 10<sup>6</sup> V I<sub>bf</sub> t / D² in J/cm² (V in kV, I<sub>bf</sub> in kA, t in s, D in mm) and the boundary D<sub>B</sub> = √(2.142 × 10<sup>6</sup> V I<sub>bf</sub> t / E<sub>B</sub>) at E<sub>B</sub> = 1.2 cal/cm² (5.0208 J/cm²) unless the caller sets it. Inshaw and Wilson (2004), eqs (9) and (11), state the cal/cm² form with 5.12 × 10<sup>5</sup> [P]. The voltage flag checks only 0.208 to 15 kV and does not establish applicability; no PPE category is assigned. <code>arc_flash_incident_energy</code> uses Lee above 15 kV for open-air electrodes and the IEEE 1584-2018 VCB model from 0.208 to 15 kV; the VCB coefficients come from a public third-party implementation and were not checked against the standard, which is not held [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_O, INVENTORY_O)}</tbody></table>
<p class="caption">Table 5d. Module-level public names of <code>{MODULE_O}</code>.</p>
<p><code>{MODULE_P}</code> (revision P) builds a fixed sequence per phase from five template steps, each depending on the step before, then adds one step per subsystem. It judges only a criterion of the form R &gt;= x or R &lt;= x in Ohm, kOhm, MOhm or GOhm, inclusive, in exact decimal arithmetic; any other criterion, such as R &gt;= 1 MOhm per km, keeps the stated status. The template criteria (for example 100 MOhm insulation resistance at 1 kV DC and 1 Ohm grounding resistance) are module choices with no cited standard [S]. A pass requires credited prerequisites. Each prerequisite period must end by the dependent start. Two dates on the same day cannot establish order. A blocked step counts as unrun and cannot satisfy later prerequisites. A malformed UTC offset cannot establish order [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_P, INVENTORY_P)}</tbody></table>
<p class="caption">Table 5e. Module-level public names of <code>{MODULE_P}</code>.</p>
<p><code>{MODULE_Q}</code> (revision Q) dispatches the available assets in (priority, marginal cost) order until the load is met; each battery respects its own rating and shares the controller discharge limit, which in island mode adds a 0.20 SOC reserve to the floor. Grid-connected, the grid covers any shortfall; once the island detector trips, the shortfall is unserved load. The merit order, the 0.20 island reserve and the 0.30 black-start SOC are module choices; the docstring names IEEE 1547.4-2011 but no clause [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_Q, INVENTORY_Q)}</tbody></table>
<p class="caption">Table 5f. Module-level public names of <code>{MODULE_Q}</code>.</p>
<p><code>{MODULE_R}</code> (revision R) holds data classes for GOOSE publishers, subscribers, datasets and control blocks, two validators and an SCL-like dictionary. It sends and parses no frame and holds no timing model. The app_id range 0x0000 to 0x3FFF is a module choice that its docstring attributes to IEC 61850-8-1 without a clause; the clause is not checked here [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_R, INVENTORY_R)}</tbody></table>
<p class="caption">Table 5g. Module-level public names of <code>{MODULE_R}</code>.</p>
<p><code>{MODULE_S}</code> and <code>{MODULE_S2}</code> (revision S) model a data-centre power path as an ordered chain of components and inspect several paths for shared components. Ratings are local input-side kVA with equal power factors; the effective capacity is a local lower bound, not a design-load check, and the tier levels are local rules (issue 2749), not Uptime Institute tiers [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_S, INVENTORY_S)}{inventory_rows(MODULE_S2, INVENTORY_S2)}</tbody></table>
<p class="caption">Table 5h. Module-level public names of <code>{MODULE_S}</code> and <code>{MODULE_S2}</code>.</p>
<p><code>{MODULE_T}</code> (revision T) screens the capacity and redundancy of data-centre power paths and gives the exact capacity-outage table and loss-of-load probability of independent two-state units. It is a capacity view only: switchgear, transfer time and common-cause failure are outside it [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_T, INVENTORY_T)}</tbody></table>
<p class="caption">Table 5i. Module-level public names of <code>{MODULE_T}</code>.</p>
<p><code>{MODULE_V}</code> (revision V) is an unlevered screening valuation of an AI data-centre campus. Revision V reviews its three cash-flow measures, revision W its <code>cash_flows</code> and <code>breakeven_revenue</code>, and revision X its <code>sensitivity</code> and the delay and later-generation paths of <code>cash_flows</code>, and revision Y its input table, <code>run</code> and <code>main</code> [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_V, INVENTORY_V)}</tbody></table>
<p class="caption">Table 5k. Module-level public names of <code>{MODULE_V}</code>; revision V reviews <code>npv</code>, <code>irr</code> and <code>payback_year</code>, revision W <code>cash_flows</code> and <code>breakeven_revenue</code>, revision X <code>sensitivity</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Curve: generator A at 59 Hz gives 1000 &times; 1 / (60 &times; 0.04) = {w['curve_a_kw']:.3f} kW. AVR: 600 &times; (480 - 470.4) / (480 &times; 0.04) = 600 &times; 9.6 / 19.2 = {w['reactive_kvar']:.3f} kVAR [H].</p>
<p>Sharing: below saturation &Sigma;P = &Delta;f / f<sub>nom</sub> &times; (1000 / 0.04 + 500 / 0.05) = 35,000 &Delta;f / 60. For 900 kW: &Delta;f = 900 &times; 60 / 35,000 = 1.542857 Hz, f = 58.457143 Hz, P<sub>A</sub> = 25,000 &times; 1.542857 / 60 = 642.857 kW and P<sub>B</sub> = 257.143 kW. The API gives {d['frequency_hz']:.6f} Hz, {pa:.3f} kW and {pb:.3f} kW [H, S]. A reaches its rating at &Delta;f = 2.4 Hz, where the load is 1400 kW. Above that, B alone takes the increment, and the full 1500 kW is reached at 57.0 Hz. At 1450 kW, B carries 450 kW and the frequency is 60 &minus; 3 &times; 450 / 500 = 57.3 Hz.</p>
<p>Isochronous A: B gives 0 kW at 60 Hz, so A carries {iso['gen_outputs'][0]['power_kw']:.3f} kW at {iso['frequency_hz']:.1f} Hz. Recommended droop for a 0.6 / 0.4 split of two 1000 kW machines: raw values 1000 / 0.6 = 1666.67 and 1000 / 0.4 = 2500, scale (1666.67 + 2500) / (2 &times; 5) = 416.667, droops {w['recommended_droop_pct'][0]:.3f} % and {w['recommended_droop_pct'][1]:.3f} % [H].</p>
<p>Load flow: with r = 0, the received power at bus 2 is P = V<sub>2</sub> sin &delta; / x and the received reactive power is Q<sub>2</sub> = (V<sub>2</sub> cos &delta; − V<sub>2</sub>²) / x, with &delta; the angle of bus 1 over bus 2 and V<sub>1</sub> = 1. Unity power factor sets Q<sub>2</sub> = 0, so V<sub>2</sub> = cos &delta; and P = sin 2&delta; / (2x) = 5 sin 2&delta;. Hence &delta; = 0.5 asin(P / 5), and with C = cos 2&delta; = (1 − (P/5)²)<sup>0.5</sup>, V<sub>2</sub> = ((1 + C) / 2)<sup>0.5</sup>. The slack supplies Q<sub>1</sub> = (1 − V<sub>2</sub> cos &delta;) / x = 10 sin² &delta; = 5 (1 − C), which is also the series loss |I|² x [H]. At P = 3 pu, C = 0.8, V<sub>2</sub> = 0.9<sup>0.5</sup> = 0.948683 pu and Q<sub>1</sub> = 1 pu; at P = 4 pu, C = 0.6, V<sub>2</sub> = 0.8<sup>0.5</sup> = 0.894427 pu and Q<sub>1</sub> = 2 pu. The transfer limit is 1 / (2x) = 5 pu at &delta; = 45°. Below it a second, low-voltage root exists (for 3 pu, C = −0.8 and V<sub>2</sub> = 0.1<sup>0.5</sup> = 0.316228 pu); the flat start reaches the high-voltage root. At 5.5 pu no real solution exists [H].</p>
<p>Battery: at 0.12 SOC the discharge margin is 0.02, so the limit is 50 &times; 0.02 / 0.05 = 20 kW; in island mode the floor is 0.30, so 0.32 SOC also gives 20 kW. At 0.87 SOC the charge margin is 0.03, so the limit is 30 kW and an 80 kW charge request becomes {bw['charge_request_kw']:.3f} kW. From 0.50 SOC an 80 kW request is clamped to 50 kW; 50 kW for 0.5 h is 25 kWh, or 0.25 of 100 kWh, so SOC falls to 0.25 [H].</p>
<p>[H17] Fault current (revision I): I<sub>FL</sub> = 1,500,000 / (√3 × 480) = {fs['full_load_current_a']:.3f} A. kVA<sub>SC</sub> = √3 × 13,200 × 6740 / 1000 = {fs['short_circuit_kva']:,.1f} kVA, so %Z<sub>source</sub> = 100 × 1500 / {fs['short_circuit_kva']:,.1f} = {fs['source_percent_impedance']:.5f} %. The total is {fs['total_percent_impedance']:.5f} %, and I<sub>SC</sub> = 100 × {fs['full_load_current_a']:.3f} / {fs['total_percent_impedance']:.5f} = {fs['fault_current_a']:,.1f} A. The article prints 26,845 A because it carries 0.97 % and 1,804 A; the difference is 0.04 %. On an infinite bus I<sub>SC</sub> = 100 × {fs['full_load_current_a']:.3f} / 5.75 = {fi['fault_current_a']:,.1f} A against 31,374 A printed. A 30,000 A rating leaves {fs['rating_margin_a']:,.1f} A against the estimate, but it is below the infinite-bus bound, so its adequacy is unresolved (revision N): an unknown utility angle could raise the current above the estimate.</p>
<p>[H18] Island detection (revision L): for t = 0, 0.1, 0.2, 0.3 s and f = 60.00, 59.90, 59.85, 59.70 Hz, the means are 0.15 s and 59.8625 Hz. The deviations give S<sub>tt</sub> = 0.15² + 0.05² + 0.05² + 0.15² = 0.05 s² and S<sub>tf</sub> = −0.15 × 0.1375 − 0.05 × 0.0375 + 0.05 × (−0.0125) + 0.15 × (−0.1625) = −0.0475 Hz s, so ROCOF = −0.0475 / 0.05 = −0.95 Hz/s; the module gives {il['rocof_hz_per_s']:.6f} Hz/s. |−0.95| is below the 1.0 Hz/s default, so ROCOF does not trip. From 350° to 10°: (10 − 350) mod 360 = 20°, at or above the 10° default, so the vector shift trips; the module gives {il['vector_shift_deg']:.3f}° [H, S].</p>
<p>[H19] Relay grading (revision M), very inverse (A = 19.61, B = 0.491, p = 2 in the module) at 2000 A: the downstream relay, 200 A pickup and TDS 1, sees M = 10, so t = 19.61 / 99 + 0.491 = 0.689081 s; the module gives {gr['downstream_time_s']:.6f} s. The upstream relay, 400 A pickup and TDS 2, sees M = 5, so t = 2 × (19.61 / 24 + 0.491) = 2.616167 s; the module gives {gr['upstream_time_s']:.6f} s. The margin, 1.927086 s, is above the 0.3 s default, so the pair passes [H, S].</p>
<p>[H20] Arc flash (revision O), Lee at 34.5 kV, 20 kA, 0.1 s and 914.4 mm: 2.142 × 10<sup>6</sup> × 34.5 × 20 × 0.1 = 1.47798 × 10<sup>8</sup>; divided by 914.4² = 836,127.36 mm² this gives 176.765 J/cm², or 176.765 / 4.184 = 42.248 cal/cm². The module gives {al['incident_energy_j_per_cm2']:.3f} J/cm² and {al['incident_energy_cal_per_cm2']:.3f} cal/cm². The boundary is √(1.47798 × 10<sup>8</sup> / 5.0208) = 5425.60 mm; the module gives {al['arc_flash_boundary_mm']:.2f} mm. The published cal/cm² constant gives 5.12 × 10<sup>5</sup> × 69 / 836,127.36 = 42.252 cal/cm², a relative difference of 9.7 × 10<sup>−5</sup> from 2.142 × 10<sup>6</sup> / 4.184. 34.5 kV lies above 15 kV, so the voltage flag is false, and the open-air dispatcher (VOA, 153 mm gap) returns {ar['dispatcher_voa']['incident_energy_j_per_cm2']:.3f} J/cm² with no arcing current [H, S, P].</p>
<p>[H21] Commissioning (revision P), FAT with one subsystem (UPS): the five template steps are FAT-001 to FAT-005 and the subsystem step is FAT-006, each depending on the step before; the module gives {esc(", ".join(cm["fat_step_ids"]))}. FAT-001 carries {esc(cm["fat_001_criterion"])}, a limit of 100 × 10<sup>6</sup> = 1 × 10<sup>8</sup> ohm. A reading of 0.1 GOhm is 0.1 × 10<sup>9</sup> = 1 × 10<sup>8</sup> ohm, equal to the limit, so the stated pass stands (passed {cm["at_limit"]["passed"]}, failed {cm["at_limit"]["failed"]}, not run {cm["at_limit"]["not_run"]}). A stated pass at 99.9 MOhm = 9.99 × 10<sup>7</sup> ohm misses the limit and is judged a fail, with the punch item “{esc(cm["below_limit_punch"][0])}” [H, S].</p>
<p>[H22] Microgrid dispatch (revision Q): the fleet is PV 300 kW at 0 $/kWh (priority 1), a BESS at 0.05 $/kWh (priority 1) and a diesel set 400 kW at 0.25 $/kWh (priority 2), so the order is PV, BESS, diesel. The BESS controller holds 100 kWh and 50 kW at 0.32 SOC with a 0.10 floor. Grid-connected, the margin is 0.32 − 0.10 = 0.22 &ge; 0.05, so the BESS gives 50 kW, and 600 kW is met by 300 + 50 + 250; the module gives {em['grid_dispatch_kw']['pv']:g}, {em['grid_dispatch_kw']['bess']:g} and {em['grid_dispatch_kw']['diesel']:g} kW. Islanded, the floor is 0.10 + 0.20 = 0.30, the margin 0.02, and the BESS gives 50 &times; 0.02 / 0.05 = 20 kW, so the diesel set carries 280 kW; the module gives {em['island_dispatch_kw']['bess']:.6f} and {em['island_dispatch_kw']['diesel']:.6f} kW. With the revision L record (H18), which trips, one cycle at 900 kW islands the grid and generates 300 + 20 + 400 = 720 kW, leaving 180 kW unserved; the module gives mode {esc(em['island_update']['mode'])}, {em['island_update']['generation_kw']:.6f} kW, {em['island_update']['unserved_kw']:.6f} kW unserved and {em['island_update']['grid_import_kw']:g} kW import at {em['island_update']['frequency_hz']:g} Hz [H, S].</p>
<p>[H23] GOOSE publisher (revision R): IED1, access point AP1, logical device LD0, control block IED1/LLN0$GO$gcb01 with app_id 1, confRev 1, maxTime 1000 ms and minTime 4 ms, and a dataset of stVal (BOOLEAN) and q (QUALITY). Python's <code>hex(1)</code> is <code>0x1</code>, so the GOOSEControl entry is appID 0x1, and the FCDA list holds the two names and types in dataset order; the module gives appID {esc(go['scl_goose_control']['appID'])}, maxTime {go['scl_goose_control']['maxTime']} and minTime {go['scl_goose_control']['minTime']}, and FCDA {esc(", ".join(f"{f['daName']} ({f['daType']})" for f in go['scl_fcda']))}. A subscriber with app_id 1, the same dataset reference and inputs stVal and q passes (pass {go['bind_carried']['pass']}). Inputs stVal and mag give one issue, because mag is not in the dataset: “{esc(go['bind_missing']['issues'][0])}”. App_id 0x99 with inputs mag, t, mag gives three issues, the app_id mismatch and mag and t once each; the module gives {len(go['bind_app_id_and_missing']['issues'])}. App_id 0x4000 is outside the range: <code>{esc(go['app_id_above_range'])}</code> [H, S].</p>
<p>[H24] Data-centre path (revision S): ratings 400, 200 and 100 kVA with efficiencies 0.5, 0.75 and 0.8 give a cascaded efficiency of 0.5 &times; 0.75 &times; 0.8 = 0.3 and an effective capacity of 100 &times; 0.3 = 30 kVA; the module gives {dc['cascaded_efficiency']:.6f}, {dc['bottleneck_kva']:g} kVA and {dc['effective_capacity_kva']:.6f} kVA. Propagating the losses downstream of each component gives min(400 &times; 0.3, 200 &times; 0.6, 100 &times; 0.8) = 80 kVA, so the local estimate is 62.5 % lower, as its docstring states. Two paths of UPS and STS with no shared component have no SPOF ({len(dc['spofs_independent'])} listed) and local level {dc['tier_independent']}; one switchgear in both paths is the SPOF ({esc(", ".join(dc['spofs_shared']))}) and the level falls to {dc['tier_shared']}, from UPS presence alone. An empty topology is level {dc['tier_empty']} [H, S].</p>
<p>[H25] Critical power (revision T): four 500 kW modules on one bus, N+1, derated 0.8, give 4 &times; 500 &times; 0.8 = 1600 kW usable; the module gives {cpa['usable_kw']:g} kW. At 1200 kW each module carries 300 kW, and the loss of one leaves 1200 kW, so nothing is short (module: {cpa['worst_single_failure']['remaining_kw']:g} kW left, {cpa['worst_single_failure']['shortfall_kw']:g} kW short, concurrently maintainable: {'yes' if cpa['concurrently_maintainable'] else 'no'}); the shared output bus means it is not fault tolerant (module: fault tolerant {'yes' if cpa['fault_tolerant'] else 'no'}). At 1300 kW the loss of one leaves 1300 &minus; 1200 = 100 kW short; the module gives {cpo['worst_single_failure']['shortfall_kw']:g} kW and concurrently maintainable: {'yes' if cpo['concurrently_maintainable'] else 'no'}. Three 500 kW units with q = 0.02 follow the binomial: (0.98)<sup>3</sup> = 0.941192, 3 &times; 0.02 &times; 0.98<sup>2</sup> = 0.057624, 3 &times; 0.02<sup>2</sup> &times; 0.98 = 0.001176 and 0.02<sup>3</sup> = 8 &times; 10<sup>&minus;6</sup> (Table 5j). A 900 kW load is carried with one unit out (1000 kW) but not with two (500 kW), so LOLP = 0.001176 + 0.000008 = 0.001184 and 0.001184 &times; 8760 = 10.372 h a year; the module gives {cpv['loss_of_load_probability']:.6g}, availability {cpv['availability']:.6f} and {cpv['loss_of_load_h_per_yr']:.3f} h, with N = {cpv['units_required_n']} and N+1 met: {'yes' if cpv['meets_n_plus_k'] else 'no'} [H, S].</p>
<table><thead><tr><th>Capacity out [kW]</th><th>Available [kW]</th><th>Hand form</th><th>Probability</th><th>Cumulative</th><th>Carries 900 kW</th></tr></thead><tbody>{copt_rows}</tbody></table>
<p class="caption">Table 5j. Capacity-outage table of three 500 kW units with q = 0.02, and the 900 kW load check (revision T) [H, S].</p>
<p>[H26] Campus cash-flow measures (revision V): flows of &minus;100, 60 and 60 USD million at mid-year give &minus;100 / 1.1<sup>0.5</sup> + 60 / 1.1<sup>1.5</sup> + 60 / 1.1<sup>2.5</sup> = &minus;95.346259 + 52.007050 + 47.279137 = 3.939928 USD million at 10 % (Table 5l); the module gives {ce['npv_10pct_mm']:.6f}. At the IRR the half-year factor cancels, so with x = 1 / (1 + r), 60 x<sup>2</sup> + 60 x &minus; 100 = 0, x = (&minus;60 + &radic;27,600) / 120 = 0.884437 and r = 0.130662; the module gives {ce['irr']:.6f}. Cumulative cash is &minus;100, &minus;40 and +20, so it turns positive 40 / 60 of the way through the third year: payback 2.667 years; the module gives {ce['payback_years']:.3f}. A fourth year of &minus;50 takes the total to &minus;30 again, and the module gives no payback ({'None' if ce['payback_years_late_loss'] is None else ce['payback_years_late_loss']}) [H, S].</p>
<table><thead><tr><th>Index i</th><th>Flow [USD million]</th><th>Years discounted</th><th>1.1<sup>&minus;(i + 0.5)</sup></th><th>Present value [USD million]</th><th>Cumulative flow [USD million]</th></tr></thead><tbody>{campus_rows}</tbody></table>
<p class="caption">Table 5l. Mid-year discounting and cumulative cash of the H26 flows at 10 % (revision V) [H, S].</p>
<p>[H27] Campus cash flows (revision W), one synthetic block of 10 MW IT load: facility 10 &times; 10 = 100 USD million in index 0; IT 5 &times; 10 = 50 paid in index 1, the year before the power arrives in index 2; revenue 4 &times; 10 = 40, power 10 &times; 1.25 &times; 8,760 &times; 0.8 &times; 50 / 10<sup>6</sup> = 4.38 and other cost 0.5 &times; 10 = 5 a year over the 2-year IT life (indices 2 and 3). Deductions: 85 % of each capital sum at once and 15 % over 5 years, with the part past the last year taken in the last year, give 85 + 3 = 88, 42.5 + 3 + 1.5 = 47, 3 + 1.5 = 4.5 and 3 + 3 + 1.5 + 1.5 + 1.5 = 10.5. Tax at 20 % of revenue less power, other cost and deductions is &minus;17.6, &minus;9.4, 0.2 &times; 26.12 = 5.224 and 0.2 &times; 20.12 = 4.024; the module gives {', '.join(f'{t:.3f}' for t in cw['tax_mm'])}. Net flows are &minus;82.4, &minus;40.6, 25.396 and 26.596 (Table 5m). Revenue enters linearly: each USD million per MW a year adds 10 &times; (1 &minus; 0.2) = 8 to indices 2 and 3 after tax, so the break-even rate at 10 % is &minus;NPV<sub>0</sub> / (8 (1.1<sup>&minus;2.5</sup> + 1.1<sup>&minus;3.5</sup>)) = 10.206476, with NPV<sub>0</sub> the net present value at zero revenue; the module's bisection gives {cw['breakeven_revenue_10pct']:.6f} and an NPV of {cw['npv_at_breakeven_mm']:.2e} there [H, S].</p>
<table><thead><tr><th>Index i</th><th>Facility</th><th>IT</th><th>Revenue</th><th>Power</th><th>Other cost</th><th>Tax</th><th>Net</th></tr></thead><tbody>{campus_w_rows}</tbody></table>
<p class="caption">Table 5m. Yearly flows of the H27 campus block [USD million] (revision W) [H, S].</p>
<p>[H28] Campus paths and sensitivity (revision X), on the H27 block. <i>Later generation</i> (two generations, later contracts at 0.75 of the rate): the second IT purchase of 50 USD million falls in index 3, the year before its life (indices 4 and 5), where revenue is 4 &times; 0.75 &times; 10 = 30. The second purchase is deducted 42.5 + 1.5 in index 3, 1.5 in index 4 and 4.5 in index 5, so deductions are 88, 47, 4.5, 48.5, 6 and 6, and tax is &minus;17.6, &minus;9.4, 5.224, 0.2 &times; (30.62 &minus; 48.5) = &minus;3.576, 0.2 &times; (30 &minus; 9.38 &minus; 6) = 2.924 and 2.924; the module gives {', '.join(f'{t:.3f}' for t in cx['later_generation']['tax_mm'])}. <i>Power one year late</i>: facility spending keeps index 0, the IT purchase waits until index 2 and revenue moves to indices 3 and 4; the 100 USD million facility is deducted 3 in index 1 against no income, a net inflow of 0.6. Net flows are &minus;82.4, 0.6, &minus;40.6, 25.396 and 25.996; the module gives {', '.join(f'{v:.3f}' for v in cx['delay']['net_mm'])}. <i>One year late, IT already bought</i>: the IT is paid in index 1 as planned and its 2-year life ends in index 3 as planned, so only index 3 earns; net flows are &minus;82.4, &minus;40.6, 0.2 &times; 4.5 = 0.9 and 26.596; the module gives {', '.join(f'{v:.3f}' for v in cx['delay_bought']['net_mm'])}. <i>Sensitivity</i> (Table 5n), base NPV at 10 % {cx['base_npv_10pct_mm']:.3f} USD million: revenue &plusmn;20 % moves each earning year by 0.8 &times; 10 &times; 0.8 = 6.4 after tax, &plusmn;6.4 &times; (1.1<sup>&minus;2.5</sup> + 1.1<sup>&minus;3.5</sup>) = &plusmn;9.628; power price &plusmn;50 % moves power by 2.19 a year, &plusmn;1.752 after tax and &plusmn;2.636 in NPV; capital +20 % adds 20 and 10 in indices 0 and 1 less 20 % tax on 20 % more deductions (88, 47, 4.5, 10.5), a change of &minus;16.48, &minus;8.12, 0.18 and 0.42, &minus;22.309 in NPV; the two delay rows equal the paths above [H, S].</p>
<table><thead><tr><th>Sensitivity</th><th>Case</th><th>Changed inputs</th><th>NPV at 10 % [USD million]</th><th>Change from base [USD million]</th></tr></thead><tbody>{campus_x_rows}</tbody></table>
<p class="caption">Table 5n. Sensitivity rows of the H27 campus block, unfavourable case first (revision X) [H, S].</p>
<p>[H29] Input table and comparison cases (revision Y). A synthetic table holds the H27 block, discount rates 8 and 10 % and the comparison inputs of Table 5o; <code>load_inputs</code> keeps the one-value lists as lists (facility phasing {'; '.join(format(v, 'g') for v in cy['loaded']['facility_phasing'])}), splits the rates on ';' ({'; '.join(format(v, 'g') for v in cy['loaded']['discount_rates'])}) and <code>base_case</code> turns the year and count inputs into whole numbers (IT life {cy['base_case']['it_life_years']}, start years {'; '.join(str(v) for v in cy['base_case']['block_start_years'])}) with the later-contract factor {cy['base_case']['later_revenue_factor']:g} and no delay, because it reads only the first 16 fields. <code>run</code> repeats the revision W flows and break-even revenue ({cy['breakeven_revenue_mm_per_mw_year']['10%']:.6f} at 10 %) and the six sensitivity rows of revision X. <i>Late-2026 prices</i> (facility 12, IT 6 and revenue 5 USD million per MW): capital 120 and 60 in indices 0 and 1, deductions 102 + 3.6 = 105.6, 51 + 3.6 + 1.8 = 56.4, 5.4 and 7.2 + 5.4 = 12.6, tax &minus;21.12, &minus;11.28, 0.2 &times; (50 &minus; 9.38 &minus; 5.4) = 7.044 and 5.604; the break-even revenue at 10 % is 5 + 84.967 / (8 &times; (1.1<sup>&minus;2.5</sup> + 1.1<sup>&minus;3.5</sup>)) = 12.060, and the module gives {cy['late_2026_prices']['breakeven_revenue_mm_per_mw_year']['10%']:.3f}. <i>Landlord</i> (rent 150 USD per kW a month = 150 &times; 12 / 1,000 = 1.8 USD million per MW a year; no IT, no power): revenue 18 in indices 2 and 3 against other cost 5, deductions 88, 3, 3 and 6, tax &minus;17.6, &minus;0.6, 2 and 1.4. The landlord case keeps the table's full other cost; whether part of it belongs to the tenant is not established. <i>LNG terminal</i> (capital 100 over the campus phasing, fee 30 and cost 5 a year for a 2-year contract from index 1, the year after the phasing ends): deductions 88, 3 and 9, tax &minus;17.6, 4.4 and 3.2. <i>Revenue scan</i>: {cy['scan_points']} rates from 6 to 24; net flows sum to 16 R &minus; 135.008 at a zero rate, so the IRR is zero at R = 135.008 / 16 = {cy['zero_irr_revenue']:.3f}, where the module gives an IRR {'within 1e-9 of zero' if abs(cy['irr_at_zero_irr_revenue']) < 1e-9 else format(cy['irr_at_zero_irr_revenue'], 'g')}, between the scan values {cy['irr_by_revenue']['8']:.4f} at 8 and {cy['irr_by_revenue']['8.5']:.4f} at 8.5. <code>main</code> prints the same JSON as <code>run</code>: {'yes' if cy['main_matches_run'] else 'no'} [H, S].</p>
<table><thead><tr><th>Case</th><th>Net flows by hand [USD million]</th><th>NPV at 10 % [USD million]</th><th>NPV at 8 % [USD million]</th></tr></thead><tbody>{campus_y_rows}</tbody></table>
<p class="caption">Table 5o. Comparison cases of <code>run</code> on the H29 synthetic table, net flows from index 0 (revision Y) [H, S].</p>
<p>[H30] Cited table copy (revision Y), <code>{CITED_TABLE}</code>. Table 5p repeats the arithmetic each row's note states; the sources behind the operands are not re-read, so the values themselves are not established here. The IT rate note gives 29 and the table carries 30, the rounding to the central value that the note states. The LNG pre-tax NPV at 8 % of the copy is, in closed form, &minus;11,800 &times; (0.15 &times; 1.08<sup>&minus;0.5</sup> + 0.30 &times; 1.08<sup>&minus;1.5</sup> + 0.35 &times; 1.08<sup>&minus;2.5</sup> + 0.20 &times; 1.08<sup>&minus;3.5</sup>) + (1,287 &minus; 421.2) &times; 1.08<sup>&minus;4.5</sup> &times; (1 &minus; 1.08<sup>&minus;20</sup>) / (1 &minus; 1.08<sup>&minus;1</sup>); the module gives {cy['cited']['lng_terminal']['npv_pre_tax_usd_bn']['8%']:.6f} USD billion [H, S].</p>
<table><thead><tr><th>Key</th><th>Arithmetic in the note</th><th>Result</th><th>Table value</th><th>Operands found in the note</th></tr></thead><tbody>{cited_rows}</tbody></table>
<p class="caption">Table 5p. Arithmetic stated in the cited table copy, repeated (revision Y) [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p>For revision Y, <code>tests/power/datacenter/test_campus_inputs_7106.py</code> checks that a bad input is refused by name; on the unfixed module 9 of its 11 tests failed (the valid table and the duplicate key passed). The report test repeats H29 and H30 from the closed forms on the delivered results and on a fresh run [T].</p>
<p>For revision X, the report test repeats H28 from the closed forms on the delivered results and on a fresh run, and a copy that ignores the later-contract factor fails it; on the revision W builder its three new tests failed. No module change [T].</p>
<p>For revision W, the report test repeats H27 from the closed forms on the delivered results and on a fresh run; on the revision V builder its three new tests failed. No module change [T].</p>
<p>For revision V, the report test repeats H26 and F26 from the closed forms on the delivered results and on a fresh run; on the revision U builder its three new tests failed. No module change [T].</p>
<p>For revision T, the report test repeats H25 from the closed forms on the delivered results and on a fresh run; on the revision S builder its three new tests failed. No module change [T].</p>
<p>For revision S, <code>tests/power/datacenter/test_validator_spof_paths_7106.py</code> checks H24 and the SPOF cases; it failed on the unfixed module (1 failed, 3 passed: only the case with a component listed twice in one path failed). The report test repeats H24 and F25 [T].</p>
<p>For revision R, <code>tests/power/protocols/test_goose_binding_inputs_7106.py</code> checks the binding cases of H23; it failed on the unfixed module (2 failed, 2 passed: the cases with every input carried passed, and both cases with a missing input failed). The report test repeats H23, F23 and F24 [T].</p>
<p>For revision P, <code>tests/power/commissioning/test_commissioning_resistance_criterion.py</code> covers the inclusive limits, unit scaling and refused readings. The report test repeats H21 and F20 [T].</p>
<p>For revision Q, <code>tests/power/microgrid/test_microgrid_ems_inputs_7106.py</code> checks H22 and the F21 refusals; it failed on the unfixed module (9 failed, 4 passed: the hand cases passed and every refusal failed). The report test repeats H22, F21 and F22 [T].</p>
<p>For revision G, <code>tests/power/microgrid/test_droop_no_load_7106.py</code> checks the no-load setting against the hand cases of F7 and its input limits.</p>
<p>For revision H, <code>tests/power/microgrid/test_droop_iso_saturation_7106.py</code> checks isochronous saturation by hand: 500 kW isochronous with a 1000 kW, 5 % droop unit at 1200 kW gives 700 kW on the droop unit at 60 − 3 × 0.7 = 57.9 Hz, and 59.4 Hz with the droop unit set to 61.5 Hz; at 1800 kW, 300 kW is unserved with both units at rating. An isochronous-only group and a load within the isochronous rating keep their earlier results.</p>
<p><code>tests/power/microgrid/test_droop_inputs_7106.py</code> checks input limits, convergence and that served plus unserved load equals the load at full capacity. <code>tests/reporting/test_power_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call. Frequencies are checked to 1e-4 Hz below saturation, and every row is checked for a power balance within 0.01 kW and utilisation within 0.002 percentage points. The test also rebuilds the report byte for byte and checks the manifest digests [T]. The comparator is hand arithmetic on synthetic inputs; no measured island data or second implementation is compared.</p>
<p>For revision C, <code>tests/power/analysis/test_load_flow.py</code> and <code>test_reference_cases.py</code> cover Y, the tap convention and a solved three-bus case. <code>tests/power/analysis/test_load_flow_inputs_7106.py</code> covers F8 and F9, and <code>test_load_flow_q_limits_7106.py</code> covers the PV reactive limits of revision K against the hand cases at q<sub>max</sub> and q<sub>min</sub>. The report test checks each converged two-bus case against the closed form to 1e-5 (the solver stops at a 1e-6 pu mismatch), the zero active loss, and that 5.5 pu does not converge [T].</p>
<p>For revision D, <code>tests/power/microgrid/test_bess_controller.py</code> covers the derating, clamping and SOC update, and <code>test_bess_inputs_7106.py</code> covers F11 to F13. The report test checks every row of Table 8 against the hand limits to 1e-9 kW, the worked step and the F13 case [T].</p>
<p>For revision I, <code>tests/power/protection/test_fault_current_8056.py</code> checks the published example (1,804 A, 154,097 kVA, 0.97 %, 26,845 A and 31,374 A to the article's rounding), the X/R reporting, the rating margin and the refusals. The report test repeats H17 to a relative 1e-12 [T, P].</p>
<p>For revision L, <code>tests/power/microgrid/test_island_detector.py</code> covers the ROCOF slope, the vector shift wrap and the trip logic at and above the thresholds. <code>test_island_inputs_7106.py</code> checks H18 to a relative 1e-9 and the refusals of F15 and F16. The report test repeats H18 [T].</p>
<p>For revision O, <code>tests/power/protection/test_arc_flash_lee_8056.py</code> checks H20, the published cal/cm² constant, the boundary level, the voltage flag and the input refusals. The report test repeats H20 to a relative 1e-12 and the published form to 1e-4 [T, P].</p>
<p>For revision M, <code>tests/power/protection/test_relay_coordination.py</code> covers the three inverse curves, definite time, the grading margin and the crossing search. <code>test_relay_inputs_7106.py</code> checks H19 to a relative 1e-9 and the refusals of F17 and F18. The report test repeats H19 [T].</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Load [kW]</th><th>Frequency [Hz]</th><th>A [kW]</th><th>B [kW]</th><th>Unserved [kW]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Load sweep, generators A and B in droop, 60 Hz nominal.</p>
<table><thead><tr><th>Load P [pu]</th><th>Converged</th><th>Iterations</th><th>V<sub>2</sub> [pu]</th><th>Angle 2 [deg]</th><th>Slack Q [pu]</th><th>Hand form</th></tr></thead><tbody>{lf_rows}</tbody></table>
<p class="caption">Table 7. Two-bus load flow, x = 0.1 pu, unity power factor load, flat start [H, S].</p>
<table><thead><tr><th>SOC</th><th>Discharge limit [kW]</th><th>Island discharge limit [kW]</th><th>Charge limit [kW]</th></tr></thead><tbody>{bess_rows}</tbody></table>
<p class="caption">Table 8. Battery power limits against SOC: 100 kWh, 50 kW, SOC 0.10 to 0.90 [H, S].</p>
<table><thead><tr><th>Fault quantity</th><th>Module</th><th>Hand form and published value</th></tr></thead><tbody>{fault_rows}</tbody></table>
<p class="caption">Table 9. Three-phase bolted fault current at the 480 V bus of the IAEI example [H17, S, P]. X/R is not established because no %R and %X split is given.</p>
<table><thead><tr><th>Quantity</th><th>Module</th><th>Hand value</th><th>Default threshold</th><th>Trip</th></tr></thead><tbody>
<tr><td>ROCOF [Hz/s]</td><td>{il['rocof_hz_per_s']:.6f}</td><td>−0.950000 [H18]</td><td>{il['thresholds']['rocof_hz_per_s']:.1f}</td><td>{'yes' if il['rocof_tripped'] else 'no'}</td></tr>
<tr><td>Vector shift [deg]</td><td>{il['vector_shift_deg']:.3f}</td><td>20.000 [H18]</td><td>{il['thresholds']['vector_shift_deg']:.1f}</td><td>{'yes' if il['vector_shift_tripped'] else 'no'}</td></tr>
</tbody></table>
<p class="caption">Table 10. Island detection on the synthetic samples of H18; the detector trips: {'yes' if il['tripped'] else 'no'} [H, S].</p>
<table><thead><tr><th>Quantity</th><th>Module</th><th>Hand value</th></tr></thead><tbody>
<tr><td>Downstream time [s]</td><td>{gr['downstream_time_s']:.6f}</td><td>0.689081 [H19]</td></tr>
<tr><td>Upstream time [s]</td><td>{gr['upstream_time_s']:.6f}</td><td>2.616167 [H19]</td></tr>
<tr><td>Margin [s]</td><td>{gr['margin_s']:.6f}</td><td>1.927086 [H19]</td></tr>
</tbody></table>
<p class="caption">Table 11. Very-inverse grading of two synthetic relays at 2000 A against a {gr['min_margin_s']:.1f} s required margin; the pair passes: {'yes' if gr['pass'] else 'no'} [H, S].</p>
<p>Frequency falls linearly at 60 / 35,000 Hz per kW until A saturates at 1400 kW. From there it falls faster, at 0.006 Hz per kW, because only B responds. At 1500 kW and above the frequency is not unique: every frequency at or below 57.0 Hz gives 1500 kW. The solver reports one point in that range, and the load above 1500 kW is unserved. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A NaN load returned nominal frequency and zero served and unserved load. Positive infinity gave infinite unserved load. The solver rejects non-finite loads, invalid generator records and non-positive or mismatched nominal frequencies [S, T].</li>
<li><b>F2, fixed.</b> A non-isochronous 0 % droop machine produced 0 kW at every frequency, while its rating counted as capacity. With 1500 kW of load on 1000 kW at 0 % plus 1000 kW at 5 %, the solver served 1000 kW and reported 0 kW unserved. It now raises <code>{esc(w['f2_zero_droop'])}</code> [S, T].</li>
<li><b>F3, fixed.</b> The droop-only bisection broke on the power tolerance after it had moved a bound. It then returned the midpoint of the new interval, not the point that met the tolerance. At 1500 kW on the 1500 kW pair it served 1492.45 kW and reported 0 kW unserved. The solver returns the converged point or raises ValueError if frequency resolution prevents a balance [S, T].</li>
<li><b>F4, fixed.</b> <code>recommend_droop_settings</code> turned a NaN split into a 10 % droop through its clamp, and accepted splits summing to 0.6. Both are now refused [S, T].</li>
<li><b>F5, fixed.</b> For equal ratings and fractions 0.9999 and 0.0001, a 5 % mean requires 0.001 % and 9.999 %. The former falls below 0.01 %. Recommendations outside [0.01, 10] % now raise ValueError because clipping changes the split [S, T].</li>
<li><b>F6, fixed.</b> The solver rejects negative load. Zero load gives zero output at nominal frequency [S, T].</li>
<li><b>F7, fixed in revisions G and H.</b> Every governor had its no-load frequency at the island nominal frequency, so a droop unit supplied 0 kW there. <code>GovernorDroop.no_load_freq_hz</code> (optional, default nominal) now shifts the droop line: a 1000 kW, 5 % unit set to 61.5 Hz carries 500 kW at 60 Hz. With an isochronous unit it takes 500 kW of a 1200 kW load; below 500 kW the isochronous unit unloads to 0 kW and the droop unit sets a frequency above nominal (60.6 Hz at 300 kW; reverse power is not modelled). Revision H adds isochronous saturation: in a mixed group, demand above the isochronous rating was reported as unserved at nominal frequency (700 kW of 1200 kW with a 500 kW isochronous unit and a 1000 kW droop unit). The isochronous units now run at their ratings and the droop units carry the excess at a frequency below nominal (57.9 Hz in that case). An isochronous-only group still reports the excess as unserved at nominal frequency; its frequency collapse is not modelled. The recommendation assumes droop units with a common no-load setting [H, S, T].</li>
<li><b>F8, fixed.</b> <code>Network</code> accepted a branch to a bus that is not in the network; <code>solve_power_flow</code> then raised <code>KeyError: 9</code>. A branch with both ends on one bus was accepted: with a tap it added a shunt to Y and was reported as a branch flow. Both now raise ValueError (<code>{esc(lfd['f8_unknown_bus'])}</code>; <code>{esc(lfd['f8_self_loop'])}</code>) [S, T].</li>
<li><b>F9, fixed.</b> A NaN resistance, reactance, charging or tap passed <code>r == 0 and x == 0</code> and <code>tap &lt;= 0</code>, and NaN bus numbers and a NaN upper voltage limit passed the bus checks, so the solve ran on NaN. Bus and branch numbers must now be finite (<code>{esc(lfd['f9_nan_tap'])}</code>) [S, T].</li>
<li><b>F10, fixed in revisions F and K.</b> When <code>converged</code> was false the bus and branch results were the last iterate, not a solution; at {lfd['f10_not_converged']['p_load_pu']:.1f} pu they are now empty. <code>v_min_pu</code> and <code>v_max_pu</code> were stored but not compared with the result. Each bus result now carries <code>v_status</code> (low, high or ok, limits inclusive), and <code>voltage_violations</code> lists the buses outside their limits: at 3 pu the load bus at {lfd['f10_low_voltage']['v_pu']:.6f} pu is {lfd['f10_low_voltage']['v_status']} against a {lfd['f10_low_voltage']['v_min_pu']:.2f} pu floor. PV reactive limits were not applied, so a PV bus held its voltage with any reactive output. Revision K adds optional <code>q_min_pu</code> and <code>q_max_pu</code> on <code>Bus</code>: a PV bus whose generator would leave them is held at the limit as a PQ bus and the solve is repeated, as MATPOWER's <code>pf.enforce_q_lims</code> does; a bus is not switched back. A PV bus set to {lfq['v_set_pu']:.1f} pu with a {lfq['q_load_pu']:.1f} pu reactive load and q<sub>max</sub> = {lfq['q_max_pu']:.1f} pu is held at {lfq['q_gen_pu']:.6f} pu ({lfq['q_limit']}) and solves to {lfq['v_pu']:.6f} pu; by hand, 10 V<sub>2</sub> (V<sub>2</sub> &minus; 1) = 0.3 &minus; 0.5 gives V<sub>2</sub> = (1 + 0.92<sup>0.5</sup>) / 2 = 0.979583 pu, and the slack supplies {lfq['slack_q_pu']:.6f} pu [H, S, T].</li>
<li><b>F11, fixed.</b> <code>BESSController</code> accepted a NaN SOC, because NaN fails both <code>soc &lt; soc_min</code> and <code>soc &gt; soc_max</code>. It also accepted zero capacity (a division by zero at the first step), negative or infinite power, and SOC limits outside 0 to 1. Each is now refused (<code>{esc(bd['f11_nan_soc'])}</code>; <code>{esc(bd['f11_zero_capacity'])}</code>) [S, T].</li>
<li><b>F12, fixed.</b> A NaN request failed <code>requested_kw &gt;= 0</code>, took the charge branch and returned a NaN setpoint. In <code>update_soc</code> a NaN power or time step set SOC to soc_max, because min(0.9, NaN) is 0.9, and a negative time step ran the battery backwards. These are now refused (<code>{esc(bd['f12_nan_request'])}</code>; <code>{esc(bd['f12_negative_dt'])}</code>) [S, T].</li>
<li><b>F13, fixed in revision E.</b> <code>update_soc</code> clamped SOC to its limits and returned nothing. 50 kW for 2 h from 0.50 SOC asks {bw['f13_energy_asked_kwh']:.0f} kWh, but only {bw['f13_energy_available_kwh']:.0f} kWh lie above soc_min; SOC ends at {bw['f13_soc_after']:.2f}, and the shortfall was not reported. <code>update_soc</code> now returns the energy actually delivered, {bw['f13_energy_delivered_kwh']:.3f} kWh here (positive = discharge), so the caller can compare it with the energy asked [S, T].</li>
<li><b>F14, fixed in revision J.</b> <code>fault_current_point_to_point</code> set <code>rating_satisfied</code> from <code>margin &gt;= 0</code>, so a rating one floating-point step below the computed current read as failing. The check now uses <code>common.limits.within_limit</code>, which judges equality to a relative 1e-9 as other checks in the repository do; a rating 1e-6 relative below the current still fails, and the reported margin is unchanged [S, T].</li>
<li><b>F15, fixed in revision L.</b> <code>compute_rocof</code> took n from the timestamps but summed over <code>zip</code>, which stops at the shorter list. Three times against two frequencies therefore gave a slope from mismatched sums instead of an error. Unequal lists are now refused (<code>{esc(il['f15_unequal_lengths'])}</code>) [S, T].</li>
<li><b>F16, fixed in revision L.</b> A NaN frequency gave a NaN ROCOF, and a NaN angle a NaN shift; <code>abs(NaN) &gt;= threshold</code> is false, so a bad record read as no trip. Timestamps that were all equal returned 0 Hz/s, which also reads as a steady grid. Each is now refused (<code>{esc(il['f16_nan_frequency'])}</code>; <code>{esc(il['f16_equal_times'])}</code>; <code>{esc(il['f16_nan_angle'])}</code>) [S, T].</li>
<li><b>F17, fixed in revision M.</b> <code>coordination_check</code> compared the margin with any requested value. With <code>min_margin_s</code> = −2 s, an upstream relay at 0.5 s and a downstream relay at 2.0 s gave a margin of −1.5 s and passed, although the backup trips first. A NaN margin never passed and gave no reason. Both are now refused (<code>{esc(gr['f17_negative_margin'])}</code>; <code>{esc(gr['f17_nan_margin'])}</code>) [S, T].</li>
<li><b>F18, fixed in revision M.</b> <code>DifferentialRelay</code> checked the minimum operate current with <code>&lt;= 0</code>, which NaN passes, and did not check the restraint current; <code>OvercurrentRelay</code> did not check the instantaneous pickup. A NaN, infinite or negative setting was stored. Each is now refused (<code>{esc(gr['f18_nan_minimum_operate'])}</code>; <code>{esc(gr['f18_negative_restraint'])}</code>; <code>{esc(gr['f18_zero_instantaneous'])}</code>) [S, T].</li>
<li><b>F19, open.</b> <code>arc_flash_incident_energy_lee</code> accepts any positive working distance, while <code>arc_flash_incident_energy</code> refuses distances below 305 mm (<code>{esc(ar['f19_dispatcher_100_mm'])}</code>). At 100 mm the Lee interface returns {ar['f19_lee_100_mm_j_per_cm2']:,.1f} J/cm², 914.4² / 100² times the 914.4 mm value, with no warning. Whether the Lee interface should share the floor is not established; its Deckhand tool takes the same inputs [S, T].</li>
<li><b>F20, fixed in revision U.</b> The validator rejects a pass and a fail for the same step before counting results. The duplicate FAT-001 example produces <code>{esc(cm["f20_duplicate"])}</code> [S, T].</li>
<li><b>F21, fixed in revision Q.</b> <code>MicrogridEMS.merit_order_dispatch</code> and <code>update</code> took any load. A NaN load failed <code>remaining &lt;= 0</code> and <code>min</code> returned NaN, so every asset was dispatched NaN kW; an infinite load dispatched every asset at its limit and reported infinite unserved load; <code>True</code> was read as 1 kW. The load is now a real number, finite and &ge; 0: <code>{esc(em['f21_nan_load'])}</code>; <code>{esc(em['f21_negative_load'])}</code> [S, T].</li>
<li><b>F22, fixed in revision U.</b> After 300 kW of PV generation the 600 kW load leaves 300 kW to serve. The smallest of that demand, the 50 kW controller limit and the 30 kW battery rating is 30 kW. Dispatch gives {em['f22_bess_dispatch_kw']:g} kW [S, T].</li>
<li><b>F23, open.</b> <code>GOOSEControlBlock</code> checks app_id only. A block with min_time_ms {go['inputs']['f23_times_ms'][0]} above max_time_ms {go['inputs']['max_time_ms']} is {esc(go['f23_min_above_max'])}, and a min_time_ms of {go['inputs']['f23_times_ms'][1]} is {esc(go['f23_zero_min'])}. The module states no rule for the retransmission times and no published limit is held here, so the change waits for a cited basis [S, T].</li>
<li><b>F24, fixed in revision R.</b> <code>validate_binding</code> compared app_id and the dataset reference but did not read <code>GOOSESubscriber.inputs</code>, which the module documents as the attribute names consumed from the dataset. A subscriber consuming an attribute the dataset does not carry passed. Each missing input is now listed once as an issue [S, T].</li>
<li><b>F25, fixed in revision S.</b> <code>TopologyValidator.find_spofs</code> counted every listing of a component instance, so a breaker listed twice in path A of two paths reached the count of two and was reported as a single point of failure shared by both paths, although path B does not contain it. Each path now counts a component once; the module gives {len(dc['f25_spofs_repeated_in_one_path'])} SPOFs for that case [S, T].</li>
<li><b>F26, open.</b> <code>payback_year</code> returns None (no payback) for flows 10, &minus;5 and 20 USD million, although cumulative cash (10, 5, 25) is never negative; by its docstring the payback is 0 years. Campus flows start with spending, so no campus result is affected. The module gives {'None' if ce['f26_payback_never_negative'] is None else ce['f26_payback_never_negative']}. Whether a never-negative history should give 0 or a separate status is a method choice left to the module owner [S, T].</li>
<li><b>F27, open.</b> With one IT generation there is no later contract, yet <code>sensitivity</code> still returns the row "Later contracts, 20 % lower", and its result equals the base case (NPV change {cx['sensitivity']['Later contracts, 20 % lower'][0]['npv_10pct_mm'] - cx['base_npv_10pct_mm']:+.3f} USD million in Table 5n). A reader can take the row for a measured zero sensitivity when the input does not apply. Whether to drop the row or mark it not applicable is a method choice left to the module owner [S, T].</li>
<li><b>F28, open.</b> For a valid case with a one-year IT life, <code>sensitivity</code> builds the row "Power one year late, IT already bought" with a delay equal to the IT life, which <code>CampusEconomics</code> refuses, so the whole call fails ({cx['f28_one_year_life']}) and <code>run</code> fails with it. Whether to skip that row or report it as not evaluated is a method choice left to the module owner [S, T].</li>
<li><b>F29, fixed in revision Y.</b> <code>load_inputs</code> raised <code>could not convert string to float</code> for a non-numeric value without naming the input, and a list given for a single-valued input reached the calculation and raised a TypeError (for example <code>'&lt;=' not supported between instances of 'tuple' and 'int'</code>). Each now names the input: {esc(cy['f29']['text_pue'])}; {esc(cy['f29']['list_it_mw'])}; {esc(cy['f29']['list_lng_capex'])} [S, T].</li>
<li>NOT_EVALUATED: dynamics (inertia, governor time constants), reactive-power sharing between parallel machines, frequency limits of any grid code, phase-shifting transformers in the load flow, and the sub-packages <code>microgrid_ems</code> and the rest of <code>microgrid</code>. For <code>datacenter</code>: campus cost, the values of the cited campus input table against their sources (only the arithmetic in its notes is repeated), the landlord's share of other cost, the cooling plant, commissioning, the block-redundant and maintenance-mode paths of <code>critical_power_capacity</code> and a textbook capacity-outage example with a printed page, the ABS checks and EPW weather; power-factor and load-dependent loss models, and any equivalence of the local levels to Uptime Institute tiers. For <code>protocols</code>: frame encoding, retransmission timing and the IEC 61850-8-1 clauses behind the app_id range. For <code>arc_flash</code>: the IEEE 1584-2018 VCB path and its coefficients, arcing-current reduction in the Lee path, and any PPE category. For <code>relay_coordination</code>: the curve constants against IEEE C37.112, the 0.3 s default margin, breaker opening time after an instantaneous trip, differential tripping, and relay and breaker tolerances. For <code>fault_current</code>: X/R, conductor runs, motor contribution and the transformer impedance tolerance, which the module states are not established.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>For the load flow, PV reactive limits should be applied (F10). The other sub-packages should each receive a report revision. A frequency study for a real island should use the governor settings from the generator data sheets.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[D] <a href="https://github.com/NREL-Sienna/PowerSimulationsDynamics.jl/blob/03acde980eaae3e6c41a71958bce1556d05c1ab9/docs/src/component_models/outer_control.md#L36-L58">PowerSimulationsDynamics.jl, outer control, equations 2f and 2g</a>. With steady measurements, zero power references and per-unit slopes on the respective ratings, the active and reactive droop relations agree. This comparison of linear slopes does not validate a physical governor or AVR.</li>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[P] <a href="{FAULT_SOURCE}">J. Phillips, "Short-circuit calculations using transformer and source impedance", IAEI Magazine, July/August 2018</a>, worked example (free). C. Inshaw and R. A. Wilson, "Arc Flash Hazard Analysis and Mitigation", 2004, eqs (9) and (11) (free); R. H. Lee, "The Other Electrical Hazard: Electric Arc Blast Burns", IEEE Trans. Industry Applications IA-18(3), 1982, as cited by the module.</li>
<li>[S] Module sources and docstrings, and the reference cases in <code>{PACKAGE}/analysis/docs/reference-cases.md</code>; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Power module report: microgrid droop control

The [module report](index.html) reviews `{MODULE}` in `{PACKAGE}`.
It works the droop curves by hand, shares an island load between two
generators and recommends droop settings for a target split. It also sweeps
the island load to the total rating and beyond. It records six corrected findings
and F7, the no-load frequency setting (revision G) and isochronous
saturation (revision H).

Revision C reviews `{MODULE_C}`: a lossless two-bus load flow is solved in
closed form from 1 pu to past the 5 pu transfer limit. It records two fixed
input faults (F8: a branch end not in the network or on one bus; F9:
non-finite numbers) and one open finding (F10). The other power sub-packages
are not covered yet.

Revision D reviews `{MODULE_D}`: the SOC derating limits are worked by hand
at ten SOC values, with a clamp-then-step example. It records two fixed input
faults (F11: invalid constructor numbers; F12: NaN requests and invalid time
steps) and one open finding (F13: `update_soc` clamps without reporting the
energy beyond the limit). Revision E fixes F13: `update_soc` now returns the
energy actually delivered in kWh.

Revision F fixes F10 except PV reactive limits: a non-converged load flow
returns no bus or branch values, and each bus result reports `v_status`
against its voltage limits.

Revision G fixes F7 except isochronous saturation: a droop governor takes an
optional no-load frequency setting (`no_load_freq_hz`), so a droop unit can
carry load at nominal frequency.

Revision H completes F7 with isochronous saturation: demand above the
isochronous rating goes to the droop units at a lower frequency (700 kW at
57.9 Hz for a 500 kW isochronous and a 1000 kW, 5 % droop unit at 1200 kW)
instead of being reported as unserved.

The ninth revision reviews `{MODULE_I}` against the IAEI July/August 2018 worked
example: 1804.220 A full load, 0.973 % source impedance and 26,835 A at the
480 V bus (26,845 A published from rounded intermediates); 31,378 A on an
infinite bus. No code change; F14 (the rating check does not use
`within_limit`) is open.

Revision J fixes F14: the interrupting-rating check uses `within_limit`, so a
rating equal to the computed fault current within 1e-9 relative is satisfied.
The reported margin is unchanged.

Revision N: a rating between the equal-angle estimate and the infinite-bus
bound is unresolved, because the utility angle is unknown. The assumed
30,000 A rating lies between 26,835 A and 31,378 A, so the check reports null;
the margin is unchanged.

Revision L reviews `{MODULE_L}`: a four-sample least-squares ROCOF of
-0.95 Hz/s and a 350 to 10 degree vector shift of 20 degrees are worked by
hand. It fixes F15 (ROCOF from time and frequency lists of unequal length) and
F16 (a NaN sample or angle, or equal timestamps, read as no trip); both are
now refused with ValueError.

Revision M reviews `{MODULE_M}`: a very-inverse grading case is worked by
hand (0.689081 s downstream, 2.616167 s upstream at 2000 A). It fixes F17 (a
negative or NaN required margin, which passed a pair whose upstream relay
trips first) and F18 (NaN, infinite or negative differential settings and a
non-positive instantaneous pickup were stored); both are now refused with
ValueError.

Revision O reviews `{MODULE_O}`: the Lee case at 34.5 kV, 20 kA, 0.1 s and
914.4 mm is worked by hand (176.765 J/cm2, boundary 5425.60 mm) and agrees
with the Inshaw and Wilson (2004) cal/cm2 form to 1e-4. F19 is open: the Lee
interface accepts a working distance below 305 mm. The IEEE 1584-2018 VCB path
is not evaluated.

Revision P reviews `{MODULE_P}`: the FAT sequence with one subsystem
(six chained steps) and the inclusive FAT-001 limit of 100 MOhm are worked by
hand; 0.1 GOhm passes at the limit and a stated pass at 99.9 MOhm becomes a
fail with a critical punch item. Revision U closes F20 by rejecting duplicate
results before counting steps. Each prerequisite must pass and its entire
timestamp period must end by the dependent step's start. Two date-only
entries on the same day leave the dependent step unrun.

Revision Q reviews `{MODULE_Q}`: the merit-order dispatch of a PV, BESS and
diesel fleet is worked by hand (600 kW as 300, 50 and 250 kW grid-connected;
300, 20 and 280 kW islanded) and one islanded cycle at 900 kW leaves 180 kW
unserved. It fixes F21 (a NaN, infinite, negative or boolean load was taken;
NaN was dispatched to every asset). Revision U closes F22 by applying each
battery rating and sharing one discharge limit across the fleet.

Revision R reviews `{MODULE_R}`: the SCL structure of one publisher is
worked by hand (appID 0x1, two FCDA entries) with three binding cases. It
fixes F24 (a subscriber input the dataset does not carry passed
`validate_binding`). F23 is open: retransmission times are not checked.

Revision S reviews `{MODULE_S}` and `{MODULE_S2}`: a three-component path
is worked by hand (cascaded efficiency 0.3, effective capacity 30 kVA
against a propagated 80 kVA), with SPOF cases and local tier levels. It
fixes F25 (a component listed twice in one path was reported as shared by
two paths).

Revision T reviews `{MODULE_T}`: an N+1 screen of four 500 kW modules
derated 0.8 at and over its limit, and the capacity-outage table of three
500 kW units at q 0.02 (LOLP 0.001184 at 900 kW), both worked by hand. No
defect found.

Revision V reviews `npv`, `irr` and `payback_year` of `{MODULE_V}`: the
flows -100, 60 and 60 USD million give a mid-year NPV of 3.939928 at 10 %,
an IRR of 0.130662 and a payback of 2.667 years, all worked by hand. F26 is
open: a cash history that is never negative gets no payback instead of 0.

Revision W reviews `cash_flows` and `breakeven_revenue` of `{MODULE_V}` for
one synthetic 10 MW block: the yearly capital, revenue, power, other cost and
tax (-17.6, -9.4, 5.224 and 4.024 USD million) and a break-even revenue of
10.206476 USD million per MW a year at 10 %, all worked by hand.

Revision X reviews `sensitivity` of `{MODULE_V}` and the delay and
later-generation paths of `cash_flows` on the same block, all worked by hand.
F27 is open: with one IT generation the later-contracts row equals the base
case. F28 is open: a one-year IT life makes `sensitivity` refuse the case.

Revision Y reviews `load_inputs`, `base_case`, `run` and `main` of
`{MODULE_V}` on a synthetic table: the landlord, LNG terminal and late-2026
cases and the revenue scan, all worked by hand. It repeats the arithmetic in
the notes of the cited table copy and the LNG pre-tax NPV of that copy in
closed form. It fixes F29: a non-numeric value or a list for a single-valued
input is now refused by name.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_power_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_power_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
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
