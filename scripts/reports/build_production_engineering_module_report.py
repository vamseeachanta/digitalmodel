# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the production_engineering module report: inflow, ESP sizing, outflow, nodal point, method selection, PI diagnostics, test quality scoring, nonlinearity flags and the model-to-test rate check (#7109)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/production_engineering"
MODULE = f"{PACKAGE}/ipr_models.py"
ESP = f"{PACKAGE}/esp_pump_hydraulics.py"
VLP = f"{PACKAGE}/vlp_correlations.py"
NODAL = f"{PACKAGE}/nodal_solver.py"
SELECTOR = f"{PACKAGE}/method_selector.py"
PI_DIAG = f"{PACKAGE}/pi_diagnostics.py"
TQS = f"{PACKAGE}/test_quality_scorer.py"
NLF = f"{PACKAGE}/nonlinearity_flags.py"
GIGO = f"{PACKAGE}/gigo_detector.py"
RECON = f"{PACKAGE}/reconciliation_workflow.py"
ECON = f"{PACKAGE}/marginal_well_economics.py"
WORKFLOW = f"{PACKAGE}/workflow.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the inflow performance models: code review, "
        "hand-calculated linear, Vogel, Fetkovich and composite worked examples "
        "and an IPR curve sweep. flowing_pressure now refuses a non-finite rate "
        "(a NaN rate had returned Pwf = Pr for Vogel and 0 psi for Fetkovich). "
        "CompositeIpr now refuses a reservoir pressure below bubble point; it "
        "had given 455.6 bopd at zero drawdown for Pr 2000, Pb 2500, PI 1."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds esp_pump_hydraulics: TDH, stage count and brake power worked by hand. "
        "Fix F8: a design rate below the pump's minimum failed the screen, but the "
        "governing check named a passing check (pump_stages at 0.736 for 50 m3/d "
        "against an 80 m3/d minimum). The rate utilization is now the larger of "
        "rate / maximum and minimum / rate, and a failing check governs."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Adds vlp_correlations and nodal_solver: the simplified homogeneous traverse "
        "worked by hand for a water column and a gassy oil, and the Vogel/VLP operating "
        "point checked by an independent bisection. Fix F10: a zero rate raised "
        "ZeroDivisionError in the laminar friction branch; it now returns the static "
        "column (2366.667 psia for 5000 ft of water at 200 psia). Fix F11: a well that "
        "cannot flow raised 'range() arg 3 must not be zero' or brentq's sign error; it "
        "now raises a ValueError that names the missing intersection."
    ),
}, {
    "revision": "D", "date": "2026-12-25",
    "change": (
        "Adds method_selector: nine IPR selection cases and four VLP requests checked "
        "against the decision rule written from the docstrings, with five input refusals. "
        "Every selection stays NOT_EVALUATED for qualification. Fix F14: a list regime "
        "raised TypeError (unhashable) instead of the documented ValueError for an "
        "unknown regime; a non-text regime is now refused as unknown."
    ),
}, {
    "revision": "E", "date": "2026-12-25",
    "change": (
        "Adds pi_diagnostics: the PI and its Pwf-error band, the Darcy radial PI, skin, "
        "skin pressure drop, flow efficiency and PI ratio worked by hand, and eight triage "
        "cases that stop at each cause. Fix F15: a NaN choke compared as equal, so the "
        "triage diagnosed skin damage (S = 29.34) from an unrecorded choke; a water cut "
        "outside 0 to 1 and a negative GOR were also accepted. Each is now refused."
    ),
}, {
    "revision": "F", "date": "2026-12-25",
    "change": (
        "Adds test_quality_scorer: three synthetic tests scored by hand (100 Green, "
        "65 Amber, 25 Red) against the five criteria. Fix F16: a static wellhead "
        "pressure of 0 psi raised ZeroDivisionError. Fix F17: invalid records were "
        "scored as measurements; an infinite duration took the duration credit and a "
        "static pressure of -100 psi with 50 psi flowing scored 100 Green. Durations "
        "and rates must now be finite and nonnegative, pressures finite and the static "
        "pressure positive, or the scorer raises ValueError."
    ),
}, {
    "revision": "G", "date": "2026-12-25",
    "change": (
        "Adds nonlinearity_flags: three synthetic tests checked against the five flag "
        "rules (none; all five; high water cut alone at the 0.80 bound). Fix F19: the "
        "detector did not check the record, so a NaN duration or water rate and a "
        "negative flowing wellhead pressure were reported as clean, and a text well "
        "type raised KeyError. It now applies validate_test_record and refuses a "
        "flowing wellhead pressure at or below 0 psi. F20 (the choke flag is raised for "
        "a subcritical pressure ratio) and F21 (uncited thresholds) stay open."
    ),
}, {
    "revision": "H", "date": "2026-12-25",
    "change": (
        "Adds gigo_detector: three synthetic tests against a linear IPR, with the "
        "divergence and the cause rules worked by hand. Fix F22: compare did not check "
        "the record, so an infinite end rate was accepted and a 0 psi static wellhead "
        "pressure raised ZeroDivisionError; it now applies validate_test_record. Fix "
        "F23: a test GOR of 0 scf/bbl was replaced by 500 scf/bbl in the traverse, so a "
        "matched dead-oil test (6.0 % divergence) was flagged at 42.6 %. Fix F24: a "
        "non-finite model rate gave a NaN divergence and no flag; it is now refused. "
        "F25 (the 500 scf/bbl placeholder for a test without oil) and F26 (uncited "
        "thresholds) stay open."
    ),
}, {
    "revision": "I", "date": "2026-12-25",
    "change": (
        "Adds reconciliation_workflow: three synthetic tests run through the five "
        "stages, with the confidence rule and the recommendations checked by hand. Fix "
        "F27: the choke_near_critical and gas_lift_instability flags had no "
        "recommendation, so a test flagged only for the choke ratio received the "
        "closing line that test quality is acceptable and model and test are "
        "consistent; each flag now has its own line, and the closing line names the "
        "three checks without the word acceptable. F28 (nonlinearity flags do not "
        "change the confidence) stays open."
    ),
}, {
    "revision": "J", "date": "2026-12-25",
    "change": (
        "Adds marginal_well_economics and workflow. Three synthetic wells give keep, "
        "shut in and plug now, each NPV checked against the closed-form annuity, and "
        "the month-1 price breakeven against its closed form; the workflow nodal route "
        "reproduces the revision C operating point. Fixes F29 (a NaN price, "
        "differential or discount rate gave NaN NPVs and still a decision), F30 (a NaN "
        "or infinite workover cost and a NaN uplift were accepted) and F31 (the horizon "
        "took True as one month) and F33 (the rationale counted the first negative "
        "month as a month of positive cash). F32 (the workflow fills uncited fluid "
        "and tubing defaults without recording them) stays open."
    ),
}, {
    "revision": "K", "date": "2026-12-27",
    "change": "Use an assumed gas-free outflow for the nodal solver and workflow regression, label water rates and compare gassy flow with shut-in.",
}]
SOURCES = [
    f"{PACKAGE}/__init__.py", MODULE, ESP, VLP, NODAL, SELECTOR, PI_DIAG, TQS, NLF, GIGO, RECON,
    ECON, WORKFLOW,
    "tests/production_engineering/test_marginal_inputs_7109.py",
    "tests/production_engineering/test_marginal_well_economics.py",
    "tests/production_engineering/test_reconciliation_inputs_7109.py",
    "tests/production_engineering/test_reconciliation_workflow.py",
    "tests/production_engineering/test_gigo_inputs_7109.py",
    "tests/production_engineering/test_gigo_detector.py",
    "tests/production_engineering/test_nonlinearity_inputs_7109.py",
    "tests/production_engineering/test_nonlinearity_flags.py",
    "tests/production_engineering/test_quality_scorer_inputs_7109.py",
    "tests/production_engineering/test_quality_scorer.py",
    "tests/production_engineering/test_pi_triage_inputs_7109.py",
    "tests/production_engineering/test_pi_diagnostics.py",
    "tests/production_engineering/test_method_selector_regime_7109.py",
    "tests/production_engineering/test_vlp_zero_rate_7109.py",
    "tests/production_engineering/test_nodal_no_flow_7109.py",
    "tests/production_engineering/test_esp_governing_check_7109.py",
    "scripts/reports/build_production_engineering_module_report.py",
    "tests/reporting/test_production_engineering_module_report.py",
    "tests/production_engineering/test_review_findings_7109.py",
    "tests/production_engineering/test_ipr_models.py",
    "tests/production_engineering/test_ipr_validation.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
_PAIR = "flow_rate(Pwf [psi]) → q [bopd]; flowing_pressure(q [bopd]) → Pwf [psi]."
INVENTORY = {
    "ReservoirConditions": ("Pr [psi], Pb [psi], PI [bopd/psi].", "Record; no checks on construction (finding F5)."),
    "LinearIpr": ("ReservoirConditions; PI [bopd/psi].", "q = PI (Pr − Pwf). " + _PAIR),
    "VogelIpr": ("ReservoirConditions; qmax [bopd], or a PI, or one stabilized test.",
                 "q = qmax (1 − 0.2 r − 0.8 r²), r = Pwf / Pr. " + _PAIR),
    "FetkovichIpr": ("ReservoirConditions; C [bopd/psi^2n]; n.", "q = C (Pr² − Pwf²)^n. " + _PAIR),
    "CompositeIpr": ("ReservoirConditions with Pr ≥ Pb.",
                     "Linear above Pb, Vogel from q_b below Pb. " + _PAIR),
}
VLP_INVENTORY = {
    "TubingConfig": ("TVD [ft]; inner diameter [in]; roughness [in], default 0.0006.", "Record."),
    "FluidProperties": ("API gravity; gas gravity [-]; mean tubing temperature [°F].", "Record; oil density 62.4 SG [lb/ft³], water 62.4 lb/ft³."),
    "FlowConditions": ("Liquid rate [bbl/d]; watercut [-]; GOR [scf/bbl].", "Record; oil, water and gas rates."),
    "simplified_homogeneous_pwf": ("Flow, tubing, fluid; wellhead pressure [psia].", "Pwf [psia], single pass at the mean pressure; static column at zero rate (F10)."),
    "hagedorn_brown_pwf": ("As above.", "Deprecated alias of the simplified traverse, with a DeprecationWarning; not the published method."),
    "beggs_brill_pwf": ("As above.", "Deprecated alias of the simplified traverse, with a DeprecationWarning; not the published method."),
    "vlp_curve": ("Rates [bbl/d]; watercut; GOR; tubing; fluid; wellhead pressure [psia]; method name.", "Pwf [psia] per rate; a rate below 1 bbl/d is evaluated at 1 bbl/d (F12)."),
}
NODAL_INVENTORY = {
    "ConfidenceBound": ("-", "GREEN, AMBER, RED."),
    "IprModel": ("-", "Protocol: flow_rate and flowing_pressure."),
    "NodalOperatingPoint": ("Rate [bopd]; Pwf [psi]; confidence; fraction.", "Record with q_low and q_high = q (1 ∓ fraction)."),
    "NodalSolver": ("IPR; tubing; fluid; watercut; GOR; wellhead pressure [psia]; quality score; method; search limit [bopd].",
                    "Operating point by Brent's method (rate tolerance 0.1 bopd); ValueError naming a missing intersection (F11)."),
}
SELECTOR_INVENTORY = {
    "SelectionAssessment": ("Method or None; rationale; sources; open checks.",
                            "Record; qualification_status is always NOT_EVALUATED."),
    "select_ipr_model": ("Reservoir state: Pr, Pb, minimum Pwf [psi], optional multirate flag; fluid: phase, optional solution_gas_drive and significant_skin flags.",
                         "linear, vogel, composite or fetkovich; ValueError for an invalid pressure or flag; NotImplementedError for an unsupported fluid, skin or drive."),
    "select_vlp_correlation": ("Regime: screening, vertical_oil, inclined_oil or gas_condensate; fluid phase.",
                               "simplified_homogeneous for oil screening only; NotImplementedError otherwise; ValueError for an unknown or non-text regime (F14)."),
    "assess_ipr_selection": ("As select_ipr_model.", "SelectionAssessment; method None with the selector's reason for an unsupported case."),
    "assess_vlp_selection": ("As select_vlp_correlation.", "SelectionAssessment; method None with the reason for an unsupported request."),
}
# Revision D: IPR selection cases [case, Pr, Pb, minimum Pwf (psi), multirate,
# solution-gas drive, phase, significant skin]; synthetic, not a field case.
SELECTOR_CASES = [
    ["interval above Pb", 3000.0, 2000.0, 2500.0, False, True, "oil", False],
    ["Pwf equal to Pb", 3000.0, 2000.0, 2000.0, False, True, "oil", False],
    ["crosses Pb", 3000.0, 2000.0, 1000.0, False, True, "oil", False],
    ["Pr equal to Pb", 2000.0, 2000.0, 1000.0, False, True, "oil", False],
    ["Pr below Pb", 1800.0, 2000.0, 1000.0, False, True, "oil", False],
    ["multirate test declared", 3000.0, 2000.0, 2500.0, True, False, "oil", False],
    ["below Pb, no solution-gas drive", 3000.0, 2000.0, 1000.0, False, False, "oil", False],
    ["gas phase", 3000.0, 2000.0, 2500.0, False, True, "gas", False],
    ["significant skin", 3000.0, 2000.0, 2500.0, False, True, "oil", True],
]
PI_INVENTORY = {
    "PwfSource": ("measured or calculated.", "Enum of the Pwf origin."),
    "TriageCause": ("None.", "Enum of the triage outcomes."),
    "PiTestResult": ("Rate [STB/d], drawdown [psi], PI and its band [STB/d/psi], Pwf source and error [psi].",
                     "Record; low and high change fractions, NaN at zero PI."),
    "pi_from_test": ("q [STB/d]; Pr, Pwf [psi]; Pwf source; Pwf error [psi], required when calculated.",
                     "PiTestResult with J = q / (Pr - Pwf) and the band for Pwf -/+ error; unbounded when error >= drawdown."),
    "ReservoirRockFluid": ("k [md], h [ft], mu [cp], Bo [rb/STB], re and rw [ft].", "Record; kh, mu Bo and ln(re/rw) - 0.75."),
    "darcy_radial_pi": ("ReservoirRockFluid; skin S.", "Pseudo-steady-state PI [STB/d/psi]; ValueError when ln(re/rw) - 0.75 + S <= 0."),
    "skin_from_pi": ("Tested and zero-skin PI [STB/d/psi]; re, rw [ft].", "S = (ln(re/rw) - 0.75)(J_ideal / J_test - 1)."),
    "skin_pressure_drop_psi": ("q [STB/d]; ReservoirRockFluid; S.", "dP_skin = 141.2 q mu Bo S / (k h) [psi]."),
    "flow_efficiency": ("Pr, Pwf, dP_skin [psi].", "FE = (Pr - Pwf - dP_skin) / (Pr - Pwf)."),
    "pi_ratio": ("re, rw [ft]; S1, S2.", "J2 / J1 = (ln(re/rw) - 0.75 + S1) / (ln(re/rw) - 0.75 + S2)."),
    "WellTestPoint": ("q [STB/d]; Pr, Pwf [psi]; Pwf source and error; water cut; GOR [scf/STB]; stabilised; flow regime; choke [/64 in]; lift setting.",
                      "Record of one test."),
    "TriageThresholds": ("PI, rate, water-cut and GOR change fractions; choke [/64 in]; Pr drop and Pwf change [psi]; all required.",
                         "Record; each value finite and nonnegative."),
    "TriageFinding": ("Step, name, cause found, detail.", "Record of one triage step."),
    "TriageResult": ("Cause, step, reason, findings, both PI results; skin values at step 5.", "Record."),
    "pre_stimulation_triage": ("Current and previous WellTestPoint; ReservoirRockFluid or None; TriageThresholds.",
                               "TriageResult at the first step that finds a cause; ValueError for an invalid test record (F15)."),
}
# Revision E: synthetic rock, fluid and tests; not a field case.
PI_INPUTS = {
    "band_test": {"q_stb_d": 300.0, "pr_psi": 2000.0, "pwf_psi": 1700.0, "pwf_error_psi": 100.0},
    "rock_fluid": {"permeability_md": 100.0, "net_pay_ft": 50.0, "oil_viscosity_cp": 1.0,
                   "oil_fvf_rb_stb": 1.2, "drainage_radius_ft": 1000.0, "wellbore_radius_ft": 0.25},
    "thresholds": {"pi_change_fraction": 0.05, "rate_drop_fraction": 0.05, "water_cut_change": 0.05,
                   "gor_change_fraction": 0.10, "choke_change_64ths": 2.0,
                   "reservoir_pressure_drop_psi": 50.0, "pwf_change_psi": 50.0},
    "base_test": {"q_oil_stb_d": 1000.0, "pr_psi": 3000.0, "pwf_psi": 2000.0, "pwf_source": "measured",
                  "pwf_error_psi": None, "water_cut_fraction": 0.1, "gor_scf_stb": 500.0,
                  "stabilised": True, "flow_regime": "radial", "choke_64ths": 32.0, "lift_setting": "none"},
}
# [case, changes to the current test, changes to the previous test, rock and fluid given]
PI_TRIAGE_CASES = [
    ["skin damage", {"q_oil_stb_d": 800.0}, {}, True],
    ["no rock and fluid data", {"q_oil_stb_d": 800.0}, {}, False],
    ["water cut 0.10 to 0.30", {"q_oil_stb_d": 800.0, "water_cut_fraction": 0.3}, {}, True],
    ["choke 32 to 40", {"q_oil_stb_d": 800.0, "choke_64ths": 40.0}, {}, True],
    ["PI held, Pr 3000 to 2800", {"q_oil_stb_d": 800.0, "pr_psi": 2800.0, "pwf_psi": 2000.0}, {"q_oil_stb_d": 1000.0, "pwf_psi": 2000.0}, True],
    ["PI held, rate held", {}, {}, True],
    ["calculated Pwf, error 100 psi", {"q_oil_stb_d": 900.0, "pwf_source": "calculated", "pwf_error_psi": 100.0}, {}, True],
    ["zero rate", {"q_oil_stb_d": 0.0}, {}, True],
]
PI_REFUSALS = [
    ["choke NaN (F15)", {"choke_64ths": "nan"}],
    ["water cut 1.5 (F15)", {"water_cut_fraction": 1.5}],
    ["GOR -100 scf/STB (F15)", {"gor_scf_stb": -100.0}],
]
TQS_INVENTORY = {
    "WellType": ("None.", "Enum: flowing, gas_lift, esp, rod_pump."),
    "QualityFlag": ("None.", "Enum of the seven quality flags."),
    "ProductionTestRecord": ("Duration [h]; oil [bopd], gas [Mscf/d], water [bwpd]; FWHP, separator and optional static WHP [psi]; optional start and end oil rates [bopd] and gas-lift rates [Mscf/d].",
                             "Record; liquid rate, water cut and GOR [scf/bbl] properties."),
    "QualityScore": ("Score 0-100; flags.", "Record; confidence Green >= 80, Amber 50-79, Red < 50."),
    "validate_test_record": ("ProductionTestRecord.",
                             "None; ValueError for a non-finite, negative or non-number duration or rate, a non-finite pressure, a static WHP <= 0 or a well type that is not a WellType (F16, F17)."),
    "ProductionTestQualityScorer": ("ProductionTestRecord.",
                                    "QualityScore: duration 25, stabilization 30, drawdown 20, separator 15 and gas lift 10 points."),
}
# Revision F: synthetic test records; not field tests.
TQS_BASE = {"well_id": "SYNTHETIC-1", "test_date": "2026-12-25", "oil_rate_bopd": 1000.0,
            "gas_rate_mscfd": 500.0, "water_rate_bwpd": 100.0}
TQS_CASES = [
    ["gas lift, every criterion met",
     {"well_type": "gas_lift", "duration_hours": 10.0, "flowing_wellhead_pressure_psi": 800.0,
      "separator_pressure_psi": 500.0, "static_wellhead_pressure_psi": 1000.0,
      "rate_start_bopd": 1000.0, "rate_end_bopd": 1040.0,
      "gas_lift_rate_start_mscfd": 1000.0, "gas_lift_rate_end_mscfd": 1050.0}],
    ["flowing, low drawdown, no rate endpoints",
     {"well_type": "flowing", "duration_hours": 4.0, "flowing_wellhead_pressure_psi": 980.0,
      "separator_pressure_psi": 500.0, "static_wellhead_pressure_psi": 1000.0}],
    ["ESP, short and unstable, no static pressure",
     {"well_type": "esp", "duration_hours": 5.0, "flowing_wellhead_pressure_psi": 800.0,
      "separator_pressure_psi": 700.0, "rate_start_bopd": 1000.0, "rate_end_bopd": 1080.0}],
]
TQS_REFUSALS = [
    ["static WHP 0 psi (F16)", {"static_wellhead_pressure_psi": 0.0}],
    ["duration infinite (F17)", {"duration_hours": "inf"}],
    ["static WHP -100 psi, FWHP 50 psi (F17)", {"static_wellhead_pressure_psi": -100.0,
                                                "flowing_wellhead_pressure_psi": 50.0,
                                                "separator_pressure_psi": 10.0}],
    ["duration given as True (F17)", {"duration_hours": True}],
]
NLF_INVENTORY = {
    "NonlinearityFlag": ("None.", "Enum: transient_flow, slug_flow_likely, gas_lift_instability, choke_near_critical, high_watercut."),
    "NonlinearityDetector": ("ProductionTestRecord (hours, bopd, Mscf/d, bwpd, psi).",
                             "List of NonlinearityFlag in rule order; ValueError for a record that fails validate_test_record or a flowing WHP <= 0 psi (F19). An empty list does not establish reliability."),
}
GIGO_INVENTORY = {
    "DiagnosticCause": ("None.", "Enum: watercut_change, stabilization_not_reached, reservoir_pressure_wrong, gor_pvt_mismatch, scale_or_formation_damage, unknown."),
    "IprModel": ("None.", "Protocol: flow_rate(Pwf [psi]) → q [bopd]; flowing_pressure(q [bopd]) → Pwf [psi]."),
    "GigoResult": ("None.", "Record: model and test oil rates [bopd], divergence |q_m − q_t| / q_m [-], flagged, causes, summary."),
    "GigoDetector": ("ProductionTestRecord; IPR; tubing; fluid; WHP [psia]; optional model GOR [scf/bbl] and skin [-].",
                     "compare: GigoResult, flagged at divergence ≥ 0.20; ValueError for a record that fails validate_test_record (F22) or a non-finite model rate (F24). pre_stimulation_triage delegates to pi_diagnostics (revision E)."),
}
RECON_INVENTORY = {
    "IprModel": ("None.", "Protocol: flow_rate(Pwf [psi]) → q [bopd]; flowing_pressure(q [bopd]) → Pwf [psi]."),
    "WorkflowStage": ("None.", "Stage names: qc, nonlinearity, gigo, confidence, recommendations."),
    "ReconciliationResult": ("None.", "Record: QualityScore, nonlinearity flags, GigoResult, confidence (Green, Amber, Red) and recommendation lines."),
    "ReconciliationWorkflow": ("ProductionTestRecord; IPR; tubing; fluid. The GIGO stage takes the test's flowing WHP [psi].",
                               "run: ReconciliationResult. Confidence is the scorer's, one step lower when the GIGO divergence is flagged; nonlinearity flags add recommendations only (F28). A Green result does not establish model validity."),
}
ECON_INVENTORY = {
    "Decision": ("None.", "Enum: keep, workover, shut_in, plug_now."),
    "WellCosts": ("Fixed opex [USD/month], variable opex [USD/bbl oil], water disposal [USD/bbl], annual carry [USD/yr], shut-in opex [USD/month], plugging cost and bond release [USD].",
                  "Record; every value finite and ≥ 0."),
    "WorkoverCase": ("Cost [USD], uplift [bopd], success probability [-], optional uplift decline [1/yr].",
                     "Record; the probability scales the uplift, not the cost. NaN or infinite values are refused (F30)."),
    "MarginalWellInput": ("Oil and water rates [bopd, bwpd], Arps decline [1/yr] and b [-], price and differential [USD/bbl], royalty, severance, WI [-], discount rate [1/yr], horizon [months], optional workover.",
                          "Record; non-finite numbers and a non-integer horizon are refused (F29, F31)."),
    "MonthlyCashflow": ("None.", "Record: month, oil rate and volume, net revenue, opex, net and discounted net cash [USD]."),
    "WellEconomicsResult": ("None.", "Record: decision, rationale, the four NPVs [USD], economic limit [month], remaining oil [bbl], month-1 net cash, PV of the deferred P&A."),
    "monthly_rate": ("Initial rate, decline [1/yr], b [-], month.", "Arps rate at month/12 years."),
    "economic_limit_month": ("MarginalWellInput.", "First month with negative net operating cash, or None inside the horizon."),
    "evaluate_well": ("MarginalWellInput.", "WellEconomicsResult: the option with the highest NPV; every branch ends with the well plugged. Keep is offered only with at least one cash-positive month."),
    "price_breakeven": ("MarginalWellInput; bracket [USD/bbl] and tolerance.", "Benchmark price with month-1 net operating cash zero, by bisection; excludes P&A."),
}
WORKFLOW_INVENTORY = {
    "ProductionEngineeringWorkflow": ("Engine config: basename nodal_analysis or vlp_correlations, or production.calculation nodal_analysis; reservoir [psi, bopd/psi], tubing [ft, in], fluid [°API, -, °F], surface WHP [psi], GOR [scf/bbl], water cut [-].",
                                      "router: the config with the operating point or VLP curve and a JSON summary path. Missing fluid inputs and roughness are filled with uncited defaults (F32)."),
}
# Revision J: synthetic wells; not a field, lease or price deck.
ECON_BASE = {"oil_price_usd_per_bbl": 70.0, "royalty_fraction": 0.125,
             "discount_rate_per_yr": 0.10, "plugging_cost_usd": 30000.0}
ECON_CASES = [
    ["3 bopd, 12 months", {"oil_rate_bopd": 3.0, "fixed_opex_usd_per_month": 300.0,
                           "shut_in_opex_usd_per_month": 0.0, "max_horizon_months": 12}],
    ["0.5 bopd, 12 months", {"oil_rate_bopd": 0.5, "fixed_opex_usd_per_month": 1000.0,
                             "shut_in_opex_usd_per_month": 200.0, "max_horizon_months": 12}],
    ["0.5 bopd, 360 months", {"oil_rate_bopd": 0.5, "fixed_opex_usd_per_month": 1000.0,
                              "shut_in_opex_usd_per_month": 500.0, "max_horizon_months": 360}],
]
ECON_REFUSALS = [
    ["NaN oil price (F29)", "well", {"oil_price_usd_per_bbl": float("nan")}],
    ["NaN discount rate (F29)", "well", {"discount_rate_per_yr": float("nan")}],
    ["NaN workover cost (F30)", "workover", {"cost_usd": float("nan"), "uplift_bopd": 1.0}],
    ["NaN workover uplift (F30)", "workover", {"cost_usd": 1.0, "uplift_bopd": float("nan")}],
    ["horizon True (F31)", "well", {"max_horizon_months": True}],
]
# Revision H: synthetic test records against a linear IPR; not field tests.
GIGO_BASE = {"well_id": "SYNTHETIC-1", "test_date": "2026-12-25", "well_type": "flowing",
             "duration_hours": 12.0, "flowing_wellhead_pressure_psi": 200.0,
             "separator_pressure_psi": 100.0, "static_wellhead_pressure_psi": 1000.0}
GIGO_IPR = {"pr_psi": 3000.0, "pb_psi": 2000.0, "pi_bopd_psi": 1.0}
GIGO_CASES = [
    ["dead oil, matched (F23)", {"oil_rate_bopd": 1000.0, "gas_rate_mscfd": 0.0, "water_rate_bwpd": 0.0}, {}],
    ["500 scf/bbl, model above test", {"oil_rate_bopd": 1000.0, "gas_rate_mscfd": 500.0, "water_rate_bwpd": 0.0}, {}],
    ["75 % water, skin 3", {"oil_rate_bopd": 500.0, "gas_rate_mscfd": 250.0, "water_rate_bwpd": 1500.0},
     {"model_gor_scf_per_bbl": 500.0, "skin": 3.0}],
]
GIGO_REFUSALS = [
    ["end rate infinite (F22)", {"rate_start_bopd": 1000.0, "rate_end_bopd": "inf"}],
    ["static WHP 0 psi (F22)", {"static_wellhead_pressure_psi": 0.0}],
    ["IPR returns NaN (F24)", {"ipr": "nan"}],
]
# Revision I: the revision H records through the full workflow; not field tests.
RECON_CASES = [
    ["no flag", GIGO_CASES[0][1], {}],
    ["choke ratio 0.600 only (F27)", GIGO_CASES[0][1], {"separator_pressure_psi": 120.0}],
    ["divergence flagged", GIGO_CASES[1][1], {}],
]
# Revision G: synthetic test records; not field tests.
NLF_BASE = {"well_id": "SYNTHETIC-1", "test_date": "2026-12-25",
            "flowing_wellhead_pressure_psi": 800.0}
NLF_CASES = [
    ["flowing, no flag",
     {"well_type": "flowing", "duration_hours": 12.0, "oil_rate_bopd": 1000.0,
      "gas_rate_mscfd": 1000.0, "water_rate_bwpd": 100.0, "separator_pressure_psi": 200.0}],
    ["gas lift, every flag",
     {"well_type": "gas_lift", "duration_hours": 10.0, "oil_rate_bopd": 100.0,
      "gas_rate_mscfd": 10.0, "water_rate_bwpd": 900.0, "separator_pressure_psi": 700.0,
      "gas_lift_rate_start_mscfd": 700.0, "gas_lift_rate_end_mscfd": 1300.0}],
    ["ESP, duration and water cut on the bounds",
     {"well_type": "esp", "duration_hours": 12.0, "oil_rate_bopd": 250.0,
      "gas_rate_mscfd": 500.0, "water_rate_bwpd": 1000.0, "separator_pressure_psi": 400.0}],
]
NLF_REFUSALS = [
    ["duration NaN (F19)", {"duration_hours": "nan"}],
    ["water rate NaN (F19)", {"water_rate_bwpd": "nan"}],
    ["flowing WHP -800 psi (F19)", {"flowing_wellhead_pressure_psi": -800.0}],
    ["well type given as text (F19)", {"well_type": "flowing"}],
]
# [H] synthetic inputs, chosen for clean hand arithmetic; not a field case.
INPUTS = {
    "undersaturated": {"pr_psi": 3000.0, "pb_psi": 2000.0, "pi_bopd_psi": 1.0},
    "saturated": {"pr_psi": 2000.0, "pb_psi": 2000.0, "test_rate_bopd": 800.0, "test_pwf_psi": 1200.0},
    "fetkovich": {"c_bopd_psi2n": 1.0e-3, "n": 0.8},
    "pwf_eval_psi": 1000.0, "vogel_eval_psi": 600.0, "inverse_rate_bopd": 1500.0,
    "vogel_inverse_rate_bopd": 1000.0,
    "sweep_pwf_psi": [0.0, 500.0, 1000.0, 1500.0, 2000.0, 2500.0, 3000.0],
    # Revision B, ESP sizing. Pump curve values are synthetic, not a catalogue pump.
    "esp": {"flow_rate_m3_per_day": 100.0, "dynamic_fluid_level_m": 1000.0,
            "pump_setting_depth_m": 1200.0, "wellhead_pressure_kpa": 1000.0,
            "specific_gravity": 1.0, "tubing_inner_diameter_m": 0.062,
            "head_per_stage_m": 6.0, "bhp_per_stage_hp": 0.25, "max_stages": 250,
            "motor_rating_hp": 80.0, "min_rate_m3_per_day": 80.0,
            "max_rate_m3_per_day": 250.0, "hazen_williams_c": 120.0},
    "esp_below_minimum_m3_per_day": 50.0,
    # Revision C, outflow: 5000 ft TVD of 2.441 in tubing, 200 psia at the wellhead.
    "vlp": {"depth_ft": 5000.0, "tubing_id_in": 2.441, "roughness_in": 0.0006,
            "whp_psia": 200.0, "oil_api": 35.0, "gas_gravity": 0.65, "temperature_f": 150.0,
            "rate_bbl_d": 1000.0, "gas_gor_scf_bbl": 500.0,
            "curve_rates_bwpd": [0.0, 250.0, 500.0, 1000.0, 1500.0, 2000.0],
            "nodal_watercut": 0.0, "nodal_pr_psi": 3000.0, "nodal_qmax_bopd": 2000.0, "green_score": 85.0},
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
    from digitalmodel.production_engineering import (
        CompositeIpr, FetkovichIpr, LinearIpr, ReservoirConditions, VogelIpr)

    i = INPUTS
    u, s, f = i["undersaturated"], i["saturated"], i["fetkovich"]
    res_u = ReservoirConditions(u["pr_psi"], u["pb_psi"], u["pi_bopd_psi"])
    res_s = ReservoirConditions(s["pr_psi"], s["pb_psi"], 0.0)
    linear = LinearIpr(res_u, u["pi_bopd_psi"])
    comp = CompositeIpr(res_u)
    fet = FetkovichIpr(res_u, f["c_bopd_psi2n"], f["n"])
    vog = VogelIpr.from_test_point(res_s, s["test_rate_bopd"], s["test_pwf_psi"])
    p = i["pwf_eval_psi"]
    worked = {
        "linear_q_bopd": linear.flow_rate(p),
        "composite_q_at_pb_bopd": comp.flow_rate(u["pb_psi"]),
        "composite_q_bopd": comp.flow_rate(p),
        "composite_aof_bopd": comp.flow_rate(0.0),
        "composite_pwf_at_rate_psi": comp.flowing_pressure(i["inverse_rate_bopd"]),
        "fetkovich_q_bopd": fet.flow_rate(p),
        "fetkovich_pwf_round_trip_psi": fet.flowing_pressure(fet.flow_rate(p)),
        "vogel_qmax_bopd": vog.qmax_bopd,
        "vogel_q_bopd": vog.flow_rate(i["vogel_eval_psi"]),
        "vogel_pwf_at_rate_psi": vog.flowing_pressure(i["vogel_inverse_rate_bopd"]),
    }
    sweep = [{"pwf_psi": x, "linear_bopd": linear.flow_rate(x),
              "composite_bopd": comp.flow_rate(x), "fetkovich_bopd": fet.flow_rate(x)}
             for x in i["sweep_pwf_psi"]]
    return {"inputs": i, "worked": worked, "sweep": sweep, "esp": calculate_esp(),
            "vlp": calculate_vlp(), "selector": calculate_selector(), "pi": calculate_pi(),
            "quality": calculate_quality(), "nonlinearity": calculate_nonlinearity(),
            "gigo": calculate_gigo(), "reconciliation": calculate_reconciliation(),
            "economics": calculate_economics(), "workflow": calculate_workflow()}


def annuity_factor(annual_rate, months):
    """End-of-month annuity a_n = (1 - (1 + i)^(-n/12)) / r with r = (1 + i)^(1/12) - 1.

    Domain: ``annual_rate`` is a real, finite rate above 0 (per year, as a fraction);
    ``months`` is a real, finite whole number of at least 1 (int, NumPy integer or an
    integral float). Booleans, None, text, complex, masked, timedelta and datetime
    values raise TypeError; NaN, infinities, zero, negatives and fractional months
    raise ValueError (digitalmodel.common.validate).
    """
    from digitalmodel.common import validate

    i = validate.positive("annual_rate", annual_rate)
    n = validate.positive("months", months)
    if not n.is_integer():
        raise ValueError(f"months must be a whole number, got {months!r}")
    r = (1.0 + i) ** (1.0 / 12.0) - 1.0
    return (1.0 - (1.0 + i) ** (-n / 12.0)) / r


def _econ_well(fields):
    from digitalmodel.production_engineering.marginal_well_economics import (
        MarginalWellInput, WellCosts)

    cost_names = ("fixed_opex_usd_per_month", "shut_in_opex_usd_per_month", "plugging_cost_usd")
    costs = WellCosts(**{k: v for k, v in fields.items() if k in cost_names})
    return MarginalWellInput(well_id="SYNTHETIC-1", costs=costs,
                             **{k: v for k, v in fields.items() if k not in cost_names})


def calculate_economics():
    """Revision J: three synthetic wells, the price breakeven and the refusals."""
    from digitalmodel.production_engineering.marginal_well_economics import (
        WorkoverCase, evaluate_well, price_breakeven)

    cases = []
    for case, changes in ECON_CASES:
        fields = {**ECON_BASE, **changes}
        r = evaluate_well(_econ_well(fields))
        cases.append({"case": case, "fields": fields, "decision": r.decision.value,
                      "npv_keep_usd": r.npv_keep_usd, "npv_shut_in_usd": r.npv_shut_in_usd,
                      "npv_plug_now_usd": r.npv_plug_now_usd,
                      "keep_offered": bool(r.cashflows),
                      "economic_limit_month": r.economic_limit_month,
                      "remaining_oil_bbl": r.remaining_oil_bbl,
                      "month1_net_cash_usd": r.monthly_net_operating_cash_usd,
                      "pv_plugging_deferred_usd": r.pv_plugging_deferred_usd,
                      "rationale": r.rationale})
    breakeven = price_breakeven(_econ_well({**ECON_BASE, **ECON_CASES[0][1]}))
    refusals = {}
    for case, kind, changes in ECON_REFUSALS:
        try:
            if kind == "workover":
                WorkoverCase(**changes)
            else:
                _econ_well({**ECON_BASE, **ECON_CASES[0][1], **changes})
        except ValueError as exc:
            refusals[case] = str(exc)
        else:
            raise RuntimeError(f"{case} was accepted")
    return {"cases": cases, "breakeven_usd_per_bbl": breakeven, "breakeven_tolerance": 0.01,
            "refusals": refusals}


def calculate_workflow():
    """Revision J: the engine nodal route against the revision C operating point."""
    import tempfile

    from digitalmodel.production_engineering.workflow import ProductionEngineeringWorkflow

    v = INPUTS["vlp"]
    # Vogel qmax = PI x Pr / 1.8, so PI = 2000 x 1.8 / 3000 = 1.2 bopd/psi.
    pi = v["nodal_qmax_bopd"] * 1.8 / v["nodal_pr_psi"]
    params = {"reservoir": {"reservoir_pressure_psi": v["nodal_pr_psi"],
                            "bubble_point_psi": v["nodal_pr_psi"],
                            "productivity_index_bopd_psi": pi, "ipr_model": "vogel"},
              "tubing": {"depth_ft": v["depth_ft"], "tubing_id_in": v["tubing_id_in"],
                         "roughness_in": v["roughness_in"]},
              "fluid": {"oil_api": v["oil_api"], "gas_gravity": v["gas_gravity"],
                        "temperature_f": v["temperature_f"]},
              "surface": {"watercut": v["nodal_watercut"], "gor_scf_per_bbl": 0.0, "whp_psi": v["whp_psia"]}}
    with tempfile.TemporaryDirectory() as tmp:
        cfg = {"basename": "nodal_analysis", "nodal_analysis": params, "_config_dir_path": tmp}
        out = ProductionEngineeringWorkflow().router(cfg)["nodal_analysis"]
    point = out["operating_point"]
    return {"pi_bopd_psi": pi, "ipr_model": out["ipr_model"], "q_bopd": point["q_bopd"],
            "pwf_psi": point["pwf_psi"], "confidence": point["confidence"],
            "inputs_not_used": [item["input"] if isinstance(item, dict) and "input" in item
                                else item for item in out["inputs_not_used"]]}


def calculate_reconciliation():
    """Revision I: three synthetic tests through the five workflow stages."""
    from digitalmodel.production_engineering import test_quality_scorer as tq
    from digitalmodel.production_engineering.ipr_models import LinearIpr, ReservoirConditions
    from digitalmodel.production_engineering.reconciliation_workflow import ReconciliationWorkflow
    from digitalmodel.production_engineering.vlp_correlations import FluidProperties, TubingConfig

    v, g = INPUTS["vlp"], GIGO_IPR
    tubing = TubingConfig(v["depth_ft"], v["tubing_id_in"], v["roughness_in"])
    fluid = FluidProperties(v["oil_api"], v["gas_gravity"], v["temperature_f"])
    ipr = LinearIpr(ReservoirConditions(g["pr_psi"], g["pb_psi"], g["pi_bopd_psi"]), g["pi_bopd_psi"])
    workflow = ReconciliationWorkflow()
    cases = []
    for case, fields, changes in RECON_CASES:
        fields = {**GIGO_BASE, **fields, **changes}
        record = tq.ProductionTestRecord(**{**fields, "well_type": tq.WellType(fields["well_type"])})
        r = workflow.run(record, ipr, tubing, fluid)
        cases.append({"case": case, "fields": fields, "qc_score": r.qc_score.score,
                      "qc_confidence": r.qc_score.confidence,
                      "qc_flags": [f.value for f in r.qc_score.flags],
                      "nonlinearity_flags": [f.value for f in r.nonlinearity_flags],
                      "separator_ratio": record.separator_pressure_psi / record.flowing_wellhead_pressure_psi,
                      "model_rate_bopd": r.gigo_result.model_rate_bopd,
                      "divergence": r.gigo_result.divergence_fraction,
                      "gigo_flagged": r.gigo_result.flagged, "confidence": r.confidence,
                      "recommendations": r.recommendations})
    return {"ipr": GIGO_IPR, "cases": cases}


def calculate_gigo():
    """Revision H: three model-to-test comparisons and the F22/F24 refusals."""
    import math
    from digitalmodel.production_engineering import gigo_detector as gd
    from digitalmodel.production_engineering import test_quality_scorer as tq
    from digitalmodel.production_engineering.ipr_models import LinearIpr, ReservoirConditions
    from digitalmodel.production_engineering.vlp_correlations import (
        FlowConditions, FluidProperties, TubingConfig, simplified_homogeneous_pwf)

    v, g = INPUTS["vlp"], GIGO_IPR
    tubing = TubingConfig(v["depth_ft"], v["tubing_id_in"], v["roughness_in"])
    fluid = FluidProperties(v["oil_api"], v["gas_gravity"], v["temperature_f"])
    ipr = LinearIpr(ReservoirConditions(g["pr_psi"], g["pb_psi"], g["pi_bopd_psi"]), g["pi_bopd_psi"])
    detector = gd.GigoDetector()

    def record(fields):
        fields = {**GIGO_BASE, **fields}
        fields["well_type"] = tq.WellType(fields["well_type"])
        return tq.ProductionTestRecord(**fields)

    cases = []
    for case, fields, options in GIGO_CASES:
        test = record(fields)
        r = detector.compare(test, ipr, tubing, fluid, v["whp_psia"], **options)
        cases.append({"case": case, "fields": fields, "options": options,
                      "watercut": test.watercut, "gor_scf_bbl": test.gor_scf_per_bbl,
                      "pwf_psi": ipr.flowing_pressure(r.model_rate_bopd),
                      "model_rate_bopd": r.model_rate_bopd, "test_rate_bopd": r.test_rate_bopd,
                      "divergence": r.divergence_fraction, "flagged": r.flagged,
                      "causes": [c.value for c in r.likely_causes]})
    # F23: the same dead-oil record with the 500 scf/bbl the unfixed code put in the traverse.
    dead = record(GIGO_CASES[0][1])
    flow = FlowConditions(q_l_bopd=dead.liquid_rate_blpd, watercut=dead.watercut, gor_scf_per_bbl=500.0)
    old_model = ipr.flow_rate(simplified_homogeneous_pwf(flow, tubing, fluid, v["whp_psia"]))
    f23 = {"model_rate_bopd": old_model,
           "divergence": abs(old_model - dead.oil_rate_bopd) / old_model}

    class NanIpr:
        def flow_rate(self, pwf_psi):
            return math.nan

        def flowing_pressure(self, q_bopd):
            return math.nan

    refusals = {}
    for case, changes in GIGO_REFUSALS:
        changes = dict(changes)
        use = NanIpr() if changes.pop("ipr", None) == "nan" else ipr
        changes = {k: (math.inf if val == "inf" else val) for k, val in changes.items()}
        try:
            detector.compare(record({**GIGO_CASES[1][1], **changes}), use, tubing, fluid, v["whp_psia"])
        except ValueError as error:
            refusals[case] = str(error)
        else:
            raise RuntimeError("an invalid comparison was not refused")
    return {"base": GIGO_BASE, "ipr": GIGO_IPR, "cases": cases, "f23_unfixed": f23,
            "refusals": refusals}


def calculate_nonlinearity():
    """Revision G: three flagged test records and the F19 refusals."""
    import math
    from digitalmodel.production_engineering import nonlinearity_flags as nl
    from digitalmodel.production_engineering import test_quality_scorer as tq

    detector = nl.NonlinearityDetector()

    def record(fields, typed=True):
        fields = {**NLF_BASE, **fields}
        if typed:
            fields["well_type"] = tq.WellType(fields["well_type"])
        return tq.ProductionTestRecord(**fields)

    cases = []
    for case, fields in NLF_CASES:
        test = record(fields)
        cases.append({"case": case, "fields": fields,
                      "watercut": test.watercut, "gor_scf_bbl": test.gor_scf_per_bbl,
                      "separator_ratio": test.separator_pressure_psi / test.flowing_wellhead_pressure_psi,
                      "flags": [f.value for f in detector.detect(test)]})
    valid = NLF_CASES[0][1]
    refusals = {}
    for case, changes in NLF_REFUSALS:
        typed = not isinstance(changes.get("well_type"), str)
        changes = {k: (math.nan if v == "nan" else v) for k, v in changes.items()}
        try:
            detector.detect(record({**valid, **changes}, typed=typed))
        except ValueError as error:
            refusals[case] = str(error)
        else:
            raise RuntimeError("an invalid test record was not refused")
    return {"base": NLF_BASE, "cases": cases, "refusals": refusals,
            "ideal_gas_critical_ratio_k1_4": (2.0 / 2.4) ** (1.4 / 0.4)}


def calculate_quality():
    """Revision F: three scored test records and the F16/F17 refusals."""
    import math
    from digitalmodel.production_engineering import test_quality_scorer as tq

    scorer = tq.ProductionTestQualityScorer()

    def record(fields):
        fields = {**TQS_BASE, **fields}
        fields["well_type"] = tq.WellType(fields["well_type"])
        return tq.ProductionTestRecord(**fields)

    cases = []
    for case, fields in TQS_CASES:
        result = scorer.score(record(fields))
        cases.append({"case": case, "fields": fields, "score": result.score,
                      "confidence": result.confidence, "flags": [f.value for f in result.flags]})
    valid = TQS_CASES[0][1]
    refusals = {}
    for case, changes in TQS_REFUSALS:
        changes = {k: (math.inf if v == "inf" else v) for k, v in changes.items()}
        try:
            scorer.score(record({**valid, **changes}))
        except ValueError as error:
            refusals[case] = str(error)
        else:
            raise RuntimeError("an invalid test record was not refused")
    return {"base": TQS_BASE, "cases": cases, "refusals": refusals}


def calculate_pi():
    """Revision E: PI band, Darcy PI and skin chain, triage cases and F15 refusals."""
    import math
    from digitalmodel.production_engineering import pi_diagnostics as pd

    b = PI_INPUTS["band_test"]
    band = pd.pi_from_test(b["q_stb_d"], b["pr_psi"], b["pwf_psi"], "calculated", b["pwf_error_psi"])
    rock = pd.ReservoirRockFluid(**PI_INPUTS["rock_fluid"])
    thresholds = pd.TriageThresholds(**PI_INPUTS["thresholds"])
    base = PI_INPUTS["base_test"]
    pi_ideal = pd.darcy_radial_pi(rock)
    q_test, drawdown = 800.0, base["pr_psi"] - base["pwf_psi"]
    skin = pd.skin_from_pi(q_test / drawdown, pi_ideal, rock.drainage_radius_ft, rock.wellbore_radius_ft)
    dp_skin = pd.skin_pressure_drop_psi(q_test, rock, skin)
    chain = {"geometry_term": rock.geometry_term(), "pi_ideal_stb_d_psi": pi_ideal,
             "pi_test_stb_d_psi": q_test / drawdown, "skin": skin, "dp_skin_psi": dp_skin,
             "flow_efficiency": pd.flow_efficiency(base["pr_psi"], base["pwf_psi"], dp_skin),
             "pi_ratio_if_skin_removed": pd.pi_ratio(rock.drainage_radius_ft, rock.wellbore_radius_ft, skin, 0.0)}
    triage = []
    for case, current, previous, with_rock in PI_TRIAGE_CASES:
        r = pd.pre_stimulation_triage(pd.WellTestPoint(**{**base, **current}),
                                      pd.WellTestPoint(**{**base, **previous}),
                                      rock if with_rock else None, thresholds)
        triage.append({"case": case, "current": current, "previous": previous, "rock_fluid": with_rock,
                       "cause": r.cause.value, "step": r.step, "reason": r.reason, "skin": r.skin})
    refusals = {}
    for case, changes in PI_REFUSALS:
        changes = {k: (math.nan if v == "nan" else v) for k, v in changes.items()}
        try:
            pd.pre_stimulation_triage(pd.WellTestPoint(**{**base, **changes}), pd.WellTestPoint(**base),
                                      rock, thresholds)
        except ValueError as error:
            refusals[case] = str(error)
        else:
            raise RuntimeError("an invalid triage record was not refused")
    return {"inputs": PI_INPUTS, "band": {"pi_stb_d_psi": band.pi_stb_d_psi, "pi_low_stb_d_psi": band.pi_low_stb_d_psi,
            "pi_high_stb_d_psi": band.pi_high_stb_d_psi, "low_change_fraction": band.low_change_fraction,
            "high_change_fraction": band.high_change_fraction, "band_bounded": band.band_bounded},
            "chain": chain, "triage": triage, "refusals": refusals}


def calculate_selector():
    """Revision D: IPR and VLP selection through the assessment API, and refusals."""
    from digitalmodel.production_engineering.method_selector import (
        assess_ipr_selection, assess_vlp_selection, select_ipr_model, select_vlp_correlation)

    rows, reasons = [], set()
    for case, pr, pb, pwf, multirate, gas, phase, skin in SELECTOR_CASES:
        a = assess_ipr_selection(
            {"reservoir_pressure_psi": pr, "bubble_point_psi": pb, "minimum_pwf_psi": pwf,
             "multirate_test_available": multirate},
            {"phase": phase, "solution_gas_drive": gas, "significant_skin": skin})
        if a.method is None:
            reasons.add(a.rationale)
        rows.append({"case": case, "pr_psi": pr, "pb_psi": pb, "pwf_psi": pwf,
                     "multirate": multirate, "solution_gas_drive": gas, "phase": phase,
                     "significant_skin": skin, "method": a.method, "rationale": a.rationale,
                     "qualification_status": a.qualification_status})
    vlp = {name: assess_vlp_selection(regime, {"phase": phase}).method
           for name, regime, phase in (("screening_oil", "screening", "oil"),
                                       ("vertical_oil", "vertical_oil", "oil"),
                                       ("screening_gas", "screening", "gas"),
                                       ("gas_condensate", "gas_condensate", "gas"))}
    good = {"reservoir_pressure_psi": 3000.0, "bubble_point_psi": 2000.0, "minimum_pwf_psi": 1000.0}
    oil = {"phase": "oil", "solution_gas_drive": True}

    def refusal(call):
        try:
            call()
        except ValueError as error:
            return str(error)
        raise RuntimeError("an invalid selector input was not refused")

    ipr_refusals = {
        "pwf_above_pr": refusal(lambda: select_ipr_model({**good, "minimum_pwf_psi": 3500.0}, oil)),
        "zero_bubble_point": refusal(lambda: select_ipr_model({**good, "bubble_point_psi": 0.0}, oil)),
        "negative_pwf": refusal(lambda: select_ipr_model({**good, "minimum_pwf_psi": -1.0}, oil)),
        "boolean_pressure": refusal(lambda: select_ipr_model({**good, "reservoir_pressure_psi": True}, oil)),
        "text_flag": refusal(lambda: select_ipr_model(good, {**oil, "solution_gas_drive": "yes"})),
    }
    vlp_refusals = {
        "unknown_text": refusal(lambda: select_vlp_correlation("annular", {"phase": "oil"})),
        "list": refusal(lambda: select_vlp_correlation(["screening"], {"phase": "oil"})),
    }
    return {"ipr": rows, "unsupported_reasons": sorted(reasons), "vlp": vlp,
            "ipr_refusals": ipr_refusals, "vlp_refusals": vlp_refusals}


def calculate_esp():
    """Revision B: ESP sizing at the design rate and below the pump minimum."""
    from digitalmodel.production_engineering.esp_pump_hydraulics import size_esp

    e = INPUTS["esp"]
    r = size_esp(**e)
    low = size_esp(**{**e, "flow_rate_m3_per_day": INPUTS["esp_below_minimum_m3_per_day"]})
    keep = ("friction_head_m", "discharge_head_m", "total_dynamic_head_m", "stages_required",
            "brake_power_hp", "screening_status", "governing_check")
    rate = next(c for c in low.checks if c["name"] == "rate_within_range")
    return {"design": {**{k: getattr(r, k) for k in keep},
                       "utilizations": {c["name"]: c["utilization"] for c in r.checks}},
            "below_minimum": {"screening_status": low.screening_status,
                              "governing_check": low.governing_check,
                              "rate_utilization": rate["utilization"]}}


def calculate_vlp():
    """Revision C: outflow traverse and the nodal operating point."""
    import warnings

    from digitalmodel.production_engineering import ReservoirConditions, VogelIpr
    from digitalmodel.production_engineering.nodal_solver import NodalSolver
    from digitalmodel.production_engineering.vlp_correlations import (
        FlowConditions, FluidProperties, TubingConfig, beggs_brill_pwf, hagedorn_brown_pwf,
        simplified_homogeneous_pwf, vlp_curve)

    v = INPUTS["vlp"]
    tubing = TubingConfig(v["depth_ft"], v["tubing_id_in"], v["roughness_in"])
    fluid = FluidProperties(v["oil_api"], v["gas_gravity"], v["temperature_f"])
    whp = v["whp_psia"]
    water = FlowConditions(v["rate_bbl_d"], 1.0, 0.0)
    gas = FlowConditions(v["rate_bbl_d"], 0.0, v["gas_gor_scf_bbl"])
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        aliases = {hagedorn_brown_pwf(gas, tubing, fluid, whp), beggs_brill_pwf(gas, tubing, fluid, whp)}
    gas_pwf = simplified_homogeneous_pwf(gas, tubing, fluid, whp)

    def oil_pressure(rate):
        flow = FlowConditions(rate, 0.0, v["gas_gor_scf_bbl"])
        return simplified_homogeneous_pwf(flow, tubing, fluid, whp)

    curve = vlp_curve(v["curve_rates_bwpd"], 1.0, 0.0, tubing, fluid, whp)
    ipr = VogelIpr(ReservoirConditions(v["nodal_pr_psi"], v["nodal_pr_psi"], 0.0), v["nodal_qmax_bopd"])
    solver = NodalSolver()

    def point(score):
        op = solver.solve(ipr, tubing, fluid, v["nodal_watercut"], 0.0, whp, test_quality_score=score)
        return {"q_bopd": op.q_bopd, "pwf_psi": op.pwf_psi, "confidence": op.confidence.value,
                "q_uncertainty_fraction": op.q_uncertainty_fraction,
                "q_low_bopd": op.q_low_bopd, "q_high_bopd": op.q_high_bopd,
                "ipr_pwf_psi": ipr.flowing_pressure(op.q_bopd)}
    return {"water_static_psi": simplified_homogeneous_pwf(FlowConditions(0.0, 1.0, 0.0), tubing, fluid, whp),
            "water_pwf_psi": simplified_homogeneous_pwf(water, tubing, fluid, whp),
            "gas_static_psi": oil_pressure(0.0), "gas_low_rate_psi": oil_pressure(1e-6),
            "gas_pwf_psi": gas_pwf, "aliases_equal": aliases == {gas_pwf},
            "curve": [{"q_bwpd": q, "pwf_psi": p} for q, p in zip(v["curve_rates_bwpd"], curve)],
            "nodal": point(None), "nodal_green": point(v["green_score"])}


def inventory_rows():
    """Bind the inventory to the public classes of the IPR module."""
    tree = ast.parse((ROOT / MODULE).read_text(encoding="utf-8"))
    names = [n.name for n in tree.body if isinstance(n, ast.ClassDef) and not n.name.startswith("_")]
    init = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    exported = set()
    for node in init.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            exported = {e.value for e in node.value.elts}
    if set(names) != set(INVENTORY) or not set(names) <= exported:
        raise ValueError("IPR inventory has drifted from ipr_models.py or __all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def module_rows(path, inventory):
    """Bind an inventory to the public module-level classes and functions."""
    tree = ast.parse((ROOT / path).read_text(encoding="utf-8"))
    names = [n.name for n in tree.body if isinstance(n, (ast.ClassDef, ast.FunctionDef))
             and not n.name.startswith("_")]
    if set(names) != set(inventory):
        raise ValueError(f"Public API inventory has drifted from {path}")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(inventory[n][0])}</td>"
        f"<td>{html.escape(inventory[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    w = data["worked"]
    ed, el = data["esp"]["design"], data["esp"]["below_minimum"]
    eu = ed["utilizations"]
    v, vi = data["vlp"], data["inputs"]["vlp"]
    vn, vg = v["nodal"], v["nodal_green"]
    sel = data["selector"]
    sv = sel["vlp"]
    pi = data["pi"]
    pb_, pc = pi["band"], pi["chain"]
    pi_triage_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td>{esc(r['cause'])}</td><td>{r['step']}</td>"
        f"<td>{esc(r['reason'])}</td></tr>" for r in pi["triage"])
    tq = data["quality"]
    tq_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td>{r['score']:.0f}</td><td>{esc(r['confidence'])}</td>"
        f"<td>{esc(', '.join(r['flags']) or 'none')}</td></tr>" for r in tq["cases"])
    nlf = data["nonlinearity"]
    nlf_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td>{r['watercut']:.3f}</td><td>{r['gor_scf_bbl']:.0f}</td>"
        f"<td>{r['separator_ratio']:.3f}</td><td>{esc(', '.join(r['flags']) or 'none')}</td></tr>"
        for r in nlf["cases"])
    nlf_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in nlf["refusals"].items())
    gg = data["gigo"]
    gg_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td>{r['watercut']:.3f}</td><td>{r['gor_scf_bbl']:.0f}</td>"
        f"<td>{r['pwf_psi']:.3f}</td><td>{r['model_rate_bopd']:.3f}</td><td>{r['test_rate_bopd']:.1f}</td>"
        f"<td>{r['divergence']:.4f}</td><td>{'yes' if r['flagged'] else 'no'}</td>"
        f"<td>{esc(', '.join(r['causes']) or 'none')}</td></tr>" for r in gg["cases"])
    gg_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in gg["refusals"].items())
    g0, g1, g2 = gg["cases"]
    rc = data["reconciliation"]
    rc0, rc1, rc2 = rc["cases"]
    ec = data["economics"]
    ek, es, ep = ec["cases"]
    econ_rate = ek["fields"]["discount_rate_per_yr"]
    econ_r = (1.0 + econ_rate) ** (1.0 / 12.0) - 1.0
    econ_a12 = annuity_factor(econ_rate, 12)
    econ_a360 = annuity_factor(econ_rate, 360)
    wf = data["workflow"]
    def keep_cell(r):
        return f"{r['npv_keep_usd']:,.2f}" if r["keep_offered"] else "not offered"

    ec_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td>{r['month1_net_cash_usd']:,.2f}</td>"
        f"<td>{keep_cell(r)}</td><td>{r['npv_shut_in_usd']:,.2f}</td>"
        f"<td>{r['npv_plug_now_usd']:,.2f}</td><td>{esc(r['decision'])}</td>"
        f"<td>{esc(r['rationale'])}</td></tr>" for r in ec["cases"])
    ec_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in ec["refusals"].items())
    rc_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td>{r['qc_score']:.0f} {esc(r['qc_confidence'])}</td>"
        f"<td>{esc(', '.join(r['nonlinearity_flags']) or 'none')}</td>"
        f"<td>{r['divergence']:.4f}, {'flagged' if r['gigo_flagged'] else 'not flagged'}</td>"
        f"<td>{esc(r['confidence'])}</td><td>{esc(' '.join(r['recommendations']))}</td></tr>"
        for r in rc["cases"])
    tq_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in tq["refusals"].items())
    pi_refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(m)}</code></td></tr>" for k, m in pi["refusals"].items())
    selector_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td>{r['pr_psi']:.0f}</td><td>{r['pb_psi']:.0f}</td>"
        f"<td>{r['pwf_psi']:.0f}</td><td>{'yes' if r['multirate'] else 'no'}</td>"
        f"<td>{'yes' if r['solution_gas_drive'] else 'no'}</td><td>{esc(r['phase'])}</td>"
        f"<td>{'yes' if r['significant_skin'] else 'no'}</td><td>{esc(str(r['method']))}</td>"
        f"<td>{esc(r['rationale'])}</td></tr>" for r in sel["ipr"])
    refusal_labels = {"pwf_above_pr": "Min. Pwf 3500 psi above Pr 3000 psi",
                      "zero_bubble_point": "Pb 0 psi", "negative_pwf": "Min. Pwf -1 psi",
                      "boolean_pressure": "Pr given as True",
                      "text_flag": "solution_gas_drive given as 'yes'",
                      "unknown_text": "VLP regime 'annular'",
                      "list": "VLP regime ['screening'] (F14)"}
    selector_refusals = "".join(
        f"<tr><td>{esc(refusal_labels[k])}</td><td><code>{esc(m)}</code></td></tr>"
        for k, m in (*sel["ipr_refusals"].items(), *sel["vlp_refusals"].items()))
    vlp_rows = "".join(f"<tr><td>{r['q_bwpd']:.0f}</td><td>{r['pwf_psi']:.3f}</td></tr>" for r in v["curve"])
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{r['pwf_psi']:.0f}</td><td>{r['linear_bopd']:.1f}</td><td>{r['composite_bopd']:.1f}</td>"
        f"<td>{r['fetkovich_bopd']:.1f}</td></tr>" for r in data["sweep"])

    def xy(q, p):
        return 70 + 560 * q / 3200.0, 170 - 140 * p / 3000.0
    lines = ""
    for key, dash in (("linear_bopd", "6 4"), ("composite_bopd", ""), ("fetkovich_bopd", "2 3")):
        pts = " ".join(f"{xy(r[key], r['pwf_psi'])[0]:.1f},{xy(r[key], r['pwf_psi'])[1]:.1f}" for r in data["sweep"])
        lines += (f'<polyline points="{pts}" fill="none" stroke="var(--brand)" stroke-width="2"'
                  + (f' stroke-dasharray="{dash}"' if dash else "") + "/>")
    figure = (f'<svg viewBox="0 0 720 215" role="img" aria-label="IPR curves, Pwf against rate">'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>{lines}'
              f'<text x="60" y="190">0</text><text x="590" y="190">3200 bopd</text>'
              f'<text x="280" y="208">liquid rate q [bopd]</text>'
              f'<text x="5" y="34">3000 psi</text><text x="20" y="174">0</text>'
              f'<text x="420" y="60">dashed: linear; solid: composite; dotted: Fetkovich</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Production engineering module report: inflow performance</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Production engineering module report: inflow performance</h1>
<p>Linear, Vogel, Fetkovich and composite inflow performance relationships, ESP sizing by total dynamic head, a simplified outflow traverse, the nodal operating point and method selection; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic undersaturated oil well (Pr 3000 psi, Pb 2000 psi, PI 1.0 bopd/psi), the composite model gives {w['composite_q_at_pb_bopd']:.1f} bopd at the bubble point, {w['composite_q_bopd']:.3f} bopd at Pwf 1000 psi and an absolute open flow of {w['composite_aof_bopd']:.3f} bopd [H, S]. The linear model gives {w['linear_q_bopd']:.1f} bopd at 1000 psi. For a saturated well (Pr = Pb = 2000 psi) calibrated on 800 bopd at 1200 psi, Vogel gives qmax = {w['vogel_qmax_bopd']:.3f} bopd. Fetkovich with C = 1e-3 bopd/psi^1.6 and n = 0.8 gives {w['fetkovich_q_bopd']:.3f} bopd at 1000 psi. Each forward value equals the hand arithmetic in section 5 to a relative tolerance of 1e-12; the closed-form inverses match to 1e-9 and the composite inverse to its solver tolerance of 0.1 psi [T]. The comparator is hand arithmetic on the models' own equations. It is a representation check, not a field or cross-simulator validation.</p>
<p>The code review found two defects, now fixed. <code>flowing_pressure</code> turned a non-finite rate into a pressure: a NaN rate gave Pwf = Pr (shut in) for Vogel and 0 psi for Fetkovich; +∞ gave 0 psi and −∞ gave Pr for the composite model. With Pr below Pb, <code>CompositeIpr</code> produced 455.6 bopd at zero drawdown (Pr 2000, Pb 2500, PI 1). Both now raise ValueError. Five inflow findings stay open (section 8).</p>
<p>Revision B adds <code>esp_pump_hydraulics</code>. For a synthetic well producing 100 m³/d from a 1000 m dynamic fluid level, with the pump at 1200 m in 0.062 m tubing (Hazen-Williams C 120) and 1000 kPa at the wellhead, the TDH is {ed['total_dynamic_head_m']:.3f} m: {ed['friction_head_m']:.3f} m of friction and {ed['discharge_head_m']:.3f} m of discharge head. A pump of 6.0 m and 0.25 hp per stage needs {ed['stages_required']} stages and {ed['brake_power_hp']:.2f} hp, inside the 250-stage housing and the 80 hp motor rating. The screen is {esc(ed['screening_status'])}, governed by the rate check at {eu['rate_within_range']:.3f} [H, S]. The review found and fixed one defect (F8): at 50 m³/d, below the pump's 80 m³/d minimum, the screen failed but named the passing stage check as governing. The rate check now governs, at a utilization of {el['rate_utilization']:.3f} [S, T]. F9 records what the ESP screen leaves out.</p>
<p>Revision C adds <code>vlp_correlations</code> and <code>nodal_solver</code>. The outflow model is a simplified single-pass homogeneous traverse, not a published correlation; the Hagedorn-Brown and Beggs-Brill names are deprecated aliases that return the same value. For 1000 bbl/d of water up 5000 ft of 2.441 in tubing at 200 psia wellhead pressure, Pwf is {v['water_pwf_psi']:.3f} psia: a 2366.667 psia static column and 17.739 psi of friction. For 35 °API oil without water and with 500 scf/bbl, Pwf is {v['gas_pwf_psi']:.3f} psia, because the gas lightens the column [H, S]. A separate numerical regression pairs a prescribed Vogel inflow curve (Pr = Pb = 3000 psi, qmax 2000 bopd) with an assumed gas-free outflow. This checks the solver only. The curves cross at {vn['q_bopd']:.1f} bopd at {vn['pwf_psi']:.3f} psia; an independent bisection on the hand traverse gives the same rate within the solver's 0.1 bopd tolerance [H, T]. The review found and fixed two defects. F10: a zero rate raised ZeroDivisionError; it now returns the static column. F11: a well that cannot flow raised "range() arg 3 must not be zero" or a root-finder sign error; it now raises a ValueError that names the missing intersection. F12 and F13 stay open (section 8).</p>
<p>Revision D adds <code>method_selector</code>. Nine synthetic IPR cases give the method the docstrings state: linear while the interval stays at or above Pb (Pwf = Pb included), composite when it crosses Pb from an undersaturated reservoir, Vogel when Pr is at or below Pb with confirmed solution-gas drive, and Fetkovich when a multirate test is declared. Below Pb without a confirmed solution-gas drive, for a gas phase and with significant skin, no method is returned and the reason is kept. Only oil screening gets a VLP method, the simplified traverse; every selection stays NOT_EVALUATED for qualification. Fix F14: a list regime raised TypeError instead of the documented ValueError [H, S].</p>
<p>Revision E adds <code>pi_diagnostics</code>. A test of 300 STB/d at 300 psi drawdown gives J = {pb_['pi_stb_d_psi']:.3f} STB/d/psi; a ±100 psi Pwf error gives a band of {pb_['pi_low_stb_d_psi']:.3f} to {pb_['pi_high_stb_d_psi']:.3f} STB/d/psi ({pb_['low_change_fraction']:+.0%} / {pb_['high_change_fraction']:+.0%}). For k = 100 md, h = 50 ft, μ = 1.0 cp, B<sub>o</sub> = 1.2, r<sub>e</sub> = 1000 ft and r<sub>w</sub> = 0.25 ft, the zero-skin Darcy PI is {pc['pi_ideal_stb_d_psi']:.3f} STB/d/psi. A tested PI of 0.800 gives S = {pc['skin']:.2f}, a skin pressure drop of {pc['dp_skin_psi']:.1f} psi of the 1000 psi drawdown, FE = {pc['flow_efficiency']:.3f} and a PI ratio of {pc['pi_ratio_if_skin_removed']:.3f} if the skin were removed [H, S]. Eight triage cases each stop at the step the docstring orders. Fix F15: a NaN choke compared as equal, so the triage went on to diagnose skin damage (S = 29.34) from an unrecorded choke; a water cut outside 0 to 1 and a negative GOR were also accepted. Each is now refused [S, T].</p>
<p>Revision F adds <code>test_quality_scorer</code>. Three synthetic tests score {tq['cases'][0]['score']:.0f} ({esc(tq['cases'][0]['confidence'])}), {tq['cases'][1]['score']:.0f} ({esc(tq['cases'][1]['confidence'])}) and {tq['cases'][2]['score']:.0f} ({esc(tq['cases'][2]['confidence'])}), each equal to the hand sum of the five criterion credits in section 5 [H, S]. The review found and fixed two defects. F16: a static wellhead pressure of 0 psi raised ZeroDivisionError. F17: invalid records were scored as measurements: an infinite duration took the 25-point duration credit, and a static pressure of −100 psi with 50 psi flowing gave a drawdown fraction of 1.5 and a score of 100 (Green). Such records are now refused with ValueError [S, T]. The minimum durations, thresholds and weights are module constants without a cited source, so the score is a screening index and not an established acceptance criterion (F18).</p>
<p>Revision G adds <code>nonlinearity_flags</code>. Three synthetic tests give the flags the five rules of section 4 predict: none for a 12 h flowing test, all five for a 10 h gas-lift test with 90 % water and a 0.60 injection variation, and high water cut alone for a 12 h ESP test at a water cut of exactly 0.80 [H, S]. The review found and fixed one defect. F19: the detector did not check the record, and a NaN compares False with every threshold, so a NaN duration or water rate and a negative flowing wellhead pressure were reported as clean (no flag), and a text well type raised KeyError. Such records are now refused with ValueError [S, T]. Two findings stay open. F20: the choke flag is raised when the separator-to-wellhead pressure ratio is above 0.528, which for an ideal gas with k = 1.4 is the subcritical side; a critical (choke-controlled) ratio of 0.25 gets no flag. F21: every threshold is a module constant without a cited source.</p>
<p>Revision H adds <code>gigo_detector</code>, which compares the IPR rate at the traverse Pwf with the test oil rate and flags a divergence |q<sub>m</sub> − q<sub>t</sub>| / q<sub>m</sub> at or above 0.20. Against a linear IPR (Pr 3000 psi, PI 1.0 bopd/psi) and the revision C tubing, a 1000 bopd dead-oil test gives a model rate of {g0['model_rate_bopd']:.3f} bopd and a divergence of {g0['divergence']:.4f}, not flagged; the same test with 500 scf/bbl gives {g1['model_rate_bopd']:.3f} bopd and {g1['divergence']:.4f}, flagged with cause unknown; a 75 % water test with skin 3 is flagged with water cut change and scale or damage [H, S]. The review found and fixed three defects. F22: <code>compare</code> did not check the record, so an infinite end rate was accepted and a 0 psi static wellhead pressure raised ZeroDivisionError. F23: <code>gor or 500.0</code> replaced a measured GOR of 0 by 500 scf/bbl, so the matched dead-oil test was flagged at a divergence of {gg['f23_unfixed']['divergence']:.4f} (model {gg['f23_unfixed']['model_rate_bopd']:.3f} bopd). F24: a non-finite IPR rate gave a NaN divergence, which compares False with 0.20, and no flag. Each is now refused or corrected [S, T]. Two findings stay open: F25, the 500 scf/bbl placeholder for a test without oil, and F26, the uncited thresholds and the comparison basis.</p>
<p>Revision I adds <code>reconciliation_workflow</code>, which runs the scorer, the nonlinearity flags and the model-to-test check on one record, takes the scorer's confidence one step lower when the divergence is flagged, and lists recommendations. The revision H dead-oil test scores {rc0['qc_score']:.0f} ({esc(rc0['qc_confidence'])}) with no flag and stays {esc(rc0['confidence'])}; the 500 scf/bbl test, flagged at a divergence of {rc2['divergence']:.4f}, falls from {esc(rc2['qc_confidence'])} to {esc(rc2['confidence'])} [H, S]. The review found and fixed one defect. F27: the choke and gas-lift nonlinearity flags had no recommendation, so the dead-oil test with a separator-to-wellhead ratio of {rc1['separator_ratio']:.3f} (flag choke_near_critical) received the closing line "Test data quality is acceptable. Model and test are consistent." Each flag now has its own line [S, T]. One finding stays open: F28, nonlinearity flags do not change the confidence, so that test stays {esc(rc1['confidence'])}.</p>
<p>Revision J adds <code>marginal_well_economics</code> and <code>workflow</code>. Three synthetic wells (70 USD/bbl, royalty 0.125, 10 %/yr, P&amp;A 30 000 USD) give keep ({ek['npv_keep_usd']:,.2f} USD against {ek['npv_plug_now_usd']:,.2f} USD to plug now), shut in ({es['npv_shut_in_usd']:,.2f} USD) and plug now (shut in {ep['npv_shut_in_usd']:,.2f} USD), each NPV equal to the closed-form annuity of section 5; the month-1 price breakeven of the first well is {ec['breakeven_usd_per_bbl']:.4f} USD/bbl against 3.7548 USD/bbl in closed form, inside the 0.01 USD/bbl bisection tolerance [H, S]. The engine route <code>nodal_analysis</code> of <code>workflow</code> gives {wf['q_bopd']:.3f} bopd at {wf['pwf_psi']:.3f} psi, the revision C numerical regression result [S]. The review found and fixed four defects. F29: a NaN oil price, price differential or discount rate gave NaN NPVs, and <code>evaluate_well</code> still returned a decision. F30: a NaN or infinite workover cost and a NaN uplift were accepted; a NaN uplift compares False with 0 and dropped out of the forecast. F31: the horizon took <code>True</code> as one month. F33: the rationale named the first negative month as a month of positive cash, so a well with no positive month read "1 months of positive cash remain". Each is now refused or corrected [S, T]. One finding stays open: F32, the workflow fills missing fluid inputs and tubing roughness with uncited defaults and does not record them.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> scores production tests, models inflow and outflow and finds the nodal operating point [S]. This report covers its inflow core, <code>ipr_models.py</code>, which the nodal solver and the reconciliation workflow call. Revision B adds <code>esp_pump_hydraulics.py</code>. Revision C adds <code>vlp_correlations</code> and <code>nodal_solver</code>. Revision D adds <code>method_selector</code>. Revision E adds <code>pi_diagnostics</code>. Revision F adds <code>test_quality_scorer</code>. Revision G adds <code>nonlinearity_flags</code>. Revision H adds <code>gigo_detector</code>. Revision I adds <code>reconciliation_workflow</code>. Revision J adds <code>marginal_well_economics</code> and <code>workflow</code>, which completes the package.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a field, well or test record. Pressures share one datum; the module does not distinguish gauge from absolute [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Undersaturated case: Pr; Pb; PI</td><td>3000; 2000; 1.0</td><td>psi; psi; bopd/psi</td><td>[H]</td></tr>
<tr><td>Saturated case: Pr = Pb</td><td>2000</td><td>psi</td><td>[H]</td></tr>
<tr><td>Saturated case: stabilized test</td><td>800 at 1200</td><td>bopd at psi</td><td>[H]</td></tr>
<tr><td>Fetkovich C; n</td><td>1.0e-3; 0.8</td><td>bopd/psi^1.6; -</td><td>[H]</td></tr>
<tr><td>Vogel coefficients</td><td>0.2; 0.8</td><td>-</td><td>[V] Vogel (1968), Eq. (1), p. 88, as cited by the module [S]</td></tr>
<tr><td>ESP: rate; dynamic fluid level; pump setting depth; wellhead pressure; SG</td><td>100; 1000; 1200; 1000; 1.0</td><td>m³/d; m; m; kPa gauge; -</td><td>[H]</td></tr>
<tr><td>ESP: tubing inner diameter; Hazen-Williams C</td><td>0.062; 120</td><td>m; -</td><td>[H]; C 120 is also the module default</td></tr>
<tr><td>ESP pump: head per stage; brake power per stage; housing stages; rate range</td><td>6.0; 0.25; 250; 80 to 250</td><td>m; hp; -; m³/d</td><td>[H] synthetic, not a catalogue pump curve</td></tr>
<tr><td>ESP motor rating</td><td>80</td><td>hp</td><td>[H]</td></tr>
<tr><td>Hazen-Williams SI constant; g</td><td>10.67; 9.81</td><td>-; m/s²</td><td>[S] as the module states</td></tr>
<tr><td>Composite join, qmax − q_b = PI Pb / 1.8</td><td>1.8</td><td>-</td><td>[H] from dq/dPwf of the Vogel form at Pwf = Pb, set equal to PI; [R] record assumed</td></tr>
<tr><td>Outflow: TVD; tubing inner diameter; roughness; wellhead pressure</td><td>{vi['depth_ft']:.0f}; {vi['tubing_id_in']:.3f}; {vi['roughness_in']}; {vi['whp_psia']:.0f}</td><td>ft; in; in; psia</td><td>[H]; roughness is the module default</td></tr>
<tr><td>Outflow fluid: API gravity; gas gravity; mean temperature; rate; GOR (gassy case)</td><td>{vi['oil_api']:.0f}; {vi['gas_gravity']:.2f}; {vi['temperature_f']:.0f}; {vi['rate_bbl_d']:.0f}; {vi['gas_gor_scf_bbl']:.0f}</td><td>°API; -; °F; bbl/d; scf/bbl</td><td>[H]; API, gas gravity and temperature equal the module defaults</td></tr>
<tr><td>Traverse constants: z; viscosity; holdup exponent; water density; standard conditions</td><td>0.85; 2.0; 0.85; 62.4; 14.7 and 519.67</td><td>-; cP; -; lb/ft³; psia and °R</td><td>[S] fixed in the module, uncited (finding F13)</td></tr>
<tr><td>Prescribed regression IPR: Pr = Pb; qmax; quality score for the Green case</td><td>{vi['nodal_pr_psi']:.0f}; {vi['nodal_qmax_bopd']:.0f}; {vi['green_score']:.0f}</td><td>psi; bopd; -</td><td>[H]</td></tr>
<tr><td>Rate uncertainty by quality band: Green (≥ 80); Amber (50 to 79, or no score); Red (&lt; 50)</td><td>0.05; 0.15; 0.30</td><td>-</td><td>[S] fixed in the module, uncited (finding F13)</td></tr>
<tr><td>Test quality: minimum duration, flowing; gas lift; ESP; rod pump</td><td>4; 8; 6; 12</td><td>h</td><td>[S] fixed in the module as "industry practice", uncited (finding F18)</td></tr>
<tr><td>Test quality weights: duration; stabilization; drawdown; separator; gas lift</td><td>25; 30; 20; 15; 10</td><td>points</td><td>[S] fixed in the module, uncited (F18)</td></tr>
<tr><td>Test quality thresholds: stable rate; marginal rate; drawdown; separator; stable gas lift</td><td>0.05; 0.10; 0.05; 0.80; 0.10</td><td>fraction</td><td>[S] fixed in the module, uncited (F18)</td></tr>
<tr><td>Test quality cases: oil; gas; water rates</td><td>1000; 500; 100</td><td>bopd; Mscf/d; bwpd</td><td>[H]; the other fields are in results.json</td></tr>
<tr><td>Nonlinearity: transient duration multiple; slug GOR below; slug water cut above; gas-lift variation above; separator ratio above; high water cut at or above</td><td>2.0; 500; 0.30; 0.15; 0.528; 0.80</td><td>-; scf/bbl; -; -; -; -</td><td>[S] fixed in the module, uncited (finding F21)</td></tr>
<tr><td>Nonlinearity cases: flowing wellhead pressure</td><td>800</td><td>psi</td><td>[H]; the other fields are in results.json</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Linear: q = PI (Pr − Pwf). Vogel: q = qmax (1 − 0.2 r − 0.8 r²) with r = Pwf / Pr; from one test, qmax = q<sub>t</sub> / ((1 − r<sub>t</sub>)(1 + 0.8 r<sub>t</sub>)). Fetkovich: q = C (Pr² − Pwf²)^n. Composite: above Pb, q = PI (Pr − Pwf); below Pb, q = q<sub>b</sub> + (qmax − q<sub>b</sub>)(1 − 0.2 s − 0.8 s²) with s = Pwf / Pb, q<sub>b</sub> = PI (Pr − Pb) and qmax − q<sub>b</sub> = PI Pb / 1.8. The last relation follows from dq/dPwf at Pwf = Pb: (qmax − q<sub>b</sub>)(0.2 + 1.6) / Pb = PI [H]. Inverses: linear and Fetkovich in closed form, Vogel by the quadratic formula, composite by Brent's method with a 0.1 psi tolerance [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public classes of <code>ipr_models.py</code>, all exported by the package <code>__all__</code>.</p>
<p><b>Outflow and nodal point (revision C).</b> The liquid density is ρ<sub>L</sub> = 62.4 SG<sub>o</sub> (1 − WC) + 62.4 WC lb/ft³ with SG<sub>o</sub> = 141.5 / (131.5 + API). A first estimate P<sub>wf</sub> = P<sub>wh</sub> + ρ<sub>L</sub> D / 144 sets the mean pressure p̄. At p̄ the in-situ gas rate is q<sub>g</sub> (14.7 / p̄)(T / 519.67) z, the no-slip holdup λ = q<sub>L</sub> / (q<sub>L</sub> + q<sub>g</sub>), the holdup H = λ<sup>0.85</sup> and ρ<sub>m</sub> = ρ<sub>L</sub> H + ρ<sub>g</sub> (1 − H). Friction uses the Churchill (1977) form of the Darcy factor at Re = ρ<sub>m</sub> v d / μ, or 64 / Re below Re 2100. P<sub>wf</sub> = P<sub>wh</sub> + ρ<sub>m</sub> D / 144 + f ρ<sub>m</sub> v² D / (2 g d 144), in a single pass. There is no flow-pattern map, no PVT and no inclination term. The nodal solver finds q where Pwf<sub>IPR</sub>(q) = Pwf<sub>VLP</sub>(q) by Brent's method on [0.1, min(search limit, 1.1 × AOF)], scanning upward from 10 bopd in steps of one twentieth of the upper bound if both ends share a sign [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(VLP, VLP_INVENTORY)}{module_rows(NODAL, NODAL_INVENTORY)}</tbody></table>
<p class="caption">Table 3a. Public names of <code>vlp_correlations.py</code>, then <code>nodal_solver.py</code>.</p>
<p><b>Method selection (revision D).</b> <code>select_ipr_model</code> first checks the inputs: each pressure is a finite nonnegative number (not a boolean), each flag a boolean, Pr and Pb positive and Pwf at most Pr. It then applies, in order: a phase other than oil or significant skin is unsupported; a declared multirate test gives Fetkovich; Pwf at or above Pb gives linear; below Pb without solution-gas drive is unsupported; otherwise composite when Pr &gt; Pb, else Vogel. <code>select_vlp_correlation</code> returns the simplified traverse only for the screening regime with an oil phase; the other known regimes are unsupported, and a regime that is not one of the four names is refused. The <code>assess_*</code> functions return the same decision as a record with the rationale, sources and open checks; an unsupported case gives method None with the selector's reason. The selector fits no parameter and states no applicability range [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(SELECTOR, SELECTOR_INVENTORY)}</tbody></table>
<p class="caption">Table 3b. Public names of <code>method_selector.py</code>.</p>
<p><b>PI diagnostics (revision E).</b> Oil, field units. J = q / (P<sub>r</sub> − P<sub>wf</sub>); the band uses P<sub>wf</sub> ∓ error. J = k h / [141.2 μ B<sub>o</sub> (ln(r<sub>e</sub>/r<sub>w</sub>) − 0.75 + S)] for pseudo-steady state in a circular drainage area; S = (ln(r<sub>e</sub>/r<sub>w</sub>) − 0.75)(J<sub>ideal</sub> / J<sub>test</sub> − 1); ΔP<sub>skin</sub> = 141.2 q μ B<sub>o</sub> S / (k h); FE = (P<sub>r</sub> − P<sub>wf</sub> − ΔP<sub>skin</sub>) / (P<sub>r</sub> − P<sub>wf</sub>); J<sub>2</sub>/J<sub>1</sub> = (X + S<sub>1</sub>) / (X + S<sub>2</sub>) with X = ln(r<sub>e</sub>/r<sub>w</sub>) − 0.75 [P, S]. The triage orders five steps: Pwf uncertainty, depletion, mobility, comparability and skin, and stops at the first that finds a cause. Every screening tolerance is a caller input; the module supplies none [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(PI_DIAG, PI_INVENTORY)}</tbody></table>
<p class="caption">Table 3c. Public names of <code>pi_diagnostics.py</code>.</p>
<p><b>Test quality scoring (revision F).</b> The score is the sum of five criterion credits, clipped to 0-100. Duration: 25 points when the duration is at least the well-type minimum. Stabilization: with start and end oil rates, the variation |q<sub>end</sub> − q<sub>start</sub>| / q̄ earns 30 points at or below 0.05, 15 points (flag rate_unstable) at or below 0.10 and none above; without both endpoints, 15 points and no flag. Drawdown: (P<sub>static</sub> − P<sub>flowing</sub>) / P<sub>static</sub> at or above 0.05 earns 20 points; no static pressure earns none (flag no_static_pressure). Separator: a separator pressure below 0.80 P<sub>flowing</sub> earns 15 points. Gas lift: 10 points for other well types; for gas lift, a variation of the injection rate at or below 0.10 earns 10 points. Green is 80 or more, Amber 50 to 79 and Red below 50. <code>validate_test_record</code> runs before scoring [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(TQS, TQS_INVENTORY)}</tbody></table>
<p class="caption">Table 3d. Public names of <code>test_quality_scorer.py</code>.</p>
<p><b>Nonlinearity flags (revision G).</b> Five independent rules, each adding one flag, in this order. Transient flow: the duration is below 2.0 times the well-type minimum of revision F. Slug flow likely: the water cut q<sub>w</sub> / (q<sub>o</sub> + q<sub>w</sub>) is above 0.30 and the GOR 1000 q<sub>g</sub> / q<sub>o</sub> is below 500 scf/bbl; without oil the GOR is undefined and the rule is skipped. Gas-lift instability: gas-lift wells only, |q<sub>end</sub> − q<sub>start</sub>| / q̄ of the injection rate above 0.15; skipped without both rates. Choke near critical: P<sub>sep</sub> / P<sub>wh</sub> above 0.528. High water cut: at or above 0.80. The detector applies <code>validate_test_record</code> first and refuses P<sub>wh</sub> at or below 0 psi [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(NLF, NLF_INVENTORY)}</tbody></table>
<p class="caption">Table 3e. Public names of <code>nonlinearity_flags.py</code>.</p>
<p><b>Model-to-test check (revision H).</b> The traverse of revision C runs at the test liquid rate (at least 1 bbl/d), test water cut and test GOR from the wellhead pressure; the IPR gives the model rate q<sub>m</sub> at that Pwf. The divergence is |q<sub>m</sub> − q<sub>t</sub>| / q<sub>m</sub> with q<sub>t</sub> the test oil rate, 1.0 when q<sub>m</sub> ≤ 0, and the test is flagged at 0.20 or more. Only a flagged test is diagnosed, by five independent rules in this order: water cut at or above 0.60; start-to-end rate variation above 0.20 of their mean; drawdown (P<sub>ws</sub> − P<sub>wf,wh</sub>) / P<sub>ws</sub> at wellhead below 0.03; |GOR<sub>test</sub> / GOR<sub>model</sub> − 1| above 0.25, only with a model GOR; skin above 0 with q<sub>t</sub> &lt; q<sub>m</sub>, only with a skin. No rule gives unknown. The detector applies <code>validate_test_record</code> first [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(GIGO, GIGO_INVENTORY)}</tbody></table>
<p class="caption">Table 3f. Public names of <code>gigo_detector.py</code>.</p>
<p><b>Reconciliation (revision I).</b> Stage 1 scores the record (revision F), stage 2 flags it (revision G) and stage 3 compares the model and test rates at the test's flowing wellhead pressure (revision H). Stage 4 takes the scorer's confidence and lowers it one step (Green to Amber, Amber to Red) when the divergence is flagged; Red stays Red, and nonlinearity flags do not enter. Stage 5 adds one line per scorer flag, one per nonlinearity flag and one for a flagged divergence; with no flag of any kind it gives the single line "No QC, nonlinearity or model-to-test divergence flag was raised. Proceed with nodal analysis calibration." [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(RECON, RECON_INVENTORY)}</tbody></table>
<p class="caption">Table 3g. Public names of <code>reconciliation_workflow.py</code>.</p>
<p><b>Marginal well economics (revision J).</b> A month has 365.25 / 12 = 30.4375 days. Net revenue is oil volume × (price − differential) × WI × (1 − royalty) × (1 − severance); opex is (fixed + carry / 12 + variable × oil + disposal × water) × WI. The monthly discount rate is (1 + i)<sup>1/12</sup> − 1, applied at the end of each month. Keep: the discounted net cash up to the first negative month (the economic limit) less the P&amp;A, net of bond release, discounted to that month or to the horizon. Plug now: −P&amp;A × WI, undiscounted. Shut in: the discounted shut-in cost and carry to the horizon, then the discounted P&amp;A. Workover: the cost × WI, then keep with the probability-weighted uplift. The decision is the highest NPV; keep is offered only with at least one cash-positive month [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(ECON, ECON_INVENTORY)}</tbody></table>
<p class="caption">Table 3h. Public names of <code>marginal_well_economics.py</code>.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{module_rows(WORKFLOW, WORKFLOW_INVENTORY)}</tbody></table>
<p class="caption">Table 3i. Public names of <code>workflow.py</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Linear at 1000 psi: 1.0 × (3000 − 1000) = 2000.0 bopd. Composite: q<sub>b</sub> = 1.0 × (3000 − 2000) = 1000.0 bopd; qmax = 1000 + 2000 / 1.8 = 2111.111 bopd. At 1000 psi, s = 0.5, Vogel factor 1 − 0.1 − 0.2 = 0.7, q = 1000 + 1111.111 × 0.7 = 1777.778 bopd. Inverse at 1500 bopd: factor = 500 / 1111.111 = 0.45, so 0.8 s² + 0.2 s − 0.55 = 0, s = (−0.2 + √1.80) / 1.6 = 0.713525, Pwf = 1427.051 psi; the API returns {w['composite_pwf_at_rate_psi']:.3f} psi, within its 0.1 psi tolerance [H, S].</p>
<p>Vogel from the test: r<sub>t</sub> = 1200 / 2000 = 0.6, factor (0.4)(1.48) = 0.592, qmax = 800 / 0.592 = 1351.351 bopd. At 600 psi, r = 0.3, factor 1 − 0.06 − 0.072 = 0.868, q = 1172.973 bopd. Inverse at 1000 bopd: 0.8 r² + 0.2 r − 0.26 = 0, r = (−0.2 + √0.872) / 1.6 = 0.458631, Pwf = 917.262 psi [H].</p>
<p>Fetkovich at 1000 psi: Pr² − Pwf² = 9.0e6 − 1.0e6 = 8.0e6 psi², q = 1e-3 × (8.0e6)^0.8 = 333.021 bopd; the inverse returns {w['fetkovich_pwf_round_trip_psi']:.6f} psi [H, S].</p>
<p><b>ESP (revision B).</b> Q = 100 / 86 400 = 1.157 × 10⁻³ m³/s. Friction h<sub>f</sub> = 10.67 × 1200 × Q<sup>1.852</sup> / (120<sup>1.852</sup> × 0.062<sup>4.87</sup>) = {ed['friction_head_m']:.3f} m. Discharge head 1000 × 10³ / (1.0 × 1000 × 9.81) = {ed['discharge_head_m']:.3f} m. TDH = 1000 + {ed['friction_head_m']:.3f} + {ed['discharge_head_m']:.3f} = {ed['total_dynamic_head_m']:.3f} m. Stages = ceil({ed['total_dynamic_head_m']:.3f} / 6.0) = {ed['stages_required']}; brake power {ed['stages_required']} × 0.25 × 1.0 = {ed['brake_power_hp']:.2f} hp. Utilizations: stages {ed['stages_required']} / 250 = {eu['pump_stages']:.3f}; motor {ed['brake_power_hp']:.2f} / 80 = {eu['motor_power']:.3f}; rate max(100 / 250, 80 / 100) = {eu['rate_within_range']:.3f}, so the rate check governs a passing screen. At 50 m³/d the rate utilization is 80 / 50 = {el['rate_utilization']:.3f}, the screen fails and the rate check governs [H].</p>
<p><b>Outflow (revision C).</b> Water, 1000 bbl/d: q<sub>L</sub> = 1000 × 5.615 / 86 400 = 0.064988 ft³/s; area π (2.441 / 12)² / 4 = 0.032498 ft²; v = 2.000 ft/s. No gas, so H = 1 and ρ<sub>m</sub> = 62.4 lb/ft³; static column 200 + 62.4 × 5000 / 144 = 2366.667 psia. Re = 62.4 × 2.000 × 0.20342 / (2 × 6.72 × 10⁻⁴) = 18 886, Churchill f = 0.026798, friction 0.026798 × 62.4 × 2.000² × 5000 / (2 × 32.174 × 0.20342 × 144) = 17.739 psi. Pwf = {v['water_pwf_psi']:.3f} psia. At zero rate the API returns {v['water_static_psi']:.3f} psia (F10) [H].</p>
<p>Oil with 500 scf/bbl: ρ<sub>o</sub> = 141.5 / 166.5 × 62.4 = 53.031 lb/ft³; p̄ = 200 + 53.031 × 5000 / 288 = 1120.671 psia; q<sub>g</sub> = 0.075698 ft³/s; λ = 0.46194, H = 0.51868; ρ<sub>g</sub> = 3.795 lb/ft³; ρ<sub>m</sub> = 29.332 lb/ft³; head 1018.489 psi; friction 38.916 psi; Pwf = {v['gas_pwf_psi']:.3f} psia. Both deprecated aliases return the same value [H, S].</p>
<table><thead><tr><th>Water rate [bwpd]</th><th>VLP Pwf [psia]</th></tr></thead><tbody>{vlp_rows}</tbody></table>
<p class="caption">Table 4. Water VLP curve from <code>vlp_curve</code>. The 0 bbl/d row is evaluated at 1 bbl/d (F12), 0.002 psi above the static column.</p>
<p><b>Nodal point.</b> This numerical regression uses an assumed gas-free outflow. Vogel describes solution-gas drive [V]. Without that drive the selector returns no IPR below Pb [S], so this crossing cannot predict a physical well rate. The test compares the Vogel inverse Pwf(q) = Pr (−0.2 + √(0.04 + 3.2 (1 − q / qmax))) / 1.6 with the oil traverse at zero water cut and GOR 0. An independent bisection in the report test finds the crossing; the API gives {vn['q_bopd']:.1f} bopd, Pwf {vn['pwf_psi']:.3f} psia (IPR {vn['ipr_pwf_psi']:.3f} psia at that rate). With no score the band is {esc(vn['confidence'])}, ±{vn['q_uncertainty_fraction']:.2f}, so {vn['q_low_bopd']:.1f} to {vn['q_high_bopd']:.1f} bopd; a score of 85 gives {esc(vg['confidence'])}, {vg['q_low_bopd']:.1f} to {vg['q_high_bopd']:.1f} bopd [H, S]. At Pr 2000 psi even the static oil column exceeds the reservoir pressure [H].</p>
<p><b>Method selection (revision D).</b> Interval above Pb: 2500 &ge; 2000, linear. Pwf = Pb: 2000 &ge; 2000, linear. Crossing Pb: 1000 &lt; 2000 with solution-gas drive and 3000 &gt; 2000, composite. Pr = Pb = 2000 and Pr = 1800 &lt; Pb: Pr is not above Pb, Vogel. A declared multirate test gives Fetkovich even without solution-gas drive. Each row of Table 4a is the API record [H, S].</p>
<table><thead><tr><th>Case</th><th>Pr [psi]</th><th>Pb [psi]</th><th>Min. Pwf [psi]</th><th>Multirate</th><th>Solution-gas drive</th><th>Phase</th><th>Skin</th><th>Method</th><th>Rationale</th></tr></thead><tbody>{selector_rows}</tbody></table>
<p class="caption">Table 4a. IPR selection from <code>assess_ipr_selection</code>; every row has qualification NOT_EVALUATED.</p>
<p>VLP: oil screening gives {esc(str(sv['screening_oil']))}; vertical oil, gas screening and gas condensate give {esc(str(sv['vertical_oil']))}, {esc(str(sv['screening_gas']))} and {esc(str(sv['gas_condensate']))} [S].</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{selector_refusals}</tbody></table>
<p class="caption">Table 4b. Selector refusals (ValueError).</p>
<p><b>PI diagnostics (revision E).</b> Band: 300 / 300 = 1.000; 300 / 400 = 0.750 and 300 / 200 = 1.500 STB/d/psi. Darcy PI: X = ln(1000 / 0.25) − 0.75 = ln 4000 − 0.75 = 8.294050 − 0.75 = {pc['geometry_term']:.6f}; J<sub>ideal</sub> = 5000 / (141.2 × 1.2 × {pc['geometry_term']:.6f}) = 5000 / {141.2 * 1.2 * pc['geometry_term']:.3f} = {pc['pi_ideal_stb_d_psi']:.4f} STB/d/psi. Tested 800 STB/d at 1000 psi drawdown, J = 0.800: S = {pc['geometry_term']:.6f} × ({pc['pi_ideal_stb_d_psi']:.4f} / 0.8 − 1) = {pc['skin']:.3f}. ΔP<sub>skin</sub> = 141.2 × 800 × 1.2 × {pc['skin']:.3f} / 5000 = {pc['dp_skin_psi']:.1f} psi; FE = (1000 − {pc['dp_skin_psi']:.1f}) / 1000 = {pc['flow_efficiency']:.3f}; J<sub>2</sub>/J<sub>1</sub> = ({pc['geometry_term']:.4f} + {pc['skin']:.3f}) / {pc['geometry_term']:.4f} = {pc['pi_ratio_if_skin_removed']:.3f} [H].</p>
<p>Triage: the previous test is 1000 STB/d at P<sub>r</sub> 3000 psi and P<sub>wf</sub> 2000 psi (J = 1.0), water cut 0.10, GOR 500 scf/STB, choke 32/64 in, stabilised; each case changes the current test as named. Tolerances: PI, rate and water cut 0.05; GOR 0.10; choke 2/64 in; P<sub>r</sub> drop and P<sub>wf</sub> change 50 psi. These are synthetic study values, not screening criteria [H].</p>
<table><thead><tr><th>Case</th><th>Cause</th><th>Step</th><th>Reason from the API</th></tr></thead><tbody>{pi_triage_rows}</tbody></table>
<p class="caption">Table 4c. Triage outcome of <code>pre_stimulation_triage</code> for each case.</p>
<table><thead><tr><th>Invalid current test</th><th>Refusal from the public API</th></tr></thead><tbody>{pi_refusal_rows}</tbody></table>
<p class="caption">Table 4d. Triage refusals (ValueError, F15).</p>
<p><b>Test quality (revision F).</b> Gas lift: 10 h ≥ 8 h, 25; rates 1000 to 1040 bopd, q̄ = 1020, variation 40 / 1020 = 0.0392 ≤ 0.05, 30; drawdown (1000 − 800) / 1000 = 0.200 ≥ 0.05, 20; separator 500 &lt; 0.80 × 800 = 640 psi, 15; injection 1000 to 1050 Mscf/d, variation 50 / 1025 = 0.0488 ≤ 0.10, 10; total 100, Green. Flowing: 4 h ≥ 4 h, 25; no rate endpoints, 15; drawdown (1000 − 980) / 1000 = 0.020 &lt; 0.05, 0; separator 500 &lt; 784 psi, 15; not gas lift, 10; total 65, Amber. ESP: 5 h &lt; 6 h, 0; variation 80 / 1040 = 0.0769, above 0.05 and at most 0.10, 15; no static pressure, 0; separator 700 ≥ 640 psi, 0; not gas lift, 10; total 25, Red [H].</p>
<table><thead><tr><th>Case</th><th>Score</th><th>Confidence</th><th>Flags from the API</th></tr></thead><tbody>{tq_rows}</tbody></table>
<p class="caption">Table 4e. Scores of <code>ProductionTestQualityScorer</code> for the three synthetic tests; the record fields are in results.json.</p>
<table><thead><tr><th>Invalid test record (gas lift case otherwise)</th><th>Refusal from the public API</th></tr></thead><tbody>{tq_refusal_rows}</tbody></table>
<p class="caption">Table 4f. Test quality refusals (ValueError, F16 and F17).</p>
<p><b>Nonlinearity (revision G).</b> Flowing: 12 h ≥ 2 × 4 h, no transient flag; water cut 100 / 1100 = 0.091, not above 0.30, no slug flag; not gas lift; ratio 200 / 800 = 0.250, not above 0.528; 0.091 &lt; 0.80; no flag. Gas lift: 10 h &lt; 2 × 8 h, transient; water cut 900 / 1000 = 0.900 &gt; 0.30 and GOR 1000 × 10 / 100 = 100 scf/bbl &lt; 500, slug; injection 700 to 1300 Mscf/d, q̄ = 1000, variation 600 / 1000 = 0.600 &gt; 0.15, instability; ratio 700 / 800 = 0.875 &gt; 0.528, choke; 0.900 ≥ 0.80, high water cut; five flags. ESP: 12 h is not below 2 × 6 h; water cut 1000 / 1250 = 0.800 &gt; 0.30 but GOR 1000 × 500 / 250 = 2000 scf/bbl, no slug flag; ratio 400 / 800 = 0.500; 0.800 ≥ 0.80, high water cut alone [H].</p>
<table><thead><tr><th>Case</th><th>Water cut</th><th>GOR [scf/bbl]</th><th>P<sub>sep</sub> / P<sub>wh</sub></th><th>Flags from the API</th></tr></thead><tbody>{nlf_rows}</tbody></table>
<p class="caption">Table 4g. Flags of <code>NonlinearityDetector</code> for the three synthetic tests; the record fields are in results.json.</p>
<table><thead><tr><th>Invalid test record (flowing case otherwise)</th><th>Refusal from the public API</th></tr></thead><tbody>{nlf_refusal_rows}</tbody></table>
<p class="caption">Table 4h. Nonlinearity refusals (ValueError, F19).</p>
<p><b>Model-to-test check (revision H).</b> Linear IPR q = 1.0 × (3000 − Pwf). Dead oil: GOR 0, traverse Pwf {g0['pwf_psi']:.3f} psia, q<sub>m</sub> = {g0['model_rate_bopd']:.3f} bopd; |{g0['model_rate_bopd']:.3f} − 1000| / {g0['model_rate_bopd']:.3f} = {g0['divergence']:.4f} &lt; 0.20, not flagged. 500 scf/bbl: Pwf {g1['pwf_psi']:.3f} psia, the revision C oil traverse at 1000 bbl/d; q<sub>m</sub> = {g1['model_rate_bopd']:.3f} bopd; divergence {g1['divergence']:.4f} ≥ 0.20, flagged; water cut 0 &lt; 0.60, no start and end rates, drawdown (1000 − 200) / 1000 = 0.800 ≥ 0.03, no model GOR and no skin, so unknown. 75 % water: water cut 1500 / 2000 = 0.750, GOR 1000 × 250 / 500 = 500 scf/bbl; Pwf {g2['pwf_psi']:.3f} psia, q<sub>m</sub> = {g2['model_rate_bopd']:.3f} bopd; divergence {g2['divergence']:.4f}, flagged; 0.750 ≥ 0.60, water cut change; 500 / 500 − 1 = 0, no GOR mismatch; skin 3 &gt; 0 and 500 &lt; {g2['model_rate_bopd']:.3f}, scale or damage [H, S].</p>
<table><thead><tr><th>Case</th><th>Water cut</th><th>GOR [scf/bbl]</th><th>Pwf [psia]</th><th>q<sub>m</sub> [bopd]</th><th>q<sub>t</sub> [bopd]</th><th>Divergence</th><th>Flagged</th><th>Causes from the API</th></tr></thead><tbody>{gg_rows}</tbody></table>
<p class="caption">Table 4i. <code>GigoDetector.compare</code> for the three synthetic tests; the record fields are in results.json.</p>
<table><thead><tr><th>Invalid comparison (500 scf/bbl case otherwise)</th><th>Refusal from the public API</th></tr></thead><tbody>{gg_refusal_rows}</tbody></table>
<p class="caption">Table 4j. Model-to-test refusals (ValueError, F22 and F24).</p>
<p><b>Reconciliation (revision I).</b> No flag: the revision H dead-oil record (12 h, no rate endpoints, static 1000 psi, flowing 200 psi, separator 100 psi) scores 25 + 15 + 20 (drawdown 0.800 ≥ 0.05) + 15 (100 &lt; 160 psi) + 10 = {rc0['qc_score']:.0f}, {esc(rc0['qc_confidence'])}; 12 h ≥ 2 × 4 h, water cut 0, ratio 100 / 200 = {rc0['separator_ratio']:.3f} ≤ 0.528, no nonlinearity flag; divergence {rc0['divergence']:.4f} &lt; 0.20; confidence {esc(rc0['confidence'])} and the single no-flag line. Choke only: separator 120 psi, still below 160 psi, so the score stays {rc1['qc_score']:.0f}; ratio 120 / 200 = {rc1['separator_ratio']:.3f} &gt; 0.528 gives choke_near_critical; the divergence does not use the separator pressure and stays {rc1['divergence']:.4f}; confidence {esc(rc1['confidence'])} (F28) and the choke line alone (F27). Divergence: the revision H 500 scf/bbl record scores {rc2['qc_score']:.0f}, {esc(rc2['qc_confidence'])}, with no nonlinearity flag; divergence {rc2['divergence']:.4f} ≥ 0.20, so {esc(rc2['qc_confidence'])} becomes {esc(rc2['confidence'])} and the divergence line is the only recommendation [H, S].</p>
<table><thead><tr><th>Case</th><th>QC score</th><th>Nonlinearity flags</th><th>Divergence</th><th>Confidence</th><th>Recommendations from the API</th></tr></thead><tbody>{rc_rows}</tbody></table>
<p class="caption">Table 4k. <code>ReconciliationWorkflow.run</code> for the three synthetic tests; the record fields are in results.json.</p>
<p><b>Marginal well economics (revision J).</b> Monthly rate r = 1.1<sup>1/12</sup> − 1 = {econ_r:.7f}; over n months the end-of-month annuity is a<sub>n</sub> = (1 − 1.1<sup>−n/12</sup>) / r, so a<sub>12</sub> = {econ_a12:.6f} and a<sub>360</sub> = {econ_a360:.6f}. Well 1: 3 × 30.4375 = 91.3125 bbl a month at 70 × 0.875 = 61.25 USD/bbl gives 5592.89 USD, less 300 USD opex, {ek['month1_net_cash_usd']:,.2f} USD a month with no decline, so no economic limit in 12 months; keep = {ek['month1_net_cash_usd']:.6f} × {econ_a12:.6f} − 30 000 / 1.1 = {ek['npv_keep_usd']:,.2f} USD; shut in with no idle cost = −30 000 / 1.1 = {ek['npv_shut_in_usd']:,.2f} USD; keep. Well 2: 0.5 × 30.4375 × 61.25 = 932.15 USD against 1000 USD opex gives {es['month1_net_cash_usd']:,.2f} USD in month 1, so keep is not offered; shut in = −200 × {econ_a12:.6f} − 30 000 / 1.1 = {es['npv_shut_in_usd']:,.2f} USD, above −30 000 USD; shut in. Well 3: shut in = −500 × {econ_a360:.6f} − 30 000 × 1.1<sup>−30</sup> = {ep['npv_shut_in_usd']:,.2f} USD, below −30 000 USD; plug now. Breakeven of well 1: 300 / (91.3125 × 0.875) = 3.7548 USD/bbl; the API gives {ec['breakeven_usd_per_bbl']:.4f} USD/bbl [H, S].</p>
<table><thead><tr><th>Well</th><th>Month-1 net cash [USD]</th><th>NPV keep [USD]</th><th>NPV shut in [USD]</th><th>NPV plug now [USD]</th><th>Decision</th><th>Rationale from the API</th></tr></thead><tbody>{ec_rows}</tbody></table>
<p class="caption">Table 4l. <code>evaluate_well</code> for the three synthetic wells; the inputs are in results.json.</p>
<table><thead><tr><th>Invalid input (well 1 otherwise)</th><th>Refusal from the public API</th></tr></thead><tbody>{ec_refusal_rows}</tbody></table>
<p class="caption">Table 4m. Marginal well economics refusals (ValueError, F29 to F31).</p>
<p><b>Workflow (revision J).</b> The same numerical regression with assumed gas-free outflow runs through <code>ProductionEngineeringWorkflow.router</code> with basename <code>nodal_analysis</code>: Vogel from a PI of 2000 × 1.8 / 3000 = {wf['pi_bopd_psi']:.1f} bopd/psi, so qmax = 2000 bopd, water cut {vi['nodal_watercut']:.1f}, GOR 0, WHP 200 psi. The route returns {wf['q_bopd']:.6f} bopd at {wf['pwf_psi']:.6f} psi ({esc(wf['confidence'])}), equal to the direct <code>NodalSolver</code> point of revision C (<code>vlp.nodal</code> in results.json), and lists {esc(', '.join(wf['inputs_not_used']))} as supplied but not read [S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_production_engineering_module_report.py</code> repeats the arithmetic of section 5 on the committed <a href="results.json">results.json</a>, checks every sweep row against the closed forms, rebuilds the report byte for byte and checks the manifest digests. <code>tests/production_engineering/test_review_findings_7109.py</code> holds the tests for F1 and F2; they failed on the unfixed code (13 failed, 5 passed). <code>tests/production_engineering/test_esp_governing_check_7109.py</code> holds the tests for F8; they failed on the unfixed code (4 failed). <code>test_vlp_zero_rate_7109.py</code> (F10, 3 failed with ZeroDivisionError) and <code>test_nodal_no_flow_7109.py</code> (F11, 2 failed) failed on the unfixed code; <code>test_pi_triage_inputs_7109.py</code> (F15, 12 failed, 1 passed) failed on the unfixed code; <code>test_quality_scorer_inputs_7109.py</code> (F16 and F17, 21 failed, 1 passed) failed on the unfixed code; <code>test_nonlinearity_inputs_7109.py</code> (F19, 13 failed, 2 passed) failed on the unfixed code; <code>test_gigo_inputs_7109.py</code> (F22 to F24, 6 failed) failed on the unfixed code; <code>test_reconciliation_inputs_7109.py</code> (F27, 3 failed) failed on the unfixed code; <code>test_marginal_inputs_7109.py</code> (F29 to F31, 25 failed, 8 passed; F33, 2 failed) failed on the unfixed code, and the report test repeats the revision J NPVs from the closed-form annuity and the workflow point from revision C, and the report test repeats the revision I confidence and recommendation lines from the stage rules of section 4, and the report test repeats the revision H divergence and causes from the rules of section 4, and the report test repeats the revision G flags from the rules of section 4, and the report test repeats the revision F credit sums from the criteria of section 4, and the report test repeats the revision E chain from the closed forms and checks each triage cause against the step order; the report test repeats the revision C traverse and finds the nodal point by its own bisection. The report test also repeats the ESP arithmetic of section 5. The existing <code>test_ipr_validation.py</code> checks the Vogel calibration against the stabilized-test example cited in the module docstring [T]. No field-data or cross-simulator comparison is made here.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Pwf [psi]</th><th>Linear [bopd]</th><th>Composite [bopd]</th><th>Fetkovich [bopd]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. IPR sweep for the undersaturated case (Pr 3000 psi, Pb 2000 psi, PI 1.0 bopd/psi; Fetkovich C 1e-3, n 0.8).</p>
<figure>{figure}<figcaption>Figure 1. IPR curves from the public API for the inputs of Table 5. The composite curve follows the linear one down to Pb = 2000 psi and bends below it [H, S].</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>flowing_pressure</code> clamped a non-finite rate into a pressure. NaN gave Pwf = Pr for Vogel, because <code>min(pr, nan)</code> returns <code>pr</code>, and 0 psi for Fetkovich, because <code>max(0.0, nan)</code> returns 0.0. For the composite model +∞ gave 0 psi and −∞ gave Pr. All four models now raise ValueError, as <code>flow_rate</code> already did for a non-finite Pwf (issue 5983) [S, T].</li>
<li><b>F2, fixed.</b> <code>CompositeIpr</code> normalises its Vogel branch by Pb. With Pr below Pb it gave flow at zero drawdown: Pr 2000, Pb 2500, PI 1 gave (2500 / 1.8)(1 − 0.16 − 0.512) = 455.6 bopd at Pwf = Pr. It now raises ValueError and names <code>VogelIpr</code> for a saturated reservoir. Pr = Pb remains valid and is the pure Vogel case [S, T].</li>
<li><b>F3, open.</b> <code>LinearIpr.flowing_pressure</code> returns a negative pressure for a rate above PI × Pr (3500 bopd gives −500 psi), while Vogel and composite return 0 psi for a rate above qmax. Neither states that the rate is not deliverable. The nodal solver brackets on these values, so a change needs a decision on the solver's behaviour.</li>
<li><b>F4, open.</b> Fetkovich does not check C or n. A negative C gives a negative rate; n outside 0.5 to 1.0 is accepted, and the module docstring states the reported test range 0.568 to 1.000 is not a validity range [S].</li>
<li><b>F5, open.</b> <code>ReservoirConditions</code>, <code>LinearIpr</code> and <code>VogelIpr(qmax)</code> accept zero, negative or non-finite pressures, PI and qmax on construction. <code>VogelIpr.from_test_point</code> is the only path that checks its inputs.</li>
<li><b>F6, open.</b> The composite attribution (Brown 1984, Neely 1976) is not checked, as the module says [S]. The repository source check records the join qmax = q<sub>b</sub> + J Pb / 1.8 as assumed, with one public lecture source after a ratio correction [R]; section 4 derives it from continuity of slope.</li>
<li><b>F7, open.</b> The composite inverse uses a 0.1 psi tolerance; the round trip at 1500 bopd differs from the closed form by 0.025 psi.</li>
<li><b>F8, fixed.</b> <code>size_esp</code> took the governing check as the highest utilization, and the rate check's utilization was rate / maximum only. A rate below the pump minimum failed the screen with a low utilization. At 50 m³/d against an 80 to 250 m³/d range, the result was a fail governed by <code>pump_stages</code> (0.736), a passing check. The rate utilization is now max(rate / maximum, minimum / rate), and a failing check governs [S, T].</li>
<li><b>F9, open.</b> The ESP screen takes the stage head and brake power at the design rate as single inputs. It does not apply viscosity or gas corrections, motor slip, cable losses, a wear allowance or a pump-intake pressure check. Net lift is the dynamic fluid level the caller supplies; casing pressure and the fluid gradient above the pump are not modelled. <code>_G</code> = 9.81 m/s² differs from standard gravity 9.80665 m/s² by 0.03 % [S].</li>
<li><b>F10, fixed (revision C).</b> <code>simplified_homogeneous_pwf</code> at zero rate took the laminar branch 64 / Re with Re = 0 and raised ZeroDivisionError. Zero rate returns the static liquid column. The water traverse approaches this pressure continuously. With 500 scf/bbl, the gas fraction remains finite at positive rates. The single-pass model jumps from {v['gas_static_psi']:.3f} psia at shut-in to {v['gas_low_rate_psi']:.3f} psia at 10⁻⁶ bbl/d [H, S].</li>
<li><b>F11, fixed (revision C).</b> When VLP exceeds IPR at every rate, <code>NodalSolver</code> raised "range() arg 3 must not be zero" for an open flow below about 18 bopd (scan step 0), and otherwise the root finder's "f(a) and f(b) must have different signs". It now raises ValueError naming the missing intersection [S, T].</li>
<li><b>F12, open.</b> <code>vlp_curve</code> and the nodal residual evaluate any rate below 1 bbl/d at 1 bbl/d. Since F10 the traverse handles zero, so the substitution can be removed; it changes values only below 1 bbl/d. The traverse also divides by the mean pressure, so a 0 psia wellhead with zero depth raises ZeroDivisionError.</li>
<li><b>F13, open.</b> The traverse constants (z 0.85, 2 cP, holdup exponent 0.85, fresh-water density for oil SG) and the ±5/15/30 % rate bands are fixed and uncited. The bands are a stated screening convention, not a statistical interval. Single-pass mean-pressure evaluation underestimates gas expansion for a long or gassy column; a segmented traverse and a published correlation are not implemented [S].</li>
<li><b>F14, fixed (revision D).</b> <code>select_vlp_correlation</code> tested the regime with <code>in</code> on a set, so a list raised "unhashable type: 'list'" (TypeError) where the docstring promises ValueError for an unknown regime, and <code>assess_vlp_selection</code> passed it through. A regime that is not text is now refused as unknown: <code>{esc(sel['vlp_refusals']['list'])}</code> [S, T].</li>
<li><b>Selection limits.</b> The selector reads declared flags; it does not test whether a multirate test is valid, whether the drive is solution gas or whether skin is significant. Fetkovich is returned for any declared multirate test, and its coefficients stay with the caller. No numerical applicability envelope, calibration or original-paper example is evaluated, so a selection is not a qualification [S].</li>
<li><b>F15, fixed (revision E).</b> <code>pre_stimulation_triage</code> did not check the test records. A NaN choke compared as equal, because <code>abs(nan - x) &gt; tol</code> is False, so step 4 passed and step 5 reported skin damage, S = 29.34, from an unrecorded choke. A water cut of 1.5 and a GOR of −100 scf/STB also passed the mobility step. A water cut outside 0 to 1, a negative GOR and a non-finite or negative choke now raise ValueError before any diagnosis [S, T].</li>
<li><b>F16, fixed (revision F).</b> <code>ProductionTestQualityScorer.score</code> divided the drawdown by the static wellhead pressure without a check, so 0 psi raised ZeroDivisionError. A static pressure at or below 0 psi is now refused with ValueError [S, T].</li>
<li><b>F17, fixed (revision F).</b> The scorer took invalid records as measurements. An infinite duration took the 25-point duration credit (80 for an otherwise valid test without a static pressure). A static pressure of −100 psi with 50 psi flowing gave a drawdown fraction of 1.5 and a score of 100 (Green). An infinite flowing pressure took the separator credit, and <code>True</code> was read as a 1 h duration. <code>validate_test_record</code> now requires durations and rates to be finite nonnegative numbers, pressures to be finite and the well type to be a <code>WellType</code> [S, T].</li>
<li><b>F18, open (revision F).</b> The minimum durations (4, 8, 6 and 12 h), the five weights and the five thresholds are fixed in the module; the docstring calls the durations "industry practice" but cites no source. The score ranks tests for screening. A pass at a given score is not established against a published criterion; a cited basis for each constant is missing [S].</li>
<li><b>F19, fixed (revision G).</b> <code>NonlinearityDetector.detect</code> did not check the record. Every rule is a comparison, and a NaN compares False, so a NaN duration and a NaN water rate gave no flag; a flowing wellhead pressure of −800 psi skipped the choke rule; an infinite gas-lift rate gave a NaN variation and no instability flag. A text well type raised KeyError. The detector now applies <code>validate_test_record</code> and refuses a flowing wellhead pressure at or below 0 psi, the divisor of the choke ratio [S, T].</li>
<li><b>F20, open (revision G).</b> The choke rule flags P<sub>sep</sub> / P<sub>wh</sub> above 0.528. For an ideal gas with k = 1.4 the isentropic critical ratio (2 / (k + 1))<sup>k / (k − 1)</sup> is {nlf['ideal_gas_critical_ratio_k1_4']:.4f} [H]; flow is critical, and the rate is set by the upstream pressure and the choke, at or below that ratio. The rule therefore flags subcritical ratios (0.875 in the gas-lift case) and not a critical one (0.250 in the flowing case), the reverse of the module docstring's "choke-controlled" description; <code>test_nonlinearity_flags.py</code> pins this behaviour under the label "subcritical". The separator pressure is also not the choke downstream pressure. Since revision I (F27) the flag adds one recommendation line in <code>reconciliation_workflow</code>, and it does not change the confidence (F28). Changing the rule changes which tests receive that line. A decision on the intended condition and a critical ratio for multiphase flow, with a cited source, are needed; the multiphase value is not established [S].</li>
<li><b>F21, open (revision G).</b> The transient multiple 2.0, the slug limits 500 scf/bbl and 0.30, the gas-lift limit 0.15 and the water-cut limit 0.80 are uncited module constants. The transient rule uses duration only; the time to pseudo-steady state depends on reservoir properties the record does not hold. The slug rule uses GOR and water cut; the record holds no pipe size or superficial velocities, which flow-pattern maps use. Each flag is a screening prompt; its physical basis is not established [S].</li>
<li><b>F22, fixed (revision H).</b> <code>GigoDetector.compare</code> did not check the record. An infinite end rate was accepted, and its stabilisation rule then compared NaN; a NaN oil rate or a negative water rate was refused only inside the traverse, as a water cut, without naming the field; a static wellhead pressure of 0 psi raised ZeroDivisionError in the drawdown rule. <code>compare</code> now applies <code>validate_test_record</code> [S, T].</li>
<li><b>F23, fixed (revision H).</b> The traverse took <code>test.gor_scf_per_bbl or 500.0</code>, so a measured GOR of 0 scf/bbl became 500 scf/bbl. The matched dead-oil test of section 5 had a model rate of {gg['f23_unfixed']['model_rate_bopd']:.3f} bopd instead of {g0['model_rate_bopd']:.3f} bopd and was flagged at {gg['f23_unfixed']['divergence']:.4f}. A GOR of 0 is now used as 0 [S, T].</li>
<li><b>F24, fixed (revision H).</b> A non-finite model rate from the IPR gave a NaN divergence, which compares False with 0.20, so the test was reported as not flagged. It is now refused with ValueError [S, T].</li>
<li><b>F25, open (revision H).</b> A test without oil has no GOR, and the traverse takes 500 scf/bbl, a placeholder without a cited source. Refusing such a test, or taking the gas-liquid ratio, changes results for callers and needs a decision [S].</li>
<li><b>F26, open (revision H).</b> The flag threshold 0.20 and the rule limits 0.60, 0.20, 0.03 and 0.25 are uncited module constants, as the module docstring states. The drawdown rule uses wellhead pressures. The model rate is the IPR rate at the traverse Pwf for the test liquid rate, not a nodal intersection, and it is compared with the oil rate whether the IPR describes oil or liquid; for a water-cut well the basis of the IPR decides the divergence. Each cause is a screening prompt; its physical basis is not established [S].</li>
<li><b>F27, fixed (revision I).</b> <code>ReconciliationWorkflow</code> gave no recommendation for the nonlinearity flags choke_near_critical and gas_lift_instability. A test flagged only for the choke ratio (Table 4k) received the closing line "Test data quality is acceptable. Model and test are consistent. Proceed with nodal analysis calibration.", which contradicts the raised flag. Each flag now has its own line, and the closing line, given only when no flag of any kind is raised, names the three checks [S, T]. In a run the gas-lift flag (variation above 0.15) comes with the scorer's gas_lift_unstable flag (above 0.10), so only the choke flag reached the closing line.</li>
<li><b>F28, open (revision I).</b> Nonlinearity flags add recommendations but do not change the confidence; the module comment said they were "handled in recommendations". A test with five nonlinearity flags and a Green score stays Green. Whether a flag, or several, should lower the confidence needs a decision with a cited basis [S].</li>
<li><b>F29, fixed (revision J).</b> <code>MarginalWellInput</code> compared numbers with limits only, and NaN compares False with every limit. A NaN oil price, price differential or discount rate gave NaN NPVs, and <code>evaluate_well</code> still returned a decision (shut in or plug now). Non-finite numbers are now refused with ValueError (Table 4m) [S, T].</li>
<li><b>F30, fixed (revision J).</b> <code>WorkoverCase</code> accepted a NaN or infinite cost and a NaN uplift. A NaN uplift compares False with 0, so the forecast dropped it without notice. Non-finite values and a negative uplift decline are now refused [S, T].</li>
<li><b>F31, fixed (revision J).</b> The horizon took <code>True</code> as one month, and 12.5 months raised TypeError instead of ValueError. It must now be an integer of at least 1 [S, T].</li>
<li><b>F32, open (revision J).</b> <code>workflow</code> fills a missing oil gravity (35 °API), gas gravity (0.65), temperature (150 °F), tubing roughness (0.0006 in) and water cut (0) without a cited source, and the summary does not record which values were filled. Refusing missing inputs or recording the defaults changes the config contract and needs a decision [S].</li>
<li><b>F33, fixed (revision J).</b> The economic limit is the first month with negative cash, but the rationale named that month as positive: well 3 (Table 4l) read "1 months of positive cash remain" with no positive month. The rationale now gives limit − 1 months, or "no month of positive cash remains" [S, T].</li>
<li><b>Economics limits.</b> Deterministic prices and costs, no taxes other than severance, no inflation or escalation, constant carry, end-of-month discounting, water rate held flat. Bond release is taken as refundable when it is given, a regulatory matter the module leaves to the caller. These are screening economics, not a reserve report [S].</li>
<li><b>PI diagnostics limits.</b> Single-phase oil above the bubble point, a vertical well in a circular drainage area, no non-Darcy skin, as the module states. The Petroleum Production Systems example reproduced in <code>test_pi_diagnostics.py</code> is steady state; the pseudo-steady-state and skin cases here are checked by hand arithmetic only. Only the Pwf error is propagated; reservoir pressure and the rock and fluid inputs are held fixed [P, S].</li>
<li>NOT_EVALUATED: skin, non-Darcy flow, gas wells, water cut effects on inflow, transient inflow, future IPR prediction and any field validation.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F5 need a decision on refusing rates above the open flow and invalid reservoir records; the nodal solver tests should move with that change. F6 should be closed by a source record checked against the cited texts. F12 is recommended as a small change with its own test. F18 should be closed by a cited basis for each scorer constant, or by moving the constants to caller inputs as <code>pi_diagnostics</code> does for its tolerances. F20 needs a decision on whether the choke flag marks critical or near-critical subcritical flow; the rule and <code>test_nonlinearity_flags.py</code> should change together, with a cited critical ratio. F21 and F26 should be closed by a cited basis for each threshold. F25 needs a decision on a test without oil. F28 needs a decision on whether nonlinearity flags lower the confidence. F32 needs a decision on refusing missing workflow inputs or recording the defaults it applies. The ESP stage curve should be checked against a published pump curve when one is available under a public licence.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[V] Vogel, J.V. (1968), Inflow performance relationships for solution-gas drive wells, JPT 20(1), 83-92, <a href="https://doi.org/10.2118/1476-PA">doi:10.2118/1476-PA</a>, Eq. (1), p. 88, checked in the <a href="https://blasingame.engr.tamu.edu/z_zCourse_Archive/P648_17A/P648_17A_Lectures/20170407_P648_17A_Lec_16_SPE_001476_%5BPDF%5D.pdf#page=6">university archive copy</a>.</li>
<li>[P] Petroleum Production Systems, second edition (2013), section 1.3.1, equations (1-6) and (1-8), and section 1.4, Example 1-1, equation (1-10), as cited in the <code>pi_diagnostics</code> module docstring; the book was not re-opened for this report.</li>
<li>[R] <a href="../../../standards/code-provision-source-check-process-thermal-corrosion-economics.yaml">Code provision source check</a>, records <code>prod.ipr.vogel_coefficients</code> (confirmed) and <code>prod.ipr.composite_join</code> (assumed).</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3><p>Compare model predictions with well tests that document the reservoir drive and the produced gas and liquid rates together.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Production engineering module report: inflow performance

The [module report](index.html) reviews the inflow performance models in
`src/digitalmodel/production_engineering/ipr_models.py`, works linear, Vogel,
Fetkovich and composite cases by hand and sweeps the IPR curve. It records two
fixed defects (non-finite rates turned into pressures; composite flow at zero
drawdown below bubble point) and five open findings. Revision B adds ESP sizing
(`esp_pump_hydraulics.py`) worked by hand and fix F8 (a rate below the pump
minimum now governs the failed screen). Revision C adds the outflow traverse
(`vlp_correlations.py`) and a numerical regression for `nodal_solver.py`,
with fixes F10 (zero rate) and F11 (no intersection). The regression pairs
a prescribed Vogel curve with assumed gas-free outflow. The crossing tests
the solver and gives no physical rate prediction.
Revision D adds the method selector (`method_selector.py`) checked against its
decision rule, with fix F14 (a non-text VLP regime is refused as unknown).
Revision E adds the PI diagnostics (`pi_diagnostics.py`) worked by hand, with
fix F15 (the triage refuses a NaN choke, a water cut outside 0 to 1 and a
negative GOR). Revision F adds the test quality scorer
(`test_quality_scorer.py`) worked by hand, with fixes F16 (a 0 psi static
pressure raised ZeroDivisionError) and F17 (invalid records are refused instead
of scored). Revision G adds the nonlinearity flags (`nonlinearity_flags.py`)
checked against their rules, with fix F19 (invalid records are refused instead
of reported clean). Revision H adds the model-to-test rate check
(`gigo_detector.py`) worked by hand, with fixes F22 (invalid records are
refused), F23 (a test GOR of 0 is no longer read as 500 scf/bbl) and F24 (a
non-finite model rate is refused instead of reported unflagged). Revision I
adds the reconciliation workflow (`reconciliation_workflow.py`) checked against
its stage rules, with fix F27 (the choke and gas-lift nonlinearity flags get a
recommendation instead of the closing "proceed" line). Revision J adds the
marginal well economics (`marginal_well_economics.py`) worked by hand and the
engine route (`workflow.py`) against the revision C regression, with fixes F29
(non-finite prices and discount rates are refused instead of giving NaN NPVs and
a decision), F30 (invalid workover inputs are refused), F31 (the horizon must be
an integer) and F33 (the rationale counts the positive months correctly).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_production_engineering_module_report.py --output-dir docs/reports/modules/production_engineering
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_production_engineering_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare the models with well tests that document reservoir drive and fluid rates.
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
