# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the well_access module report (#7860) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/well_access"
CORE = ("__init__", "models", "intervention_rates", "resource_queue", "uptime_rollup", "lifecycle_summary")
SPEC = kit.ReportSpec(
    slug="well_access",
    title="Well access module analysis",
    subtitle="Age-banded intervention demand, resource-pool loading and lifecycle uptime, dry tree against subsea",
    package=PACKAGE,
    reviewed_revision="e0161057e85cc044c559e530e0b22702a069544b",
    builder="scripts/reports/build_well_access_module_report.py",
    report_test="tests/reporting/test_well_access_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in CORE] + ["tests/well_access/test_well_access.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7860: API inventory of the lifecycle core (models, "
              "intervention_rates, resource_queue, uptime_rollup, lifecycle_summary), a synthetic "
              "10-well field worked by hand for dry tree and subsea access, open findings F1 to F5."},
             {"revision": "B", "date": "2026-12-26", "change":
              "F1 fixed: expected_events refuses a non-finite, boolean, non-numeric or out-of-range "
              "access multiplier and a type key that names no intervention type, with tests that fail "
              "on revision A. Section 8 records the three refusals; valid-input values are unchanged. "
              "The reviewed source revision stays at revision A's commit until this fix is on main."}],
    readme_intro=("inventories the lifecycle core of\n"
                  "`src/digitalmodel/well_access` (age-banded intervention demand, resource-pool\n"
                  "loading and lifecycle uptime), works a synthetic 10-well field for dry-tree and\n"
                  "subsea access against hand calculations and records findings F1 to F5 (F1\n"
                  "fixed in revision B, F2 to F5 open). The\n"
                  "demand projection, calibration, recovery comparison and router modules are\n"
                  "outside this revision. Calibration against field history is `NOT_EVALUATED`."),
)
CALIBRATION = {"base_rates": {
    "light_well_intervention": {"duration_days": 8.0, "resource_class": "lwi_vessel", "age_curve": [
        {"age_min_yr": 0, "age_max_yr": 10, "rate_per_well_year": 0.15},
        {"age_min_yr": 10, "age_max_yr": 30, "rate_per_well_year": 0.25}]},
    "workover": {"duration_days": 45.0, "resource_class": "modu", "age_curve": [
        {"age_min_yr": 0, "age_max_yr": 30, "rate_per_well_year": 0.03}]},
}}
MULTIPLIERS = {"dry_tree_tlp": {"light_well_intervention": 1.0, "workover": 1.0},
               "subsea_hub_spoke": {"light_well_intervention": 0.6, "workover": 0.5}}
POOLS_DRY = [{"resource_class": "lwi_vessel", "available_days_per_year": 60.0},
             {"resource_class": "modu", "available_days_per_year": 30.0}]
POOLS_SUBSEA = [{"resource_class": "lwi_vessel", "available_days_per_year": 60.0,
                 "mobilisation_lead_days": 20.0, "batch_campaign": True},
                {"resource_class": "modu", "available_days_per_year": 30.0, "mobilisation_lead_days": 30.0}]
PROGRAM = {"n_wells": 10, "field_life_years": 20, "facility_availability": 0.95}
DEFERRED_LOSS_DAYS = 90.0
INPUTS = {"program": PROGRAM, "calibration": CALIBRATION, "multipliers": MULTIPLIERS,
          "pools_dry_tree": POOLS_DRY, "pools_subsea": POOLS_SUBSEA,
          "deferred_loss_per_event_days": DEFERRED_LOSS_DAYS}


def _summary(summary):
    return {
        "events": {e.intervention_type: [e.demand, e.realized, e.deferred] for e in summary.events},
        "pools": {r.resource_class: {"demand_days": r.demand_days, "available_days": r.available_days,
                                     "rho": r.rho, "wait_days": r.wait_days,
                                     "mobilisation_days": r.mobilisation_days} for r in summary.resources},
        "uptime": {"f_intervention": summary.uptime.f_intervention,
                   "f_deferred": summary.uptime.f_deferred,
                   "field_uptime": summary.uptime.field_uptime},
    }


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.well_access import (
        AccessClass, InterventionType, ResourcePool, WellProgram, build_intervention_types,
        compare_architectures, compute_resource_demand, expected_demand_per_well, expected_events,
        run_lifecycle,
    )

    types = {t.name: t for t in build_intervention_types(CALIBRATION)}
    life = PROGRAM["field_life_years"]

    def program(access):
        return WellProgram(PROGRAM["n_wells"], life, access,
                           facility_availability=PROGRAM["facility_availability"])

    dry = run_lifecycle(program(AccessClass.DRY_TREE_TLP), CALIBRATION, MULTIPLIERS, POOLS_DRY,
                        DEFERRED_LOSS_DAYS)
    sub = run_lifecycle(program(AccessClass.SUBSEA_HUB_SPOKE), CALIBRATION, MULTIPLIERS,
                        POOLS_SUBSEA, DEFERRED_LOSS_DAYS)
    lwi = [types["light_well_intervention"]]

    def refusal(multiplier):
        try:
            expected_events(program(AccessClass.SUBSEA_HUB_SPOKE), lwi, multiplier)
        except ValueError as error:
            return str(error)
        return "accepted"

    negative = [InterventionType("light_well_intervention", lwi[0].age_curve, -8.0, "lwi_vessel")]
    shared = compare_architectures(program(AccessClass.DRY_TREE_TLP), AccessClass.DRY_TREE_TLP,
                                   AccessClass.SUBSEA_HUB_SPOKE, CALIBRATION, MULTIPLIERS,
                                   POOLS_SUBSEA, DEFERRED_LOSS_DAYS)
    return kit.canonical({
        "inputs": INPUTS,
        "lwi_demand_per_well": expected_demand_per_well(types["light_well_intervention"], life),
        "workover_demand_per_well": expected_demand_per_well(types["workover"], life),
        "dry_tree": _summary(dry),
        "subsea": _summary(sub),
        "uptime_delta": dry.uptime.field_uptime - sub.uptime.field_uptime,
        "f1_refusal_nan_multiplier": refusal({"light_well_intervention": float("nan")}),
        "f1_refusal_multiplier_1p5": refusal({"light_well_intervention": 1.5}),
        "f1_refusal_misspelt_key": refusal({"light_well_interventions": 0.6}),
        "f2_negative_duration_demand_days": compute_resource_demand(
            expected_events(program(AccessClass.SUBSEA_HUB_SPOKE), lwi,
                            {"light_well_intervention": MULTIPLIERS["subsea_hub_spoke"]["light_well_intervention"]}),
            negative, [ResourcePool("lwi_vessel", 60.0)], life)[0].demand_days,
        "f3_dry_tree_mob_days_shared_pools": sum(
            r.mobilisation_days for r in shared["dry_tree"]["summary"].resources),
    })


def sections(data):
    """The ten section bodies."""
    dry, sub = data["dry_tree"], data["subsea"]
    sl, sm = sub["pools"]["lwi_vessel"], sub["pools"]["modu"]
    f_int = (24 * 8 + 3 * 45) / 73000.0
    f_def = (16 + 3) * 90 / 73000.0
    numbers = kit.number_rows([
        ("LWI demand per well, 20 years", data["lwi_demand_per_well"], "events", "[R, H1]"),
        ("Workover demand per well, 20 years", data["workover_demand_per_well"], "events", "[R, H1]"),
        ("Subsea LWI realized / deferred", f"{sub['events']['light_well_intervention'][1]:.1f} / {sub['events']['light_well_intervention'][2]:.1f}", "events", "[R, H1]"),
        ("Subsea workover realized / deferred", f"{sub['events']['workover'][1]:.1f} / {sub['events']['workover'][2]:.1f}", "events", "[R, H1]"),
        ("Subsea LWI vessel demand", sl["demand_days"], "days", "[Q, H2]"),
        ("Subsea LWI vessel utilisation ρ", sl["rho"], "dimensionless", "[Q, H2]"),
        ("Subsea MODU demand", sm["demand_days"], "days", "[Q, H2]"),
        ("Subsea MODU utilisation ρ", sm["rho"], "dimensionless", "[Q, H2]"),
        ("Dry-tree LWI vessel / MODU utilisation ρ", f"{dry['pools']['lwi_vessel']['rho']:.4f} / {dry['pools']['modu']['rho']:.4f}", "dimensionless", "[Q, H2]"),
        ("Subsea f_intervention", sub["uptime"]["f_intervention"], "fraction", "[U, H3]"),
        ("Subsea f_deferred", sub["uptime"]["f_deferred"], "fraction", "[U, H3]"),
        ("Subsea field uptime U", sub["uptime"]["field_uptime"], "fraction", "[U, H3]"),
        ("Dry-tree field uptime U", dry["uptime"]["field_uptime"], "fraction", "[U, H3]"),
        ("Uptime delta, dry tree minus subsea", data["uptime_delta"], "fraction", "[L, H3]"),
    ], digits=4)
    inventory = kit.inventory(PACKAGE, [
        ("models", "Dataclasses: rates in events per well-year, durations and leads in days, availability as a fraction"),
        ("intervention_rates", "age bands, life (years), n_wells, m_access → demand, realized and deferred events"),
        ("resource_queue", "realized events, durations (days), pools (days per year) → demand days, ρ, wait days"),
        ("uptime_rollup", "events, durations, deferred loss (days per event) → f_intervention, f_deferred, U"),
        ("lifecycle_summary", "well program, calibration dict, multiplier table, pools → summary and dry-tree/subsea deltas"),
    ])
    return [
        f"<p>The lifecycle core of <code>well_access</code> reproduces independent hand values for a synthetic 10-well field over 20 years: {data['lwi_demand_per_well']:.3f} light-well interventions (LWI) and {data['workover_demand_per_well']:.3f} workovers demanded per well [H1]; subsea access with m = 0.6 and 0.5 defers 16 and 3 of them; the subsea LWI vessel runs at ρ = {sl['rho']:.4f} with 400 mobilisation days [H2]; field uptime is {sub['uptime']['field_uptime']:.4f} subsea against {dry['uptime']['field_uptime']:.4f} dry tree, a delta of {data['uptime_delta']:.4f} [H3]. No defect changes a reported value for valid inputs. F1 is fixed in revision B: a NaN or out-of-range access multiplier, or a misspelt type key, is now refused instead of being taken as full access. Open findings: F2, the resource pool accepts negative and non-finite inputs; F3, <code>compare_architectures</code> charges one set of pools, mobilisation leads included, to both architectures; F4, booleans pass as counts; F5, four modules are not covered. Calibration against field history is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package is a statistical screening engine for well access: intervention demand from age-banded rates (a non-homogeneous Poisson process integrated by band), realized events through an access multiplier, rig and vessel loading, and a lifecycle uptime fraction. It is not a reservoir or flow model, and its rates are inputs. This revision covers the lifecycle core below. <code>demand_projection</code>, <code>wed_calibration</code>, <code>recovery_comparison</code> and <code>router</code> are follow-ups (F5).</p>{inventory}",
        "<p>All inputs are synthetic and chosen for hand checking. They are not calibrated rates, durations or access multipliers of any field or fleet.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Well program", "10 wells, 20-year life, A_facility 0.95", "Synthetic"),
            ("LWI demand rate", "0.15 per well-year for ages 0–10 years, 0.25 for 10–30; 8 days per event; LWI vessel", "Synthetic"),
            ("Workover demand rate", "0.03 per well-year for ages 0–30 years; 45 days per event; MODU", "Synthetic"),
            ("Access multiplier m", "Dry tree (TLP) 1.0 and 1.0; subsea 0.6 (LWI) and 0.5 (workover)", "Synthetic"),
            ("Dry-tree pools", "LWI vessel 60 days per year, MODU 30 days per year, no lead", "Synthetic"),
            ("Subsea pools", "LWI vessel 60 days per year, 20-day lead, batched; MODU 30 days per year, 30-day lead per event", "Synthetic"),
            ("Deferred loss", "90 production days per deferred event", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[R] Demand per well is the integral of the age-banded rate over the field life, Σ rate × (years of the band inside [0, L]); demand = N × that; realized = demand × m with m clipped to [0, 1]; deferred = demand − realized. Demand is taken as access-neutral (calibrated on dry-tree analogs) and subsea enters only through m. [Q] Each pool sums realized events × duration; mobilisation adds the lead per campaign, one campaign per event, or with batching min(events, life in years); ρ = demand days/(days per year × life) and the screening wait is the excess over capacity. [U] U = A_facility × (1 − f_intervention − f_deferred), with f_intervention = Σ realized × duration/(N × L × 365) and f_deferred = Σ deferred × deferred loss/(N × L × 365), the bracket clipped at 0. [L] <code>run_lifecycle</code> chains the three; <code>compare_architectures</code> runs it twice. The pool model is deterministic and comparative, not a queue simulation.</p>",
        "<p>[H1] LWI per well: 0.15 × 10 + 0.25 × 10 = 4.000 events; workover: 0.03 × 20 = 0.600. Ten wells: 40 and 6. Subsea: 40 × 0.6 = 24 realized, 16 deferred; 6 × 0.5 = 3 realized, 3 deferred. Dry tree realizes all 46.</p>"
        "<p>[H2] Subsea LWI vessel: 24 × 8 + 20 × 20 = 592 days (batched, so min(24, 20) = 20 campaigns of a 20-day lead); capacity 60 × 20 = 1200 days; ρ = 592/1200 = 0.4933. MODU: 3 × 45 + 3 × 30 = 225 days; 225/600 = 0.375. Dry tree: 320/1200 = 0.2667 and 270/600 = 0.45. No pool exceeds capacity, so every wait is 0.</p>"
        f"<p>[H3] Well-days 10 × 20 × 365 = 73 000. Subsea f_intervention = (24 × 8 + 3 × 45)/73 000 = {f_int:.6f}; f_deferred = (16 + 3) × 90/73 000 = {f_def:.6f}; U = 0.95 × (1 − {f_int:.6f} − {f_def:.6f}) = {0.95 * (1 - f_int - f_def):.4f}. Dry tree: f_intervention = 590/73 000 = {590 / 73000:.6f}, f_deferred = 0, U = {0.95 * (1 - 590 / 73000):.4f}. Delta 0.9423 − 0.9235 = 0.0188.</p>",
        "<p>The report test [K] compares the delivered results and a fresh run with H1 to H3 at relative tolerance 1e-12 on the module's rounded outputs, and pins the finding probes of section 8. A negative control regenerates a consistent report with a wrong subsea uptime and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover the circularity guard, the FrPS assumption flag and determinism.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>. Outputs are rounded inside the module (events to 4 decimals, days to 2, ρ to 4, f to 6, U to 4).</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed in revision B). Revision A clipped m with <code>max(0, min(1, m))</code>. A NaN multiplier passed through <code>min</code> as 1.0, so the subsea LWI case deferred 0.0 events instead of 16; m = 1.5 was clipped to 1.0 without a message, and a misspelt type key fell back to the default 1.0, each deferring 0.0. Each hid the deferred backlog, the signal the package exists to show. <code>expected_events</code> now raises <code>ValueError</code> for all three:</p>"
        + kit.table(["Probe", "Result"], [
            ("m = NaN", data["f1_refusal_nan_multiplier"]),
            ("m = 1.5", data["f1_refusal_multiplier_1p5"]),
            ("Key light_well_interventions", data["f1_refusal_misspelt_key"]),
        ], "Table 8.1. F1 probes on the subsea LWI case.") +
        f"<p>F2 (open). <code>compute_resource_demand</code> validates nothing: a duration of −8 days gives {data['f2_negative_duration_demand_days']:.1f} demand days and ρ below 0, negative availability gives ρ = inf, and a NaN lead gives NaN demand with a wait of 0. <code>rollup_uptime</code> already refuses negative durations and events.</p>"
        f"<p>F3 (open). <code>compare_architectures</code> passes one <code>resources_cfg</code> to both runs. With the subsea pools the dry-tree case is charged {data['f3_dry_tree_mob_days_shared_pools']:.1f} mobilisation days, and the mobilisation delta compares two runs that carry the same leads. Separate pool sets per architecture, or a warning, are needed before the delta is used.</p>"
        "<p>F4 (open). <code>WellProgram</code> accepts <code>n_wells=True</code> and fractional well counts. F5 (open). <code>demand_projection</code>, <code>wed_calibration</code>, <code>recovery_comparison</code> and <code>router</code> are not reviewed; their results are not established by this report.</p>"
        "<p>NOT_EVALUATED: the demand rates, durations, multipliers and deferred loss of any real field (calibration is a worldenergydata input); queue dynamics beyond the deterministic excess; production or recovery effects of uptime; economics.</p>",
        "<p>The next revision should fix F2 with a test that fails on this revision, give <code>compare_architectures</code> a pool set per architecture (F3), refuse booleans (F4), and then extend the report to the four uncovered modules one at a time (F5).</p>",
        f"<ul><li>[R] {kit.source_link(PACKAGE + '/intervention_rates.py')}: age-banded demand, realized and deferred events.</li>"
        f"<li>[Q] {kit.source_link(PACKAGE + '/resource_queue.py')}: pool demand days, mobilisation and utilisation.</li>"
        f"<li>[U] {kit.source_link(PACKAGE + '/uptime_rollup.py')}: lifecycle uptime fraction.</li>"
        f"<li>[L] {kit.source_link(PACKAGE + '/lifecycle_summary.py')} and {kit.source_link(PACKAGE + '/models.py')}: orchestration and data models.</li>"
        f"<li>[T] {kit.source_link('tests/well_access/test_well_access.py')}: module tests.</li>"
        f"<li>[K] {kit.source_link(SPEC.report_test)}: hand checks, finding probes, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H3]: hand calculations in section 5. No published worked example of this screening method is cited; the method is the package's own.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
