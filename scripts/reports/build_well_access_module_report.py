# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the well_access module report (#7860) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from dataclasses import asdict, replace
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
    reviewed_revision="e4c792a66aefcbe50c9212c267841ba380d9065d",
    builder="scripts/reports/build_well_access_module_report.py",
    report_test="tests/reporting/test_well_access_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in CORE] + [
        f"{PACKAGE}/router.py", f"{PACKAGE}/demand_projection.py",
        f"{PACKAGE}/recovery_comparison.py", "examples/workflows/well-access/input.yml",
        "tests/well_access/test_well_access.py",
        "src/digitalmodel/base_configs/modules/well_access/intervention_demand_scenario.yml",
        f"{PACKAGE}/wed_calibration.py",
        "src/digitalmodel/base_configs/modules/well_access/wed_intervention_snapshot.yml",
        "examples/workflows/well-access/calibration.yml",
    ],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7860: API inventory of the lifecycle core (models, "
              "intervention_rates, resource_queue, uptime_rollup, lifecycle_summary), a synthetic "
              "10-well field worked by hand for dry tree and subsea access, open findings F1 to F5."},
             {"revision": "B", "date": "2026-12-26", "change":
              "F1 fixed: expected_events refuses a non-finite, boolean, non-numeric or out-of-range "
              "access multiplier and a type key that names no intervention type, with tests that fail "
              "on revision A. Section 8 records the three refusals; valid-input values are unchanged. "
              "The reviewed source revision stays at revision A's commit until this fix is on main."},
             {"revision": "C", "date": "2026-12-26", "change":
              "F2 and F3 fixed. The queue rejects invalid inputs and preserves small overloads. "
              "Separate dry-tree and subsea pools give the mobilisation difference in H4. "
              "The reviewed baseline is the revision B merge (#8524). The manifest hashes "
              "identify the updated sources pending a new main revision."},
             {"revision": "D", "date": "2026-12-26", "change":
              "F4 fixed. WellProgram refuses a boolean, fractional or non-numeric well count, "
              "and the router refuses a fractional configured count instead of truncating it. "
              "Section 8 records the three refusals; valid-input values are unchanged. "
              "The reviewed baseline stays at revision C; the manifest hashes identify the "
              "updated sources pending a new main revision."},
             {"revision": "E", "date": "2026-12-27", "change":
              "The reviewed source revision moves from revision A's commit to the revision D merge "
              "on main (#8792, dd571f0c), which holds every bound source byte for byte. A test "
              "checks this against main. Values are unchanged."},
             {"revision": "F", "date": "2026-12-27", "change":
              "Part of F5: binds demand_projection.py and checks project_rig_days on a synthetic "
              "10-well 2020 cohort plus 2 new wells a year, 2023 to 2026, against hand calculation "
              "H5. No defect found; scenario_rig_days and the shipped scenario YAML stay outside "
              "the report, with wed_calibration, recovery_comparison and router. Earlier values "
              "are unchanged."},
             {"revision": "G", "date": "2026-12-27", "change":
              "Part of F5: binds recovery_comparison.py and checks compare_recovery on four "
              "synthetic fields in two plays against hand calculation H6: oil per well, per "
              "well-year and recovery factor of each field, the pooled within-play dry/subsea "
              "ratio 9/7 and the single confounding caveat. No defect found. Earlier values are "
              "unchanged."},
             {"revision": "H", "date": "2026-12-27", "change":
              "Part of F5: checks field_ooip on three synthetic sands with two blank sands "
              "(100 MMbbl, a lower bound) and recovery_table on the revision G comparison "
              "against hand calculation H7: rows, units, caption below the table, ratio line "
              "and caveat. No defect found. Earlier values are unchanged."},
             {"revision": "I", "date": "2026-12-27", "change":
              "Part of F5: binds the shipped intervention_demand_scenario.yml and checks "
              "scenario_rig_days on its three cases against hand calculation H8: low 3178.3 "
              "rig-days every year (859 wells x 0.10 x 37), central 6622.55 in 2026 and "
              "6942.65 in 2027, high 13468.0 in 2026 and 20261.2 in 2035. The YAML's committed "
              "one-decimal curve agrees. No defect found. Earlier values are unchanged."},
             {"revision": "J", "date": "2026-12-27", "change":
              "Part of F5: binds wed_calibration.py and the shipped worldenergydata snapshot "
              "and checks the 500-3,000 ft band against hand calculation H9: 114 wells x 0.15 "
              "per year x 48 days = 820.8 rig-days against the GoM-resident supply 2 x 365 x "
              "0.7 = 511.0, gap 309.8, ratio 1.606 and m_access 0.6227. Two defects fixed: a "
              "misspelt supply_scope took the global ratio and returned m_access 1.0 (F6); a "
              "NaN utilisation ratio returned m_access 1.0, full access (F7). Both are now "
              "refused with ValueError. Earlier values are unchanged."},
             {"revision": "K", "date": "2026-12-27", "change":
              "Closes F5: checks router on the shipped example input.yml and calibration.yml "
              "against hand calculation H10: 8 wells over 25 years give 44.16 LWI, 7.8 workover "
              "and 3.04 recompletion events, 886.68 downtime days over 73,000 well-days and "
              "dry-tree uptime 0.95 x (1 - 0.012146) = 0.9385; the subsea multipliers defer "
              "13.624 events. Two defects fixed: float() read a boolean or text deferred loss "
              "and facility availability as numbers (F8); int() truncated a fractional "
              "first_production_year and read True as year 1 (F9). All are now refused. "
              "Earlier values are unchanged."},
             {"revision": "L", "date": "2026-12-27", "change":
              "After-merge read of #8669. A calibration without base rates or age bands is "
              "refused, so a missing calibration can no longer give a zero-demand capacity "
              "verdict. Ages and intervention types that the calibration does not cover still "
              "count as zero demand. The queue "
              "assesses unrounded realized counts, so display rounding cannot hide an overload, "
              "and reads demand within 1e-9 of capacity, relative, as equal to it. Values in "
              "this report are unchanged. The manifest hashes identify the updated sources "
              "pending a new main revision."},
             {"revision": "M", "date": "2026-12-30", "change":
              "H8 checks the scenario YAML rebuilt from BSEE OGOR-A 2025 in #7331. "
              "The 36 yearly rows total 870 wells. Annual additions are 34.7 wells in the "
              "central case and 55 in the high case. Low demand is 3219.0 rig-days every "
              "year, central demand is 6400.35 in 2026 and 6747.95 in 2027, and high demand "
              "is 13690.0 in 2026 and 21016.0 in 2035. These results supersede the four "
              "decade rows and 859 wells in revision I."},
             {"revision": "N", "date": "2027-01-02", "change":
              "The reviewed source revision moves from the revision D merge (dd571f0c) to "
              "the #7331 merge on main (e4c792a6), which holds every bound source byte for "
              "byte. Between the two, intervention_rates, lifecycle_summary, resource_queue, "
              "router, wed_calibration, test_well_access.py and the scenario YAML changed in "
              "four merges: #9092 (revision J), #9101 (revision K), #8898 (revision L) and "
              "#7331 (revision M). Each change is recorded in its revision. Values are "
              "unchanged."}],
    readme_intro=("inventories the lifecycle core of\n"
                  "`src/digitalmodel/well_access` (age-banded intervention demand, resource-pool\n"
                  "loading and lifecycle uptime). The report compares a synthetic 10-well field\n"
                  "with hand calculations for dry-tree and subsea access. Revisions B to D fix\n"
                  "F1 to F4. Revision E names the revision D merge as the reviewed source.\n"
                  "Revisions F to H check `project_rig_days`, `compare_recovery`, `field_ooip` and\n"
                  "`recovery_table` (H5 to H7). The ninth revision checks `scenario_rig_days` (H8).\n"
                  "Revision J checks `wed_calibration` (H9) and fixes F6 and F7. Revision K checks\n"
                  "`router` on the shipped example (H10), fixes F8 and F9 and closes F5.\n"
                  "Revision L applies the after-merge review of #8669. Revision M updates H8\n"
                  "for the 870-well yearly inventory. Revision N names the #7331 merge as the\n"
                  "reviewed source. Calibration against field history is\n"
                  "`NOT_EVALUATED`."),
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
TIGHT_CAPACITY = 25.0
# Revision F, demand_projection.project_rig_days: synthetic cohort, curve and pipeline.
DEMAND_PROJECTION = {"cohorts": {"2020": 10.0}, "duration_days": 20.0, "start_year": 2023,
                     "end_year": 2026, "new_wells_per_year": 2.0, "age_curve": [
                         {"age_min_yr": 0, "age_max_yr": 5, "rate_per_well_year": 0.1},
                         {"age_min_yr": 5, "age_max_yr": 30, "rate_per_well_year": 0.2}]}
# Revision G, recovery_comparison.compare_recovery: synthetic fields in two plays.
RECOVERY_COMPARISON = [
    {"name": name, "access_class": access, "play": play, "cumulative_oil_bbl": cum,
     "well_count": wells, "well_count_unit": "wells", "producing_years": 10.0,
     "ooip_bbl": ooip, "production_scope": "field"}
    for name, access, play, cum, wells, ooip in (
        ("A", "dry_tree_tlp", "Play P", 30e6, 10, 100e6),
        ("B", "subsea_hub_spoke", "Play P", 8e6, 4, 40e6),
        ("C", "subsea_hub_spoke", "Play Q", 5e6, 5, 50e6),
        ("D", "dry_tree_spar", "Play P", 6e6, 4, 30e6))]
# Revision H, recovery_comparison.field_ooip: three synthetic sands, two blank.
FIELD_OOIP = {"field_code": "SYN001", "sand_oip_bbl": [60e6, 25e6, 15e6], "unreported_sands": 2}
INPUTS = {"field_ooip": FIELD_OOIP, "recovery_comparison": RECOVERY_COMPARISON, "demand_projection": DEMAND_PROJECTION, "tight_lwi_days_per_year": TIGHT_CAPACITY, "program": PROGRAM,
          "calibration": CALIBRATION, "multipliers": MULTIPLIERS,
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
        AccessClass, ResourcePool, WellProgram, build_intervention_types,
        compare_architectures, compute_resource_demand, expected_demand_per_well, expected_events,
    )

    types = {t.name: t for t in build_intervention_types(CALIBRATION)}
    life = PROGRAM["field_life_years"]

    program = WellProgram(**PROGRAM, access_class=AccessClass.DRY_TREE_TLP)

    comparison = compare_architectures(
        program, AccessClass.DRY_TREE_TLP, AccessClass.SUBSEA_HUB_SPOKE,
        CALIBRATION, MULTIPLIERS, {"dry_tree": POOLS_DRY, "subsea": POOLS_SUBSEA}, DEFERRED_LOSS_DAYS,
    )
    dry = comparison["dry_tree"]["summary"]
    sub = comparison["subsea"]["summary"]
    lwi = types["light_well_intervention"]
    events = [e for e in sub.events if e.intervention_type == lwi.name]
    pool = ResourcePool(**POOLS_SUBSEA[0])

    def refusal(function, *args):
        try:
            function(*args)
        except ValueError as error:
            return str(error)
        raise AssertionError(f"{function.__name__} accepted an invalid input")

    def multiplier_refusal(multiplier):
        return refusal(expected_events, replace(program, access_class=AccessClass.SUBSEA_HUB_SPOKE), [lwi], multiplier)

    from digitalmodel.well_access.demand_projection import project_rig_days
    from digitalmodel.well_access.models import AgeBandRate

    dp = DEMAND_PROJECTION
    projection = [asdict(r) for r in project_rig_days(
        {int(k): v for k, v in dp["cohorts"].items()}, [AgeBandRate(**b) for b in dp["age_curve"]],
        dp["duration_days"], dp["start_year"], dp["end_year"], dp["new_wells_per_year"])]

    from digitalmodel.well_access.recovery_comparison import (
        FieldRecord, compare_recovery, field_ooip, recovery_table,
    )

    compared = compare_recovery([FieldRecord(**{**f, "access_class": AccessClass(f["access_class"])})
                                 for f in RECOVERY_COMPARISON])
    table = recovery_table(compared)
    recovery = asdict(compared)
    recovery["rows"] = [{**r, "access_class": r["access_class"].value} for r in recovery["rows"]]
    recovery["caveats"] = list(recovery["caveats"])
    recovery["undefined_ratio_plays"] = list(recovery["undefined_ratio_plays"])

    from digitalmodel.well_access import load_demand_scenario, scenario_rig_days

    shipped = load_demand_scenario()
    scenario = {case: [asdict(r) for r in scenario_rig_days(shipped, case)] for case in ("low", "central", "high")}

    from digitalmodel.well_access import WedCalibration, load_wed_calibration

    wed = load_wed_calibration()
    wed_bands = {name: wed.access_multiplier_from_supply_ratio(name)
                 for name in ("band_500_3000", "band_5000_10000", "band_gt_10000")}
    shallow = wed.band("band_500_3000")
    nan_raw = {"bands": {"band_500_3000": {"utilization_ratio_gom_resident": {"central": float("nan")}}}}
    wed_data = {
        "gom_resident_days_per_year": wed.heavy_pool_available_days_per_year(),
        "global_days_per_year": wed.heavy_pool_available_days_per_year("global"),
        "band_500_3000": {"subsea_wells": shallow.subsea_wells,
                          "interventions_per_yr": shallow.interventions_per_yr_central,
                          "heavy_duration_days_median": shallow.heavy_duration_days_median,
                          "demand_rig_days_per_yr": shallow.demand_rig_days_per_yr_central,
                          "gap_vs_gom_resident": shallow.gap_vs_gom_resident_rig_days_per_yr_central},
        "m_access": {name: {"utilization_ratio": r["utilization_ratio"], "m_access": r["m_access"]}
                     for name, r in wed_bands.items()},
        "pool_days_per_year": wed.calibrated_resource_pools()[0]["available_days_per_year"],
        "f6_refusal_misspelt_scope": refusal(wed.access_multiplier_from_supply_ratio,
                                             "band_500_3000", "gom-resident"),
        "f7_refusal_nan_ratio": refusal(WedCalibration.from_dict(nan_raw).access_multiplier_from_supply_ratio,
                                        "band_500_3000"),
    }

    import copy
    import tempfile

    import yaml

    from digitalmodel.well_access.router import router

    example = Path(__file__).resolve().parents[2] / "examples/workflows/well-access"
    shipped_cfg = yaml.safe_load((example / "input.yml").read_text(encoding="utf-8"))

    def route(**well_program):
        cfg = copy.deepcopy(shipped_cfg)
        cfg["_config_dir_path"] = str(example)
        cfg["well_access"]["well_program"].update(well_program)
        with tempfile.TemporaryDirectory(dir=scratch) as out:
            cfg["well_access"]["outputs"] = {"directory": out}
            return router(cfg)["well_access"]

    def route_refusal(**kwargs):
        try:
            route(**kwargs)
        except (TypeError, ValueError) as error:
            return str(error)
        raise AssertionError(f"router accepted {kwargs}")

    routed = route()
    routed_events = {e["intervention_type"]: e for e in routed["primary"]["events"]}
    router_data = {
        "events": {name: {"demand": e["demand"], "realized": e["realized"], "deferred": e["deferred"]}
                   for name, e in sorted(routed_events.items())},
        "uptime": routed["primary"]["uptime"],
        "deltas": routed["comparison"]["deltas"],
        "f8_refusal_deferred_loss_true": None,
        "f8_refusal_facility_availability_true": route_refusal(facility_availability=True),
        "f9_refusal_fractional_year": route_refusal(first_production_year=2020.7),
        "f9_refusal_year_true": route_refusal(first_production_year=True),
    }
    bad = copy.deepcopy(shipped_cfg)
    bad["_config_dir_path"] = str(example)
    bad["well_access"]["deferred_loss_per_event_days"] = True
    try:
        router(bad)
    except (TypeError, ValueError) as error:
        router_data["f8_refusal_deferred_loss_true"] = str(error)
    else:
        raise AssertionError("router accepted deferred_loss_per_event_days = True")

    tight, = compute_resource_demand(
        events, [lwi], [replace(pool, available_days_per_year=TIGHT_CAPACITY)], life,
    )
    return kit.canonical({
        "inputs": INPUTS,
        "lwi_demand_per_well": expected_demand_per_well(types["light_well_intervention"], life),
        "workover_demand_per_well": expected_demand_per_well(types["workover"], life),
        "dry_tree": _summary(dry),
        "subsea": _summary(sub),
        "uptime_delta": comparison["deltas"]["uptime_delta"],
        "f1_refusal_nan_multiplier": multiplier_refusal({"light_well_intervention": float("nan")}),
        "f1_refusal_multiplier_1p5": multiplier_refusal({"light_well_intervention": 1.5}),
        "f1_refusal_misspelt_key": multiplier_refusal({"light_well_interventions": 0.6}),
        "f2_refusals": {
            "duration_days": refusal(compute_resource_demand, events,
                                     [replace(lwi, duration_days=-8)], [pool], life),
            "available_days_per_year": refusal(compute_resource_demand, events, [lwi],
                                                [replace(pool, available_days_per_year=-1)], life),
            "mobilisation_lead_days": refusal(compute_resource_demand, events, [lwi],
                                               [replace(pool, mobilisation_lead_days=float("nan"))], life),
        },
        "f4_refusals": {
            "n_wells_true": refusal(WellProgram, True, life, AccessClass.DRY_TREE_TLP),
            "n_wells_2p5": refusal(WellProgram, 2.5, life, AccessClass.DRY_TREE_TLP),
            "n_wells_string": refusal(WellProgram, "4", life, AccessClass.DRY_TREE_TLP),
        },
        "mobilisation_delta_days": comparison["deltas"]["mobilisation_delta_days"],
        "tight_lwi": asdict(tight),
        "demand_projection": projection,
        "recovery_comparison": recovery,
        "field_ooip": asdict(field_ooip(**FIELD_OOIP)),
        "recovery_table": table,
        "scenario_rig_days": scenario,
        "scenario_committed_rig_days": shipped["outputs"]["rig_days_per_yr"],
        "wed_calibration": wed_data,
        "router": router_data,
    })


def sections(data):
    """Render the ten sections from the complete result mapping returned by calculate."""
    dry, sub = data["dry_tree"], data["subsea"]
    sl, sm = sub["pools"]["lwi_vessel"], sub["pools"]["modu"]
    f_int = (24 * 8 + 3 * 45) / 73000.0
    f_def = (16 + 3) * 90 / 73000.0
    tight = data["tight_lwi"]
    numbers = kit.number_rows([
        ("Mobilisation delta, subsea minus dry tree", data["mobilisation_delta_days"], "days", "[L, H4]"),
        ("Reduced LWI capacity", tight["available_days"], "days", "[Q, H4]"),
        ("Reduced capacity utilisation ρ", tight["rho"], "dimensionless", "[Q, H4]"),
        ("Excess demand at reduced capacity", tight["wait_days"], "days", "[Q, H4]"),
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
    ] + [(f"Projected rig-days {r['year']}", r["rig_days"], "days", "[P, H5]")
         for r in data["demand_projection"]]
      + [(f"Scenario rig-days, {case} {rows[i]['year']}", rows[i]["rig_days"], "days", "[P, Y, H8]")
         for case, rows in data["scenario_rig_days"].items() for i in (0, -1)]
      + [("GoM-resident heavy supply", data["wed_calibration"]["gom_resident_days_per_year"], "rig-days per year", "[W, H9]"),
         ("Band 500-3,000 ft demand", data["wed_calibration"]["band_500_3000"]["demand_rig_days_per_yr"], "rig-days per year", "[W, H9]")]
      + [(f"m_access, {name}", r["m_access"], "dimensionless", "[W, H9]")
         for name, r in data["wed_calibration"]["m_access"].items()]
      + [("Shipped example dry-tree uptime", data["router"]["uptime"]["field_uptime"], "fraction", "[O, H10]"),
         ("Shipped example deferred backlog, subsea minus dry tree", data["router"]["deltas"]["deferred_backlog_delta_events"], "events", "[O, H10]")]
      + [(f"Recovery factor, field {r['name']}", r["recovery_factor"], "fraction", "[C, H6]")
         for r in data["recovery_comparison"]["rows"]]
      + [(f"Dry/subsea oil per well ratio, {play}", ratio, "dimensionless", "[C, H6]")
         for play, ratio in data["recovery_comparison"]["within_play_dry_to_subsea_ratio"].items()],
      digits=4)
    inventory = kit.inventory(PACKAGE, [
        ("models", "Dataclasses: rates in events per well-year, durations and leads in days, availability as a fraction"),
        ("intervention_rates", "age bands, life (years), n_wells, m_access → demand, realized and deferred events"),
        ("resource_queue", "realized events, durations (days), pools (days per year) → demand days, ρ, wait days"),
        ("uptime_rollup", "events, durations, deferred loss (days per event) → f_intervention, f_deferred, U"),
        ("lifecycle_summary", "well program, calibration dict, multiplier table, pools → summary and dry-tree/subsea deltas"),
        ("recovery_comparison", "field records (cumulative oil bbl, wells, producing years, OOIP bbl, play, access class) → oil per well, per well-year, recovery factor, within-play dry/subsea ratio and caveats; atlas sand OIP (bbl) → field OOIP (bbl) and lower-bound flag; comparison → Markdown table (MMbbl, %)"),
        ("wed_calibration", "dated worldenergydata snapshot (YAML) → band demand (rig-days per year), fleet supply (rig-days per year), resource pools and the access multiplier min(1, 1/utilisation ratio)"),
        ("router", "input YAML (well program, calibration inline or by path, multiplier table, pools, deferred loss days, optional comparison and wed_calibration blocks) → JSON summary and Markdown lifecycle note"),
        ("demand_projection", "cohorts (first-production year → wells), age bands, days per intervention, years, new wells per year → wells in service, interventions and rig-days per calendar year"),
    ])
    return [
        f"<p>The subsea light-well intervention (LWI) vessel needs {sl['demand_days']:g} days "
        f"over the assumed 20-year life of a 10-well field [H1, H2]. The base case has "
        f"{sl['available_days'] - sl['demand_days']:g} days to spare. At 25 available days per year "
        f"the vessel is over capacity (ρ = {tight['rho']:.3f} against 1). Allow for "
        f"{tight['wait_days']:g} additional vessel-days [H4]. Subsea mobilisation adds "
        f"{data['mobilisation_delta_days']:g} days relative to dry tree across both pools. "
        f"Uptime is {sub['uptime']['field_uptime']:.4f} subsea and {dry['uptime']['field_uptime']:.4f} "
        "dry tree [H3]. The uptime model excludes queue delays. "
        "Screening result. Verify with a qualified engineer before use.</p>",
        f"<p>Reviewed source revision (the #7331 merge on main, revisions J to M included): <code>{SPEC.reviewed_revision}</code>. The package is a statistical screening engine for well access: intervention demand from age-banded rates (a non-homogeneous Poisson process integrated by band), realized events through an access multiplier, rig and vessel loading, and a lifecycle uptime fraction. It is not a reservoir or flow model, and its rates are inputs. This revision covers the lifecycle core below and, from revision F, <code>project_rig_days</code> of <code>demand_projection</code> and, from revision G, <code>compare_recovery</code> of <code>recovery_comparison</code> and, from revision H, its <code>field_ooip</code> and <code>recovery_table</code> and, from revision I, <code>scenario_rig_days</code> on the shipped scenario YAML and, from revision J, <code>wed_calibration</code> on the shipped worldenergydata snapshot and, from revision K, <code>router</code> on the shipped example input.</p>{inventory}",
        "<p>The lifecycle example uses synthetic inputs. H8 uses the BSEE inventory and assumed intervention rates. The rates, durations and access multipliers are planning assumptions.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Well program", "10 wells, 20-year life, A_facility 0.95", "Synthetic"),
            ("LWI demand rate", "0.15 per well-year for ages 0–10 years, 0.25 for 10–30; 8 days per event; LWI vessel", "Synthetic"),
            ("Workover demand rate", "0.03 per well-year for ages 0–30 years; 45 days per event; MODU", "Synthetic"),
            ("Access multiplier m", "Dry tree (TLP) 1.0 and 1.0; subsea 0.6 (LWI) and 0.5 (workover)", "Synthetic"),
            ("Dry-tree pools", "LWI vessel 60 days per year, MODU 30 days per year, no lead", "Synthetic"),
            ("Subsea pools", "LWI vessel 60 days per year, 20-day lead, batched; MODU 30 days per year, 30-day lead per event", "Synthetic"),
            ("Reduced LWI capacity", "25 days per year, all other subsea inputs unchanged", "Synthetic sensitivity"),
            ("Deferred loss", "90 production days per deferred event", "Synthetic"),
            ("Demand projection", "10 wells first producing in 2020, 2 new wells a year from 2023; 0.1 per well-year for ages 0–5 years, 0.2 for 5–30; 20 rig-days per intervention; 2023 to 2026", "Synthetic"),
            ("Recovery comparison", "Play P: A dry tree (TLP) 30 MMbbl, 10 wells, OOIP 100 MMbbl; D dry tree (spar) 6 MMbbl, 4 wells, OOIP 30 MMbbl; B subsea 8 MMbbl, 4 wells, OOIP 40 MMbbl. Play Q: C subsea 5 MMbbl, 5 wells, OOIP 50 MMbbl. All 10 producing years, field scope", "Synthetic"),
            ("Field OOIP", "Field SYN001: sands of 60, 25 and 15 MMbbl OIP, 2 sands with a blank OIP", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[R] Demand per well is the integral of the age-banded rate over the field life, Σ rate × (years of the band inside [0, L]); demand = N × that; realized = demand × m with m required to lie in [0, 1]; deferred = demand − realized. Demand is taken as access-neutral (calibrated on dry-tree analogs) and subsea enters only through m. [Q] Each pool sums realized events × duration; mobilisation adds the lead per campaign, one campaign per event, or with batching min(events, life in years); ρ = demand days/(days per year × life) and the screening wait is the excess over capacity. [U] U = A_facility × (1 − f_intervention − f_deferred), with f_intervention = Σ realized × duration/(N × L × 365) and f_deferred = Σ deferred × deferred loss/(N × L × 365), the bracket clipped at 0. [L] <code>run_lifecycle</code> chains the three; <code>compare_architectures</code> runs it twice with pool lists keyed by <code>dry_tree</code> and <code>subsea</code>. The pool model is deterministic and comparative, not a queue simulation.</p>",
        "<p>[H1] LWI per well: 0.15 × 10 + 0.25 × 10 = 4.000 events; workover: 0.03 × 20 = 0.600. Ten wells: 40 and 6. Subsea: 40 × 0.6 = 24 realized, 16 deferred; 6 × 0.5 = 3 realized, 3 deferred. Dry tree realizes all 46.</p>"
        "<p>[H2] Subsea LWI vessel: 24 × 8 + 20 × 20 = 592 days (batched, so min(24, 20) = 20 campaigns of a 20-day lead); capacity 60 × 20 = 1200 days; ρ = 592/1200 = 0.4933. MODU: 3 × 45 + 3 × 30 = 225 days; 225/600 = 0.375. Dry tree: 320/1200 = 0.2667 and 270/600 = 0.45. No pool exceeds capacity, so every wait is 0.</p>"
        f"<p>[H3] Well-days 10 × 20 × 365 = 73 000. Subsea f_intervention = (24 × 8 + 3 × 45)/73 000 = {f_int:.6f}; f_deferred = (16 + 3) × 90/73 000 = {f_def:.6f}; U = 0.95 × (1 − {f_int:.6f} − {f_def:.6f}) = {0.95 * (1 - f_int - f_def):.4f}. Dry tree: f_intervention = 590/73 000 = {590 / 73000:.6f}, f_deferred = 0, U = {0.95 * (1 - 590 / 73000):.4f}. Delta 0.9423 − 0.9235 = 0.0188.</p>"
        "<p>[H4] The dry-tree pools have zero lead. Subsea mobilisation adds "
        "20 × 20 + 3 × 30 − 0 = 490 days [H2]. The base LWI margin is 1200 − 592 = 608 days. "
        "Reducing annual LWI capacity alone gives 25 × 20 = 500 days. "
        "592/500 = 1.184 exceeds the limit of 1 by 0.184. Excess demand is 592 − 500 = 92 days.</p>"
        "<p>[H5] [P] Each cohort first producing in year F has age Y − F in year Y and adds wells × rate of its band; new wells enter at age 0 from the start year. 2023: ages 3 (10 wells) and 0 (2), 10 × 0.1 + 2 × 0.1 = 1.2 interventions, 24 rig-days. 2024: 1.0 + 0.2 + 0.2 = 1.4, 28 rig-days. 2025: the 2020 cohort is 5 and moves to 0.2, 2.0 + 3 × 2 × 0.1 = 2.6, 52 rig-days. 2026: 2.0 + 4 × 2 × 0.1 = 2.8, 56 rig-days. Wells in service rise 12, 14, 16 and 18.</p>"
        "<p>[H6] [C] Oil per well is cumulative over wells, per well-year over 10 years, and the recovery factor cumulative over OOIP: A 30/10 = 3.0 MMbbl, 0.30; B 8/4 = 2.0, 0.20; C 5/5 = 1.0, 0.10; D 6/4 = 1.5, 0.20. Play P holds both architectures, so its ratio pools the dry-tree fields: (30 + 6)/(10 + 4) = 2.571 MMbbl per well against 8/4 = 2.0 subsea, 36/28 = 9/7 = 1.2857. The mean of the per-well values would give 1.125; the module pools. Play Q holds subsea only, which gives the single caveat; every field has an OOIP that is not a lower bound and the same age, so no other caveat applies. "
        + "Module ratio line: " + ", ".join(f"{play}: {ratio:.2f}" for play, ratio in sorted(data["recovery_comparison"]["within_play_dry_to_subsea_ratio"].items()))
        + ".</p>"
        f"<p>[H8] [P] [Y] <code>scenario_rig_days</code> on the shipped scenario (revision M): 36 yearly rows, 1990 to 2025, 870 wells. By age in 2026 they sum to 126 first producing to 2006 (37 in 1990–1999 and 89 in 2000–2006), 266 in 2007–2016 and 478 in 2017–2025. Low: 870 × 0.10 × 37 = 3219.0 rig-days in every year, with no new wells. Central 2026: 126 at age 20 or more at 0.20 give 25.2; 266 at age 10 to 19 at 0.15 give 39.9; 478 at age 1 to 9 and the 34.7 new wells at 0.10 give 51.27. That is 116.37 interventions and 116.37 × 55 = 6400.35 rig-days. Central 2027: the 18 wells of 2007 reach age 20 and the 39 of 2017 age 10, giving 144 × 0.20 + 287 × 0.15 + (439 + 69.4) × 0.10 = 28.8 + 43.05 + 50.84 = 122.69 interventions and 6747.95 rig-days. High: (870 + 55) × 0.20 × 74 = 13 690.0 in 2026 and (870 + 550) × 0.20 × 74 = 21 016.0 in 2035. The oldest well is 45 in 2035, so none leaves the last band. "
        + "Module: " + "; ".join(f"{case} {rows[0]['year']} {rows[0]['rig_days']:.2f}, {rows[-1]['year']} {rows[-1]['rig_days']:.2f}" for case, rows in data["scenario_rig_days"].items())
        + ". The YAML's committed one-decimal curve gives 3219.0 (low), 6400.4 and 6748.0 (central, 2026 and 2027) and 13690.0 and 21016.0 (high, 2026 and 2035); 6400.35 and 6747.95 lie on the half-step. Revision I checked the earlier four decade rows (859 wells, low 3178.3); those values are superseded.</p>"
        f"<p>[H9] [W] <code>wed_calibration</code> on the shipped snapshot (as of 2026-06-26). Supply: 2 GoM-resident heavy units × 365 days × 0.7 utilisation = 511.0 rig-days per year (module {data['wed_calibration']['gom_resident_days_per_year']:.1f}); the global pool 471 × 365 × 0.7 = 120 340.5 (module {data['wed_calibration']['global_days_per_year']:.1f}). Band 500–3,000 ft: 114 subsea wells × 0.15 per well-year = 17.1 interventions per year, × 48 days median heavy duration = 820.8 rig-days per year (snapshot {data['wed_calibration']['band_500_3000']['demand_rig_days_per_yr']:.1f}); gap 820.8 − 511.0 = 309.8 (snapshot {data['wed_calibration']['band_500_3000']['gap_vs_gom_resident']:.1f}); ratio 820.8/511.0 = 1.6063, held as 1.606; m_access = min(1, 1/1.606) = 0.6227 (module {data['wed_calibration']['m_access']['band_500_3000']['m_access']:.4f}). Band 5,000–10,000 ft: 1/4.359 = 0.2294 (module {data['wed_calibration']['m_access']['band_5000_10000']['m_access']:.4f}). Band above 10,000 ft has a null ratio and keeps m_access 1.0 (module {data['wed_calibration']['m_access']['band_gt_10000']['m_access']:.1f}). The calibrated pool carries 511.0 days per year. The snapshot's own caveat applies: a ratio above 1 is a forward-looking access-risk indicator, not a measured shortfall.</p>"
        f"<p>[H10] [O] <code>router</code> on the shipped example (input.yml with its calibration.yml): 8 wells, 25 years, dry tree TLP with every multiplier 1.0. LWI 8 × (3 × 0.12 + 7 × 0.18 + 15 × 0.26) = 44.16 events (module {data['router']['events']['light_well_intervention']['realized']:.2f}); workover 8 × (5 × 0.015 + 10 × 0.035 + 10 × 0.055) = 7.8 (module {data['router']['events']['workover']['realized']:.2f}); recompletion 8 × (10 × 0.008 + 15 × 0.020) = 3.04 (module {data['router']['events']['recompletion']['realized']:.2f}). Downtime 44.16 × 8 + 7.8 × 45 + 3.04 × 60 = 886.68 days over 8 × 25 × 365 = 73 000 well-days, f_intervention 0.012146 (module {data['router']['uptime']['f_intervention']:.6f}); U = 0.95 × (1 − 0.012146) = 0.9385 (module {data['router']['uptime']['field_uptime']:.4f}). The subsea multipliers 0.80, 0.60 and 0.45 defer 8.832 + 3.12 + 1.672 = 13.624 events (module {data['router']['deltas']['deferred_backlog_delta_events']:.3f}). The mobilisation delta of the example, {data['router']['deltas']['mobilisation_delta_days']:.2f} days, is the module's value and is not checked by hand here.</p>"
        f"<p>[H7] [C] <code>field_ooip</code>: 60 + 25 + 15 = 100 MMbbl over 3 reported sands; the 2 blank sands make it a lower bound, module {data['field_ooip']['ooip_bbl'] / 1e6:.2f} MMbbl, lower bound {data['field_ooip']['lower_bound']}. "
        "<code>recovery_table</code> renders the H6 comparison: field A prints 30.00 MMbbl, 10 wells, 3.00 MMbbl per well, 0.30 MMbbl per well-year and 30.0 %; field C 5.00, 5, 1.00, 0.10 and 10.0 %; the caption follows the table, the Play P ratio prints 9/7 to two decimals as 1.29, and the one caveat is the Play Q confounding. The module's Markdown is held as <code>recovery_table</code> in results.json and in the canonical calculation data below.</p>",
        "<p>The report test [K] compares the delivered results and a fresh run with H1 to H4 at relative tolerance 1e-12 on the module's rounded outputs, and pins the finding probes of section 8. A negative control regenerates a consistent report with a wrong subsea uptime and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover the circularity guard, the FrPS assumption flag and determinism.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>. Outputs are rounded inside the module (events to 4 decimals, days to 2, ρ to 4, f to 6, U to 4). The queue checks capacity before rounding and retains extra precision when rounding would hide an overload.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed in revision B). Revision A clipped m with <code>max(0, min(1, m))</code>. A NaN multiplier passed through <code>min</code> as 1.0, so the subsea LWI case deferred 0.0 events instead of 16; m = 1.5 was clipped to 1.0 without a message, and a misspelt type key fell back to the default 1.0, each deferring 0.0. Each hid the deferred backlog, the signal the package exists to show. <code>expected_events</code> now raises <code>ValueError</code> for all three:</p>"
        + kit.table(["Probe", "Result"], [
            ("m = NaN", data["f1_refusal_nan_multiplier"]),
            ("m = 1.5", data["f1_refusal_multiplier_1p5"]),
            ("Key light_well_interventions", data["f1_refusal_misspelt_key"]),
        ], "Table 8.1. F1 probes on the subsea LWI case.") +
        "<p>F2 (fixed in C). Duration, life and pool capacity must be positive. "
        "Realized counts and leads may be zero. Numeric inputs must be finite.</p>"
        + kit.table(["Invalid input", "Refusal"], [
            ("Duration −8 days", data["f2_refusals"]["duration_days"]),
            ("Capacity −1 day per year", data["f2_refusals"]["available_days_per_year"]),
            ("NaN lead", data["f2_refusals"]["mobilisation_lead_days"]),
        ], "Table 8.2. F2 probes on the subsea LWI case.") +
        "<p>F3 (fixed in C). The comparison now accepts separate pool lists [H4]. "
        "One nonempty list models shared pools. The resulting delta isolates the effect "
        "of event counts. With no pools, uptime and backlog remain available. "
        "The mobilisation delta is NOT_EVALUATED unless pools cover every intervention class.</p>"
        f"<p>The {kit.source_link('examples/workflows/well-access/input.yml', 'workflow example')} "
        "sets <code>comparison.resources.dry_tree</code> and <code>comparison.resources.subsea</code> "
        "separately. The primary run uses <code>resources</code>.</p>"
        "<p>F4 (fixed in D). <code>WellProgram</code> accepted <code>n_wells=True</code> as one well and fractional well counts, and the router truncated a configured 2.5 wells to 2. A well count must now be a whole number.</p>"
        + kit.table(["Invalid input", "Refusal"], [
            ("n_wells = True", data["f4_refusals"]["n_wells_true"]),
            ("n_wells = 2.5", data["f4_refusals"]["n_wells_2p5"]),
            ("n_wells = \"4\"", data["f4_refusals"]["n_wells_string"]),
        ], "Table 8.3. F4 probes on the well program.") +
        "<p>F5 (closed in K). Revision F reviews <code>project_rig_days</code> [H5], revision G <code>compare_recovery</code> [H6] and revision H <code>field_ooip</code> and <code>recovery_table</code> [H7]; and revision I <code>scenario_rig_days</code> on the shipped scenario YAML [H8]; none finds a defect. Revision J reviews <code>wed_calibration</code> [H9] and fixes F6 and F7. Revision K reviews <code>router</code> [H10] and fixes F8 and F9; this completes the review of the modules present in K (F5 closed).</p>"
        "<p>F6 (fixed in J). <code>access_multiplier_from_supply_ratio</code> took the global ratio for any <code>supply_scope</code> other than <code>gom_resident</code>, so a misspelt scope returned m_access 1.0 for the 500–3,000 ft band in place of 0.6227. F7 (fixed in J). A NaN ratio passed the ≤ 0 test, and min(1, 1/NaN) returned 1.0, full access. Both are now refused:</p>"
        + kit.table(["Invalid input", "Refusal"], [
            ("supply_scope = \"gom-resident\"", data["wed_calibration"]["f6_refusal_misspelt_scope"]),
            ("NaN utilisation ratio", data["wed_calibration"]["f7_refusal_nan_ratio"]),
        ], "Table 8.4. F6 and F7 probes on the 500–3,000 ft band.") +
        "<p>F8 (fixed in K). The router passed <code>deferred_loss_per_event_days</code> and <code>facility_availability</code> through <code>float()</code>, so a YAML <code>yes</code> (True) became 1 day of deferred loss or an availability of 1.0, and text such as \"90\" was read as a number; the downstream checks never saw the raw value. F9 (fixed in K). <code>int()</code> truncated a <code>first_production_year</code> of 2020.7 to 2020 and read True as year 1. The year is stored, not used in the age integral, so no computed value changed, but the summary JSON reported an input the user did not give. All are now refused:</p>"
        + kit.table(["Invalid input", "Refusal"], [
            ("deferred_loss_per_event_days = True", data["router"]["f8_refusal_deferred_loss_true"]),
            ("facility_availability = True", data["router"]["f8_refusal_facility_availability_true"]),
            ("first_production_year = 2020.7", data["router"]["f9_refusal_fractional_year"]),
            ("first_production_year = True", data["router"]["f9_refusal_year_true"]),
        ], "Table 8.5. F8 and F9 probes on the shipped example.") +
        "<p>NOT_EVALUATED: the demand rates, durations, multipliers and deferred loss of any real field (calibration is a worldenergydata input); queue dynamics beyond the deterministic excess; production or recovery effects of uptime; economics.</p>",
        "<p>H8 checks the projection from the shipped YAML. It does not rerun <code>bsee_inventory</code> on the raw BSEE files. A later revision should move the reviewed source revision to the merge that holds the revision J, K and L source bytes and the revision M scenario YAML, so that the reviewed-revision test checks them on main.</p>",
        f"<ul><li>[R] {kit.source_link(PACKAGE + '/intervention_rates.py')}: age-banded demand, realized and deferred events.</li>"
        f"<li>[Q] {kit.source_link(PACKAGE + '/resource_queue.py')}: pool demand days, mobilisation and utilisation.</li>"
        f"<li>[U] {kit.source_link(PACKAGE + '/uptime_rollup.py')}: lifecycle uptime fraction.</li>"
        f"<li>[L] {kit.source_link(PACKAGE + '/lifecycle_summary.py')} and {kit.source_link(PACKAGE + '/models.py')}: orchestration and data models.</li>"
        f"<li>[T] {kit.source_link('tests/well_access/test_well_access.py')}: module tests including refusal, overload and pool checks.</li>"
        f"<li>[K] {kit.source_link(SPEC.report_test)}: hand checks, finding probes, negative control, links and byte rebuild.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/demand_projection.py')}: cohort-age projection of interventions and rig-days per calendar year.</li>"
        f"<li>[Y] {kit.source_link('src/digitalmodel/base_configs/modules/well_access/intervention_demand_scenario.yml', 'intervention_demand_scenario.yml')}: the shipped deepwater GoM demand scenario (inventory, three cases and the committed curve).</li>"
        f"<li>[W] {kit.source_link(PACKAGE + '/wed_calibration.py')} and {kit.source_link('src/digitalmodel/base_configs/modules/well_access/wed_intervention_snapshot.yml', 'wed_intervention_snapshot.yml')}: the dated worldenergydata access-gap snapshot (worldenergydata#638) and its adapter.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/recovery_comparison.py')}: oil per well, recovery factor and within-play dry/subsea ratio.</li>"
        f"<li>[O] {kit.source_link(PACKAGE + '/router.py')} and {kit.source_link('examples/workflows/well-access/input.yml', 'input.yml')}: the engine entry and its shipped example.</li>"
        "<li>[H1] to [H10] are hand calculations in section 5. The base case reproduces "
        "<a href='https://github.com/vamseeachanta/digitalmodel/blob/afb48bc57d6e1f6f1e0ec3ab4b6cb1157d4e7161/docs/reports/modules/well_access/results.json'>"
        "revision B, subsea.pools.lwi_vessel</a> [H2]. This is a regression check. "
        "An independent published benchmark is not established. No standard edition or clause "
        "applies to this package-specific screen.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
