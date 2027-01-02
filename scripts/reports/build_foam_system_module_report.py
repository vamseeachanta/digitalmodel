# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the foam_system module report (#7993) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; every rate is synthetic, none is taken
from a standard.
"""
import csv
import hashlib
import os
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/foam_system"
# Revision L changed these inputs after the revision K baseline. Revision M
# binds them, with the package, to main commit 7d4f22b0 (#8673); the pins
# keep a later edit from rebuilding the report without a review.
REVISION_L_SOURCES = {
    "src/digitalmodel/foam_system/workflow.py":
        "64193fed7f9507392f191dea54a40fa9996539e14cb54514af9e04e5c526c5a9",
    "docs/domains/fire_safety/foam-system-sizing.md":
        "44cabdb7dbac73665a944de41b5672fe32578d53dbdc3d31f973403f645d0069",
    "tests/fire_safety/test_foam_system_sizing.py":
        "8f55bc93ae08ceac41d52d372c45c698b62ddfa396efcab939c7b716b14c0e1a",
}

SPEC = kit.ReportSpec(
    slug="foam_system",
    title="Foam system sizing module report",
    subtitle="Foam solution demand, concentrate quantity, proportioner duty, tree-network hydraulics, fire-water pump redundancy, the cited criteria library and the routed workflow",
    package=PACKAGE,
    reviewed_revision="7d4f22b0a3fcee59bbc253dce00db71a09512457",
    builder="scripts/reports/build_foam_system_module_report.py",
    report_test="tests/reporting/test_foam_system_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "sizing", "criteria_library", "pump_redundancy")] + [
                 f"{PACKAGE}/data/foam_criteria_library.yml",
             ] + list(REVISION_L_SOURCES),
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7993: public API inventory of foam_system, a synthetic "
              "two-area deck worked by hand through demand, concentrate, proportioner and "
              "Hazen-Williams network, a Darcy-Weisbach run, fixes F1 to F3 (non-finite and "
              "impossible inputs refused) and open findings F4 to F6."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Rebinds the reviewed source revision to main commit a55c07bd (the merge of #8019), which "
              "holds the bound bytes. Revision A named 436ead9e, a pull request branch commit the squash "
              "merge left out of main. No reported value changes. F4 to F6 stay open."},
             {"revision": "C", "date": "2026-12-26", "change":
              "Fixes F4 and F5. concentrate_quantity now takes the hose streams counted in the demand "
              "when none are passed (3300.000 L, not 2340.000 L) and refuses a list that differs; it "
              "names the area whose volume governs and warns, in its result and in the routed workflow, "
              "when that is not the area whose flow "
              "governs. F6 stays open. The reviewed revision is the fix commit of the pull request; "
              "it is to be rebound to the merge commit on main."},
             {"revision": "D", "date": "2026-12-26", "change":
              "Fixes F6. solve_tree_network names the flow regime of every run (laminar below Re = "
              "2300, transitional for 2300 ≤ Re < 4000, turbulent for Re ≥ 4000) and warns, in its result and in the routed "
              "workflow summary, for a Darcy-Weisbach run in the transition range, where a positive effective length "
              "uses the turbulent Swamee-Jain factor. No reported value changes: the worked Darcy-Weisbach run is "
              "at Re = 3.61 x 10^5. The reviewed revision is the fix commit of the pull request; it is "
              "to be rebound to the merge commit on main."},
             {"revision": "E", "date": "2026-12-26", "change":
              "Works pump_redundancy on a synthetic four-system set against hand calculation H6 and "
              "fixes F7: common-mode identifiers that differ only in case or spacing (gen-1, Gen-1) "
              "were judged independent, so two systems on one generator were both counted (3 instead "
              "of 2 here). Identifiers are now matched with case and inner spacing ignored. Revision D's "
              "reviewed revision c109a3fc is not on main; its bytes were merged as 29a6ffe3 (#8370). "
              "The reviewed revision is the fix commit of the pull request; it is to be rebound to the "
              "merge commit on main. No earlier reported value changes."},
             {"revision": "F", "date": "2026-12-26", "change":
              "Works criteria_library on a synthetic library against hand calculation H7 and fixes "
              "F8 to F10: a key written twice was read as its last entry with no error (F8); a YAML "
              "boolean loaded as a rate or time of 1.0 and a quoted string as a number (F9); a null "
              "citation note came out as the text None (F10). Revision E's reviewed revision "
              "11a7187b is not on main; its bytes were merged as 10df1fdb (#8422). The reviewed "
              "revision is the fix commit of the pull request; it is to be rebound to the merge "
              "commit on main. No earlier reported value changes."},
             {"revision": "G", "date": "2026-12-26", "change":
              "Binds revision F to main commit 31423c7e (#8528), which holds the reviewed "
              "criteria library and all other bound sources (#8557). No reported value changes."},
             {"revision": "H", "date": "2026-12-26", "change":
              "Binds the report to main commit d2d91cec (#8824), which holds all bound sources. "
              "#8824 made the F7 match ignore every inner space (gen- 1 and gen-1 are one generator) "
              "and named 87afd5a3, a pull request branch commit the squash merge left out of main "
              "(#8876). No reported value changes."},
             {"revision": "I", "date": "2026-12-26", "change":
              "Fixes F11, found by the second reader after #8269 merged: the F5 check compared area "
              "names, so two areas named deck (1000 L/min for 10 min and 500 L/min for 30 min, 450 L "
              "at 3 %) gave no warning, and the workflow turned an omitted name into area_2 even when "
              "a given name was area_2. foam_demand now refuses names that differ only in case or "
              "outer spaces, ProtectedArea refuses a blank or non-text name, and concentrate_quantity "
              "compares the governing records. The reviewed revision is 526fc27a, the pull request's "
              "merge of main that holds this fix and the #8824 sources; it is to be rebound to the "
              "merge commit on main. No reported value changes."},
             {"revision": "J", "date": "2026-12-27", "change":
              "FIX 081 applies the monitor minimum and corrects its source and the other deck rate "
              "references. It checks injection, hose duration, solution density and duplicate "
              "category or library keys. Inline criteria keep the monitor minimum; injection is "
              "checked at the rated concentration when none is given and is not qualified when "
              "neither is known; the FSS deck notes state both 30 min conditions of paragraph "
              "2.2.1.3; inline criterion keys and area criterion references must be text, so YAML 1 "
              "and \"1\" cannot select each other. Reported injection may differ by up to 1% from the required rate. "
              "The higher rate governs capacity. The synthetic duties are unchanged."},
             {"revision": "K", "date": "2026-12-27", "change":
              "Corrects both Darcy regime boundaries and the warning at zero effective length. "
              "The router checks the lowest alternative flow including hoses against the "
              "proportioner minimum and requires nonblank hydraulic node identifiers. "
              "Numbered nodes are valid. An omitted pump node defaults to PUMP. "
              "The worked example values are unchanged. The reviewed revision now names "
              "the squash commit on main."},
             {"revision": "L", "date": "2026-12-30", "change":
              "Checks workflow.router and its three CSVs for two and four hoses [H8, H9]. "
              "Fixes F12 (input coercion) and F13 (incomplete checks). Earlier values stand. "
              "The reviewed revision covers K. The manifest binds the updated workflow, "
              "usage guide and sizing tests by digest."},
             {"revision": "M", "date": "2027-01-02", "change":
              "Binds the report to main commit 7d4f22b0 (#8673), which holds the revision L "
              "workflow, usage guide and sizing tests and every other bound source. The "
              "reviewed revision now covers all four public modules. No reported value changes."},
             {"revision": "N", "date": "2027-01-02", "change":
              "Corrects the J1 → HOSE loss in both parts of H4 using the same run as Table 7.1. "
              "F1 explains how a NaN discharge time affected volume. The calculated results are unchanged."}],
    readme_intro=("inventories the public API of `src/digitalmodel/foam_system`, works the\n"
                  "`sizing` core on a synthetic two-area deck against hand calculations and\n"
                  "works `pump_redundancy` on a synthetic four-system set and\n"
                  "`criteria_library` on a synthetic library. Revision L runs `workflow.router`\n"
                  "and checks the demand, run and terminal CSVs against H8 and H9. Four hoses\n"
                  "exceed the pump and proportioner flow ratings. F1 to F13 are recorded.\n"
                  "Revision M binds the report to main commit 7d4f22b0 (#8673).\n"
                  "All rates are synthetic (assumed) and\n"
                  "values from NFPA 11, the FSS Code or class rules are `NOT_EVALUATED`."),
)
# Synthetic inputs (round numbers); the same deck as tests/fire_safety/test_foam_system_sizing.py.
INPUTS = {
    "criteria": {"helideck": [6.5, 10.0], "drill_floor": [6.5, 15.0]},
    "areas": [["helideck", 300.0, "helideck"], ["drill floor", 400.0, "drill_floor"]],
    "hose": {"flow_lpm": 400.0, "count": 2, "duration_min": 20.0},
    "four_hose_case": {"count": 4, "hose_terminal_lpm": 2250.0},
    "concentration_percent": 3.0,
    "reserve_percent": 100.0,
    "proportioner": {"min": 500.0, "max": 4000.0, "max_concentrate": 150.0, "rated_percent": 3.0},
    "pump": {"node": "PUMP", "rated_flow_lpm": 3600.0, "rated_head_m": 120.0},
    "runs": [["PUMP", "J1", 100.0, 200.0], ["J1", "HELIDECK", 50.0, 150.0], ["J1", "HOSE", 60.0, 100.0]],
    "terminals": [["HELIDECK", 1950.0, 7.0, 25.0], ["HOSE", 1450.0, 5.0, 10.0]],
    "hazen_williams_c": 120.0,
    "darcy_run": {"flow_lpm": 3400.0, "length_m": 100.0, "diameter_mm": 200.0,
                  "roughness_mm": 0.045, "kinematic_viscosity_m2_s": 1.0e-6},
    "pump_redundancy": {
        "demand": {"flow_lpm": 3400.0, "head_m": 100.0},
        "capacity_fraction": 1.0,
        "required_systems": [2, 3],
        "systems": [["FP-A", 3600.0, 120.0, "gen-1", "room-A", "caisson-1"],
                    ["FP-B", 3400.0, 100.0, "gen-2", "room-B", "caisson-2"],
                    ["FP-C", 4000.0, 130.0, "Gen-1", "room-C", "caisson-3"],
                    ["FP-D", 3000.0, 140.0, "gen-3", "room-D", "caisson-4"]],
    },
    "criteria_library": {"rows": {"deck": [6.5, 10.0], "spill": [4.1, 15.0]},
                         "pick": "deck", "area_m2": 300.0},
}

LIBRARY_ROW = """\
  {key}:
    application: synthetic report row
    application_rate_lpm_per_m2: {rate}
    discharge_time_min: {time}
    verify_against_source: {verify}
    citation:
      standard: "SYNTHETIC"
      edition: "report example"
      clause: "none"
      note: {note}
"""


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    work = kit.check_scratch(scratch)
    from digitalmodel.foam_system.sizing import (
        Citation, FoamCriterion, HoseStream, PipeRun, Proportioner, ProtectedArea, Pump, Terminal,
        concentrate_quantity, darcy_weisbach_headloss_m, foam_demand, proportioner_check,
        solve_tree_network,
    )

    cite = Citation(standard="SYNTHETIC", edition="report example", clause="none")
    crit = {k: FoamCriterion(k, rate, time, cite) for k, (rate, time) in INPUTS["criteria"].items()}
    areas = [ProtectedArea(name, area, crit[key]) for name, area, key in INPUTS["areas"]]
    h = INPUTS["hose"]
    hoses = [HoseStream("hose stations", h["flow_lpm"], h["count"], h["duration_min"])]
    demand = foam_demand(areas, hoses, "max")
    simultaneous = foam_demand(areas, hoses, "sum")
    conc = concentrate_quantity(demand, INPUTS["concentration_percent"], INPUTS["reserve_percent"], hoses)
    conc_no_hose = concentrate_quantity(demand, INPUTS["concentration_percent"], INPUTS["reserve_percent"])
    p = INPUTS["proportioner"]
    check = proportioner_check(Proportioner(p["min"], p["max"], p["max_concentrate"], p["rated_percent"]),
                               demand.design_solution_flow_lpm, conc.injection_rate_lpm,
                               INPUTS["concentration_percent"])
    pump = Pump(INPUTS["pump"]["node"], INPUTS["pump"]["rated_flow_lpm"], INPUTS["pump"]["rated_head_m"])
    net = solve_tree_network(pump, [PipeRun(*r) for r in INPUTS["runs"]],
                             [Terminal(*t) for t in INPUTS["terminals"]],
                             hazen_williams_c=INPUTS["hazen_williams_c"])
    pumps = pump_redundancy(cite)
    return kit.canonical({
        "inputs": INPUTS,
        "pump_redundancy": pumps,
        "criteria_library": criteria_library(work),
        "workflow": {
            "two_hoses": routed_deck(work / "two", h["count"], INPUTS["terminals"][1][1]),
            "four_hoses": routed_deck(work / "four", **INPUTS["four_hose_case"]),
        },
        "demand": {"governing_area": demand.governing_area,
                   "governing_area_flow_lpm": demand.governing_area_flow_lpm,
                   "hose_flow_lpm": demand.hose_flow_lpm,
                   "design_solution_flow_lpm": demand.design_solution_flow_lpm,
                   "sum_policy_design_flow_lpm": simultaneous.design_solution_flow_lpm},
        "concentrate": {"area_l": conc.area_concentrate_l, "hose_l": conc.hose_concentrate_l,
                        "base_l": conc.base_concentrate_l, "reserve_l": conc.reserve_concentrate_l,
                        "total_l": conc.total_concentrate_l, "injection_lpm": conc.injection_rate_lpm,
                        "total_hose_list_defaulted_F4_l": conc_no_hose.total_concentrate_l,
                        "concentrate_area_F5": conc.concentrate_area,
                        "warnings_F5": list(conc.warnings)},
        "proportioner": {"utilization_percent": check.utilization_percent, "ok": check.ok},
        "network": {"runs": {r.to_node: {"flow_lpm": r.flow_lpm, "velocity_m_s": r.velocity_m_s,
                                         "headloss_m": r.headloss_m} for r in net.runs},
                    "terminals": {t.node: {"friction_m": t.friction_headloss_m,
                                           "pressure_head_m": t.pressure_head_m,
                                           "required_pump_head_m": t.required_pump_head_m}
                                  for t in net.terminals},
                    "governing_terminal": net.governing_terminal,
                    "head_margin_m": net.pump_head_margin_m,
                    "head_margin_percent": net.pump_head_margin_percent,
                    "flow_margin_lpm": net.pump_flow_margin_lpm,
                    "head_ok": net.pump_head_ok, "flow_ok": net.pump_flow_ok},
        "darcy_weisbach_headloss_m": darcy_weisbach_headloss_m(**INPUTS["darcy_run"]),
    })


def routed_deck(output_dir, count, hose_terminal_lpm):
    """Run the public router, then read back each CSV from its private scratch tree."""
    from digitalmodel.foam_system.workflow import router

    citation = {"standard": "SYNTHETIC", "edition": "H", "clause": "Table 3.1",
                "note": "assumed"}
    p = INPUTS["proportioner"]
    settings = {
        "output_dir": str(output_dir),
        "criteria": {
            key: {"application_rate_lpm_per_m2": rate, "discharge_time_min": time,
                  "citation": citation}
            for key, (rate, time) in INPUTS["criteria"].items()
        },
        "protected_areas": [{"name": name, "area_m2": area, "criterion": key}
                            for name, area, key in INPUTS["areas"]],
        "hose_streams": [{**INPUTS["hose"], "name": "hoses", "count": count, "citation": citation}],
        "concentrate": {key: INPUTS[key] for key in ("concentration_percent", "reserve_percent")},
        "proportioner": {"min_solution_flow_lpm": p["min"], "max_solution_flow_lpm": p["max"],
                         "max_concentrate_flow_lpm": p["max_concentrate"],
                         "rated_concentration_percent": p["rated_percent"]},
        "hydraulics": {
            "pump": INPUTS["pump"], "hazen_williams_c": INPUTS["hazen_williams_c"],
            "runs": [{"from": a, "to": b, "length_m": length, "diameter_mm": diameter}
                     for a, b, length, diameter in INPUTS["runs"]],
            "terminals": [{"node": node, "flow_lpm": hose_terminal_lpm if node == "HOSE" else flow,
                           "required_pressure_bar": pressure, "elevation_m": elevation}
                          for node, flow, pressure, elevation in INPUTS["terminals"]],
        },
    }
    key = "foam_system_sizing"
    result = router({"basename": key, key: settings})[key]

    def read_rows(name):
        with Path(result[name]).open(encoding="utf-8", newline="") as stream:
            return list(csv.DictReader(stream))

    demand = read_rows("foam_demand_csv")
    runs = read_rows("hydraulic_runs_csv")
    terminals = read_rows("hydraulic_terminals_csv")
    return {
        "flow_lpm": result["demand"]["design_solution_flow_lpm"],
        "total_l": result["concentrate_result"]["total_concentrate_l"],
        "injection_lpm": result["concentrate_result"]["injection_rate_lpm"],
        "proportioner": result["proportioner_result"],
        "hydraulics": result["hydraulics_result"],
        "csv": {
            "demand_flow_lpm": {r["name"]: float(r["solution_flow_lpm"]) for r in demand},
            "citations": [r["citation"] for r in demand],
            "run_flow_lpm": {r["to_node"]: float(r["flow_lpm"]) for r in runs},
            "terminal_head_m": {r["terminal"]: float(r["required_pump_head_m"]) for r in terminals},
        },
    }


def pump_redundancy(cite):
    """Screen the synthetic pump set for N = 2 and N = 3 independent systems."""
    from digitalmodel.foam_system.pump_redundancy import (
        FireWaterDemand, FireWaterPumpSystem, PumpRedundancyCriteria, screen_pump_redundancy,
    )

    p = INPUTS["pump_redundancy"]
    demand = FireWaterDemand(p["demand"]["flow_lpm"], p["demand"]["head_m"], cite)
    systems = [FireWaterPumpSystem(name, flow, head,
                                   {"power": power, "fire_area": area, "suction": suction}, cite)
               for name, flow, head, power, area, suction in p["systems"]]
    results = {n: screen_pump_redundancy(demand, systems, PumpRedundancyCriteria(
        cite.standard, cite.edition, "project", n, p["capacity_fraction"], cite))
        for n in p["required_systems"]}
    first = results[p["required_systems"][0]]
    out = {"required_flow_lpm": first.required_flow_lpm,
           "checks": {c.name: {"flow_margin_lpm": c.flow_margin_lpm, "flow_ok": c.flow_ok,
                               "head_ok": c.head_ok, "qualifies": c.qualifies} for c in first.checks},
           "common_mode_pairs": first.common_mode_pairs,
           "independent_set": first.independent_set}
    for n, result in results.items():
        out[f"meets_requirement_n{n}"] = result.meets_requirement
        out[f"shortfall_n{n}"] = result.shortfall
    return out


def _library(work, name, rows):
    path = work / f"{name}.yml"
    path.write_text("schema_version: 1\ncriteria:\n" + "".join(
        LIBRARY_ROW.format(**{"verify": "false", "note": '"synthetic"', **row}) for row in rows),
        encoding="utf-8", newline="\n")
    return path


def _refused(load, path):
    try:
        load(path)
    except ValueError:
        return True
    return False


def criteria_library(work):
    """Select a synthetic row by key, size one area with it and probe the loader (F8 to F10)."""
    from digitalmodel.foam_system.criteria_library import (
        get_criterion, list_criteria, load_criteria_library,
    )
    from digitalmodel.foam_system.sizing import ProtectedArea, foam_demand

    p = INPUTS["criteria_library"]
    rows = [{"key": k, "rate": r, "time": t} for k, (r, t) in p["rows"].items()]
    good = _library(work, "synthetic", rows)
    crit = get_criterion(p["pick"], good)
    demand = foam_demand([ProtectedArea("deck", p["area_m2"], crit)], [], "max")
    null_note = load_criteria_library(_library(work, "null_note", [
        {"key": "plain", "note": "null", "rate": 6.5, "time": 10.0},
        {"key": "flagged", "note": "null", "rate": 6.5, "time": 10.0, "verify": "true"}]))
    shipped = list_criteria()
    return {"keys": sorted(load_criteria_library(good)),
            "pick_rate_lpm_per_m2": crit.application_rate_lpm_per_m2,
            "pick_discharge_time_min": crit.discharge_time_min,
            "area_flow_lpm": demand.design_solution_flow_lpm,
            "solution_volume_l": demand.design_solution_flow_lpm * crit.discharge_time_min,
            "shipped_entries": len(shipped),
            "shipped_verify_flagged": sum(e.verify_against_source for e in shipped),
            "duplicate_key_refused_F8": _refused(load_criteria_library, _library(
                work, "duplicate", [rows[0], {**rows[0], "rate": 1.0}])),
            "boolean_rate_refused_F9": _refused(load_criteria_library, _library(
                work, "boolean", [{**rows[0], "rate": "yes"}])),
            "quoted_rate_refused_F9": _refused(load_criteria_library, _library(
                work, "quoted", [{**rows[0], "rate": '"6.5"'}])),
            "null_notes_F10": [null_note["flagged"].criterion.citation.note,
                               null_note["plain"].criterion.citation.note],
            "coinciding_area_names_refused_F11": _refused(lambda _: foam_demand(
                [ProtectedArea("deck", p["area_m2"], crit), ProtectedArea("Deck ", p["area_m2"], crit)],
                [], "max"), None)}


def sections(data):
    """Render the result mapping from calculate for the synthetic deck.

    Displayed measurements must be finite real scalars, including NumPy
    integers and floats. Run losses, the defaulted concentrate volume and
    library counts must be non-negative. Margins may be negative. Missing
    values, booleans, masks, times, complex values and text are invalid in
    numeric fields.
    """
    from digitalmodel.common.validate import finite, non_negative

    d, c, n = data["demand"], data["concentrate"], data["network"]
    t = n["terminals"]
    trunk, helideck, hose = (
        non_negative(f"{node}.headloss_m", n["runs"][node].get("headloss_m"))
        for node in ("J1", "HELIDECK", "HOSE")
    )
    pr = data["pump_redundancy"]
    lib = data["criteria_library"]
    base, high = data["workflow"]["two_hoses"], data["workflow"]["four_hoses"]
    values = [
        ("Governing area flow (drill floor)", d["governing_area_flow_lpm"], "L/min", "[Z, H1]"),
        ("Design solution flow", d["design_solution_flow_lpm"], "L/min", "[Z, H1]"),
        ("Design flow, sum policy", d["sum_policy_design_flow_lpm"], "L/min", "[Z, H1]"),
        ("Area concentrate", c["area_l"], "L", "[Z, H2]"),
        ("Hose concentrate", c["hose_l"], "L", "[Z, H2]"),
        ("Total concentrate with 100 % reserve", c["total_l"], "L", "[Z, H2]"),
        ("Injection rate", c["injection_lpm"], "L/min", "[Z, H2]"),
        ("Proportioner utilisation", data["proportioner"]["utilization_percent"], "%", "[Z, H3]"),
        ("Head loss PUMP → J1", trunk, "m", "[Z, H4]"),
        ("Head loss J1 → HELIDECK", helideck, "m", "[Z, H4]"),
        ("Head loss J1 → HOSE", hose, "m", "[Z, H4]"),
        ("Required pump head (HELIDECK)", t["HELIDECK"]["required_pump_head_m"], "m", "[Z, H4]"),
        ("Required pump head (HOSE)", t["HOSE"]["required_pump_head_m"], "m", "[Z, H4]"),
        ("Pump head margin", n["head_margin_m"], "m", "[Z, H4]"),
        ("Darcy-Weisbach loss, 100 m of 200 mm at 3400 L/min", data["darcy_weisbach_headloss_m"], "m", "[Z, H5]"),
        ("Flow each counted pump system must deliver", pr["required_flow_lpm"], "L/min", "[P, H6]"),
        ("Flow margin FP-A", pr["checks"]["FP-A"]["flow_margin_lpm"], "L/min", "[P, H6]"),
        ("Flow margin FP-B", pr["checks"]["FP-B"]["flow_margin_lpm"], "L/min", "[P, H6]"),
        ("Flow margin FP-C", pr["checks"]["FP-C"]["flow_margin_lpm"], "L/min", "[P, H6]"),
        ("Flow margin FP-D", pr["checks"]["FP-D"]["flow_margin_lpm"], "L/min", "[P, H6]"),
        ("Independent qualifying systems", len(pr["independent_set"]), "count", "[P, H6]"),
        ("Solution flow, 300 m² at the library row deck", lib["area_flow_lpm"], "L/min", "[L, H7]"),
        ("Solution volume, library row deck", lib["solution_volume_l"], "L", "[L, H7]"),
    ]
    for count, case, source in [(2, base, "[W, V, H8]"), (4, high, "[W, H9]")]:
        hyd = case["hydraulics"]
        for label, value, unit in [
            ("design flow", case["flow_lpm"], "L/min"),
            ("concentrate including reserve", case["total_l"], "L"),
            ("injection", case["injection_lpm"], "L/min"),
            ("proportioner utilisation", case["proportioner"]["utilization_percent"], "%"),
            ("pump flow margin", hyd["pump_flow_margin_lpm"], "L/min"),
            ("required head", hyd["required_pump_head_m"], "m"),
            ("pump head margin", hyd["pump_head_margin_m"], "m"),
        ]:
            values.append((f"Router, {count} hoses, {label}", value, unit, source))
    numbers = kit.number_rows(
        (label, value if unit == "count" else finite(label, value), unit, source)
        for label, value, unit, source in values
    )
    non_negative("total_hose_list_defaulted_F4_l", c["total_hose_list_defaulted_F4_l"])
    for key in ("shipped_verify_flagged", "shipped_entries"):
        non_negative(key, lib[key])
    inventory = kit.inventory(PACKAGE, [
        ("sizing", "m², L/min/m², min, L/min, mm, m, bar → L/min, L, %, m of head"),
        ("criteria_library", "library key → cited FoamCriterion from the shipped YAML"),
        ("pump_redundancy", "fire-water demand, pump set and common modes → largest independent qualifying set"),
        ("workflow", "routed config → duty checks and demand, run and terminal CSVs [H8, H9]"),
    ])
    return [
        f"<p><strong>Four hoses exceed both flow ratings.</strong> At {high['flow_lpm']:.0f} L/min "
        f"the pump flow margin is {high['hydraulics']['pump_flow_margin_lpm']:.0f} L/min against "
        f"3600 L/min. The proportioner reaches {high['proportioner']['utilization_percent']:.0f} % "
        "of 4000 L/min [H9]. Both flow checks fail despite positive head margin. "
        "Screening result. Verify with a qualified engineer before use.</p>"
        f"<p>The <code>foam_system.sizing</code> functions reproduce hand calculations for a synthetic two-area deck. The drill floor governs at {d['governing_area_flow_lpm']:.3f} L/min, and the hose streams bring the design solution flow to {d['design_solution_flow_lpm']:.3f} L/min [H1]. The 3 % concentrate with a 100 % reserve totals {c['total_l']:.3f} L [H2]. The proportioner runs at {data['proportioner']['utilization_percent']:.3f} % of its rated flow [H3]. The Hazen-Williams network needs {t['HELIDECK']['required_pump_head_m']:.3f} m at the helideck, which leaves {n['head_margin_m']:.3f} m of the pump's synthetic 120 m rated head [H4]. Three fixes refuse non-finite and impossible inputs (F1 to F3), two keep the concentrate on the demand's fire scenario (F4, F5) and one flags runs in the transition range (F6). The pump redundancy screen counts {len(pr['independent_set'])} independent systems that each deliver {pr['required_flow_lpm']:.3f} L/min at 100 m, FP-A and FP-B; FP-C shares FP-A's generator and FP-D is short of flow [H6]. One fix makes the screen treat differently spelt names of one source as one source (F7). A row selected by key from a synthetic criteria library sizes a 300 m² deck at {lib['area_flow_lpm']:.3f} L/min [H7]; three fixes make the library loader refuse a key written twice (F8) and a boolean or quoted rate (F9), and keep a null note empty (F10). One fix refuses protected areas whose names coincide (F11). No rate in this report comes from a standard, and the standard values are NOT_EVALUATED.</p>",
        f"<p>Revision M was reviewed at <code>{SPEC.reviewed_revision}</code>, the main commit that holds every bound source. The package screens foam and fire-water systems. This report works the <code>sizing</code> core (demand, concentrate, the proportioner check and the tree-network hydraulics), the fire-water pump redundancy screen, the cited criteria library loader and the routed workflow [W].</p>{inventory}",
        "<p>All equipment ratings, rates, durations and scenarios are synthetic (assumed). They are the same deck as the module test <code>tests/fire_safety/test_foam_system_sizing.py</code>, but here the citation is marked SYNTHETIC instead of naming a standard.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Helideck", "300 m², 6.5 L/min/m², 10 min", "Synthetic"),
            ("Drill floor", "400 m², 6.5 L/min/m², 15 min", "Synthetic"),
            ("Hose streams", "2 × 400 L/min for 20 min", "Synthetic"),
            ("Routed variant [H9]", "4 × 400 L/min for 20 min, HOSE terminal at 2250 L/min", "assumed"),
            ("Concentrate", "3 %, reserve 100 %", "Synthetic"),
            ("Proportioner", "500 to 4000 L/min solution, 150 L/min concentrate, rated 3 %", "Synthetic"),
            ("Pump", "3600 L/min, 120 m, elevation 0 m", "Synthetic"),
            ("Runs", "PUMP–J1 100 m 200 mm; J1–HELIDECK 50 m 150 mm; J1–HOSE 60 m 100 mm; C = 120", "Synthetic"),
            ("Terminals", "HELIDECK 1950 L/min, 7 bar, +25 m; HOSE 1450 L/min, 5 bar, +10 m", "Synthetic"),
            ("Darcy-Weisbach run", "3400 L/min, 100 m, 200 mm, roughness 0.045 mm, ν = 10⁻⁶ m²/s", "Synthetic"),
            ("Fire-water demand", "3400 L/min at 100 m; capacity fraction 1.0; N = 2, then N = 3", "Synthetic"),
            ("FP-A", "3600 L/min at 120 m; power gen-1, room-A, caisson-1", "Synthetic"),
            ("FP-B", "3400 L/min at 100 m; power gen-2, room-B, caisson-2", "Synthetic"),
            ("FP-C", "4000 L/min at 130 m; power Gen-1, room-C, caisson-3", "Synthetic"),
            ("FP-D", "3000 L/min at 140 m; power gen-3, room-D, caisson-4", "Synthetic"),
            ("Criteria library", "rows deck 6.5 L/min/m², 10 min and spill 4.1 L/min/m², 15 min; deck selected for 300 m²", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[Z] Area flow is the larger of the criterion minimum and area times application rate. Solution volume is that flow times discharge time. Under the max policy, the largest area flow governs and the hose flow is added on top. The concentrate is the largest area volume plus the hose flow × count × duration, times the concentration; the reserve is a percentage of that base. The injection rate is the design flow times the concentration. Utilisation is the design flow divided by the proportioner's maximum. The Hazen-Williams loss is h = 10.67 L Q^1.852 / (C^1.852 d^4.87), with Q in m³/s and d in m. The Darcy-Weisbach loss uses the Swamee-Jain friction factor 0.25 / log₁₀(ε/(3.7 d) + 5.74/Re^0.9)². The pressure head is p / (ρ g) with g = 9.80665 m/s². [P] A pump system qualifies when f × Q_demand ≤ Q_i and H_demand ≤ H_i, with Q_i the flow it delivers at H_i. Two systems are independent when they differ in every declared common-mode category (here power, fire area and suction). The screen returns the largest pairwise-independent set of qualifying systems; the requirement is met when that set holds at least N systems. [L] The library loader reads a YAML file of cited rows, refuses a row without standard, edition and clause, and returns the row named by key as a <code>FoamCriterion</code>.</p>"
        "<p>[W] The router applies the max policy and writes the three CSVs in scratch. "
        "The builder reads back flows, citations and terminal heads. The hydraulic split is "
        "assumed independently of the protected areas. The terminal total matches design flow "
        "in both cases. Coverage at individual devices is NOT_EVALUATED.</p>",
        "<p>[H1] Helideck: 300 × 6.5 = 1950 L/min. Drill floor: 400 × 6.5 = 2600 L/min, which governs. Hose: 2 × 400 = 800 L/min. Design flow: 2600 + 800 = 3400 L/min. Under the sum policy: 1950 + 2600 + 800 = 5350 L/min.</p>"
        "<p>[H2] The largest area volume is 2600 × 15 = 39 000 L, which gives 39 000 × 0.03 = 1170 L of concentrate. Hose: 800 × 20 × 0.03 = 480 L. The base is 1650 L, the reserve is 1650 L and the total is 3300 L. Injection: 3400 × 0.03 = 102 L/min.</p>"
        "<p>[H3] 3400 lies in [500, 4000] L/min and 102 ≤ 150 L/min. Utilisation: 3400/4000 = 85 %.</p>"
        "<p>[H4] The downstream terminal flows give 3400, 1950 and 1450 L/min in the three runs. "
        f"The Hazen-Williams losses are {trunk:.3f}, {helideck:.3f} and {hose:.3f} m. "
        "7 bar = 7 × 10⁵ / (1000 × 9.80665) = 71.380 m, and 5 bar = 50.986 m. "
        f"HELIDECK: {trunk:.3f} + {helideck:.3f} + 25 + 71.380 = "
        f"{t['HELIDECK']['required_pump_head_m']:.3f} m, which governs. "
        f"HOSE: {trunk:.3f} + {hose:.3f} + 10 + 50.986 = {t['HOSE']['required_pump_head_m']:.3f} m. "
        f"The margins are 120 − {t['HELIDECK']['required_pump_head_m']:.3f} = {n['head_margin_m']:.3f} m "
        "of head and 3600 − 3400 = 200 L/min of flow.</p>"
        "<p>[H5] v = (3400/60 000) / (π 0.2²/4) = 1.804 m/s and Re = 1.804 × 0.2 / 10⁻⁶ = 3.61 × 10⁵. The Swamee-Jain f with ε/d = 2.25 × 10⁻⁴ gives h = f (100/0.2) v²/(2g). The report test recomputes f from the closed form.</p>"
        "<p>[H6] Required flow: 1.0 × 3400 = 3400 L/min at 100 m. Flow margins: FP-A 3600 − 3400 = 200, FP-B 3400 − 3400 = 0 (at the limit, counted), FP-C 4000 − 3400 = 600 and FP-D 3000 − 3400 = −400 L/min, so FP-D does not qualify although its head of 140 m does. FP-A and FP-C name the same generator (gen-1, Gen-1), so they are not independent. No three of FP-A, FP-B and FP-C are pairwise independent; FP-A with FP-B is, so the set holds 2 systems. N = 2 is met; N = 3 is short by 1.</p>"
        "<p>[H7] The row deck gives 6.5 L/min/m² for 10 min. Flow: 300 × 6.5 = 1950 L/min, with no hose streams. Volume: 1950 × 10 = 19 500 L.</p>"
        "<p>[H8] With two hoses the demand CSV gives 1950 and 2600 L/min for alternative fires "
        "plus 800 L/min for hoses. The run CSV gives 1950 + 1450 = 3400 L/min at J1. "
        "The terminal CSV gives 99.612 m at HELIDECK and 69.642 m at HOSE [H4]. "
        "The routed 3400 L/min, 3300 L, 85 % and 99.61 m at published precision agree with [V].</p>"
        "<p>[H9] Four hoses add 1600 L/min to 2600, giving 4200 L/min. "
        "Injection is 4200 × 0.03 = 126 L/min. Storage is (39 000 + 1600 × 20) × 0.03 × 2 = 4260 L. "
        "The pump falls short by 4200 − 3600 = 600 L/min. The proportioner falls short by "
        "4200 − 4000 = 200 L/min at 105 % utilisation, even though 126 ≤ 150 L/min. "
        "Routing the extra 800 L/min to HOSE gives 2250 L/min there. The trunk loss rises to "
        "2.771 m and the HOSE branch loss to 15.303 m [H4 method]. HELIDECK still governs at "
        "2.771 + 1.358 + 25 + 71.380 = 100.509 m. The 120 m rating leaves 19.491 m.</p>",
        "<p>[V] publishes the synthetic reference case to 0.01 m. The check allows half that "
        "increment. An independent published four-hose result is not established. "
        "The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H9. The test evaluates the Hazen-Williams and Swamee-Jain forms itself at relative 1e-12. A negative control regenerates a consistent report with a wrong total concentrate and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back. The regression tests of F1 to F3 are in <code>tests/fire_safety/test_foam_sizing_input_checks.py</code>.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed). The original sign checks allowed NaN and infinite values. A NaN rate, "
        "area or hose flow could make demand NaN. With a NaN discharge time, demand stayed at 1950 L/min "
        "for a single 300 m² area at 6.5 L/min/m² with no hoses. Volume equals flow times discharge "
        "time, so solution volume and total concentrate were NaN at 3 %. "
        "<code>FoamCriterion</code> now rejects non-finite discharge times at construction. "
        "<code>ProtectedArea</code> and <code>HoseStream</code> also reject non-finite inputs. "
        "A negative hose duration once gave negative hose concentrate. The constructor now rejects "
        "negative durations and boolean or fractional counts.</p>"
        "<p>F2 (fixed). <code>concentrate_quantity</code> accepted a NaN or infinite <code>reserve_percent</code>, so the total concentrate came out as NaN or infinite. It now refuses both.</p>"
        "<p>F3 (fixed). <code>hazen_williams_headloss_m</code>, <code>PipeRun</code>, <code>Terminal</code> and <code>Pump</code> accepted NaN and infinite inputs; <code>darcy_weisbach_headloss_m</code> already refused them. They now raise <code>ValueError</code>.</p>"
        f"<p>F4 (corrected, revision C). <code>concentrate_quantity</code> took the hose streams as a separate argument, although <code>foam_demand</code> already counted their flow. When the list was left out, the total was 2340.000 L instead of 3300.000 L, with no warning. It now takes <code>demand.hose_streams</code> when none are passed ({c['total_hose_list_defaulted_F4_l']:.3f} L here) and refuses a list that differs from them. Tests [T] fail on the revision before the fix.</p>"
        f"<p>F5 (corrected, revision C). Under the max policy, the demand uses the area with the largest flow, but the concentrate uses the area with the largest volume. When these were different areas, the design flow and the stored concentrate described different fire scenarios and nothing reported it. <code>ConcentrateResult</code> now names the volume-governing area in <code>concentrate_area</code> ({c['concentrate_area_F5']} here) and returns a warning when it differs from <code>demand.governing_area</code>; the deck gives {len(c['warnings_F5'])} warnings. Tests [T].</p>"
        "<p>F6 (flagged, revision D). <code>darcy_weisbach_headloss_m</code> uses the turbulent Swamee-Jain factor for Re ≥ 2300 on runs with positive effective length. A zero effective length gives zero loss without applying a friction factor. <code>solve_tree_network</code> now gives each run its regime (<code>darcy_weisbach_regime</code>: laminar below Re = 2300, transitional for 2300 ≤ Re &lt; 4000, turbulent for Re ≥ 4000, the limits of <code>process_piping.hydraulics</code>) and a warning for each Darcy-Weisbach run in the transition range. Tests [T6] fail on the revision before the fix.</p>"
        f"<p>F7 (corrected, revision E). <code>independent</code> and <code>screen_pump_redundancy</code> compared common-mode identifiers byte for byte, so one generator written gen-1 and Gen-1, or gen 1 and gen  1, was read as two sources. The screen then counted both systems on it, a result on the unsafe side: here it counted 3 independent systems where {len(pr['independent_set'])} are. Identifiers are now matched with case and inner spacing ignored, and the spelling given is kept for display. Different names for one source (gen-1 and main generator) are still read as different; the caller must use one name per source. Tests [T7] fail on the revision before the fix.</p>"
        "<p>F8 (corrected, revision F). <code>load_criteria_library</code> read the YAML with the safe loader, which keeps the last of two entries under one key. An edit that repeated a key therefore replaced a cited rate with no error. The loader now refuses a key written twice and names its line. Tests [T8].</p>"
        "<p>F9 (corrected, revision F). The rate and time went through <code>float()</code>, so a YAML boolean (true, yes, on) loaded as 1.0 and a quoted string as a number. Both are now refused; an integer is still accepted. Tests [T8].</p>"
        f"<p>F10 (corrected, revision F). A null citation note became the text None, which then went into the citation label. A null note is now empty; a flagged row carries only the marker ({lib['null_notes_F10'][0]} here). Tests [T8].</p>"
        f"<p>F11 (corrected, revision I). The F5 check compared the names of the flow-governing and volume-governing areas, not the areas. Two areas both named deck, one of 1000 L/min for 10 min and one of 500 L/min for 30 min, therefore gave no warning, and the result named deck for both; the workflow also turned an omitted name into area_2 when a given name was already area_2. <code>foam_demand</code> now refuses names that differ only in case or outer spaces ({'refused' if lib['coinciding_area_names_refused_F11'] else 'accepted'} here), <code>ProtectedArea</code> refuses a blank or non-text name and <code>concentrate_quantity</code> compares the governing records. Tests [T11] fail on the revision before the fix.</p>"
        "<p>F12 (corrected, revision L). The router converted booleans and text to numbers "
        "and truncated fractional hose counts. It now validates numbers and citation fields "
        "before writing any CSV; Python and NumPy integers and floats are accepted. Omit "
        "optional numbers to use defaults [T12].</p>"
        "<p>F13 (corrected, revision L). A missing proportioner rating "
        "(min_solution_flow_lpm, max_concentrate_flow_lpm or rated_concentration_percent) "
        "or a hydraulic scenario below design flow could produce a pass. Affected checks "
        "now report null (NOT_EVALUATED) with a message, so the proportioner or pump duty "
        "cannot pass. Known failures remain false [T12].</p>"
        f"<p>NOT_EVALUATED: application rates, discharge times and reserve policies from NFPA 11, the SOLAS II-2 / FSS Code and class rules; the values in the shipped criteria library ({lib['shipped_verify_flagged']} of its {lib['shipped_entries']} rows are flagged VERIFY AGAINST SOURCE); the number of independent systems and the capacity fraction from a current standard (the bundled NORSOK S-DP-001 values are superseded and tests-only); physical separation, start logic and fuel endurance of the pump systems, which the screen does not calculate; foam-solution properties other than water-like flow.</p>",
        "<p>For the four-hose case, review both flow ratings and obtain a pump curve at design flow before selection [H9]. The library's flagged rates need to be checked against the purchased editions before they are used in a deliverable.</p>",
        f"<ul><li>[Z] {kit.source_link(PACKAGE + '/sizing.py')}: demand, concentrate, proportioner, Hazen-Williams, Darcy-Weisbach and the tree network.</li>"
        f"<li>[L] {kit.source_link(PACKAGE + '/criteria_library.py')}: cited criteria library loader.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/pump_redundancy.py')}: fire-water pump redundancy screen.</li>"
        f"<li>[W] {kit.source_link(PACKAGE + '/workflow.py')}: routed workflow and CSV writer.</li>"
        f"<li>[V] {kit.source_link('docs/domains/fire_safety/foam-system-sizing.md')}, "
        "revision 9672c404, § Validation. Published synthetic fixture, not independent field evidence.</li>"
        "<li>[H4] NIST SP 811 (2008 edition), Appendix B.8, bar to pascal conversion and "
        "standard gravity. The assumed density is 1000 kg/m³.</li>"
        "<li>Swamee, P. K. and Jain, A. K. (1976), Explicit equations for pipe-flow problems, J. Hydraulics Div. ASCE 102(5): the friction-factor form named in <code>sizing.py</code>.</li>"
        f"<li>[T] {kit.source_link('tests/fire_safety/test_foam_concentrate_scenario_7993.py')}: tests of fixes F4 and F5.</li>"
        f"<li>[T6] {kit.source_link('tests/fire_safety/test_foam_transition_flag_7993.py')}: tests of fix F6.</li>"
        f"<li>[T7] {kit.source_link('tests/fire_safety/test_pump_common_mode_spelling_7993.py')}: tests of fix F7.</li>"
        f"<li>[T8] {kit.source_link('tests/fire_safety/test_foam_criteria_library_loader_7993.py')}: tests of fixes F8 to F10.</li>"
        f"<li>[T11] {kit.source_link('tests/fire_safety/test_foam_area_names_8269.py')}: tests of fix F11.</li>"
        f"<li>[T12] {kit.source_link('tests/fire_safety/test_foam_system_sizing.py')}, "
        "router input, incomplete duty and failure checks.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H9]: hand calculations in section 5.</li></ul>"
        "<h3>Continual improvement</h3><p>Extend the H4 rebuild check to compare the other "
        "worked examples with their results in Table 7.1.</p>",
    ]


def build(scratch, output_dir):
    """Write to a nonblank text path (str or PathLike) distinct from the working directory.

    Existing components must be directories and each `..` must have an existing parent.
    Scratch must be a nonblank text path outside the checkout.
    """
    if not os.fspath(scratch).strip():
        raise ValueError("--scratch must name a nonblank directory outside the checkout")
    # Keep the path as given. Non-strict resolve() can erase a missing
    # component before ".." and redirect writes through a broken link.
    output_dir = Path(output_dir)
    if not str(output_dir).strip() or "\0" in str(output_dir):
        raise ValueError("--output-dir must be a nonblank directory path without NUL")
    for part in (output_dir, *output_dir.parents):
        if part.name == ".." and not part.parent.is_dir():
            raise ValueError("--output-dir cannot traverse an unresolved directory")
        if os.path.lexists(part) and not part.is_dir():
            raise ValueError("--output-dir contains a broken link or a non-directory")
    # samefile() alone misses a link that reports its own file ID (seen on a
    # mounted-VHD Windows profile); strict resolve() of an existing path does not.
    if output_dir.exists() and (output_dir.samefile(".")
                                or output_dir.resolve(strict=True) == Path.cwd().resolve(strict=True)):
        raise ValueError("--output-dir cannot be the working directory")
    for path, digest in REVISION_L_SOURCES.items():
        if hashlib.sha256((kit.ROOT / path).read_bytes()).hexdigest() != digest:
            raise ValueError(f"{path} differs from revision L. Review and update REVISION_L_SOURCES.")
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
