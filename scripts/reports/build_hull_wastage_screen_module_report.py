# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hull_wastage_screen module report: thickness, pitting, plate and stiffened-panel buckling, CSV intake, the global check and the workflow (#7120)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re
import tempfile

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/hull_wastage_screen"
OUT = "docs/reports/modules/hull_wastage_screen"
CORE = "screen.py"
PITTING = "pitting.py"
BUCKLING = "buckling.py"
TM_CSV = "tm_csv.py"
WORKFLOW = "workflow.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the core thickness screen of hull_wastage_screen "
        "(screen.py local screen and decision): code review, CSR BC&OT and UR Z7 "
        "thickness screens worked by hand and a measured-thickness sweep. The review "
        "found no defect that changes a status; four open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds pitting.py: four 20-cell grids worked by hand (5 % scattered, 10 % at the "
        "selected limit with adjacent and diagonal cells, and a deep pit to renewal) and "
        "the missing-grid path. Corrects finding F1: revision A said the pitting check "
        "returns NOT_EVALUATED for a reading above as-built; it returns ACCEPT, and only "
        "the buckling check refuses a lower bound above as-built thickness."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Adds the unstiffened plate path of buckling.py: elastic plate buckling worked by "
        "hand at the measured lower bound (utilization 0.638 ACCEPT at 50 MPa, 1.149 RENEW "
        "at 90 MPa), the inelastic, transverse and shear refusals and a two-case "
        "combination. The review found no status-changing defect; finding F5 records that "
        "the result omits the elastic stress it rests on. The stiffened-panel path stays "
        "a follow-up."
    ),
}, {
    "revision": "D", "date": "2026-12-25",
    "change": (
        "Adds tm_csv.py: the CSR plate read from a one-row CSV with its SHA-256 provenance, "
        "the imported element screening as the inline one, and four refusals with their row "
        "and field. Finding F6, fixed in this revision: an element ID with surrounding "
        "whitespace was accepted, so 'plate' and ' plate' were screened as two elements; "
        "the reader and assess() now refuse it. No status of a valid input changes."
    ),
}, {
    "revision": "E", "date": "2026-12-25",
    "change": (
        "Adds the worked global check of screen.global_screen: a three-member section "
        "(bottom and deck strakes, one neutral-axis web) worked by hand at gross offered "
        "11.000 mm and at two measured lower bounds. At 8.800 mm every member passes the "
        "local thickness screen, but both moduli fall to 0.800 of gross and the web area "
        "to 0.0088 m2 against the required 0.0095 m2, so the global check is RENEW; at 10.300 mm "
        "it is ACCEPT. The percentage-family and incomplete-section refusals are shown. "
        "The review found no status-changing defect; finding F7 records that the 0.9D "
        "deck-zone test rejects a vertical member reaching the deck unless it is zoned deck."
    ),
}, {
    "revision": "F", "date": "2026-12-25",
    "change": (
        "Adds workflow.py: the router run on the revision A CSR plate writes "
        "hull-wastage.json, equal to the assess() result, and hull-wastage.html with eleven "
        "sections; an element ID with markup is written escaped; a second issue into the "
        "same folder and elements given together with elements_csv are refused, and the "
        "first issue's files are left unchanged. The review found no status-changing "
        "defect; finding F8 records that the HTML revision row carries the run date and is "
        "always revision 0, so the analysis bytes differ from day to day."
    ),
}, {
    "revision": "G", "date": "2026-12-25",
    "change": (
        "Adds the stiffened-panel path of buckling.py: the revision C plate field with one "
        "150 mm flat-bar stiffener whose web is a second CSR element (lower bound 8.800 mm), "
        "worked by hand through the plate field, the column check "
        "and the tripping check. At 50 MPa the column mode governs at 0.669 "
        "(ACCEPT); at 90 MPa it governs at 1.204 (RENEW). A fully consumed web, a span "
        "shorter than the spacing and a flat bar with a flange are shown. The review found "
        "no status-changing defect; the tripping length is fixed at the panel span."
    ),
}, {
    "revision": "H", "date": "2026-12-25",
    "change": (
        "Fixes finding F9 (after-merge read of the revision E report): the method text says a "
        "fully consumed member gives RENEW, but global_screen built the member at its 0 mm "
        "lower bound first and raised ValueError, so a reading at or below its uncertainty "
        "crashed the global check. The check now reports RENEW with the consumed members "
        "before any section property. Every number of the check now passes "
        "digitalmodel.common.validate, which also refuses an np.timedelta64 reading that "
        "screen.number accepted. The revision E section with every member read at 0.200 mm is "
        "shown. No status of an input that was accepted before changes."
    ),
}, {
    "revision": "I", "date": "2026-12-26",
    "change": (
        "Fixes finding F8: the router takes the HTML revision row from an optional issue "
        "mapping (revision, ISO date, note) in the configuration. Two runs of the revision A "
        "CSR plate with the same issue give identical HTML bytes, and an issue with a "
        "non-ISO date or an unknown key is refused before any file is written. Without the "
        "mapping the row is still revision 0 dated with the run date. No status changes."
    ),
}, {
    "revision": "J", "date": "2026-12-26",
    "change": "Corrects the governing mode, pitting defaults, lower-bound comparison and survey condition.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py", CORE, PITTING, "buckling.py", TM_CSV, WORKFLOW)] + [
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/naval_architecture/hull_girder_screening.py",
    "src/digitalmodel/structural/structural_analysis/buckling.py",
    "src/digitalmodel/structural/structural_analysis/panel_buckling.py",
    "src/digitalmodel/structural/structural_analysis/plate_metal_loss_ffs.py",
    "src/digitalmodel/asset_integrity/assessment/pitting.py",
    "scripts/reports/build_hull_wastage_screen_module_report.py",
    "tests/reporting/test_hull_wastage_screen_module_report.py",
    "tests/asset_integrity/hull_wastage_screen/test_screen.py",
    "tests/asset_integrity/hull_wastage_screen/test_global_consumed.py",
    "tests/asset_integrity/hull_wastage_screen/test_tm_csv.py",
    "tests/asset_integrity/hull_wastage_screen/test_workflow.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "CSR_SOURCE": ("-", "Citation text: IACS CSR BC&OT, 01 July 2025, Pt 1 Ch 13 Sec 2 [2.1, 2.2]."),
    "Z7_SOURCE": ("-", "Citation text: IACS UR Z7 Rev.21 (2014), 1.2.8."),
    "number": ("Mapping; key; positive flag.", "Finite real value, checked with digitalmodel.common.validate; ValueError for booleans, text, None, NaN, complex, masked or time values (np.timedelta64 included) or a negative (or zero, if positive)."),
    "source": ("Mapping.", "Non-blank source text naming the selected limits; ValueError otherwise."),
    "fraction": ("Mapping; key.", "Value in (0, 1]."),
    "not_evaluated": ("Reason text.", "NOT_EVALUATED record with its reason."),
    "csr_deviations": ("Limits; section block.", "Notes where a selected value differs from the CSR constant (0.5 mm reserve, 0.9 modulus, 0.5 neutral-axis corrosion)."),
    "age_applicability": ("Section block (age [yr], special survey flag).", "Age-threshold status; applicable only above 10 years at a special survey."),
    "thickness_status": ("Lower bound; renewal; monitor boundary [mm].", "RENEW below renewal, MONITOR below the boundary, otherwise ACCEPT; equality judged to 1e-9 relative."),
    "governing_status": ("Statuses.", "First of RENEW, NOT_EVALUATED, MONITOR, ACCEPT present."),
    "decimal": ("Number.", "Decimal of its text form, so 9.0 - 0.5 is exactly 8.5."),
    "lower_bound_mm": ("Measured; uncertainty [mm].", "max(0, measured - uncertainty) [mm]."),
    "local_screen": ("Element; rule family; limits.", "Renewal, monitor boundary, lower bound, margins [mm] and status."),
    "global_screen": ("Section block; elements; local rows; family.", "Hull-girder modulus and neutral-axis area check, CSR family only; RENEW with the consumed members when a member's lower bound is 0 mm."),
    "assess": ("Input mapping (rule family, limits, elements, optional global, buckling, pitting).", "Governing status, verdict, decision and every check."),
}
PITTING_INVENTORY = {
    "pitting_screen": ("Pitting block (source, pit threshold fraction, scattered limit fraction, grids [mm] keyed by element ID); local rows.",
                       "Per-grid pit count, pitted cells, intensity [%], class, grid minimum and its lower bound [mm], status; overall status with missing grids NOT_EVALUATED."),
}
BUCKLING_INVENTORY = {
    "plate_screen": ("Buckling case (source, element ID, length a and width b [mm], sigma_x, sigma_y, tau [MPa], gamma_m, material [MPa, kg/m3, -]); local rows.",
                     "ACCEPT or RENEW with utilization, remaining thickness [mm], retained capacity fraction, basis and limitation; NOT_EVALUATED for transverse or shear load, a lower bound above nominal or a nominal elastic stress above half yield; RENEW for a fully consumed plate. Routes to the stiffened-panel check when a stiffener is given."),
    "buckling_screen": ("A case or a list of cases; local rows.",
                        "The single-case record, or the governing status over all cases with each case marked code_qualified False; NOT_EVALUATED when no case is given."),
}
TM_CSV_INVENTORY = {
    "read_elements_csv": ("Local CSV path; rule family (csr or percentage); optional base directory.",
                          "Elements with float millimetre fields, one per row, and provenance (schema, units mm, SHA-256 of the exact bytes, record count); ValueError naming the CSV row and field for an encoding, header, width, identifier or number defect, or a URL or network-share path."),
}
WORKFLOW_INVENTORY = {
    "router": ("Configuration mapping with a hull_wastage_screen block (the assess() input plus output_dir, or elements_csv in place of elements); optional _config_dir_path or _config_file_path.",
               "The configuration with the result added; writes hull-wastage.json (the result) and hull-wastage.html (the escaped analysis) into a fresh output folder; FileExistsError if either file exists; ValueError if both elements and elements_csv are given."),
}
CSV_HEADER = "id,as_built_mm,measured_mm,uncertainty_mm,corrosion_mm,voluntary_mm"
# [H] synthetic inputs, chosen for clean hand arithmetic; not a vessel or survey.
INPUTS = {
    "csr": {"as_built_mm": 12.0, "corrosion_mm": 3.0, "voluntary_mm": 1.0,
            "measured_mm": 9.0, "uncertainty_mm": 0.2, "reserve_mm": 0.5},
    "z7": {"as_built_mm": 10.0, "renewal_mm": 7.0, "measured_mm": 7.6,
           "uncertainty_mm": 0.1, "substantial_fraction": 0.75},
    "sweep_measured_mm": [7.0, 7.5, 7.75, 8.0, 8.25, 8.5, 8.75, 9.0],
    # Revision B: one CSR element (renewal 8 mm, boundary 8.5 mm) and 4 x 5 grids.
    "pitting": {"representative_mm": 10.0, "rows": 4, "columns": 5,
                "pit_threshold_fraction": 0.9, "scattered_limit_fraction": 0.1,
                # case: [(row, column, reading mm), ...] on a 10.000 mm background
                "cells": {"scattered": [[1, 1, 8.9], [2, 3, 9.0]],
                          "adjacent_at_limit": [[1, 1, 8.9], [1, 2, 8.9]],
                          "diagonal_at_limit": [[0, 0, 8.9], [1, 1, 8.9]],
                          "deep_pit": [[1, 1, 7.9]]},
                "over_nominal_mm": 14.0},
    # Revision C: the CSR plate above (as-built 12 mm, lower bound 8.8 mm), a = 3b.
    "buckling": {"length_mm": 2400.0, "width_mm": 800.0, "gamma_m": 1.15,
                 "sigma_x_accept_mpa": 50.0, "sigma_x_renew_mpa": 90.0,
                 "sigma_y_mpa": 10.0, "tau_mpa": 5.0, "low_yield_mpa": 235.0,
                 "material": {"yield_strength": 355.0, "ultimate_strength": 490.0,
                              "youngs_modulus": 206000.0, "density": 7850.0,
                              "poissons_ratio": 0.3}},
    # Revision E: three members of the CSR element above (gross offered 12 - 1 = 11 mm),
    # depth 2.0 m; [element ID, zone, orientation, span m, centroid z m].
    "global": {"depth_m": 2.0, "modulus_fraction": 0.9, "na_corrosion_fraction": 0.5,
               "age_years": 15.0, "special_survey": True,
               "members": [["bottom", "bottom", "horizontal", 2.0, 0.0],
                           ["deck", "deck", "horizontal", 1.0, 2.0],
                           ["web", "neutral_axis", "vertical", 1.0, 1.0]],
               "renew_measured_mm": 9.0, "accept_measured_mm": 10.5},
    # Revision G: the revision C plate field (a 2400 mm, s 800 mm) with one flat-bar
    # stiffener; its web is a second CSR element with the same reading (8.800 mm).
    "stiffened": {"web_height_mm": 150.0, "sigma_x_accept_mpa": 50.0,
                  "sigma_x_renew_mpa": 90.0, "short_length_mm": 700.0},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")



def csr_case(measured):
    c = INPUTS["csr"]
    return {"rule_family": "csr", "limits": {"reserve_mm": c["reserve_mm"], "source": "[H] synthetic"},
            "elements": [{"id": "plate", "as_built_mm": c["as_built_mm"], "corrosion_mm": c["corrosion_mm"],
                          "voluntary_mm": c["voluntary_mm"], "measured_mm": measured,
                          "uncertainty_mm": c["uncertainty_mm"]}]}


def z7_case(measured):
    z = INPUTS["z7"]
    return {"rule_family": "percentage",
            "limits": {"substantial_fraction": z["substantial_fraction"], "source": "[H] synthetic"},
            "elements": [{"id": "plate", "as_built_mm": z["as_built_mm"], "renewal_mm": z["renewal_mm"],
                          "measured_mm": measured, "uncertainty_mm": z["uncertainty_mm"]}]}


def pitting_grid(cells):
    q = INPUTS["pitting"]
    grid = [[q["representative_mm"]] * q["columns"] for _ in range(q["rows"])]
    for row, column, reading in cells:
        grid[row][column] = reading
    return grid


def pitting_case(grids, measured=None, extra=()):
    q = INPUTS["pitting"]
    case = csr_case(q["representative_mm"] if measured is None else measured)
    for name in extra:
        case["elements"].append({**case["elements"][0], "id": name})
    case["pitting"] = {"source": "[H] synthetic selected fractions",
                       "pit_threshold_fraction": q["pit_threshold_fraction"],
                       "scattered_limit_fraction": q["scattered_limit_fraction"],
                       "grids_mm": grids}
    return case


def calculate_pitting():
    """Call assess() with a pitting block for each hand-worked grid."""
    from digitalmodel.hull_wastage_screen.screen import assess

    q = INPUTS["pitting"]
    cases = {name: assess(pitting_case({"plate": pitting_grid(cells)}))["checks"]["pitting"]["fields"]["plate"]
             for name, cells in q["cells"].items()}
    missing = assess(pitting_case({"plate": pitting_grid(q["cells"]["scattered"])},
                                  extra=("q",)))["checks"]["pitting"]
    high = q["over_nominal_mm"]
    over = pitting_case({"plate": [[high] * 2] * 2}, measured=high)
    over["buckling"] = {"source": "[H] synthetic", "element_id": "plate", "length_mm": 2400.0,
                        "width_mm": 800.0, "sigma_x_mpa": 100.0, "sigma_y_mpa": 0.0,
                        "tau_mpa": 0.0, "gamma_m": 1.15,
                        "material": {"yield_strength": 235.0, "ultimate_strength": 400.0,
                                     "youngs_modulus": 206000.0, "density": 7850.0,
                                     "poissons_ratio": 0.3}}
    result = assess(over)
    return {"cases": cases,
            "missing_grid": {"status": missing["status"], "missing_grids": missing["missing_grids"]},
            "over_nominal": {"local": result["elements"][0]["status"],
                             "buckling": result["checks"]["buckling"]["status"],
                             "pitting": result["checks"]["pitting"]["status"]}}


def buckling_case(**change):
    q = INPUTS["buckling"]
    case = {"source": "[H] synthetic", "element_id": "plate", "length_mm": q["length_mm"],
            "width_mm": q["width_mm"], "sigma_x_mpa": q["sigma_x_accept_mpa"], "sigma_y_mpa": 0.0,
            "tau_mpa": 0.0, "gamma_m": q["gamma_m"], "material": dict(q["material"])}
    return {**case, **change}


def calculate_buckling():
    """Call assess() with a buckling block for each hand-worked case."""
    from digitalmodel.hull_wastage_screen.screen import assess

    q = INPUTS["buckling"]

    def run(block):
        case = csr_case(INPUTS["csr"]["measured_mm"])
        case["buckling"] = block
        return assess(case)

    accept = run(buckling_case())
    renew = buckling_case(sigma_x_mpa=q["sigma_x_renew_mpa"])
    low = buckling_case(material={**q["material"], "yield_strength": q["low_yield_mpa"]})
    out = {"accept": accept["checks"]["buckling"],
           "renew": run(renew)["checks"]["buckling"],
           "inelastic_nominal": run(low)["checks"]["buckling"],
           "transverse": run(buckling_case(sigma_y_mpa=q["sigma_y_mpa"]))["checks"]["buckling"],
           "shear": run(buckling_case(tau_mpa=q["tau_mpa"]))["checks"]["buckling"],
           "combined": run([buckling_case(), renew])["checks"]["buckling"],
           "overall_with_accept": accept["status"]}
    # Compression at utilization 1: the API utilization is linear in sigma_x.
    out["limit_stress_mpa"] = q["sigma_x_accept_mpa"] / out["accept"]["utilization"]
    return out


def stiffened_case(sigma_x, web_measured=None, **change):
    """The revision C plate with a flat-bar stiffener whose web is element 'web'."""
    case = csr_case(INPUTS["csr"]["measured_mm"])
    web = {**case["elements"][0], "id": "web"}
    if web_measured is not None:
        web["measured_mm"] = web_measured
    case["elements"].append(web)
    stiffener = {"section_type": "flatbar", "web_height_mm": INPUTS["stiffened"]["web_height_mm"],
                 "web_element_id": "web"}
    case["buckling"] = buckling_case(sigma_x_mpa=sigma_x, stiffener=stiffener, **change)
    return case


def calculate_stiffened():
    """Call assess() on the revision G stiffened panel: two stresses, three edge cases."""
    from digitalmodel.hull_wastage_screen.screen import assess

    k = INPUTS["stiffened"]
    check = lambda case: assess(case)["checks"]["buckling"]
    flanged = stiffened_case(k["sigma_x_accept_mpa"])
    flanged["buckling"]["stiffener"]["flange_width_mm"] = 100.0
    try:
        assess(flanged)
    except ValueError as error:
        flange_refusal = str(error)
    else:
        raise RuntimeError("a flat bar with a flange was not refused")
    return {"accept": check(stiffened_case(k["sigma_x_accept_mpa"])),
            "renew": check(stiffened_case(k["sigma_x_renew_mpa"])),
            "consumed_web": {key: value for key, value in check(stiffened_case(
                k["sigma_x_accept_mpa"], web_measured=0.2)).items() if key in ("status", "reason")},
            "short_span": check(stiffened_case(k["sigma_x_accept_mpa"], length_mm=k["short_length_mm"])),
            "flatbar_flange_refusal": flange_refusal}


def global_case(measured, family="csr", complete=True):
    """The revision E section: each member is one CSR element at the same reading."""
    c, q = INPUTS["csr"], INPUTS["global"]
    case = csr_case(measured)
    plate = case["elements"][0]
    case["elements"] = [{**plate, "id": m[0]} for m in q["members"]]
    case["global"] = {
        "complete_section": complete, "depth_m": q["depth_m"],
        "modulus_fraction": q["modulus_fraction"], "na_corrosion_fraction": q["na_corrosion_fraction"],
        "age_years": q["age_years"], "special_survey": q["special_survey"],
        "source": "[H] synthetic section; fractions as the module states CSR Ch13 Sec2 [2.2.2]",
        "members": [{"element_id": key, "zone": zone, "orientation": orientation, "span_m": span,
                     "z_m": z, "gross_offered_mm": c["as_built_mm"] - c["voluntary_mm"]}
                    for key, zone, orientation, span, z in q["members"]]}
    if family != "csr":
        z = INPUTS["z7"]
        case["rule_family"] = "percentage"
        case["limits"] = {"substantial_fraction": z["substantial_fraction"], "source": "[H] synthetic"}
        for element in case["elements"]:
            element.pop("corrosion_mm")
            element.pop("voluntary_mm")
            element["renewal_mm"] = c["as_built_mm"] - c["corrosion_mm"] - c["voluntary_mm"]
    return case


def calculate_global():
    """Call assess() with the revision E section at two readings and two refusals."""
    from digitalmodel.hull_wastage_screen.screen import assess

    q = INPUTS["global"]
    renew = assess(global_case(q["renew_measured_mm"]))
    accept = assess(global_case(q["accept_measured_mm"]))
    full_depth = global_case(q["renew_measured_mm"])
    web = full_depth["global"]["members"][2]
    web["span_m"], web["z_m"] = q["depth_m"], q["depth_m"] / 2
    try:
        assess(full_depth)
    except ValueError as error:
        full_depth_refusal = str(error)
    else:
        raise RuntimeError("a full-depth neutral-axis web was not refused")
    return {"renew": renew["checks"]["global"], "accept": accept["checks"]["global"],
            "full_depth_web_refusal": full_depth_refusal,
            "renew_local_status": governing_local(renew["elements"]),
            "accept_local_status": governing_local(accept["elements"]),
            "percentage_family": assess(global_case(q["renew_measured_mm"], "percentage"))["checks"]["global"],
            "incomplete_section": assess(global_case(q["renew_measured_mm"], complete=False))["checks"]["global"],
            "consumed_section": {key: value for key, value in assess(global_case(
                INPUTS["csr"]["uncertainty_mm"]))["checks"]["global"].items()
                if key in ("status", "reason", "consumed_members")}}


def governing_local(elements):
    """Worst element status; every member is the same plate, so they agree."""
    statuses = {e["status"] for e in elements}
    if len(statuses) != 1:
        raise RuntimeError(f"section members disagree: {sorted(statuses)}")
    return statuses.pop()


def calculate_csv():
    """Read the revision A CSR plate from a one-row CSV and record four refusals."""
    from digitalmodel.hull_wastage_screen.screen import assess
    from digitalmodel.hull_wastage_screen.tm_csv import read_elements_csv

    c = INPUTS["csr"]
    row = (f"plate,{c['as_built_mm']:.3f},{c['measured_mm']:.3f},{c['uncertainty_mm']:.3f},"
           f"{c['corrosion_mm']:.3f},{c['voluntary_mm']:.3f}")
    text = f"{CSV_HEADER}\n{row}\n"
    cases = {"whitespace_id": text + row.replace("plate", " plate", 1) + "\n",
             "comma_decimal": text.replace("9.000", '"9,000"'),
             "inch_header": text.replace("measured_mm", "measured_in"),
             "duplicate_id": text + row + "\n"}
    with tempfile.TemporaryDirectory() as folder:
        path = Path(folder) / "elements.csv"
        path.write_bytes(text.encode("utf-8"))
        imported = read_elements_csv(path, "csr")
        refusals = {}
        for name, bad in cases.items():
            path.write_bytes(bad.encode("utf-8"))
            try:
                read_elements_csv(path, "csr")
            except ValueError as error:
                refusals[name] = str(error)
            else:
                raise RuntimeError(f"CSV case {name} was not refused")
    case = csr_case(c["measured_mm"])
    case["elements"] = imported["elements"]
    return {"text": text, "elements": imported["elements"], "provenance": imported["provenance"],
            "imported_element": assess(case)["elements"][0], "refusals": refusals}


def calculate_workflow():
    """Run workflow.router on the revision A CSR plate in fresh folders (revisions F, I).

    Without an issue mapping the HTML carries the run date, so only date-independent
    facts are recorded for that run; the configured-issue runs are compared byte for byte.
    """
    from digitalmodel.hull_wastage_screen.screen import assess
    from digitalmodel.hull_wastage_screen.workflow import router

    def config(folder, case):
        return {"_config_dir_path": str(folder), "hull_wastage_screen": {**case, "output_dir": "out"}}

    case = csr_case(INPUTS["csr"]["measured_mm"])
    with tempfile.TemporaryDirectory() as folder:
        folder = Path(folder)
        result = router(config(folder, case))["hull_wastage_screen"]["result"]
        out = folder / "out"
        files = sorted(p.name for p in out.iterdir())
        saved = json.loads((out / "hull-wastage.json").read_text(encoding="utf-8"))
        page = (out / "hull-wastage.html").read_text(encoding="utf-8")
        before = {name: (out / name).read_bytes() for name in files}
        try:
            router(config(folder, case))
        except FileExistsError as error:
            reissue = str(error)
        else:
            raise RuntimeError("a second issue into the same folder was not refused")
        unchanged = before == {name: (out / name).read_bytes() for name in files}
        both = config(folder / "both", case)
        both["hull_wastage_screen"]["elements_csv"] = "elements.csv"
        try:
            router(both)
        except ValueError as error:
            both_refusal = str(error)
        else:
            raise RuntimeError("elements and elements_csv together were not refused")
        marked = csr_case(INPUTS["csr"]["measured_mm"])
        marked["elements"][0]["id"] = "<b>plate</b>"
        router(config(folder / "marked", marked))
        marked_page = (folder / "marked" / "out" / "hull-wastage.html").read_text(encoding="utf-8")
        issue = {"revision": "G", "date": "2026-12-25", "note": "Re-issue with a configured revision."}
        issued = []
        for name in ("issued-1", "issued-2"):
            cfg = config(folder / name, case)
            cfg["hull_wastage_screen"]["issue"] = dict(issue)
            router(cfg)
            issued.append((folder / name / "out" / "hull-wastage.html").read_bytes())
        bad = config(folder / "bad-date", case)
        bad["hull_wastage_screen"]["issue"] = {**issue, "date": "25/12/2026"}
        try:
            router(bad)
        except ValueError as error:
            bad_date_refusal = str(error)
        else:
            raise RuntimeError("a non-ISO issue date was not refused")
        bad_date_wrote = (folder / "bad-date" / "out").exists() and any((folder / "bad-date" / "out").iterdir())
    history = page.split("<h2>Revision history</h2>", 1)[1]
    issued_history = issued[0].decode("utf-8").split("<h2>Revision history</h2>", 1)[1]
    return {
        "files": files,
        "saved_equals_assess": saved == result == assess(csr_case(INPUTS["csr"]["measured_mm"])),
        "element_status": result["elements"][0]["status"],
        "lower_bound_mm": result["elements"][0]["lower_bound_mm"],
        "status": result["status"],
        "verdict": result["verdict"],
        "html_sections": re.findall(r"<h2>(.*?)</h2>", page),
        "html_has_verdict": f"<strong>{html.escape(result['verdict'])}</strong>" in page,
        "escaped_id": {"escaped": "&lt;b&gt;plate&lt;/b&gt;" in marked_page,
                       "raw": "<b>plate</b>" in marked_page},
        "revision_rows": history.count("<tr><td>"),
        "revision_row_dated": re.search(r"<tr><td>0</td><td>\d{4}-\d{2}-\d{2}</td>", history) is not None,
        "reissue_refusal": reissue,
        "reissue_left_files_unchanged": unchanged,
        "both_inputs_refusal": both_refusal,
        "configured_issue": issue,
        "configured_row": "<tr><td>G</td><td>2026-12-25</td><td>Re-issue with a configured revision.</td></tr>" in issued_history,
        "configured_runs_identical": issued[0] == issued[1],
        "bad_date_refusal": bad_date_refusal,
        "bad_date_wrote_files": bad_date_wrote,
    }


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.hull_wastage_screen.screen import assess

    i = INPUTS
    csr = assess(csr_case(i["csr"]["measured_mm"]))
    z7 = assess(z7_case(i["z7"]["measured_mm"]))
    keep = ("status", "governing", "verdict", "decision")
    return {
        "inputs": i,
        "worked": {
            "csr_element": csr["elements"][0], "csr_decision": {k: csr[k] for k in keep},
            "z7_element": z7["elements"][0], "z7_decision": {k: z7[k] for k in keep},
            "missing_checks": {k: csr["checks"][k]["status"] for k in ("global", "buckling", "pitting")},
        },
        "sweep": [{"measured_mm": m,
                   "csr_status": assess(csr_case(m))["elements"][0]["status"],
                   "z7_status": assess(z7_case(m))["elements"][0]["status"]}
                  for m in i["sweep_measured_mm"]],
        "pitting": calculate_pitting(),
        "buckling": calculate_buckling(),
        "csv": calculate_csv(),
        "global": calculate_global(),
        "workflow": calculate_workflow(),
        "stiffened": calculate_stiffened(),
    }


def public_names(module=CORE):
    """Module-level public names defined in a package module, in file order."""
    tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            found = [node.name]
        elif isinstance(node, ast.Assign):
            found = [t.id for t in node.targets if isinstance(t, ast.Name)]
        else:
            found = []
        names += [n for n in found if not n.startswith("_")]
    return names


def inventory_rows(module=CORE, inventory=INVENTORY):
    """Bind the inventory to the public names the module defines."""
    names = public_names(module)
    if set(names) != set(inventory):
        raise ValueError(f"Public API inventory has drifted from {module}")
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
    c, z = i["csr"], i["z7"]
    ce, ze = w["csr_element"], w["z7_element"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)

    def element_row(name, e):
        return (f"<tr><td>{name}</td><td>{e['as_built_mm']:.3f}</td><td>{e['measured_mm']:.3f}</td>"
                f"<td>{e['lower_bound_mm']:.3f}</td><td>{e['renewal_mm']:.3f}</td>"
                f"<td>{e['monitor_boundary_mm']:.3f}</td><td>{e['allowable_margin_mm']:.3f}</td>"
                f"<td>{e['renewal_margin_mm']:.3f}</td><td>{esc(e['status'])}</td></tr>")
    sweep_rows = "".join(
        f"<tr><td>{p['measured_mm']:.3f}</td><td>{esc(p['csr_status'])}</td><td>{esc(p['z7_status'])}</td></tr>"
        for p in data["sweep"])
    missing = ", ".join(f"{k} {v}" for k, v in w["missing_checks"].items())
    cd, zd = w["csr_decision"], w["z7_decision"]
    q, pc = i["pitting"], data["pitting"]
    pf = pc["cases"]
    labels = {"scattered": "1 cell at 8.900 mm, 1 cell at 9.000 mm",
              "adjacent_at_limit": "2 side-by-side cells at 8.900 mm",
              "diagonal_at_limit": "2 corner-touching cells at 8.900 mm",
              "deep_pit": "1 cell at 7.900 mm"}
    pit_rows = "".join(
        f"<tr><td>{esc(labels[n])}</td><td>{f['pit_count']}</td><td>{f['pitted_cells']} of {f['total_cells']}</td>"
        f"<td>{f['intensity_percent']:.1f}</td><td>{esc(f['intensity_class'])}</td><td>{f['minimum_mm']:.3f}</td>"
        f"<td>{f['lower_bound_mm']:.3f}</td><td>{esc(f['status'])}</td></tr>" for n, f in pf.items())
    on = pc["over_nominal"]
    bq, bk = i["buckling"], data["buckling"]
    ba, br = bk["accept"], bk["renew"]
    bm = bq["material"]
    combined = ", ".join(esc(r["status"]) for r in bk["combined"]["cases"])
    buckling_rows = "".join(
        f"<tr><td>{esc(label)}</td><td>{esc(r['status'])}</td><td>{esc(r.get('reason', r.get('basis', '')))}</td></tr>"
        for label, r in (("Compression 50 MPa", ba), ("Compression 90 MPa", br),
                         ("Yield 235 MPa, compression 50 MPa", bk["inelastic_nominal"]),
                         ("Transverse 10 MPa added", bk["transverse"]),
                         ("Shear 5 MPa added", bk["shear"])))
    cv = data["csv"]
    refusal_labels = (("whitespace_id", "Second row with ID ' plate' (F6)"),
                      ("comma_decimal", "Reading written \"9,000\""),
                      ("inch_header", "Column measured_in instead of measured_mm"),
                      ("duplicate_id", "Second row with ID 'plate'"))
    refusal_rows = "".join(
        f"<tr><td>{esc(label)}</td><td><code>{esc(cv['refusals'][key])}</code></td></tr>"
        for key, label in refusal_labels)
    gq, gl = i["global"], data["global"]
    wf = data["workflow"]
    gr, ga = gl["renew"], gl["accept"]
    gg = gr["gross"]
    member_rows = "".join(
        f"<tr><td>{esc(key)}</td><td>{esc(zone)}</td><td>{esc(orientation)}</td><td>{span:.3f}</td><td>{z:.3f}</td></tr>"
        for key, zone, orientation, span, z in gq["members"])

    def global_row(label, lower, r):
        m = r["measured"]
        return (f"<tr><td>{esc(label)}</td><td>{lower:.3f}</td><td>{m['area_m2']:.4f}</td>"
                f"<td>{m['neutral_axis_m']:.3f}</td><td>{m['inertia_m4']:.6f}</td>"
                f"<td>{m['sm_deck_m3']:.6f}</td><td>{m['sm_keel_m3']:.6f}</td>"
                f"<td>{r['modulus_ratios']['sm_deck_m3']:.3f}</td><td>{r['na_area_m2']:.4f}</td>"
                f"<td>{esc(r['status'])}</td></tr>")
    global_rows = (
        f"<tr><td>Gross offered</td><td>11.000</td><td>{gg['area_m2']:.4f}</td><td>{gg['neutral_axis_m']:.3f}</td>"
        f"<td>{gg['inertia_m4']:.6f}</td><td>{gg['sm_deck_m3']:.6f}</td><td>{gg['sm_keel_m3']:.6f}</td>"
        f"<td>1.000</td><td>{gr['na_required_m2']:.4f} required</td><td>-</td></tr>"
        + global_row(f"Reading {gq['renew_measured_mm']:.3f} mm", 8.8, gr)
        + global_row(f"Reading {gq['accept_measured_mm']:.3f} mm", 10.3, ga))
    kq, kd = i["stiffened"], data["stiffened"]
    ka, kr = kd["accept"], kd["renew"]
    stiffened_rows = "".join(
        f"<tr><td>{esc(label)}</td><td>{r['plate_utilization']:.3f}</td><td>{r['column_utilization']:.3f}</td>"
        f"<td>{r['torsional_utilization']:.3f}</td><td>{esc(r['governing_mode'])}</td><td>{r['utilization']:.3f}</td>"
        f"<td>{r['capacity_retained_fraction']:.3f}</td><td>{esc(r['status'])}</td></tr>"
        for label, r in ((f"Compression {kq['sigma_x_accept_mpa']:.1f} MPa", ka),
                         (f"Compression {kq['sigma_x_renew_mpa']:.1f} MPa", kr)))
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Hull wastage screen module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Hull wastage screen module report</h1>
<p>Plate thickness screen against IACS CSR BC&amp;OT renewal criteria and the IACS UR Z7 percentage alternative, the governing decision, the pitting-intensity screen, the plate and stiffened-panel buckling screens, the CSV reader, the hull-girder global check and the offline workflow; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 12.000 mm plate with a 3.000 mm corrosion addition and a 1.000 mm voluntary addition, the CSR BC&amp;OT renewal thickness is {ce['renewal_mm']:.3f} mm and the substantial-corrosion boundary {ce['monitor_boundary_mm']:.3f} mm; a 9.000 mm reading with 0.200 mm uncertainty gives a lower bound of {ce['lower_bound_mm']:.3f} mm, status {esc(ce['status'])}, {ce['renewal_margin_mm']:.3f} mm above renewal [H, S]. For a 10.000 mm plate with a 7.000 mm renewal thickness, the UR Z7 75 % boundary is {ze['monitor_boundary_mm']:.3f} mm; a 7.600 mm reading with 0.100 mm uncertainty gives {ze['lower_bound_mm']:.3f} mm, status {esc(ze['status'])} [H, S]. Each value equals the hand arithmetic of section 5. With elements only, the overall status is {esc(cd['status'])} ({missing}); a thickness pass alone does not clear the structure.</p>
<p>Revision C adds the unstiffened plate path of <code>buckling.py</code>. The same CSR plate, 2400 &times; 800 mm, simply supported, under uniform longitudinal compression with &gamma;<sub>M</sub> = {bq['gamma_m']:.2f}, has an elastic buckling stress of 90.113 MPa at its 8.800 mm lower bound. At 50 MPa the utilization is {ba['utilization']:.3f}, status {esc(ba['status'])}; at 90 MPa it is {br['utilization']:.3f}, status {esc(br['status'])}; the limit is {bk['limit_stress_mpa']:.3f} MPa. The plate keeps {ba['capacity_retained_fraction']:.3f} of its as-built capacity [H, S]. Transverse load, shear and a nominal plate past half yield return NOT_EVALUATED. With the 50 MPa case accepted, the overall status stays {esc(bk['overall_with_accept'])}, because the global and pitting checks are missing.</p>
<p>Revision B adds the pitting-intensity screen of <code>pitting.py</code>. On a 20-cell grid with a 10.000 mm representative reading and a selected pit threshold of 0.9, a cell is a pit below {pf['scattered']['threshold_mm']:.3f} mm. One pit cell gives {pf['scattered']['intensity_percent']:.1f} % intensity, class {esc(pf['scattered']['intensity_class'])}, status {esc(pf['scattered']['status'])}. Two pit cells reach the selected 10 % limit, and the status becomes {esc(pf['adjacent_at_limit']['status'])} whether the cells form one pit or two. A 7.900 mm pit gives a lower bound of {pf['deep_pit']['lower_bound_mm']:.3f} mm, below the 8.000 mm renewal thickness, so {esc(pf['deep_pit']['status'])} [H, S]. Each value equals the hand count of section 5.</p>
<p>Revision D adds the CSV reader <code>tm_csv.py</code>. The CSR plate above, written as one CSV row, reads back as the same six millimetre values with record count {cv['provenance']['record_count']} and the SHA-256 of the exact file bytes. The imported element screens as the inline one: lower bound {cv['imported_element']['lower_bound_mm']:.3f} mm, status {esc(cv['imported_element']['status'])} [H, S]. Finding F6 is fixed in this revision: an ID with surrounding whitespace was accepted, so <code>plate</code> and <code> plate</code> were screened as two elements. The reader and <code>assess</code> now refuse such an ID.</p>
<p>Revision E works the global check of <code>global_screen</code> by hand. Three members of the CSR plate above (a 2.000 m bottom strake, a 1.000 m deck strake and a 1.000 m neutral-axis web, depth 2.000 m) have gross offered thickness 11.000 mm. At the 8.800 mm lower bound each member passes the local thickness screen ({esc(gl['renew_local_status'])}), but the deck and bottom moduli are {gr['modulus_ratios']['sm_deck_m3']:.3f} of gross against the selected 0.9, and the web area is {gr['na_area_m2']:.4f} m<sup>2</sup> against the required {gr['na_required_m2']:.4f} m<sup>2</sup>, so the global check is {esc(gr['status'])}. At a 10.300 mm lower bound the ratio is {ga['modulus_ratios']['sm_keel_m3']:.3f} and the web area {ga['na_area_m2']:.4f} m<sup>2</sup>, so it is {esc(ga['status'])} [H, S]. A thickness pass on every member does not clear the hull girder.</p>
<p>Revision F adds the offline workflow <code>workflow.py</code>. Run on the CSR plate above, <code>router</code> writes {esc(", ".join(wf['files']))} into a fresh folder. The JSON file equals the <code>assess</code> result (lower bound {wf['lower_bound_mm']:.3f} mm, element {esc(wf['element_status'])}, overall {esc(wf['status'])}), and the HTML file holds {len(wf['html_sections'])} sections. A second issue into the same folder is refused and leaves the first issue's files unchanged [S].</p>
<p>Revision G adds the stiffened-panel path of <code>buckling.py</code>. The revision C plate field carries one {kq['web_height_mm']:.0f} mm flat-bar stiffener whose web is a second CSR element read at the same 8.800 mm lower bound. At {kq['sigma_x_accept_mpa']:.1f} MPa the plate field gives {ka['plate_utilization']:.3f}, the column check {ka['column_utilization']:.3f} and the tripping check {ka['torsional_utilization']:.3f}; the column mode governs and the panel is {esc(ka['status'])}. At {kq['sigma_x_renew_mpa']:.1f} MPa the column mode gives {kr['column_utilization']:.3f}, above 1.000, so {esc(kr['status'])}. The flat bar’s torsional strength of 204.609 MPa reduces the stiffener-side column strength to 160.483 MPa. The column check reaches unity while the separate tripping check remains below unity. Column buckling governs at 74.761 MPa (625005 N divided by 8360 mm²); tripping utilization is 0.319 at that load. Each utilization is worked by hand in section 5 and Table 12.</p>
<p>No status of a valid input changes. Six open findings and three fixed findings are in section 8; revision B corrects the statement in F1 about the pitting check, revision C adds F5, revision D adds F6, fixed, revision E adds F7, revision F adds F8, revision H fixes F9 and revision I fixes F8. The CSR and UR Z7 clause references are as the module states them; the 0.5 mm reserve and the 75 % fraction are inputs the caller selects, or opt-in defaults, and are not verified here against the publisher copies.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> screens hull-structure wastage from representative thickness readings: a local thickness screen, a hull-girder modulus and neutral-axis area check, plate and stiffened-panel buckling, a pitting-intensity screen, a CSV reader and an offline HTML workflow [S]. This report covers the core, <code>screen.py</code>: the local thickness screen, the opt-in defaults and the governing decision. Revision B adds <code>pitting.py</code>. Revision C adds the unstiffened plate path of <code>buckling.py</code> (<code>plate_screen</code> without a stiffener, and <code>buckling_screen</code>). Revision D adds <code>tm_csv.py</code>. Revision E works the global check (<code>global_screen</code>) on a three-member section. Revision F adds <code>workflow.py</code>, and revision G fixes its finding F8. The stiffened-panel path of <code>buckling.py</code> is listed on issue #7120 as a follow-up report.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. No value is added by this report.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>CSR plate: as-built; corrosion addition; voluntary addition</td><td>{c['as_built_mm']:.3f}; {c['corrosion_mm']:.3f}; {c['voluntary_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>CSR reading; uncertainty</td><td>{c['measured_mm']:.3f}; {c['uncertainty_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>CSR substantial-corrosion reserve</td><td>{c['reserve_mm']:.3f}</td><td>mm</td><td>[S] CSR BC&amp;OT Pt 1 Ch 13 Sec 2, Symbols, as the module states; selected input</td></tr>
<tr><td>UR Z7 plate: as-built; renewal thickness</td><td>{z['as_built_mm']:.3f}; {z['renewal_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>UR Z7 reading; uncertainty</td><td>{z['measured_mm']:.3f}; {z['uncertainty_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>UR Z7 substantial-corrosion fraction of the allowable margin</td><td>{z['substantial_fraction']:.2f}</td><td>-</td><td>[S] IACS UR Z7 Rev.21 (2014) 1.2.8, as the module states; selected input</td></tr>
<tr><td>Pitting: representative reading; background cell reading</td><td>{q['representative_mm']:.3f}; {q['representative_mm']:.3f}</td><td>mm</td><td>[H]; the CSR plate above, renewal 8.000 mm, boundary 8.500 mm, u = 0.200 mm</td></tr>
<tr><td>Pitting grid: rows &times; columns of equal-area cells</td><td>{q['rows']} &times; {q['columns']}</td><td>-</td><td>[H]</td></tr>
<tr><td>Pit threshold fraction of the representative reading; scattered-pitting limit fraction</td><td>{q['pit_threshold_fraction']:.2f}; {q['scattered_limit_fraction']:.2f}</td><td>-</td><td>[H] selected inputs; with <code>use_defaults=true</code>, omitted fractions take defaults of 0.90 and 0.20. Two pits in 20 cells pass the default scattered limit but reach the selected 0.10 limit (NOT_EVALUATED). Neither is a value taken from IACS Rec. 84 or UR Z10.4</td></tr>
<tr><td>Buckling plate: length a; width b (stiffener spacing)</td><td>{bq['length_mm']:.1f}; {bq['width_mm']:.1f}</td><td>mm</td><td>[H]; plate thickness from the CSR element above</td></tr>
<tr><td>Steel: yield; ultimate; Young's modulus; Poisson's ratio</td><td>{bm['yield_strength']:.1f}; {bm['ultimate_strength']:.1f}; {bm['youngs_modulus']:.1f}; {bm['poissons_ratio']:.2f}</td><td>MPa; MPa; MPa; -</td><td>[H] synthetic values; the module asks the caller for each</td></tr>
<tr><td>Longitudinal compression: accepted case; renewal case; transverse; shear</td><td>{bq['sigma_x_accept_mpa']:.1f}; {bq['sigma_x_renew_mpa']:.1f}; {bq['sigma_y_mpa']:.1f}; {bq['tau_mpa']:.1f}</td><td>MPa</td><td>[H]</td></tr>
<tr><td>Global section: depth D; members as Table 8</td><td>{gq['depth_m']:.3f}</td><td>m</td><td>[H]; every member is the CSR plate above, gross offered 12.000 - 1.000 = 11.000 mm</td></tr>
<tr><td>Global readings: RENEW case; ACCEPT case (u = 0.200 mm)</td><td>{gq['renew_measured_mm']:.3f}; {gq['accept_measured_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Modulus fraction; neutral-axis corrosion fraction</td><td>{gq['modulus_fraction']:.2f}; {gq['na_corrosion_fraction']:.2f}</td><td>-</td><td>[S] CSR BC&amp;OT Pt 1 Ch 13 Sec 2 [2.2.2 a, b], as the module states; selected inputs, not checked here against the publisher copy</td></tr>
<tr><td>Ship age; special survey</td><td>{gq['age_years']:.1f}; {gq['special_survey']}</td><td>yr; -</td><td>[H]</td></tr>
<tr><td>Stiffened panel: flat-bar web height; web reading (element web); compression accepted; renewal</td><td>{kq['web_height_mm']:.1f}; 9.000; {kq['sigma_x_accept_mpa']:.1f}; {kq['sigma_x_renew_mpa']:.1f}</td><td>mm; mm; MPa; MPa</td><td>[H]; plate field, steel and &gamma;<sub>M</sub> as the plate buckling rows; tripping length l<sub>T</sub> = span a</td></tr>
<tr><td>Material factor &gamma;<sub>M</sub>; low-yield case</td><td>{bq['gamma_m']:.2f}; {bq['low_yield_mpa']:.1f}</td><td>-; MPa</td><td>[H] selected input; the module holds no default</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Lower bound t<sub>lb</sub> = max(0, t<sub>m</sub> - u). CSR (Pt 1 Ch 13 Sec 2 [2.1.1, 2.1.3]): t<sub>ren</sub> = t<sub>as-built</sub> - t<sub>c</sub> - t<sub>vol</sub>; boundary t<sub>ren</sub> + reserve. UR Z7 1.2.8: boundary t<sub>as-built</sub> - f (t<sub>as-built</sub> - t<sub>ren</sub>). Status RENEW if t<sub>lb</sub> &lt; t<sub>ren</sub>, MONITOR if t<sub>lb</sub> &lt; boundary, otherwise ACCEPT; equality is judged to 1e-9 relative and passes. Subtractions use decimal arithmetic so that a decimal boundary is kept exactly. The overall status is the first of RENEW, NOT_EVALUATED, MONITOR, ACCEPT across the elements, global, survey, buckling and pitting checks. The CSR global check requires a special survey and age over 10 years for applicability. Missing checks or unmet survey conditions contribute NOT_EVALUATED [S].</p>
<p><b>Pitting (revision B).</b> For each grid the cutoff is t<sub>rep</sub> &times; f<sub>pit</sub> in decimal arithmetic, where t<sub>rep</sub> is the element's representative reading, not its as-built thickness, so uniform general corrosion does not turn every cell into a pit. A cell is a pit candidate below the cutoff; a reading equal to the cutoff is not a pit. Pit candidates that share a side form one pit (4-connectivity); cells that touch only at a corner are two pits. Intensity is pitted cells over valid cells, so it assumes equal-area cells. The class is NONE at 0 %, SCATTERED below the limit and AT_OR_ABOVE_LIMIT at or above it. The grid minimum less the element's uncertainty is screened against the general renewal thickness and boundary, without local pit credit. At or above the limit, any status other than RENEW becomes NOT_EVALUATED, for survey review. An element without a grid makes the pitting check NOT_EVALUATED [S].</p>
<p><b>Plate buckling (revision C).</b> &sigma;<sub>e</sub> = k &pi;<sup>2</sup> E / (12 (1 - &nu;<sup>2</sup>)) (t/b)<sup>2</sup>, with k = 4 for a/b &ge; 1 and k = (a/b + b/a)<sup>2</sup> below, simply supported under uniform compression parallel to a (NACA TN 3781, as the module states). The screen first evaluates &sigma;<sub>e</sub> at the as-built thickness; above 0.5 f<sub>y</sub> it returns NOT_EVALUATED, so only the elastic branch of the Johnson-Ostenfeld correction is used, and &sigma;<sub>cr</sub> = &sigma;<sub>e</sub>. The check is then re-run at the element's lower bound t<sub>lb</sub>: u = &sigma;<sub>x</sub> &gamma;<sub>M</sub> / &sigma;<sub>cr</sub>(t<sub>lb</sub>), ACCEPT when u &le; 1 (equality to 1e-9 relative), otherwise RENEW. The retained fraction is &sigma;<sub>cr</sub>(t<sub>lb</sub>) / &sigma;<sub>cr</sub>(t<sub>as-built</sub>) = (t<sub>lb</sub> / t<sub>as-built</sub>)<sup>2</sup> on this branch. Nonzero &sigma;<sub>y</sub> or &tau;, or a lower bound above as-built thickness, gives NOT_EVALUATED; a lower bound of zero gives RENEW. A list of cases takes the governing status [S].</p>
<p><b>Stiffened panel (revision G).</b> A <code>stiffener</code> block (flatbar or tee) routes the case to <code>StiffenedPanelBucklingAnalyzer.check_panel</code>, with the plate, web and, for a tee, flange each a distinct measured element. A member with lower bound zero gives RENEW; a member whose lower bound exceeds nominal or a span shorter than the spacing gives NOT_EVALUATED. A column load at or above the Euler load gives RENEW. The DNV-RP-C201 October 2010 clause and equation numbers are assumed pending publisher verification. Three modes are screened at the lower bounds and the largest governs: the plate field between stiffeners (as revision C), the continuous stiffener with its effective plate flange as a beam-column (DNV-RP-C201, October 2010, Sec. 7.7.1, Eq. 7.50 to 7.53 with no lateral pressure and no shear, so u = max(N<sub>Sd</sub>/N<sub>ks,Rd</sub>, N<sub>Sd</sub>/N<sub>kp,Rd</sub>)), and stiffener tripping (Sec. 7.5.2, &beta; from Eq. 7.35). The retained fraction is the governing utilization at nominal thickness over the one at the lower bound [S].</p>
<p><b>CSV reader (revision D).</b> The file is read as exact bytes and decoded as UTF-8, with an optional byte-order mark. The header must hold exactly the common columns (id, as_built_mm, measured_mm, uncertainty_mm) and the family columns (CSR: corrosion_mm, voluntary_mm; percentage: renewal_mm), in any order. Each row is one representative element, and every row must be as wide as the header. An ID must be non-empty, unique and free of surrounding whitespace. Each number must be a finite decimal with a dot separator, and it is then checked as the inline input is. No unit conversion, averaging, zone assignment or limit inference is performed. The provenance holds the SHA-256 of the bytes, not the path [S].</p>
<p><b>Global check (revision E).</b> CSR family only, and only for a section block marked complete; otherwise NOT_EVALUATED. Each member names one element, its zone (deck, bottom, neutral_axis or other), orientation, span s [m] and centroid height z [m]. The supplied gross offered thickness must equal as-built less voluntary addition (CSR Pt 1 Ch 3 Sec 2 [1.2.2], as the module states). A horizontal member is a strake of area s t and own inertia s t<sup>3</sup>/12; a vertical member of area s t and own inertia t s<sup>3</sup>/12. The deck zone must match the geometry: a member whose top (z + s/2 vertical, z + t/2 horizontal) is at or above 0.9D is deck, and only such a member (CSR Ch 13 Sec 2 [1.2.1]). Section properties about the keel: A = &Sigma; a, z<sub>NA</sub> = &Sigma; a z / A, I = &Sigma; (i + a (z - z<sub>NA</sub>)<sup>2</sup>), Z<sub>deck</sub> = I / (D - z<sub>NA</sub>), Z<sub>keel</sub> = I / z<sub>NA</sub>, at gross offered and at the lower bounds. Both moduli at the lower bounds must be at least the selected fraction of gross ([2.2.2 a]). The neutral-axis zone members must be vertical, and their area at the lower bounds must be at least their area at t<sub>offered</sub> - f<sub>NA</sub> t<sub>c</sub> ([2.2.2 b]). Equality passes. A fully consumed member gives RENEW. The age record is applicable only above 10 years at a special survey ([2.2.1]) [S].</p>
<p><b>Workflow (revision F).</b> <code>router</code> reads the <code>hull_wastage_screen</code> block. Either <code>elements</code> or <code>elements_csv</code> is given, never both; a CSV path is resolved against the configuration folder and read by <code>read_elements_csv</code>, and its provenance is added to the result as <code>ingestion</code>. The block is screened by <code>assess</code>. A relative <code>output_dir</code> is resolved against the configuration folder. If either output file exists, the router stops before it writes, so a retained issue is never overwritten. It then writes the result as JSON without NaN or infinity, and the analysis as HTML in which every text value is escaped; floats are shown to three decimals, and areas, moduli and inertias to four significant figures [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}{inventory_rows(PITTING, PITTING_INVENTORY)}{inventory_rows(BUCKLING, BUCKLING_INVENTORY)}{inventory_rows(TM_CSV, TM_CSV_INVENTORY)}{inventory_rows(WORKFLOW, WORKFLOW_INVENTORY)}</tbody></table>
<p class="caption">Table 3. Public names of <code>screen.py</code>, then <code>pitting.py</code>, then <code>buckling.py</code>, then <code>tm_csv.py</code>, then <code>workflow.py</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p><b>CSR.</b> t<sub>ren</sub> = 12.000 - 3.000 - 1.000 = 8.000 mm; boundary 8.000 + 0.500 = 8.500 mm; t<sub>lb</sub> = 9.000 - 0.200 = 8.800 mm, at or above 8.500 mm, so ACCEPT. Allowable margin 12.000 - 8.000 = 4.000 mm; renewal margin 8.800 - 8.000 = 0.800 mm [H].</p>
<p><b>UR Z7.</b> Allowable margin 10.000 - 7.000 = 3.000 mm; boundary 10.000 - 0.75 &times; 3.000 = 7.750 mm; t<sub>lb</sub> = 7.600 - 0.100 = 7.500 mm, below 7.750 mm and at or above 7.000 mm, so MONITOR. Renewal margin 0.500 mm [H].</p>
<table><thead><tr><th>Case</th><th>As-built [mm]</th><th>Measured [mm]</th><th>Lower bound [mm]</th><th>Renewal [mm]</th><th>Boundary [mm]</th><th>Allowable margin [mm]</th><th>Renewal margin [mm]</th><th>Status</th></tr></thead><tbody>{element_row("CSR", ce)}{element_row("UR Z7", ze)}</tbody></table>
<p class="caption">Table 4. Local screen rows from the public API.</p>
<p><b>Decision.</b> CSR case: status {esc(cd['status'])}, governing {esc(", ".join(cd['governing']))}, decision {esc(cd['decision']['verdict'])}. UR Z7 case: status {esc(zd['status'])}, governing {esc(", ".join(zd['governing']))}, decision {esc(zd['decision']['verdict'])}. The missing global, buckling and pitting checks outrank the element result unless an element is RENEW [S].</p>
<p><b>Pitting.</b> Cutoff 10.000 &times; 0.9 = 9.000 mm. One 8.900 mm cell: 1 of 20 cells = 5.0 %, below 10 %, so SCATTERED; the 9.000 mm cell equals the cutoff and is not a pit. Lower bound 8.900 - 0.200 = 8.700 mm, at or above 8.500 mm, so ACCEPT. Two 8.900 mm cells: 2 of 20 = 10.0 %, at the limit, so the ACCEPT from the thickness becomes NOT_EVALUATED; side-by-side cells count as 1 pit and corner-touching cells as 2, with the same intensity. One 7.900 mm cell: 5.0 %, lower bound 7.700 mm, below 8.000 mm, so RENEW [H].</p>
<table><thead><tr><th>Grid on a 10.000 mm background</th><th>Pits</th><th>Pitted cells</th><th>Intensity [%]</th><th>Class</th><th>Grid minimum [mm]</th><th>Lower bound [mm]</th><th>Status</th></tr></thead><tbody>{pit_rows}</tbody></table>
<p class="caption">Table 5. Pitting fields from the public API, cutoff {pf['scattered']['threshold_mm']:.3f} mm, limit 10 %.</p>
<p><b>Plate buckling.</b> a/b = 2400 / 800 = 3 &ge; 1, so k = 4. D = &pi;<sup>2</sup> &times; 206000 / (12 &times; (1 - 0.09)) = 186 184.845 MPa. As-built: &sigma;<sub>e</sub> = 4 &times; 186 184.845 &times; (12 / 800)<sup>2</sup> = 167.566 MPa, at most 0.5 &times; 355 = 177.500 MPa, so the elastic branch applies; with f<sub>y</sub> = 235 MPa the half-yield bound is 117.500 MPa and the case is NOT_EVALUATED. Lower bound: &sigma;<sub>e</sub> = 4 &times; 186 184.845 &times; (8.8 / 800)<sup>2</sup> = 90.113 MPa. At 50 MPa: u = 50 &times; 1.15 / 90.113 = 0.638, ACCEPT. At 90 MPa: u = 90 &times; 1.15 / 90.113 = 1.149, RENEW. Limit 90.113 / 1.15 = 78.359 MPa. Retained fraction (8.8 / 12)<sup>2</sup> = 0.538. Both cases in one list: {combined}, governing {esc(bk['combined']['status'])} [H].</p>
<table><thead><tr><th>Buckling case on the 8.800 mm lower bound</th><th>Status</th><th>Basis or reason</th></tr></thead><tbody>{buckling_rows}</tbody></table>
<p class="caption">Table 6. Plate buckling records from the public API.</p>
<p><b>Stiffened panel.</b> Equation numbers assume the October 2010 mapping. The solver records a check of Eq. 7.34 against the October 2002 edition amended in October 2008. t = t<sub>w</sub> = 8.800 mm, s = 800 mm, h<sub>w</sub> = 150 mm, l = l<sub>T</sub> = 2400 mm, G = E / 2.6 = 79 230.769 MPa. Plate field: 0.638, as revision C. Effective width (Eq. 7.13 to 7.15): &lambda;<sub>p</sub> = 0.525 &times; (800 / 8.8) &times; &radic;(355 / 206000) = 1.9813 &gt; 0.673, so C<sub>xs</sub> = (1.9813 - 0.22) / 1.9813<sup>2</sup> = 0.4487 and s<sub>e</sub> = 358.943 mm. Section with s<sub>e</sub>: A<sub>e</sub> = 358.943 &times; 8.8 + 150 &times; 8.8 = 4478.699 mm<sup>2</sup>; neutral axis z<sub>p</sub> = 1320 &times; 79.4 / 4478.699 = 23.401 mm above the plate mid-thickness; I<sub>e</sub> = 8 364 481 mm<sup>4</sup>; i<sub>e</sub> = 43.216 mm; z<sub>t</sub> = 4.4 + 150 - 23.401 = 130.999 mm. f<sub>E</sub> = &pi;<sup>2</sup> E (i<sub>e</sub> / l)<sup>2</sup> = 659.222 MPa. Stiffener-side f<sub>r</sub>: Eq. 7.34 with &beta; = 1.0 gives f<sub>ET</sub> = (1 + 2 (150 / 2400)<sup>2</sup>) G (8.8 / 150)<sup>2</sup> = 274.825 MPa, &lambda;<sub>T</sub> = 1.1365 &gt; 0.6, so f<sub>T</sub> = 204.609 MPa. Column strengths (Eq. 7.21 to 7.26): stiffener side &lambda; = 0.5571, f<sub>ks</sub> = 160.483 MPa; plate side &lambda; = 0.7338, f<sub>kp</sub> = 264.568 MPa. At 50 MPa: N<sub>Sd</sub> = 50 &times; (1320 + 7040) = 418 000 N, below N<sub>E</sub> = 2 952 456 N; N<sub>ks,Rd</sub> = 4478.699 &times; 160.483 / 1.15 = 625 005 N, so 418 000 / 625 005 = 0.669 governs over the plate side 0.406. Tripping at 50 MPa: f<sub>Epx</sub> = 3.62 E (8.8 / 800)<sup>2</sup> = 90.232 MPa, x<sub>3</sub> = 0.5717, C = 0.1227, &beta; = 1.7605, f<sub>ET</sub> = 482.200 MPa, &lambda;<sub>T</sub> = 0.8580, f<sub>T</sub> = 289.550 MPa, u = 50 &times; 1.15 / 289.550 = 0.199. At 90 MPa: column 90 / 50 &times; 0.669 = 1.204; x<sub>3</sub> exceeds 1, so the plate gives no restraint, &beta; = 1.0 and f<sub>T</sub> = 204.609 MPa, u = 0.506. With the web read at 0.200 mm, its lower bound is 0.200 - 0.200 = 0 and the panel is {esc(kd['consumed_web']['status'])}; a 700 mm span (shorter than the 800 mm spacing; k = (0.875 + 1/0.875)<sup>2</sup> = 4.072 keeps the nominal elastic stress at 170.572 MPa, at most 177.5 MPa) gives {esc(kd['short_span']['status'])}; a flat bar given a flange width is refused: <code>{esc(kd['flatbar_flange_refusal'])}</code> [H].</p>
<p><b>CSV reader.</b> The file <code>{esc(CSV_HEADER)}</code> plus one row <code>plate,12.000,9.000,0.200,3.000,1.000</code> reads as id plate, 12.000, 9.000, 0.200, 3.000 and 1.000 mm. Its SHA-256 is <code>{cv['provenance']['sha256']}</code>, and the record count is 1. Screened by <code>assess</code>, the imported element gives the lower bound 9.000 - 0.200 = {cv['imported_element']['lower_bound_mm']:.3f} mm and status {esc(cv['imported_element']['status'])}, the same row as Table 4 [H, S].</p>
<table><thead><tr><th>Defect in the one-row file</th><th>Refusal from the public API</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 7. CSV refusals, each naming its row and field.</p>
<p><b>Global check.</b> Gross offered 12.000 - 1.000 = 11.000 mm on every member (t = 0.011 m). Areas: bottom 2.000 &times; 0.011 = 0.0220, deck 1.000 &times; 0.011 = 0.0110, web 1.000 &times; 0.011 = 0.0110 m<sup>2</sup>; A = 0.0440 m<sup>2</sup>. z<sub>NA</sub> = (0.0220 &times; 0 + 0.0110 &times; 2.000 + 0.0110 &times; 1.000) / 0.0440 = 0.750 m. Transfer terms 0.0220 &times; 0.750<sup>2</sup> + 0.0110 &times; 1.250<sup>2</sup> + 0.0110 &times; 0.250<sup>2</sup> = 0.012375 + 0.017188 + 0.000688 = 0.030250 m<sup>4</sup>; web own inertia 0.011 &times; 1.000<sup>3</sup> / 12 = 0.000917 m<sup>4</sup>; strake own inertia 3.000 &times; 0.011<sup>3</sup> / 12 = 3.3e-7 m<sup>4</sup>; I = 0.031167 m<sup>4</sup>. Z<sub>deck</sub> = 0.031167 / 1.250 = 0.024934 m<sup>3</sup>; Z<sub>keel</sub> = 0.031167 / 0.750 = 0.041556 m<sup>3</sup>. At the 8.800 mm lower bound every area scales by 0.8 and z<sub>NA</sub> stays 0.750 m; I = 0.8 &times; 0.030250 + 0.0088 / 12 + 3.000 &times; 0.0088<sup>3</sup> / 12 = 0.024934 m<sup>4</sup>, so both ratios are 0.800, below 0.9. Required web area 1.000 &times; (11.000 - 0.5 &times; 3.000) / 1000 = 0.0095 m<sup>2</sup>; present 0.0088 m<sup>2</sup>, short. Status RENEW, failing {esc(", ".join(gr['failed_checks']))}. At 10.300 mm: I = (10.300 / 11.000) &times; 0.030250 + 0.0103 / 12 + 3.000 &times; 0.0103<sup>3</sup> / 12 = 0.029184 m<sup>4</sup>, ratio 0.936 &ge; 0.9 and web 0.0103 &ge; 0.0095 m<sup>2</sup>, so ACCEPT [H].</p>
<table><thead><tr><th>Element ID</th><th>Zone</th><th>Orientation</th><th>Span [m]</th><th>Centroid z [m]</th></tr></thead><tbody>{member_rows}</tbody></table>
<p class="caption">Table 8. Revision E section members, depth {gq['depth_m']:.3f} m.</p>
<table><thead><tr><th>State</th><th>Thickness [mm]</th><th>A [m<sup>2</sup>]</th><th>z<sub>NA</sub> [m]</th><th>I [m<sup>4</sup>]</th><th>Z<sub>deck</sub> [m<sup>3</sup>]</th><th>Z<sub>keel</sub> [m<sup>3</sup>]</th><th>Modulus ratio</th><th>Web area [m<sup>2</sup>]</th><th>Status</th></tr></thead><tbody>{global_rows}</tbody></table>
<p class="caption">Table 9. Global check from the public API; measured thickness is the lower bound, reading less 0.200 mm.</p>
<p>The same section in the percentage family gives {esc(gl['percentage_family']['status'])} ({esc(gl['percentage_family']['reason'])}); with <code>complete_section</code> false it gives {esc(gl['incomplete_section']['status'])} ({esc(gl['incomplete_section']['reason'])}). Age 15 years at a special survey records {esc(ga['age_applicability']['status'])}, applicable {ga['age_applicability']['applicable']}. With every member read at 0.200 mm, each lower bound is 0.200 - 0.200 = 0 mm and the check is {esc(gl['consumed_section']['status'])} ({esc(gl['consumed_section']['reason'])}: {esc(", ".join(gl['consumed_section']['consumed_members']))}) [S].</p>
<p>With a second measured element and no grid for it, the pitting check is {esc(pc['missing_grid']['status'])} and lists the element as missing [S].</p>
<p><b>Workflow.</b> The revision A CSR plate, with <code>output_dir</code> <code>out</code>, gives the same element row as Table 4: lower bound 9.000 - 0.200 = {wf['lower_bound_mm']:.3f} mm, {esc(wf['element_status'])}. The overall status is {esc(wf['status'])}, because the global, buckling and pitting checks are not supplied. The saved JSON {'equals' if wf['saved_equals_assess'] else 'differs from'} a direct <code>assess</code> call. The HTML {'shows' if wf['html_has_verdict'] else 'omits'} the verdict and holds the sections {esc(", ".join(wf['html_sections']))}. With the element ID <code>&lt;b&gt;plate&lt;/b&gt;</code>, the HTML {'holds the escaped text' if wf['escaped_id']['escaped'] else 'lacks the escaped text'} and {'a raw tag' if wf['escaped_id']['raw'] else 'no raw tag'} [S].</p>
<table><thead><tr><th>Second call</th><th>Refusal from the public API</th></tr></thead><tbody><tr><td>Same output folder again (first issue's files {'unchanged' if wf['reissue_left_files_unchanged'] else 'changed'})</td><td><code>{esc(wf['reissue_refusal'])}</code></td></tr><tr><td><code>elements</code> and <code>elements_csv</code> both given</td><td><code>{esc(wf['both_inputs_refusal'])}</code></td></tr></tbody></table>
<p class="caption">Table 10. Workflow refusals.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/asset_integrity/hull_wastage_screen/</code> holds the module tests; <code>test_screen.py</code> asserts the CSR boundaries at 9.000, 8.500, 8.490, 8.000 and 7.990 mm by hand. <code>test_workflow.py</code> runs the example workflow and compares its JSON with the committed reference. <code>tests/reporting/test_hull_wastage_screen_module_report.py</code> repeats the hand oracle of section 5 (thickness, pitting, plate buckling, the CSV reader, the global check and the workflow) and the sweep on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on selected limits; no survey record or class-society calculation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Measured [mm]</th><th>CSR status (renewal 8.000 mm, boundary 8.500 mm, u = 0.200 mm)</th><th>UR Z7 status (renewal 7.000 mm, boundary 7.750 mm, u = 0.100 mm)</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 11. Element status against the measured reading. The CSR status changes at readings of 8.200 mm (lower bound 8.000 mm) and 8.700 mm (8.500 mm); the UR Z7 status at 7.100 mm and 7.850 mm.</p>
<table><thead><tr><th>Stiffened panel at the 8.800 mm lower bounds</th><th>Plate field u</th><th>Column u</th><th>Tripping u</th><th>Governing mode</th><th>Governing u</th><th>Retained fraction</th><th>Status</th></tr></thead><tbody>{stiffened_rows}</tbody></table>
<p class="caption">Table 12. Stiffened-panel records from the public API (revision G); flat bar 150 &times; 8.800 mm on an 800 mm spacing, span 2400 mm, &gamma;<sub>M</sub> 1.15.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> <code>local_screen</code> accepts a reading above the as-built thickness (14.000 mm on 12.000 mm gives ACCEPT and a diminution of -2.000 mm), while the buckling check returns NOT_EVALUATED because the lower bound exceeds the as-built thickness. A 12.100 mm reading with 0.200 mm uncertainty gives a lower bound of 11.900 mm and proceeds to buckling. Revision A also named the pitting check here; it does not refuse the reading: a 14.000 mm reading on the 12.000 mm plate gives local {esc(on['local'])}, buckling {esc(on['buckling'])} and pitting {esc(on['pitting'])}. A reading above nominal can be rolling tolerance or a gauging error; a flag in the element row is recommended rather than a refusal [S].</li>
<li><b>F2, open.</b> With corrosion and voluntary additions both zero, the CSR renewal thickness equals the as-built thickness and an as-built reading screens MONITOR. The input is accepted without a flag [S].</li>
<li><b>F3, open.</b> The percentage family takes a caller-supplied renewal thickness per element; the module does not derive it from a rule table, and the global check returns NOT_EVALUATED for that family [S].</li>
<li><b>F4, open.</b> The CSR and UR Z7 clause references, the 0.5 mm reserve and the 75 % fraction are as the module states them; they are not checked here against the publisher copies [S].</li>
<li><b>F5, open (revision C).</b> The plate record gives the utilization and retained fraction but not the elastic or critical stress, the buckling coefficient k or the half-yield bound it was screened against. The 90.113 MPa of section 5 cannot be read from the result, only derived from it. Adding these fields is recommended; no status changes [S].</li>
<li><b>F6, fixed (revision D).</b> <code>read_elements_csv</code> and <code>assess</code> accepted an element ID with leading or trailing whitespace. A file with rows <code>plate</code> and <code> plate</code> therefore screened two elements where a reviewer reads one, and a section member naming <code>plate</code> bound to only one of them. Both paths now refuse such an ID; <code>test_tm_csv.py</code> holds the regression tests [S, T].</li>
<li><b>F7, open (revision E).</b> The deck-zone test makes a vertical member whose top reaches 0.9D a deck member, and a neutral-axis member must be vertical. A side shell or longitudinal bulkhead modelled as one member from keel to deck is therefore refused: the 2.000 m web centred at 1.000 m gives <code>{esc(gl['full_depth_web_refusal'])}</code>. The caller must split it into a deck segment and a neutral-axis segment. Recording the split rule in the docstring is recommended; no status changes [S].</li>
<li><b>F8, fixed (revision I).</b> The HTML revision table had one row, revision 0, dated with the day of the run (<code>date.today()</code>). Two runs on the same inputs on different days therefore gave different HTML bytes, and a re-issue in a fresh folder was again revision 0. The JSON record carries no date and is unaffected. The router now takes the row from an optional <code>issue</code> mapping (<code>revision</code>, <code>date</code> as YYYY-MM-DD, <code>note</code>): two runs with issue {esc(wf['configured_issue']['revision'])}, {esc(wf['configured_issue']['date'])} {'give identical' if wf['configured_runs_identical'] else 'give different'} HTML bytes, and the row {'reads' if wf['configured_row'] else 'does not read'} that revision and date. The date 25/12/2026 is refused with <code>{esc(wf['bad_date_refusal'])}</code>, and {'files were' if wf['bad_date_wrote_files'] else 'no file is'} written. Without the mapping the row is still revision 0 with the run date. No status changes; <code>test_workflow.py</code> holds the regression tests [S, T].</li>
<li><b>F9, fixed (revision H).</b> The method text said a fully consumed member gives RENEW, but <code>global_screen</code> built each member at its lower bound before that branch, so a 0 mm lower bound raised <code>strake dimensions must be finite and positive</code>. The check now returns RENEW with the consumed members, after the geometry and zone checks and before any section property. <code>screen.number</code> now checks its value with <code>digitalmodel.common.validate</code>, so an <code>np.timedelta64</code> value is refused; <code>test_global_consumed.py</code> holds the regression tests [S, T].</li>
<li><b>Workflow limits.</b> The router writes an initial issue only; retaining earlier issues and their revision history stays with the caller. The HTML repeats the result and adds no check of its own [S].</li>
<li><b>Global check limits.</b> Lumped thin-walled members about a horizontal keel axis, one thickness per member, no shear lag, no openings and no effective-width reduction. The modulus and area fractions are caller inputs; 0.9 and 0.5 are the values the module states for CSR [2.2.2 a, b] and are not checked here against the publisher copy. Which members contribute, and whether the section is complete, stay with the reviewer [S].</li>
<li><b>CSV reader limits.</b> Local files only; no URL or network share. One row is one representative element; selecting the readings and assigning zones stay with the reviewer. The SHA-256 binds the bytes read, not the survey record they came from [S].</li>
<li><b>Stiffened-panel limits.</b> One continuous longitudinal stiffener with equal spans and its plate flange; no lateral pressure, shear or transverse stress reaches this path, and girder interaction and sniped stiffeners are out of scope. The tripping length l<sub>T</sub> is the panel span: the case block has no tripping-bracket spacing, so a bracket between frames is not credited. The mapping of the column and tripping checks to DNV-RP-C201 (October 2010) Sec. 7.7.1 and Sec. 7.5.2 is assumed pending publisher verification. The tee path has the same structure with a flange element and is not worked by hand in this revision [S].</li>
<li><b>Plate buckling limits.</b> Unstiffened plate field only, simply supported, uniform longitudinal compression, no lateral pressure and no initial imperfection beyond the classical solution; k = 4 is the lower bound for a/b &ge; 1. The inelastic branch is refused rather than evaluated. The basis is as the module states it; DNV-RP-C201 and the NACA report are not re-opened here. RENEW on this check means the plate fails the buckling screen at the measured thickness, not a rule renewal thickness [S].</li>
<li><b>Pitting limits.</b> The pit threshold and the scattered-pitting limit are caller inputs. The module cites IACS Rec. 84 Rev.1 and UR Z10.4 Rev.18 1.2.16, Fig. 1 and 8.2.1 as the reference; the fractions used here are synthetic and are not checked against the publisher copies. Intensity by cell count is valid only for equal-area cells; grid pitch and pit depth do not enter the class [S].</li>
<li>NOT_EVALUATED: class acceptance, survey applicability, selection of representative readings, zone membership, local pitting and grooving relaxations, and any strength check beyond the supplied section and load cases.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F1 and F2 are recommended to become warnings in the element row. F4 needs the publisher copies. F5 and F7 are recommended as small issues. A tripping-bracket spacing in the case block is recommended as a small issue, so that a bracket between frames can be credited.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and its stated bases: IACS CSR BC&amp;OT, 01 July 2025, Pt 1 Ch 13 Sec 2 [2.1, 2.2]; IACS UR Z7 Rev.21 (2014) 1.2.8; IACS Rec. 84 Rev.1 and UR Z10.4 Rev.18 1.2.16, Fig. 1 and 8.2.1 (pitting); NACA TN 3781 equations (1) and (20) (plate buckling); CSR BC&amp;OT Pt 1 Ch 13 Sec 2 [1.2.1, 2.2.1, 2.2.2] and Pt 1 Ch 3 Sec 2 [1.2.2] (global check); digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Hull wastage screen module report

The [module report](index.html) reviews the core of `{PACKAGE}`
(`screen.py`): the CSR BC&OT and IACS UR Z7 local thickness screens worked by
hand, the governing decision and a measured-thickness sweep. Revision B adds the
pitting-intensity screen (`pitting.py`) worked by hand on four 20-cell grids.
Revision C adds the unstiffened plate buckling path of `buckling.py` worked by
hand. Revision D adds the CSV reader (`tm_csv.py`) and fixes finding F6 (IDs
with surrounding whitespace). Revision E works the hull-girder global check
(`global_screen`) by hand on a three-member section. Revision F adds the
offline workflow (`workflow.py`). Revision G adds the stiffened-panel path of
`buckling.py` (column and tripping) worked by hand. Revision H fixes finding
F9 (a fully consumed section member). Revision `I` fixes finding F8 (the workflow
HTML revision row now comes from the configuration). It records six open
findings and three fixed.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_hull_wastage_screen_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_hull_wastage_screen_module_report.py` checks the hand
calculations against `results.json`, a byte-identical rebuild and the manifest.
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
