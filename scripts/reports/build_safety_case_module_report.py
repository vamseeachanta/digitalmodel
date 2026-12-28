# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the safety-case module report (#7987)."""

import argparse
import ast
import hashlib
import html
import io
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/asset_integrity/safety_case"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, ALARP region classification, "
        "gross-disproportion check, the MAH register and a two-threat bow-tie "
        "LOPA with the required SIF worked by hand, with three sweeps. "
        "risk_from_likelihood_consequence now raises ValueError "
        "when the product overflows; it had returned inf to the caller although "
        "it refuses non-finite inputs."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Define the release and exposure endpoints, retain the exact PFD limit "
              "and distinguish the assumed SIL bands from the software cap.",
}, {
    "revision": "C", "date": "2026-12-27",
    "change": (
        "Bow-tie mitigation now checks for elements shared with initiating "
        "causes and credited preventive barriers on each threat. The SIF "
        "check uses the sum of the mitigated rates. The two-threat example "
        "has no such overlap and its consequence frequency is unchanged. "
        "Each conflict names the credited barrier holding the shared element. "
        "Coverage is checked separately for each threat."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "alarp_demonstration.py", "mah_register.py",
        "qra_mooring_failure.py", "qra_vessel_collision.py", "bowtie.py",
    )
] + [
    "scripts/reports/build_safety_case_module_report.py",
    "tests/reporting/test_safety_case_module_report.py",
    "tests/asset_integrity/test_alarp_demonstration.py",
    "tests/asset_integrity/test_bowtie_lopa.py",
    f"{PACKAGE}/data/lopa_criteria.yml",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "BarrierSide": ("-", "PREVENTIVE or MITIGATIVE."),
    "BowTie": (
        "Top event; threats [1/yr] with initiating elements; consequences with modifiers [-] and tolerable frequency [1/yr]; barriers with PFD [-] or SIF reliability.",
        "Validated bow tie; unique ids; each barrier on a known path of its side; YAML or JSON reader.",
    ),
    "BowTieResult": ("-", "Top-event frequency, threat and consequence paths, barrier credits, governing threat."),
    "LopaCriteria": ("-", "One edition of credit limits; bpcs_min_pfd = 1 / RRF_max."),
    "SIFRequirement": ("-", "Required PFD and SIL band; check(pfd) passes when PFD ≤ required PFD and required PFD ≥ 1e-5."),
    "analyse_bowtie": ("BowTie; criteria (default IEC 61511-1 2016 entry, status unverified).", "BowTieResult."),
    "load_lopa_criteria": ("Edition key; optional path.", "LopaCriteria from data/lopa_criteria.yml; no fallback."),
    "required_sif": ("Tolerable and unmitigated frequency [1/yr].", "SIFRequirement; PFD_req = f_tol / f_c."),
    "to_major_accident_hazard": ("BowTieResult; consequence id; fatalities per event [-].", "MajorAccidentHazard with f_c and credited barrier names."),
    "ALARPRegion": ("-", "Enum of the three regions."),
    "ALARPThresholds": (
        "Upper intolerable and lower broadly acceptable lines [1/yr]; defaults 1e-3 and 1e-6.",
        "Validated threshold pair; positive, finite, lower below upper.",
    ),
    "ALARPResult": ("-", "Risk, region, thresholds, demonstration flag and rationale."),
    "GrossDisproportionResult": ("-", "Cost, benefit, GDF, ratio, disposition and rationale."),
    "classify_risk": ("Individual risk per annum [1/yr]; thresholds.", "ALARPResult; equal to a line takes the outer region."),
    "gross_disproportion_check": ("Cost and benefit [currency]; GDF [-], default 3.", "GrossDisproportionResult; measure required iff cost < GDF × benefit."),
    "risk_from_likelihood_consequence": ("Frequency [1/yr]; consequence [-].", "Product [1/yr]; refuses overflow (F1)."),
    "EvaluationStatus": ("-", "EVALUATED or NOT_EVALUATED."),
    "MAHRegister": ("Hazards; or a UTF-8 CSV path or stream.", "Immutable inventory with unique ids and an exact-schema CSV round trip; no total."),
    "MAHValidationError": ("-", "CSV error naming line and field."),
    "MajorAccidentHazard": (
        "Frequency [1/yr] and fatalities per event [-], each optional; bases; barriers; roles.",
        "Expected fatalities per year (PLL contribution) and status.",
    ),
    "MooringFailureResult": ("-", "Hazard plus top and horizontal tension [kN] as context."),
    "assess_mooring_failure": ("CatenaryResult; supplied frequency and consequence with bases.", "MooringFailureResult; tensions set no rate."),
    "PassingShipForceEvidence": ("Surge, sway [N]; yaw [N·m].", "Interaction-load context only."),
    "VesselCollisionInputs": ("Transits [1/yr]; collision probability per transit [-]; fatalities per collision [-]; bases.", "Validated input record."),
    "VesselCollisionResult": ("-", "Hazard, inputs, optional forces and impact screen, missing-input list."),
    "assess_vessel_collision": ("VesselCollisionInputs; ids; optional context.", "VesselCollisionResult; frequency = transits × probability."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a facility or a design case.
INPUTS = {
    "event_frequency_per_year": 1.0e-3,
    "fatality_probability_given_event": 0.2,
    "sweep_irpa_per_year": [1.0e-7, 1.0e-6, 5.0e-6, 1.0e-4, 1.0e-3, 1.0e-2],
    "benefit": 1.0e6, "gdf": 3.0,
    "sweep_cost": [1.0e6, 2.0e6, 2.999e6, 3.0e6, 4.0e6],
    "catenary": {"water_depth": 100.0, "line_length": 500.0,
                 "submerged_weight_per_m": 1000.0, "pretension": 300.0},
    "line_break_frequency_per_year": 0.02, "line_break_fatalities": 0.5,
    "transits_per_year": 1000.0, "collision_probability_per_transit": 0.0002,
    "fatalities_per_collision": 0.5,
    "bowtie": {
        "top_event": "Sustained release after the isolation window",
        "consequence": "Occupied jet-fire exposure with failed deluge",
        "threats": {"T1": {"frequency_per_year": 0.1, "initiating_elements": ["BPCS-1"]},
                    "T2": {"frequency_per_year": 0.4, "initiating_elements": []}},
        "barriers": [
            {"id": "B1", "name": "BPCS high-pressure trip", "side": "preventive", "path": "T1", "pfd": 0.1, "elements": ["BPCS-1"], "bpcs": True},
            {"id": "B2", "name": "Relief valve", "side": "preventive", "path": "T1", "pfd": 0.01, "elements": [], "bpcs": False},
            {"id": "B3", "name": "BPCS leak isolation", "side": "preventive", "path": "T2", "pfd": 0.01, "elements": ["BPCS-2"], "bpcs": True},
            {"id": "B4", "name": "Operator response", "side": "preventive", "path": "T2", "pfd": 0.1, "elements": ["PT-7"], "bpcs": False},
            {"id": "B5", "name": "Gas detection isolation", "side": "preventive", "path": "T2", "pfd": 0.05, "elements": ["PT-7"], "bpcs": False},
            {"id": "B6", "name": "Deluge", "side": "mitigative", "path": "C1", "pfd": 0.1, "elements": [], "bpcs": False},
        ],
        "ignition_probability": 0.1, "occupancy_probability": 0.5,
        "tolerable_frequency_per_year": 1.0e-6, "fatalities_per_event": 0.5,
        "sif_lambda_du_per_hour": 1.0e-6, "sif_proof_test_interval_hours": 8760.0,
        "sweep_tolerable_per_year": [1.0e-4, 1.0e-5, 1.0e-6, 1.0e-7, 1.0e-8, 1.0e-10],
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


def region_row(result):
    return {"risk": result.risk, "region": result.region.value,
            "requires_alarp_demonstration": result.requires_alarp_demonstration}


def gdf_row(result):
    return {"cost": result.cost, "benefit": result.benefit, "gdf": result.gdf,
            "ratio": result.disproportion_ratio,
            "grossly_disproportionate": result.is_grossly_disproportionate,
            "measure_required": result.measure_required}


def hazard_row(hazard):
    return {"hazard_id": hazard.hazard_id, "frequency_per_year": hazard.frequency_per_year,
            "fatalities_per_event": hazard.fatalities_per_event,
            "expected_fatalities_per_year": hazard.expected_fatalities_per_year,
            "status": hazard.status.value}


def requirement_row(req):
    return {"tolerable": req.tolerable_frequency_per_year, "required_pfd": req.required_pfd,
            "sif_needed": req.sif_needed, "sil": None if req.sil is None else int(req.sil),
            "message": req.message}


def bowtie_case(b):
    """Analyse the synthetic bow tie through the public API."""
    from digitalmodel.asset_integrity.safety_case import (
        BarrierSide, BowTie, analyse_bowtie, required_sif, to_major_accident_hazard,
    )
    from digitalmodel.asset_integrity.safety_case.bowtie import (
        Barrier, ConditionalModifier, Consequence, SIFReliability, Threat,
    )

    bowtie = BowTie(
        top_event=b["top_event"],
        threats=tuple(Threat(threat_id=k, description=f"Threat {k}", frequency_basis="[H] synthetic",
                             frequency_per_year=v["frequency_per_year"],
                             initiating_elements=tuple(v["initiating_elements"]))
                      for k, v in b["threats"].items()),
        consequences=(Consequence(
            consequence_id="C1", description=b["consequence"],
            modifiers=(ConditionalModifier(name="ignition", probability=b["ignition_probability"], basis="[H] synthetic"),
                       ConditionalModifier(name="occupancy", probability=b["occupancy_probability"], basis="[H] synthetic")),
            tolerable_frequency_per_year=b["tolerable_frequency_per_year"], tolerable_basis="[H] synthetic"),),
        barriers=tuple(Barrier(barrier_id=x["id"], name=x["name"], side=BarrierSide(x["side"]), path=x["path"],
                               pfd=x["pfd"], pfd_basis="[H] synthetic", elements=tuple(x["elements"]),
                               bpcs=x["bpcs"]) for x in b["barriers"]),
    )
    result = analyse_bowtie(bowtie)
    path = result.consequences[0]
    sif = SIFReliability(architecture="1oo1", lambda_du_per_hour=b["sif_lambda_du_per_hour"],
                         proof_test_interval_hours=b["sif_proof_test_interval_hours"])
    check = path.sif_requirement.check(sif.pfd_avg)
    hazard = to_major_accident_hazard(
        result, "C1", hazard_id="bowtie-C1", fatalities_per_event=b["fatalities_per_event"],
        consequence_basis="[H] synthetic", responsible_roles=("Process safety engineer",))
    return {
        "top_event_frequency_per_year": result.top_event_frequency_per_year,
        "threats": [{"threat_id": t.threat_id, "frequency_per_year": t.frequency_per_year,
                     "share": t.share, "credited": list(t.credited_barrier_ids)} for t in result.threats],
        "governing_threat_id": result.governing_threat_id,
        "credits": [{"barrier_id": c.barrier_id, "claimed_pfd": c.claimed_pfd,
                     "credited_pfd": c.credited_pfd, "capped": c.capped,
                     "conflicts_with": c.conflicts_with, "shared": list(c.shared_elements)}
                    for c in result.barrier_credits],
        "consequence_frequency_per_year": path.frequency_per_year,
        "modifier_product": path.modifier_product,
        "requirement": requirement_row(path.sif_requirement),
        "sif_check": {"pfd": check.pfd, "sil": int(check.sil), "meets": check.meets},
        "hazard": hazard_row(hazard),
        "hazard_barriers": list(hazard.barriers),
        "tolerable_sweep": [requirement_row(required_sif(t, path.frequency_per_year))
                            for t in b["sweep_tolerable_per_year"]],
    }


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.asset_integrity.safety_case import (
        MAHRegister, VesselCollisionInputs, assess_mooring_failure,
        assess_vessel_collision, classify_risk, gross_disproportion_check,
        risk_from_likelihood_consequence,
    )
    from digitalmodel.orcaflex.mooring_design import solve_catenary

    i = INPUTS
    irpa = risk_from_likelihood_consequence(
        i["event_frequency_per_year"], i["fatality_probability_given_event"])
    design = solve_catenary(**i["catenary"])
    mooring = assess_mooring_failure(
        design, hazard_id="line-break", description="Single line break (synthetic)",
        frequency_per_year=i["line_break_frequency_per_year"],
        fatalities_per_event=i["line_break_fatalities"],
        frequency_basis="Synthetic assumed rate for one line-break scenario",
        consequence_basis="Synthetic assumed conditional mean fatalities",
        barriers=("Inspection",), responsible_roles=("Integrity engineer",))
    traffic = dict(traffic_basis="Synthetic transit exposure",
                   probability_basis="Synthetic probability per transit",
                   consequence_basis="Synthetic conditional mean fatalities")
    collision = assess_vessel_collision(
        VesselCollisionInputs(
            transits_per_year=i["transits_per_year"],
            collision_probability_per_transit=i["collision_probability_per_transit"],
            fatalities_per_collision=i["fatalities_per_collision"], **traffic),
        hazard_id="passing-collision", description="Passing traffic collision (synthetic)",
        barriers=("Traffic control",), responsible_roles=("Marine operations",))
    incomplete = assess_vessel_collision(
        VesselCollisionInputs(
            transits_per_year=i["transits_per_year"], collision_probability_per_transit=None,
            fatalities_per_collision=None, **traffic),
        hazard_id="incomplete-collision", description="Collision without a probability model",
        barriers=(), responsible_roles=("Marine operations",))
    register = MAHRegister(hazards=(mooring.hazard, collision.hazard, incomplete.hazard))
    round_trip = MAHRegister.from_csv(io.StringIO(register.to_csv()))
    return {
        "inputs": i,
        "irpa_per_year": irpa,
        "worked_region": region_row(classify_risk(irpa)),
        "irpa_sweep": [region_row(classify_risk(r)) for r in i["sweep_irpa_per_year"]],
        "worked_gdf": gdf_row(gross_disproportion_check(2.0e6, i["benefit"], i["gdf"])),
        "cost_sweep": [gdf_row(gross_disproportion_check(c, i["benefit"], i["gdf"]))
                       for c in i["sweep_cost"]],
        "mooring_tension_kn": {"top": mooring.top_tension_kn,
                               "horizontal": mooring.horizontal_tension_kn},
        "register": [hazard_row(h) for h in register.hazards],
        "collision_missing_inputs": list(incomplete.missing_inputs),
        "csv_round_trip_equal": round_trip == register,
        "bowtie": bowtie_case(i["bowtie"]),
    }


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from __all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def credited_text(credit):
    return "not credited" if credit["credited_pfd"] is None else f"{credit['credited_pfd']:.3g}"


def fmt(value):
    return "unknown" if value is None else f"{value:.3e}"


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w, g = data["inputs"], data["worked_region"], data["worked_gdf"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{r['risk']:.1e}</td><td>{esc(r['region'])}</td>"
        f"<td>{'yes' if r['requires_alarp_demonstration'] else 'no'}</td></tr>"
        for r in data["irpa_sweep"])
    cost_rows = "".join(
        f"<tr><td>{r['cost']:.4e}</td><td>{r['ratio']:.3f}</td>"
        f"<td>{'yes' if r['grossly_disproportionate'] else 'no'}</td>"
        f"<td>{'yes' if r['measure_required'] else 'no'}</td></tr>"
        for r in data["cost_sweep"])
    reg_rows = "".join(
        f"<tr><td><code>{esc(h['hazard_id'])}</code></td><td>{fmt(h['frequency_per_year'])}</td>"
        f"<td>{fmt(h['fatalities_per_event'])}</td><td>{fmt(h['expected_fatalities_per_year'])}</td>"
        f"<td>{esc(h['status'])}</td></tr>" for h in data["register"])
    t = data["mooring_tension_kn"]
    bt, bi = data["bowtie"], i["bowtie"]
    barrier_rows = "".join(
        f"<tr><td>{esc(x['id'])}</td><td>{esc(x['name'])}</td><td>{esc(x['side'])}</td><td>{esc(x['path'])}</td>"
        f"<td>{x['pfd']}</td><td>{esc(', '.join(x['elements']) or '-')}</td><td>{'yes' if x['bpcs'] else 'no'}</td></tr>"
        for x in bi["barriers"])
    credit_rows = "".join(
        f"<tr><td>{esc(c['barrier_id'])}</td><td>{c['claimed_pfd']:.3g}</td>"
        f"<td>{credited_text(c)}</td>"
        f"<td>{'yes' if c['capped'] else 'no'}</td>"
        f"<td>{esc(', '.join(c['shared']) or '-')}{(' (with ' + esc(c['conflicts_with']) + ')') if c['conflicts_with'] else ''}</td></tr>"
        for c in bt["credits"])
    threat_rows = "".join(
        f"<tr><td>{esc(p['threat_id'])}</td><td>{p['frequency_per_year']:.3e}</td><td>{p['share']:.4f}</td>"
        f"<td>{esc(', '.join(p['credited']))}</td></tr>" for p in bt["threats"])
    def sil_label(row):
        if row["required_pfd"] < 1e-5:
            return f"{row['sil']} (software cap)"
        return "-" if row["sil"] is None else row["sil"]

    sil_rows = "".join(
        f"<tr><td>{r['tolerable']:.1e}</td><td>{r['required_pfd']}</td><td>{'yes' if r['sif_needed'] else 'no'}</td>"
        f"<td>{sil_label(r)}</td><td>{esc(r['message'])}</td></tr>"
        for r in bt["tolerable_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Safety-case module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Safety-case module report</h1>
<p>ALARP region classification, the gross-disproportion check, the major-accident-hazard register and the bow-tie LOPA; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic event frequency of 1.0e-3 per year and a conditional fatality probability of 0.2, the public API gives an individual risk of {data['irpa_per_year']:.1e} per year. Against the module default lines of 1e-3 and 1e-6 per year that risk is in the region <code>{esc(w['region'])}</code>, so an ALARP demonstration is required [H, S]. A measure costing 2.0e6 against a monetised benefit of 1.0e6 with GDF 3 has a ratio of {g['ratio']:.3f}; 2.0e6 &lt; 3 × 1.0e6, so the measure is required [H, S]. The register entries give 0.01 and 0.1 expected fatalities per year for the line-break and collision scenarios; the third entry has no collision probability and stays NOT_EVALUATED [H, S]. The synthetic top event, <b>{esc(bi["top_event"])}</b>, occurs {bt['top_event_frequency_per_year']:.1e} times per year and C1, <b>{esc(bi["consequence"])}</b>, occurs {bt['consequence_frequency_per_year']:.1e} times per year; against a tolerable {bi['tolerable_frequency_per_year']:.0e} per year a new SIF needs PFD ≤ 1/15, the SIL {bt['requirement']['sil']} band, and a 1oo1 SIF with PFDavg {bt['sif_check']['pfd']:.2e} meets it [H, S]. Every value agrees with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: <code>risk_from_likelihood_consequence(1e200, 1e200)</code> returned inf, although the function refuses non-finite inputs. It now raises ValueError (F1). The bow-tie review found one defect, now fixed: a valve credited in prevention could reduce the same consequence frequency a second time (F7). Five findings are recorded in section 8 without a change in method. The module sets no acceptance criterion of its own; the default lines are the module's stated R2P2 worker values, and their R2P2 paragraph locators are not established in this report (section 8, F2).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> supports a safety case for a floating asset: a validated hazard inventory with CSV exchange, the three-region ALARP classification of an individual risk per annum, a gross-disproportion cost-benefit test, and two scenario helpers (mooring line break and passing-traffic collision) that form register entries from supplied frequencies and consequences [S]. This report covers all five sub-modules: <code>alarp_demonstration</code>, <code>mah_register</code>, <code>qra_mooring_failure</code>, <code>qra_vessel_collision</code> and the bow-tie LOPA <code>bowtie</code>.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not facility data, a failure-rate source or a value of preventing a fatality. The monetised benefit is a synthetic currency amount.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Event frequency f</td><td>{i['event_frequency_per_year']:.1e}</td><td>1/yr</td><td>[H]</td></tr>
<tr><td>Fatality probability given the event, one individual</td><td>{i['fatality_probability_given_event']:.1f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Upper intolerable line</td><td>1e-3</td><td>1/yr</td><td>[S] module default, stated as the R2P2 worker value; locator not established (F2)</td></tr>
<tr><td>Lower broadly acceptable line</td><td>1e-6</td><td>1/yr</td><td>[S] module default, stated as the R2P2 value; locator not established (F2)</td></tr>
<tr><td>Monetised benefit of the measure</td><td>{i['benefit']:.1e}</td><td>currency</td><td>[H]</td></tr>
<tr><td>Gross-disproportion factor</td><td>{i['gdf']:.0f}</td><td>-</td><td>[S] module default; no cited source (F3)</td></tr>
<tr><td>Catenary: depth, length, submerged weight, pretension</td><td>100; 500; 1000; 300</td><td>m; m; N/m; kN</td><td>[H], as the shipped example</td></tr>
<tr><td>Line-break frequency and fatalities per break</td><td>{i['line_break_frequency_per_year']}; {i['line_break_fatalities']}</td><td>1/yr; -</td><td>[H]</td></tr>
<tr><td>Transits, collision probability per transit, fatalities per collision</td><td>{i['transits_per_year']:.0f}; {i['collision_probability_per_transit']}; {i['fatalities_per_collision']}</td><td>1/yr; -; -</td><td>[H]</td></tr>
<tr><td>Bow-tie threat frequencies T1, T2</td><td>0.1; 0.4</td><td>1/yr</td><td>[H]</td></tr>
<tr><td>Ignition and occupancy probabilities on C1</td><td>{bi['ignition_probability']}; {bi['occupancy_probability']}</td><td>-</td><td>[H]</td></tr>
<tr><td>Tolerable frequency of C1; fatalities per event</td><td>{bi['tolerable_frequency_per_year']:.0e}; {bi['fatalities_per_event']}</td><td>1/yr; -</td><td>[H]</td></tr>
<tr><td>BPCS maximum risk reduction</td><td>10</td><td>-</td><td>[C] <code>data/lopa_criteria.yml</code>, IEC 61511-1 (2016) 9.3, status unverified (F6)</td></tr>
<tr><td>SIF λ<sub>DU</sub> and proof-test interval, 1oo1</td><td>{bi['sif_lambda_du_per_hour']:.0e}; {bi['sif_proof_test_interval_hours']:.0f}</td><td>1/h; h</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<table><thead><tr><th>Barrier</th><th>Name</th><th>Side</th><th>Path</th><th>Claimed PFD [-]</th><th>Elements</th><th>BPCS</th></tr></thead><tbody>{barrier_rows}</tbody></table>
<p class="caption">Table 3. Synthetic bow-tie barriers [H]. T1 starts with failure of BPCS-1.</p>
<p>On T2, B3 and B5 act after initial loss of containment. The model assumes either can stop the leak within the isolation window. Their credit applies only to a sustained release. C1 assumes ignition, occupancy and failure of deluge to protect occupants. Deluge does not prevent ignition [H].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Individual risk per annum IRPA = f × P(fatality | event) [S]. The region is Intolerable for IRPA ≥ upper line, Broadly Acceptable for IRPA ≤ lower line, and Tolerable/ALARP between them; a value equal to a line takes the outer region [S]. Gross disproportion: the measure is required if and only if cost &lt; GDF × benefit; the ratio cost / benefit is reported [S]. A register entry's expected fatalities per year is f × N, the PLL contribution of one scenario (the module cites IMO MSC-MEPC.2/Circ.12/Rev.2, appendix 5, section 3.2.3) [S]. The collision frequency is transits per year × collision probability per transit [S]. The register returns no total, because alternative scenarios can overlap [S].</p>
<p>Bow tie (the module cites CCPS 2001 chapter 7 and the IEC 61511-3:2016 Annex F method): threat path f<sub>i</sub> = F<sub>i</sub> × ∏ credited preventive PFD; top event f<sub>top</sub> = Σ f<sub>i</sub>; consequence path f<sub>c</sub> = Σ (f<sub>i</sub> × ∏ mitigative PFDs credited on threat i) × ∏ modifiers; required SIF PFD = f<sub>tol</sub> / f<sub>c</sub> [S]. Credit rules: a barrier sharing an element with its threat's initiating cause is not credited; a BPCS layer is credited at no better than PFD = 1 / RRF<sub>max</sub>; of barriers on one path sharing an element, the lower credited PFD is credited and the other is not [S]. Mitigation excludes elements shared with the initiating cause or credited preventive barriers. Each barrier record lists the reasons for its credit and, when credit differs, the credited PFD for each threat. The consequence lists only barriers credited on every threat. It is unprotected if any threat lacks credited mitigation. Different barriers can cover different threats. The SIF check uses the combined consequence frequency [S]. The SIL band follows <code>sil_analysis.classify_sil</code> with the assumed lower edge inclusive; a 1oo1 SIF has PFDavg = λ<sub>DU</sub> T / 2 [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>IRPA = 1.0e-3 × 0.2 = 2.0e-4 per year. 1e-6 &lt; 2.0e-4 &lt; 1e-3, so the region is Tolerable/ALARP and a demonstration is required [H].</p>
<p>Gross disproportion: GDF × benefit = 3 × 1.0e6 = 3.0e6. A cost of 2.0e6 is below 3.0e6, so the measure is required; ratio 2.0e6 / 1.0e6 = 2.000. At a cost of 3.0e6 the cost equals GDF × benefit and the measure is grossly disproportionate (the test is strict) [H].</p>
<p>Register: catenary top tension T = H + w h, so H = 300 − 1000 × 100 / 1000 = 200 kN; the API returns T = {t['top']:.3f} kN and H = {t['horizontal']:.3f} kN, kept as context only [H, S]. Line break: 0.02 × 0.5 = 0.01 fatalities per year. Collision: 1000 × 0.0002 = 0.2 collisions per year, × 0.5 = 0.1 fatalities per year. Without a collision probability and a consequence, the third entry has no value and lists the missing fields {esc(', '.join(data['collision_missing_inputs']))} [H, S].</p>
<p>Bow tie, T1: B1 shares BPCS-1 with the initiating cause and is not credited; B2 is credited, so f<sub>1</sub> = 0.1 × 0.01 = 1.0e-3 per year. T2: B3 claims 0.01 but is a BPCS layer, credited at 1 / 10 = 0.1; B5 (0.05) and B4 (0.1) share PT-7, so B5, the lower, is credited and B4 is not; f<sub>2</sub> = 0.4 × 0.1 × 0.05 = 2.0e-3 per year. f<sub>top</sub> = 3.0e-3 per year; shares 1/3 and 2/3; T2 governs. C1: f<sub>c</sub> = 3.0e-3 × 0.1 × 0.5 × 0.1 = 1.5e-5 per year. PFD<sub>req</sub> = 1e-6 / 1.5e-5 = 1/15, in [0.01, 0.1), so SIL 1. The 1oo1 SIF: 1e-6 × 8760 / 2 = 4.38e-3 ≤ 1/15, so it meets the requirement (its own band is SIL 2). Register record: 1.5e-5 × 0.5 = 7.5e-6 fatalities per year [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_safety_case_module_report.py</code> asserts every value above against the hand arithmetic written out with numbers, checks each sweep row against the boundary rules (the test applies the assumed SIL bands independently), rebuilds the report byte for byte and checks the manifest digests [T]. <code>tests/asset_integrity/test_alarp_demonstration.py</code> holds the F1 overflow test. <code>tests/asset_integrity/test_bowtie_lopa.py</code> checks the shared valve in F7. The comparator is hand calculation; no independent reference calculation or published worked example exists for this arithmetic in the repository.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>IRPA [1/yr]</th><th>Region</th><th>ALARP demonstration</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. IRPA sweep with the default lines; 1e-6 and 1e-3 sit on the lines and take the outer regions.</p>
<table><thead><tr><th>Cost [currency]</th><th>Cost / benefit [-]</th><th>Grossly disproportionate</th><th>Measure required</th></tr></thead><tbody>{cost_rows}</tbody></table>
<p class="caption">Table 6. Cost sweep at benefit 1.0e6 and GDF 3; the change of disposition is at cost = 3.0e6.</p>
<table><thead><tr><th>Hazard</th><th>Frequency [1/yr]</th><th>Fatalities per event [-]</th><th>Expected fatalities [1/yr]</th><th>Status</th></tr></thead><tbody>{reg_rows}</tbody></table>
<p class="caption">Table 7. Register entries; the CSV round trip returns an equal register: {'yes' if data['csv_round_trip_equal'] else 'no'}.</p>
<table><thead><tr><th>Barrier</th><th>Claimed PFD</th><th>Credited PFD</th><th>BPCS capped</th><th>Shared elements</th></tr></thead><tbody>{credit_rows}</tbody></table>
<p class="caption">Table 8. Bow-tie barrier credit from the public API.</p>
<table><thead><tr><th>Threat</th><th>Frequency [1/yr]</th><th>Share [-]</th><th>Credited barriers</th></tr></thead><tbody>{threat_rows}</tbody></table>
<p class="caption">Table 9. Threat paths; governing threat {esc(bt['governing_threat_id'])}.</p>
<table><thead><tr><th>Tolerable f [1/yr]</th><th>Required PFD [-]</th><th>SIF needed</th><th>SIL</th><th>Message</th></tr></thead><tbody>{sil_rows}</tbody></table>
<p class="caption">Table 10. Tolerable-frequency sweep at f<sub>c</sub> = 1.5e-5 per year; required_sif output.</p>
<p>The IEC 61508-1 Table 2 attribution and band endpoints are assumed. Verification against the source is not established. The classifier uses inclusive lower edges at 1e-2, 1e-3, 1e-4 and 1e-5 for SIL 1 through 4. The final row requires 1e-10 / 1.5e-5 ≈ 6.67e-6, below the assumed 1e-5 floor. The software caps the label at 4. Further risk reduction is needed [S].</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>risk_from_likelihood_consequence</code> checked that each input is finite but not the product: 1e200 × 1e200 returned inf. It now raises ValueError [S, T].</li>
<li><b>F2, open.</b> The default lines 1e-3 and 1e-6 per year are attributed in the docstring to HSE R2P2 (2001) without a paragraph locator. The R2P2 PDF was not reachable from hse.gov.uk on 2026-12-25 (HTTP 404 at three addresses), so the locators are not established here. Callers should pass project criteria through <code>ALARPThresholds</code>.</li>
<li><b>F3, open.</b> The default GDF of 3 and the docstring range "~1 to ~10" carry no cited source [S]. A GDF is a project choice; the default is recommended to be removed or cited.</li>
<li><b>F4, open.</b> With cost = 0 and benefit = 0 the result is grossly disproportionate (0 ≥ 0) while the ratio reads 0.0, below any GDF [S]. The two fields disagree; the intended disposition of a measure with no benefit needs a decision.</li>
<li><b>F5, open.</b> <code>ALARPThresholds</code> accepts an upper line above 1 per year, which is not a probability per annum [S].</li>
<li><b>F6, open.</b> The BPCS credit limit (RRF 10) is read from <code>data/lopa_criteria.yml</code>, whose IEC 61511-1 (2016) entry has status unverified: the sub-clause and page are not established against a held copy [C].</li>
<li><b>F7, fixed.</b> In a synthetic case with no modifiers, a single valve with PFD 0.01 appeared on both sides of the top event. Counting its failure twice gave 1e-5 per year. Counting it once gives 0.1 × 0.01 = 1e-3 per year, ten times the target of 1e-4 per year. An independent SIF needs PFD ≤ 0.1 [S, T].</li>
<li>NOT_EVALUATED: failure-rate data, consequence modelling, societal risk (F-N curves), NORSOK Z-013 and ISO 17776 clause checks, and any regulatory acceptance.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 needs the R2P2 text to add locators; F3 to F5 need decisions on intended behaviour before results change.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below. Its docstrings cite UK SI 2015/398 regulation 16 and IMO MSC-MEPC.2/Circ.12/Rev.2 (2018).</li>
<li>[C] <code>{PACKAGE}/data/lopa_criteria.yml</code>; digest below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Safety-case module report

The [module report](index.html) reviews `src/digitalmodel/asset_integrity/safety_case`
(ALARP classification, gross-disproportion check, MAH register, the two
scenario helpers and the bow-tie LOPA), works a synthetic case by hand and
sweeps the individual risk, the measure cost and the tolerable frequency. It
records two fixed defects (risk overflow and duplicate credit for a shared
valve) and five open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_safety_case_module_report.py --output-dir docs/reports/modules/safety_case
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_safety_case_module_report.py` checks the hand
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
