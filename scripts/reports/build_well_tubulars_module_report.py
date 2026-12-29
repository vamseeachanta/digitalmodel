# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the well/tubulars casing design-check module report with external scratch only."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/well/tubulars"
REVIEWED_REVISION = "141aa9fad546739326081a121d16454ac96e5be7"
CHANGES = [{
    "revision": "A", "date": "2026-12-19",
    "change": "Initial module report added to expose the input, method and answer chain of the casing ratings and production-casing design checks, with two open findings (triaxial load case and isotropic VME envelope root selection) recorded and reproduced; no source change.",
}, {
    "revision": "B", "date": "2026-12-20",
    "change": "A design factor shown beside its minimum (Table 4 and the summary) now carries the digits that separate it from that minimum, so a factor of 1.0996 against 1.10 reads 1.0996, not 1.100, beside a failed check (PRO-122). No calculated number or pass result changed, and every design factor of this example reads as in revision A.",
}, {
    "revision": "C", "date": "2026-12-23",
    "change": "Finding F2 is closed (#6275): IsotropicVmeEnvelope.compute now returns the burst root from axial compression to tension and the collapse root back on the same grid, so Table 5 has a burst and a collapse point at every axial force; for example point 4 changes from (-81,028.7 lbf, +16,874.0 psi) to (+729,258.7 lbf, +17,954.8 psi), and every point is now checked against hand values of the closed ellipse. The public function inventory now lists api_5c3_collapse.py (NOT_EVALUATED), which was added to the package after revision B. Section 2 and the source list now name revision 141aa9f as the historical baseline of revisions A and B; the revision C calculation source is identified by the SHA-256 digests in section 10, because 141aa9f does not contain the revision C code. Table 5 labels zero axial force (points 2 and 7) none instead of tension. No casing rating, load profile, design factor or pass result of this example changed.",
}, {
    "revision": "D", "date": "2026-12-25",
    "change": "The public function inventory now lists burst_collapse_limits.py (#7859, NOT_EVALUATED), which was added to the package after revision C, and casing_design.gas_column_gradient_psi_ft (#7909, NOT_EVALUATED), the real-gas column gradient that may replace the 0.1 psi/ft default. Section 10 digests now include burst_collapse_limits.py. No casing rating, load profile, design factor or pass result of this example changed.",
}, {
    "revision": "E", "date": "2026-12-26",
    "change": "check_collapse now derates the collapse rating for internal pressure (#6015). It requires a positive total depth and a nonnegative hanging weight when supplied. Buoyancy requires a mud density from zero up to but excluding the steel density of 65.4 ppg. PressureProfile requires strictly increasing depths so interpolation cannot hide a pressure step. collapse_pressure rejects yields below about 17,302 psi because the regime limits have no root or fall out of order. This example uses full evacuation without hanging weight. Its calculated values and verdicts are unchanged.",
}, {
    "revision": "F", "date": "2026-12-26",
    "change": "Close finding F1. Check both leak and frac for triaxial stress and compare burst factors against each case’s minimum.",
}, {
    "revision": "G", "date": "2026-12-27",
    "change": "Identify the leak-only burst relaxation and validate the frac pressure limit inputs.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", "casing.py", "casing_design.py", "design_envelope.py",
    "tubing_design.py", "sucker_rod.py", "api_5c3_collapse.py",
    "burst_collapse_limits.py",
)] + [
    "scripts/reports/build_well_tubulars_module_report.py",
    "tests/reporting/test_well_tubulars_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
# Every public top-level class or function, per file. Drift fails the build.
# Status words: "Evaluated" means exercised in section 5 against hand arithmetic.
INVENTORY = {
    "casing.py": {
        "CasingGrade": "Frozen grade record: minimum and maximum yield, minimum tensile [psi]. Catalog values NOT_EVALUATED.",
        "casing_grade": "Case-insensitive grade lookup; KeyError on unknown grade. Evaluated (P110).",
        "internal_yield_pressure": "Burst rating 0.875 x 2 Yp t / D [psi]. Evaluated.",
        "pipe_body_yield_strength": "Axial body yield Yp x metal area [lbf]. Evaluated.",
        "collapse_pressure": "Four-regime collapse rating [psi] and regime name, selected on D/t. Evaluated (plastic regime only).",
        "table_collapse_pressure": "Four-regime collapse [psi] and regime at D/t rounded to two decimals, an inferred table convention. NOT_EVALUATED.",
        "Casing": "Product: OD, wall [in], grade, optional weight [lb/ft] and drift [in]; rating properties and to_tubular_geometry. Evaluated.",
        "list_sizes": "Sorted casing (OD, weight) catalog keys. NOT_EVALUATED.",
        "wall_for_size": "Catalog wall [in] for a casing (OD, weight) key. Evaluated (5.5 in, 23 lb/ft).",
        "casing": "Builds a Casing from grade plus weight or wall; default drift for OD up to 8.625 in. Evaluated.",
        "list_tubing_sizes": "Sorted tubing catalog keys. NOT_EVALUATED.",
        "tubing_wall_for_size": "Catalog wall [in] for a tubing key. NOT_EVALUATED.",
        "tubing": "Builds a tubing product (Casing class) from the tubing catalog. NOT_EVALUATED.",
    },
    "casing_design.py": {
        "api_round_pressure_psi": "Rounds a pressure to 10 psi with Python round (ties to even). Evaluated.",
        "api_round_force_lbf": "Rounds a force to 1,000 lbf with Python round. Evaluated.",
        "PressureProfile": "Piecewise-linear pressure [psi] at strictly increasing depths [ft]. Evaluated.",
        "fluid_column_profile": "Surface pressure plus 0.052 x density x depth [psi]. Evaluated.",
        "shut_in_tubing_pressure": "Reservoir pressure minus gas gradient x depth [psi]. Evaluated.",
        "gas_column_gradient_psi_ft": "Average real-gas column gradient (p_bh - WHP) / TVD [psi/ft] from well.gas_column. NOT_EVALUATED.",
        "tubing_leak_internal_profile": "Shut-in tubing pressure on the packer-fluid column [psi]. Evaluated.",
        "injection_internal_profile": "Surface pressure on the injected-fluid column, no friction [psi]. Evaluated.",
        "burst_external_profile": "Mud to TOC, mix water to outer shoe, pore gradient to TD [psi]. Evaluated.",
        "full_evacuation_internal_profile": "Zero internal pressure [psi]. Evaluated (collapse default).",
        "DesignFactors": "Minimum design factors; leak burst minimum relaxed below an SICP threshold. Evaluated (defaults).",
        "ModeCheckResult": "Rating, maximum load, minimum DF, governing depth, required DF, pass flag. Evaluated.",
        "check_burst": "Rounded burst rating over the maximum net internal pressure on a depth grid. Evaluated.",
        "reduced_yield_under_tension": "Axial-stress-reduced yield [psi]. NOT_EVALUATED.",
        "collapse_pressure_under_tension": "Collapse at the reduced yield [psi]. NOT_EVALUATED.",
        "check_collapse": "Rounded rating over maximum net external pressure without weight or internal-pressure derating. With weight or internal-pressure derating, use full precision at each depth. Both editions fail the combined check below 24,000 psi equivalent yield. Evaluated (uniaxial only).",
        "buoyancy_factor": "1 - mud density / 65.4 [-] for 0 ≤ mud density < 65.4 ppg. Evaluated.",
        "axial_load_profile": "Buoyed hanging weight plus adders [lbf] against depth. Evaluated.",
        "ballooning_tension_delta_lbf": "2 nu dP_i A_i [lbf]. NOT_EVALUATED.",
        "cooling_tension_delta_lbf": "E alpha dT A_s [lbf]. NOT_EVALUATED.",
        "check_tension": "Rounded body yield over the maximum buoyed tension. Evaluated.",
        "check_triaxial": "Minimum yield over the maximum VME stress (thin-wall hoop, axial, no radial or torsion). Evaluated.",
        "max_frac_surface_pressure": "Least surface pressure keeping the burst DF at its minimum over depth [psi]. Evaluated.",
        "h2s_partial_pressure_psia": "ppm x total pressure / 1e6 [psia]. NOT_EVALUATED.",
        "SourServiceAssessment": "Sour-screen record. NOT_EVALUATED.",
        "sour_service_screen": "H2S partial-pressure and total-pressure screen with grade list. NOT_EVALUATED.",
        "grade_sour_ok": "Grade minimum service temperature check. NOT_EVALUATED.",
        "ConnectionClass": "Connection family with screening tension efficiency. NOT_EVALUATED.",
        "connection_class": "Connection family lookup. NOT_EVALUATED.",
        "ProductionCasingWell": "Well-side inputs for the orchestrated check. Evaluated.",
        "check_production_casing": "Burst (governing of leak and frac), evacuation collapse, tension, triaxial. Evaluated; see finding F1.",
    },
    "design_envelope.py": {
        "TubularGeometry": "OD, ID, SMYS, burst and collapse ratings; derived wall, mean diameter, area, yield force. Evaluated via Casing.to_tubular_geometry.",
        "compute_hoop_stress": "Thin-wall mean-diameter hoop stress [psi]. Evaluated (through check_triaxial).",
        "compute_vme_stress": "sqrt(sa^2 + st^2 - sa st + 3 tau^2) [psi]. Evaluated (through check_triaxial).",
        "IsotropicVmeEnvelope": "Closed envelope of axial force against differential pressure on the VME limit. Probed at 10 points (Table 5); F2 closed in revision C.",
        "ApiEllipseEnvelope": "Rated burst and collapse pressures each multiplied by an ellipse root, a model assumption, not a verified API clause. NOT_EVALUATED.",
        "AnisotropicVmeEnvelope": "VME envelope with separate axial and hoop yields. NOT_EVALUATED here; same closed sweep as IsotropicVmeEnvelope.",
        "design_envelope_points": "Dictionary of the envelope curves. NOT_EVALUATED.",
    },
    "tubing_design.py": {
        "shut_in_tubing_profile": "Tubing internal profile at shut-in. NOT_EVALUATED.",
        "packer_fluid_annulus_profile": "Annulus packer-fluid profile. NOT_EVALUATED.",
        "shut_in_piston_force_lbf": "Packer piston force at shut-in. NOT_EVALUATED.",
        "TubingWell": "Well-side inputs for the tubing check. NOT_EVALUATED.",
        "check_production_tubing": "Shut-in burst and maximum free-seal hook load over shut-in and evacuation. Evacuated collapse combines full external pressure with maximum evacuated tension. Below tubing OD, only hydrostatic annulus pressure contributes to end force because surface pressure can bleed off. NOT_EVALUATED.",
    },
    "sucker_rod.py": {
        "RodGrade": "Rod grade record. NOT_EVALUATED.",
        "rod_grade": "Rod grade lookup. NOT_EVALUATED.",
        "rod_area": "Rod cross-section area. NOT_EVALUATED.",
        "modified_goodman_allowable": "Modified Goodman allowable stress. NOT_EVALUATED.",
        "SuckerRod": "Rod product with Goodman check. NOT_EVALUATED.",
        "sucker_rod": "Rod product builder. NOT_EVALUATED.",
        "RodTaperSection": "Taper section record. NOT_EVALUATED.",
        "rod_string_goodman": "Goodman check over a tapered string. NOT_EVALUATED.",
    },
    "api_5c3_collapse.py": {
        "formula_factors": "Collapse formula factors A, B, C from yield [psi]. NOT_EVALUATED.",
        "transition_factors": "Transition collapse factors F, G from yield and A, B. NOT_EVALUATED.",
        "yield_collapse_pressure": "Yield-strength collapse pressure [psi]. NOT_EVALUATED.",
        "plastic_collapse_pressure": "Plastic collapse pressure [psi]. NOT_EVALUATED.",
        "transition_collapse_pressure": "Transition collapse pressure [psi]. NOT_EVALUATED.",
        "elastic_collapse_pressure": "Elastic collapse pressure [psi]. NOT_EVALUATED.",
        "collapse_regime_limits": "D/t limits between the collapse regimes. NOT_EVALUATED.",
        "collapse_pressure_from_factors": "Collapse pressure [psi] and regime for given factors. NOT_EVALUATED.",
        "pipe_end_areas": "Areas inside the outside and inside diameters. NOT_EVALUATED.",
        "axial_stress_from_effective_tension": "Axial wall stress from effective tension. NOT_EVALUATED.",
        "axial_stress_equivalent_yield": "Yield of the axial stress equivalent grade. NOT_EVALUATED.",
        "equivalent_external_pressure": "Equivalent external pressure with internal pressure. NOT_EVALUATED.",
        "burst_pressure": "Internal yield pressure with wall tolerance. NOT_EVALUATED.",
        "fluid_column_pressure": "Pressure at the foot of a fluid column. NOT_EVALUATED.",
    },
    "burst_collapse_limits.py": {
        "axial_wall_stress": "Axial wall stress Fa / pipe-body area [psi]. NOT_EVALUATED.",
        "burst_limits": "Burst pressures by eleven closed-form limits [psi], with basis labels. NOT_EVALUATED.",
        "timoshenko_collapse": "Timoshenko ring collapse with initial ovality [psi]. NOT_EVALUATED.",
        "tamano_collapse": "Tamano collapse with ovality, eccentricity and residual stress [psi]. NOT_EVALUATED.",
    },
}


def json_text(value):
    """Use stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate(scratch):
    """Call normal public APIs using explicitly synthetic well inputs [H]."""
    from digitalmodel.well.tubulars import (
        IsotropicVmeEnvelope, ProductionCasingWell, api_round_pressure_psi,
        burst_external_profile, casing, check_production_casing, check_triaxial,
        fluid_column_profile, injection_internal_profile, max_frac_surface_pressure,
        tubing_leak_internal_profile,
    )
    from digitalmodel.well.tubulars.casing import _collapse_constants
    from digitalmodel.well.tubulars.casing_design import buoyancy_factor

    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    # [H] Synthetic arithmetic fixture; not a project well or a product selection.
    inputs = {
        "grade": "P110", "od_in": 5.5, "weight_ppf": 23.0,
        "td_ft": 10000.0, "mud_ppg": 10.0, "toc_ft": 4000.0, "outer_shoe_ft": 8000.0,
        "pore_ppg": 9.0, "mix_water_ppg": 8.4, "reservoir_pressure_psi": 6000.0,
        "packer_fluid_ppg": 8.6, "gas_gradient_psi_ft": 0.1,
        "frac_surface_pressure_psi": 8000.0, "frac_fluid_ppg": 8.6,
        "depth_reference": "true vertical depth below the wellhead; synthetic",
    }
    product = casing(inputs["grade"], od_in=inputs["od_in"], weight_ppf=inputs["weight_ppf"])
    well = ProductionCasingWell(
        td_ft=inputs["td_ft"], mud_ppg=inputs["mud_ppg"], toc_ft=inputs["toc_ft"],
        outer_shoe_ft=inputs["outer_shoe_ft"],
        reservoir_pressure_psi=inputs["reservoir_pressure_psi"],
        packer_fluid_ppg=inputs["packer_fluid_ppg"],
        frac_surface_pressure_psi=inputs["frac_surface_pressure_psi"],
        frac_fluid_ppg=inputs["frac_fluid_ppg"], mix_water_ppg=inputs["mix_water_ppg"],
        pore_ppg=inputs["pore_ppg"], gas_gradient_psi_ft=inputs["gas_gradient_psi_ft"],
    )
    results = check_production_casing(product, inputs["weight_ppf"], well)
    td, mud = inputs["td_ft"], inputs["mud_ppg"]
    external = burst_external_profile(mud, inputs["toc_ft"], inputs["outer_shoe_ft"], td,
                                      mix_water_ppg=inputs["mix_water_ppg"], pore_ppg=inputs["pore_ppg"])
    leak = tubing_leak_internal_profile(inputs["reservoir_pressure_psi"], td,
                                        inputs["packer_fluid_ppg"], td, inputs["gas_gradient_psi_ft"])
    frac = injection_internal_profile(inputs["frac_surface_pressure_psi"], inputs["frac_fluid_ppg"], td)
    evac = fluid_column_profile(mud, td)
    leak_triaxial = check_triaxial(product, leak, external, inputs["weight_ppf"], td, mud)
    frac_triaxial = check_triaxial(product, frac, external, inputs["weight_ppf"], td, mud)
    a, b, c, f, g = _collapse_constants(product.grade.min_yield_psi)
    envelope = IsotropicVmeEnvelope(product.to_tubular_geometry(), 1.0).compute(10)
    anchors = sorted(set(external.depths_ft) | {0.0, td})
    return {
        "inputs": inputs,
        "product": {
            "wall_in": product.wt_in, "id_in": product.id_in, "d_over_t": product.d_over_t,
            "drift_in": product.drift_in, "metal_area_in2": product.metal_area_in2,
            "min_yield_psi": product.grade.min_yield_psi,
            "burst_psi": product.burst_psi, "burst_rated_psi": api_round_pressure_psi(product.burst_psi),
            "collapse_psi": product.collapse_psi, "collapse_regime": product.collapse_regime,
            "collapse_constants": {"A": a, "B": b, "C": c, "F": f, "G": g},
            "body_yield_lbf": product.body_yield_lbf,
            "buoyancy_factor": buoyancy_factor(mud),
        },
        "profiles": [
            {"depth_ft": z, "external_psi": float(external.at(z)), "leak_internal_psi": float(leak.at(z)),
             "frac_internal_psi": float(frac.at(z)), "evacuation_external_psi": float(evac.at(z))}
            for z in anchors
        ],
        "checks": {mode: result.as_dict() for mode, result in results.items()},
        "leak_triaxial": leak_triaxial.as_dict(),
        "frac_triaxial": frac_triaxial.as_dict(),
        "max_frac_surface_pressure_psi": max_frac_surface_pressure(product, inputs["frac_fluid_ppg"], external, td),
        "vme_envelope_probe": [[float(x), float(y)] for x, y in envelope],
    }


def _public_names(path):
    tree = ast.parse((ROOT / PACKAGE / path).read_text(encoding="utf-8"))
    return [node.name for node in tree.body
            if isinstance(node, (ast.ClassDef, ast.FunctionDef)) and not node.name.startswith("_")]


def inventory_rows():
    """Bind the human inventory to the public symbols of every package file."""
    present = {p.name for p in (ROOT / PACKAGE).glob("*.py")} - {"__init__.py"}
    if present != set(INVENTORY):
        raise ValueError("Package module inventory has drifted")
    rows = []
    for path in sorted(INVENTORY):
        names = _public_names(path)
        if set(names) != set(INVENTORY[path]):
            raise ValueError(f"Public symbol inventory has drifted in {path}")
        rows += [f'<tr><td><code>{html.escape(path)}</code></td><td><code>{html.escape(name)}</code></td>'
                 f'<td>{html.escape(INVENTORY[path][name])} [S]</td></tr>' for name in names]
    return "".join(rows)


def psi(value):
    return f"{value:,.1f}"


def df_text(value, minimum=None):
    """Three decimals; beside its minimum, the digits that separate the two (PRO-122)."""
    if minimum is None:
        return f"{value:.3f}"
    from digitalmodel.common.limits import display_round
    shown = display_round(value, 3, minimum)
    return f"{shown:.3f}" if round(shown, 3) == shown else f"{shown:.12g}"


def bar_figure(checks, leak_triaxial):
    """Design-factor bars; lengths are presentation coordinates proportional to DF."""
    rows = [(f"{mode} ({checks[mode]['load_case']})", checks[mode]) for mode in ("burst", "collapse", "tension", "triaxial")]
    rows.append(("triaxial, leak case (finding F1)", leak_triaxial))
    scale = 400 / 4.0
    parts = []
    for i, (label, row) in enumerate(rows):
        y = 20 + 40 * i
        width = scale * min(row["min_design_factor"], 4.0)
        req = 300 + scale * row["required_design_factor"]
        parts.append(
            f'<rect x="300" y="{y}" width="{width:.1f}" height="24" fill="var(--brand)"/>'
            f'<line x1="{req:.1f}" y1="{y - 3}" x2="{req:.1f}" y2="{y + 27}" stroke="currentColor" stroke-width="2"/>'
            f'<text x="10" y="{y + 17}">{html.escape(label)}</text>'
            f'<text x="{300 + width + 6:.1f}" y="{y + 17}">{row["min_design_factor"]:.3f}</text>')
    return (f'<svg viewBox="0 0 760 230" role="img" aria-label="Design factors by mode">{"".join(parts)}'
            f'<text x="300" y="225">0</text><text x="690" y="225">DF = 4</text></svg>')


def profile_figure(profiles, td):
    """Pressure against depth from the anchor points; depth increases downwards."""
    pmax = max(max(r["frac_internal_psi"], r["external_psi"], r["evacuation_external_psi"]) for r in profiles)
    x0, x1, y0, y1 = 60, 700, 20, 300

    def xy(p, z):
        return x0 + (x1 - x0) * p / pmax, y0 + (y1 - y0) * z / td

    series = (("external_psi", "external (burst backup)", "4"),
              ("leak_internal_psi", "tubing-leak internal", ""),
              ("frac_internal_psi", "frac screen-out internal", "8 3"),
              ("evacuation_external_psi", "mud column (evacuation collapse)", "2 2"))
    parts = [f'<line x1="{x0}" y1="{y0}" x2="{x0}" y2="{y1}" stroke="currentColor"/>',
             f'<line x1="{x0}" y1="{y0}" x2="{x1}" y2="{y0}" stroke="currentColor"/>']
    for k, (key, label, dash) in enumerate(series):
        pts = " ".join(f"{a:.1f},{b:.1f}" for a, b in (xy(r[key], r["depth_ft"]) for r in profiles))
        style = f' stroke-dasharray="{dash}"' if dash else ""
        parts.append(f'<polyline points="{pts}" fill="none" stroke="currentColor" stroke-width="2"{style}/>')
        parts.append(f'<line x1="{x0}" y1="{330 + 22 * k}" x2="{x0 + 40}" y2="{330 + 22 * k}" stroke="currentColor" stroke-width="2"{style}/>'
                     f'<text x="{x0 + 46}" y="{335 + 22 * k}">{html.escape(label)}</text>')
    parts.append(f'<text x="{x0}" y="14">0 psi</text><text x="{x1 - 80}" y="14">{pmax:,.0f} psi</text>'
                 f'<text x="4" y="{y0 + 5}">0 ft</text><text x="4" y="{y1}">{td:,.0f} ft</text>')
    return f'<svg viewBox="0 0 720 420" role="img" aria-label="Pressure profiles against depth">{"".join(parts)}</svg>'


def render(data):
    """Render a self-contained report using the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    escape = html.escape
    history = "".join(
        f'<tr><td>{escape(row["revision"])}</td><td>{escape(row["date"])}</td><td>{escape(row["change"])}</td></tr>'
        for row in CHANGES)
    provenance = "".join(
        f'<li><code>{escape(path)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>'
        for path in SOURCES)
    i, p, k = data["inputs"], data["product"], data["product"]["collapse_constants"]
    lt = data["leak_triaxial"]
    ch, ft = data["checks"], data["frac_triaxial"]
    burst, col, ten, tri = ch["burst"], ch["collapse"], ch["tension"], ch["triaxial"]
    prof = {r["depth_ft"]: r for r in data["profiles"]}
    top, toc, shoe, tdr = (prof[z] for z in (0.0, i["toc_ft"], i["outer_shoe_ft"], i["td_ft"]))
    sitp = top["leak_internal_psi"]
    tension0 = ten["max_load"]
    burst_leak = top["leak_internal_psi"] - top["external_psi"]
    profile_rows = "".join(
        f'<tr><td>{r["depth_ft"]:,.0f}</td><td>{psi(r["external_psi"])}</td><td>{psi(r["leak_internal_psi"])}</td>'
        f'<td>{psi(r["leak_internal_psi"] - r["external_psi"])}</td><td>{psi(r["frac_internal_psi"])}</td>'
        f'<td>{psi(r["frac_internal_psi"] - r["external_psi"])}</td><td>{psi(r["evacuation_external_psi"])}</td><td>[H, S]</td></tr>'
        for r in data["profiles"])
    check_rows = "".join(
        f'<tr><td>{escape(mode)}</td><td>{escape(row["load_case"])}</td><td>{row["rating"]:,.1f}</td>'
        f'<td>{row["max_load"]:,.1f}</td><td>{row["governing_depth_ft"]:,.0f}</td><td>{df_text(row["min_design_factor"], row["required_design_factor"])}</td>'
        f'<td>{row["required_design_factor"]:.2f}</td><td>{row["passes"]}</td><td>[H, S]</td></tr>'
        for mode, row in list(ch.items()) + [("triaxial (leak case, called directly)", lt)])
    env = data["vme_envelope_probe"]
    env_rows = "".join(
        f'<tr><td>{n}</td><td>{x:,.0f}</td><td>{"none" if abs(x) < 0.5 else "compression" if x < 0 else "tension"}</td><td>{y:,.1f}</td>'
        f'<td>{"burst" if y > 0 else "collapse" if y < 0 else "zero"}</td></tr>' for n, (x, y) in enumerate(env))
    numbers = [
        ("Catalog wall, 5.5 in 23 lb/ft", f"{p['wall_in']:.3f} in", "[S] catalog value; NOT_EVALUATED against API 5CT"),
        ("Minimum yield, P110", f"{p['min_yield_psi']:,.0f} psi", "[S] catalog value; NOT_EVALUATED against API 5CT"),
        ("D/t", f"{p['d_over_t']:.3f}", "[H, S]"),
        ("Burst, unrounded / rated", f"{psi(p['burst_psi'])} / {p['burst_rated_psi']:,.0f} psi", "[H, S]"),
        ("Collapse constants A, B, C, F, G", f"{k['A']:.5f}, {k['B']:.6f}, {k['C']:.2f}, {k['F']:.5f}, {k['G']:.6f}", "[H, S]"),
        ("Collapse, unrounded / rated; regime", f"{psi(p['collapse_psi'])} / {col['rating']:,.0f} psi; {p['collapse_regime']}", "[H, S]"),
        ("Metal area; body yield, unrounded / rated", f"{p['metal_area_in2']:.4f} in2; {p['body_yield_lbf']:,.1f} / {ten['rating']:,.0f} lbf", "[H, S]"),
        ("Buoyancy factor at 10 ppg", f"{p['buoyancy_factor']:.6f}", "[H, S]"),
        ("Default drift (ID - 0.125 in)", f"{p['drift_in']:.3f} in", "[S]"),
        ("Maximum frac surface pressure at DF 1.25", f"{psi(data['max_frac_surface_pressure_psi'])} psi", "[H, S]"),
        ("Design-factor minimums 1.25 / 1.1 (leak only, SICP < 5,000 psi) / 1.1 / 1.4 / 1.25", "as implemented", "[S]"),
        ("Constants 0.052 psi/ft per ppg, steel 65.4 ppg, 0.875 wall factor, 46.95e6 psi elastic constant", "as implemented", "[S]"),
        ("Standards conformance of every constant, catalog value and form", "NOT_EVALUATED", "-"),
    ]
    number_rows = "".join(
        f'<tr><td>{escape(name)}</td><td>{escape(value)}</td><td>{escape(basis)}</td></tr>' for name, value, basis in numbers)
    hoop_frac = ft["max_load"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Well tubulars module analysis</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }} svg text {{ fill: currentColor; font-size: 13px; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Well tubulars module analysis</h1>
<p>Public API of <code>well/tubulars</code>: casing ratings and the production-casing design checks as implemented; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Calculation</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 10,000 ft well with 5.5 in 23 lb/ft P110 production casing, the public <code>check_production_casing</code> reproduces independent hand arithmetic for every rating, load profile and design factor to floating-point roundoff [H, S, T]. Against the implemented minimums, the frac screen-out governs burst at DF {df_text(burst['min_design_factor'], burst['required_design_factor'])} (minimum {burst['required_design_factor']:.2f}), evacuation collapse gives DF {df_text(col['min_design_factor'], col['required_design_factor'])} (minimum {col['required_design_factor']:.2f}), tension DF {df_text(ten['min_design_factor'], ten['required_design_factor'])} (minimum {ten['required_design_factor']:.2f}) and the reported triaxial DF is {df_text(tri['min_design_factor'], tri['required_design_factor'])} (minimum {tri['required_design_factor']:.2f}) [H, S]. These numbers check the arithmetic of the implemented forms and constants; standards conformance is NOT_EVALUATED.</p>
<p>Revision F closes finding F1. The frac case governs triaxial stress at TD. Finding F2 is closed in revision C: <code>IsotropicVmeEnvelope.compute</code> now returns a burst and a collapse point at every axial force (Table 5). Both are described in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<h2 id="s2">2. Context and scope</h2>
<p>The package rates API casing and tubing products, builds triaxial envelopes, checks production casing and tubing against well load cases and checks sucker rods on a modified Goodman diagram. Historical baseline revision (revisions A and B): <code>{REVIEWED_REVISION}</code>; the revision E calculation source is the package source given by the SHA-256 digests in section 10, which that baseline does not produce [S]. This report evaluates the casing ratings in <code>casing.py</code> and the production-casing checks in <code>casing_design.py</code>, and probes the isotropic VME envelope (Table 5). Every other public symbol is inventoried in section 4 and marked NOT_EVALUATED.</p>
<p>Related evidence is linked, not repeated: the <a href="../../../../src/digitalmodel/well/tubulars/docs/agent-pack.md">module knowledge pack</a> holds input contracts, source citations and test inventory; the <a href="../../../../src/digitalmodel/well/tubulars/docs/worked-tubular-stress-invariants.md">tubular stress invariants worked note</a> covers the envelope stress identities; the <a href="../pipe_capacity/README.md">pipe-capacity worked example</a> covers pipeline section properties and does not overlap [W].</p>
<h2 id="s3">3. Input basis</h2>
<p>[H] defines every well input as a synthetic arithmetic value for this calculation only; no project well, operator practice or product selection is implied. The product (grade, OD, nominal weight) is chosen because the module and its tests already use it as their worked example; its wall and yield come from the module's own catalog [S].</p>
<table><thead><tr><th>Input</th><th>Unit</th><th>Basis</th></tr></thead><tbody>
<tr><td>Grade; OD; nominal weight</td><td>-; in; lb/ft</td><td>P110, 5.5, 23 [H]; wall and yield from the catalog [S].</td></tr>
<tr><td>TD; top of cement; outer casing shoe</td><td>ft</td><td>Synthetic depths, true vertical [H].</td></tr>
<tr><td>Mud; mix water; pore; packer fluid; frac fluid</td><td>lb/gal</td><td>Synthetic densities [H]; mix water at the implementation default [S].</td></tr>
<tr><td>Reservoir pressure; gas gradient</td><td>psi; psi/ft</td><td>Synthetic reservoir pressure at TD [H]; gas gradient at the implementation default [S].</td></tr>
<tr><td>Frac surface pressure</td><td>psi</td><td>Synthetic screen-out surface pressure [H].</td></tr>
<tr><td>Design-factor minimums</td><td>-</td><td>Implementation defaults [S]; a caller sets its own.</td></tr>
</tbody></table>
<p>Table 1. Input basis. Exact values follow.</p>
<pre>{escape(json_text(i))}</pre>
<h2 id="s4">4. Method and public function inventory</h2>
<p>Ratings, as implemented [S]: burst P_iy = 0.875 &times; 2 Y_p t/D; body yield F_y = Y_p &pi;(D<sup>2</sup> &minus; d<sup>2</sup>)/4; collapse by D/t against three boundaries built from the grade constants A, B, C (cubic or linear in Y_p) and the derived F, G: yield 2Y_p(D/t &minus; 1)/(D/t)<sup>2</sup>, plastic Y_p(A/(D/t) &minus; B) &minus; C, transition Y_p(F/(D/t) &minus; G), elastic 46.95&times;10<sup>6</sup>/((D/t)(D/t &minus; 1)<sup>2</sup>). In this full-evacuation example without hanging weight in the collapse check, <code>check_burst</code> and <code>check_collapse</code> round the rating to 10 psi and <code>check_tension</code> to 1,000 lbf before dividing.</p>
<p>Load cases, as implemented [S]: a fluid column adds 0.052 &times; density psi per ft. Tubing leak: SITP = reservoir pressure &minus; gas gradient &times; TD, applied on the packer fluid. Frac screen-out: surface pressure on the frac fluid with no friction. Burst backup: mud to TOC, mix water to the outer shoe, pore gradient to TD. Collapse: mud column outside, empty inside. Each check evaluates net pressure on a 201-point depth grid plus every profile anchor and reports DF = rating/maximum net load. Tension: buoyed hanging weight w(TD &minus; z)(1 &minus; &rho;_mud/65.4). Triaxial: thin-wall hoop stress &sigma;_t = &Delta;p D_m/(2t) with D_m the mean diameter, axial stress = tension/area, VME = &radic;(&sigma;_a<sup>2</sup> + &sigma;_t<sup>2</sup> &minus; &sigma;_a&sigma;_t), DF = Y_p/max VME. Only the leak check uses the reduced burst minimum of 1.1 when SICP &lt; 5,000 psi. Frac retains 1.25. Here SICP = {psi(sitp)} psi, so 1.25 applies to both burst cases.</p>
<table><thead><tr><th>File</th><th>Public symbol</th><th>Role and evaluated scope</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p>Table 2. Public classes and functions of every package file, bound to the source by the builder; drift fails the build.</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H] Product: t = {p['wall_in']:.3f} in, d = 5.500 &minus; 2 &times; 0.415 = {p['id_in']:.3f} in, D/t = {p['d_over_t']:.3f}. Burst = 0.875 &times; 2 &times; 110,000 &times; 0.415/5.5 = {psi(p['burst_psi'])} psi. Python <code>round</code> resolves the exact tie to the even multiple, giving {p['burst_rated_psi']:,.0f} psi, which is also the value the module's own golden test pins. Area = &pi;/4 &times; (5.5<sup>2</sup> &minus; 4.67<sup>2</sup>) = {p['metal_area_in2']:.4f} in<sup>2</sup>; body yield = {p['body_yield_lbf']:,.1f} lbf, rated {ten['rating']:,.0f} lbf.</p>
<p>[H] Collapse at Y_p = 110,000 psi: A = {k['A']:.5f}, B = {k['B']:.6f}, C = {k['C']:.2f}, F = {k['F']:.5f}, G = {k['G']:.6f}. D/t = {p['d_over_t']:.3f} lies between the yield-plastic and plastic-transition boundaries, so plastic collapse = 110,000 &times; ({k['A']:.5f}/{p['d_over_t']:.3f} &minus; {k['B']:.6f}) &minus; {k['C']:.2f} = {psi(p['collapse_psi'])} psi, rated {col['rating']:,.0f} psi.</p>
<p>[H] Backup: 0.052 &times; 10 &times; 4,000 = {psi(toc['external_psi'])} psi at TOC; + 0.052 &times; 8.4 &times; 4,000 = {psi(shoe['external_psi'])} psi at the shoe; + 0.052 &times; 9 &times; 2,000 = {psi(tdr['external_psi'])} psi at TD. Leak: SITP = 6,000 &minus; 0.1 &times; 10,000 = {psi(sitp)} psi; the packer-fluid gradient 0.4472 psi/ft is below the mud gradient above TOC, so net burst is largest at surface, {psi(burst_leak)} psi, DF = {p['burst_rated_psi']:,.0f}/{psi(burst_leak)} = {df_text(p['burst_rated_psi'] / burst_leak)}. Frac: net at surface {psi(burst['max_load'])} psi, DF = {p['burst_rated_psi']:,.0f}/{psi(burst['max_load'])} = {df_text(burst['min_design_factor'])}; this case governs.</p>
<p>[H] Collapse: net external at TD = 0.052 &times; 10 &times; 10,000 = {psi(col['max_load'])} psi, DF = {col['rating']:,.0f}/{psi(col['max_load'])} = {df_text(col['min_design_factor'])}. Tension: 23 &times; 10,000 &times; (1 &minus; 10/65.4) = {tension0:,.1f} lbf at surface, DF = {ten['rating']:,.0f}/{tension0:,.1f} = {df_text(ten['min_design_factor'])}.</p>
<p>[H] Triaxial, as called by <code>check_production_casing</code> (leak case): at surface &sigma;_a = {tension0:,.1f}/{p['metal_area_in2']:.4f} = {tension0 / p['metal_area_in2']:,.1f} psi and &sigma;_t = {psi(burst_leak)} &times; {(5.5 + p['id_in']) / 2:.3f}/(2 &times; 0.415) = {burst_leak * (5.5 + p['id_in']) / 2 / (2 * p['wall_in']):,.1f} psi, VME = {psi(lt['max_load'])} psi, DF = 110,000/{psi(lt['max_load'])} = {df_text(lt['min_design_factor'])}. On the frac case the maximum VME is at TD, where tension is zero and VME = |&sigma;_t| = {psi(hoop_frac)} psi, DF = {df_text(ft['min_design_factor'])}.</p>
<p>[H] Maximum frac surface pressure at DF 1.25: P_s = min over depth of ({p['burst_rated_psi']:,.0f}/1.25 &minus; 0.4472 z + p_ext(z)). The backup gradient exceeds 0.4472 psi/ft above TOC and below the shoe and is lower only between them, so the minimum is at surface, P_s = {psi(data['max_frac_surface_pressure_psi'])} psi.</p>
<figure>{profile_figure(data["profiles"], i["td_ft"])}<figcaption>Figure 1. Generated pressure profiles at the anchor depths from public API output [H, S].</figcaption></figure>
<figure>{bar_figure(ch, lt)}<figcaption>Figure 2. Generated minimum design factors from public API output; the vertical tick marks the implemented minimum for each mode [H, S].</figcaption></figure>
<h2 id="s6">6. Checks</h2>
<p>The dedicated test writes every formula above independently, with the as-implemented constants as literals, and does not call the implementation for expected values. Closed forms use relative tolerance 1e-12 for binary roundoff. Decision flags, governing depths, load-case labels and the collapse regime are compared exactly. The envelope probe checks every point of Table 5 against hand values of the closed ellipse: axial force = r F_y with r = &minus;1, &minus;0.5, 0, 0.5, 1, and differential pressure = q &times; 110,000 &times; 0.830/5.085 = q &times; 17,954.769 psi with q = r/2 &plusmn; &radic;(1 &minus; 3r<sup>2</sup>/4) [T].</p>
<p>Separate checks compare API replay, two clean external rebuilds and committed bytes. A negative control regenerates a coherent report with a wrong value: the manifest passes and the hand oracle fails. Tampering without regeneration fails the manifest check [T]. These are arithmetic and freshness checks, not physical or standards validation.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Depth [ft]</th><th>Backup [psi]</th><th>Leak internal [psi]</th><th>Leak net [psi]</th><th>Frac internal [psi]</th><th>Frac net [psi]</th><th>Mud column [psi]</th><th>Basis</th></tr></thead><tbody>{profile_rows}</tbody></table>
<p>Table 3. Pressure profiles at the anchor depths.</p>
<table><thead><tr><th>Mode</th><th>Load case</th><th>Rating [psi or lbf]</th><th>Maximum load [psi, lbf or psi VME]</th><th>Depth [ft]</th><th>Minimum DF [-]</th><th>Required DF [-]</th><th>Passes</th><th>Basis</th></tr></thead><tbody>{check_rows}</tbody></table>
<p>Table 4. Design-factor results of <code>check_production_casing</code>, and of <code>check_triaxial</code> called directly on the leak case. Every mode passes its implemented minimum; the pass flags are arithmetic outcomes, not a casing qualification.</p>
<table><thead><tr><th>Point</th><th>Axial force [lbf]</th><th>Axial sense</th><th>Differential pressure [psi]</th><th>Branch</th></tr></thead><tbody>{env_rows}</tbody></table>
<p>Table 5. <code>IsotropicVmeEnvelope(geometry, 1.0).compute(10)</code> for the same product. Points 0 to 4 are the burst root from compression to tension and points 5 to 9 the collapse root on the same forces in reverse, so each axial force carries both limits (finding F2 closed, revision C). F_y = 110,000 &times; 6.629624 = 729,258.688 lbf [H, S, T].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Source</th></tr></thead><tbody>{number_rows}</tbody></table>
<p>Table 6. Numbers and sources. Display values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Limits / NOT_EVALUATED</h2>
<ul><li>Standards conformance: the formulas, constants, catalog walls, grade strengths and default design factors are reported as implemented [S]. No clause text or table is reproduced and none is checked here; conformance to API 5CT, API 5C3 / API TR 5C3, NACE MR0175 / ISO 15156 or any operator practice is NOT_EVALUATED.</li>
<li>Closed finding F1. Burst uses the smallest ratio of DF to the applicable minimum. Triaxial stress is checked independently for both profiles. The leak DF is {df_text(lt['min_design_factor'])} and the frac DF is {df_text(ft['min_design_factor'])}, both above 1.25 [S, T].</li>
<li>Closed finding F2 (revision C, #6275): before revision C, <code>IsotropicVmeEnvelope.compute</code> took the burst root for the first half of its axial sweep and the collapse root for the second, so it returned burst points only in compression and collapse points only in tension. It now evaluates both roots on one axial grid, as Table 5 shows. <code>AnisotropicVmeEnvelope</code> uses the same sweep and is not probed here. The sweep still stops at |&sigma;_a| = Y_p; the ellipse tips out to 2Y_p/&radic;3 are not traced [S, T].</li>
<li>Observation O1: <code>api_round_pressure_psi</code> uses Python <code>round</code>, which resolves an exact tie to the even multiple. The tie here (14,525 psi) rounds to 14,520 psi. Whether the governing rounding rule is ties-to-even or half-up is NOT_EVALUATED [S].</li>
<li>Tension derating of collapse, ballooning and cooling adders, sour-service screen, connection classes, tubing checks, sucker-rod Goodman checks, the API ellipse and anisotropic envelopes, and other catalog sizes and grades are NOT_EVALUATED here.</li>
<li>The triaxial check uses thin-wall hoop stress, omits radial stress, bending, torsion and temperature effects, and takes axial load from the buoyancy-factor method, which leaves out pressure end loads; physical validation and measured material data are NOT_EVALUATED.</li></ul>
<h2 id="s9">9. Way forward</h2>
<p>Before engineering use, the inputs should be replaced by specified well and product data, and the forms and catalog values checked against the governing editions by a qualified reviewer.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{escape(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[H] Independent hand arithmetic in section 5 from the stated synthetic inputs; repeated in the dedicated test without importing implementation constants.</li>
<li>[S] Public package source: historical baseline revision <code>{REVIEWED_REVISION}</code> (revisions A and B), plus later main changes, including the revision C change (#6275), the revision D inventory update (#7859, #7909) and the revision E collapse change (#6015). The exact hashes that follow identify the calculation source; the baseline revision alone does not reproduce Table 5 or these hashes. Docstrings and comments are descriptions of code, not evidence of standards conformance.</li>
<li>[W] Linked repository evidence: module knowledge pack, tubular stress invariants note and the pipe-capacity worked example.</li>
<li>[T] <code>tests/reporting/test_well_tubulars_module_report.py</code> (independent oracle, finding probes, negative controls, replay, rebuild, manifest and links). Test outcomes belong to the delivery record; running the builder does not assert a passing test run.</li></ul>
<p>No external source is cited: every number is computed by the builder from the public API, derived by hand above, or marked as implemented or NOT_EVALUATED.</p>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest. Digests are SHA-256 over exact UTF-8 bytes with LF line endings. No runtime timestamps, absolute paths or environment identities enter the evidence.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Well tubulars module analysis

The [module report](index.html) inventories the public API of `well/tubulars`
and works one synthetic production-casing case (5.5 in 23 lb/ft P110, 10,000 ft)
through the casing ratings and `check_production_casing` against independent
hand arithmetic. Revision F closes finding F1 by checking both triaxial load cases. Finding F2 (`IsotropicVmeEnvelope` selected one
root per half of its axial sweep) is closed in revision C. Formulas and constants are reported as implemented;
standards conformance is `NOT_EVALUATED`.

Rebuild with normal source imports and caller-selected external scratch:

```sh
uv run --no-project --python 3.12 --no-sources --with-editable '.[test]' python scripts/reports/build_well_tubulars_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/well_tubulars
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required. Only the five small delivery files are written to the
output directory. The builder needs the standard library and the existing
public package, without a solver.

The [results](results.json) keep unrounded inputs and public API outputs.
The [manifest](manifest.json) binds the other delivery files and the exact
source, builder, styles and tests; it excludes itself.
The [change history](changes.json) matches the report revision table.

Run `tests/reporting/test_well_tubulars_module_report.py`. Its independent
hand calculation is separate from the API replay and byte-rebuild checks, so
coherently regenerated wrong values fail the oracle.
"""


def build(scratch, output_dir):
    """Write deterministic artifacts and bind their actual bytes in a manifest."""
    data = calculate(scratch)
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {
        "index.html": render(data), "results.json": json_text(data),
        "changes.json": json_text(CHANGES), "README.md": README,
    }
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1, "reviewed_source_revision": REVIEWED_REVISION,
        "reviewed_source_revision_role": "historical baseline",
        "calculation_source": "The files and digests under sources identify the source: the baseline plus later main changes, including revision C (#6275), revision D (#7859, #7909) and revision E (#6015).",
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest() for path in SOURCES},
        "artifacts": {name: hashlib.sha256((output_dir / name).read_bytes()).hexdigest() for name in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    """Require explicit calculation scratch and delivery destinations."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    build(args.scratch, args.output_dir)


if __name__ == "__main__":
    main()
