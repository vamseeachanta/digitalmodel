# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the bounded grounded-catenary mooring report with external scratch only."""

import argparse
import ast
from dataclasses import asdict
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/mooring_analysis"
REVIEWED_REVISION = "fcba79c8563fac883084e2cec94f98845159c08c"
# Package digests at REVIEWED_REVISION (revision F, the squash of #9266 on main).
# The manifest lists later changes under changed_since_review and new files
# under added_since_review.
REVIEWED_SOURCES = {
    "src/digitalmodel/subsea/mooring_analysis/README.md":
        "25c9a447056e642a65e0bae733adaefc026d6dea3720bd15c125555bae959d1d",
    "src/digitalmodel/subsea/mooring_analysis/__init__.py":
        "d1092567effe8e0c7c0c4dda4fea2959368045cf9b45940bd0addc7a375ac3e6",
    "src/digitalmodel/subsea/mooring_analysis/catenary.py":
        "69560453b33a79aac28e6f8308ea20b5d8f03cc3472dd42bc7f5b7e2fac48422",
    "src/digitalmodel/subsea/mooring_analysis/cli.py":
        "baa96ed5a123f5b18c025d4a85fe082e5690a6b46f80fb62a9c7e06fdb47e603",
    "src/digitalmodel/subsea/mooring_analysis/designer.py":
        "67fe3e1c2bb0841b450320bee553c5573049ea888a9c075758567b15c1762ff4",
    "src/digitalmodel/subsea/mooring_analysis/dynmoor.py":
        "2f8e7ada1b0976b832aba4a921a6cb8460277c56c64000938a699bcb52dc6c87",
    "src/digitalmodel/subsea/mooring_analysis/endpoint_geometry.py":
        "48a8f011d85299ef12765eb6ac1109a6f4f4bddf66623529b0881e16856c3517",
    "src/digitalmodel/subsea/mooring_analysis/fpso_workflow.py":
        "c65aa453fdaa91323d15fef14196e8a77232d9a160adf290bf6bdd7b4ef3862a",
    "src/digitalmodel/subsea/mooring_analysis/models.py":
        "faec8a470db00c43689a4a65e138b23f0ac0cf37c7f080df0ddfd6e88d706c22",
    "src/digitalmodel/subsea/mooring_analysis/moorpy_adapter.py":
        "934125a585de860afa77e3e51c44389a66a80bbd9907055b0155e3ac39343b32",
    "src/digitalmodel/subsea/mooring_analysis/orcaflex_generator.py":
        "e644cf31b387ec945611df61ff1f55e7336f3b7107e42d12e652eda83fa33019",
}
CHANGES = [{
    "revision": "A", "date": "2026-12-18",
    "change": (
        "Initial module report for the grounded catenary, the scalar line-strength "
        "screen and the command line; the design command no longer writes its line "
        "length into the shared material catalog."
    ),
}, {
    "revision": "B", "date": "2026-12-19",
    "change": (
        "The line-strength screen uses the quasi-static factors 2.00 intact and 1.43 "
        "damaged, because the designer now selects them for a unit dynamic factor "
        "(#5153). Revision A quoted the dynamic factors 1.67 and 1.25. No tension or "
        "pass result changed."
    ),
}, {
    "revision": "C", "date": "2026-12-20",
    "change": (
        "The lift-off reach is evaluated as a*asinh(L/a), equal to a*acosh(1 + z/a) "
        "without its precision loss as z/a tends to 0 (#4349). The reported reach "
        "agrees with revision B to within the relative tolerance 1e-12 of the hand check."
    ),
}, {
    "revision": "D", "date": "2026-12-20",
    "change": (
        "A safety factor in Table 7.2 now carries the digits that separate it from the "
        "factor beside it, so 1.66996 against 1.67 reads 1.66996, not 1.6700, beside a "
        "failed screen (PRO-122). No tension, factor or pass result changed, and every "
        "value of this example reads as in revision C."
    ),
}, {
    "revision": "E", "date": "2026-12-21",
    "change": (
        "The inventoried OrcaFlex writer (orcaflex_generator.py) dumps with the "
        "no-alias OrcaFlexDumper, so an object used twice is written in full rather "
        "than as a YAML anchor and alias (assetutilities#250). The worked example "
        "does not use the writer; no tension, factor or pass result changed."
    ),
}, {
    "revision": "F", "date": "2026-12-27",
    "change": "Use the full frictionless line in the elastic term, distinguish suspended projection from anchor reach and reject simultaneous tension options.",
}, {
    "revision": "G", "date": "2026-12-30",
    "change": (
        "The catenary result adds a sourced caution about wind loading. Rebinds the "
        "reviewed revision to main commit fcba79c8 (the squash of #9266), which holds "
        "every package file of revision F; ae8ad205 predates them. models.py changed "
        "after that review and the shared caution table is new; the manifest lists both. "
        "The calculated values and strength checks are unchanged."
    ),
}]
REVIEWED_FILES = ("catenary.py", "designer.py", "models.py", "cli.py")
INVENTORIED_ONLY = (
    "dynmoor.py", "endpoint_geometry.py", "fpso_workflow.py",
    "moorpy_adapter.py", "orcaflex_generator.py",
)
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py",) + REVIEWED_FILES + INVENTORIED_ONLY
] + [
    f"{PACKAGE}/README.md",
    "src/digitalmodel/common/safety_cautions.py",
    "scripts/reports/build_mooring_analysis_module_report.py",
    "tests/reporting/test_mooring_analysis_module_report.py",
    "tests/subsea/mooring_analysis/test_cli_catalog_isolation.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
LIBRETEXTS = "https://phys.libretexts.org/@go/page/92208"
# Reviewed public callables: (inputs and units, outputs and evaluated scope). [S]
INVENTORY = {
    "CatenaryAnalyzer.solve_catenary": (
        "MooringLineProperties (length [m], submerged mass [kg/m]); horizontal tension H [kN]; optional vertical span z [m], else water depth.",
        "CatenaryResult: H, fairlead and touchdown tension [kN], suspended arc, suspended projection (horizontal_distance) and grounded length [m]. Anchor reach = horizontal_distance + grounded_length, fairlead angle [deg], a = H/w [m]. Evaluated.",
    ),
    "CatenaryAnalyzer.solve_for_horizontal_tension": (
        "Line; target fairlead tension [kN]; optional span [m]. Iteration arguments are unused.",
        "CatenaryResult from the closed form H = T_top - w z. Evaluated.",
    ),
    "CatenaryAnalyzer.calculate_stiffness": (
        "Line (EA [kN], length [m]); CatenaryResult.",
        "StiffnessResult [kN/m]: geometric dH/dX, elastic EA/L, series horizontal, inextensible vertical dV/dz. Evaluated; elastic term is finding F2.",
    ),
    "CatenaryAnalyzer.check_touchdown": (
        "Line; anchor-to-fairlead horizontal distance [m]; span is the analyzer water depth.",
        "Dict: touchdown flag, lift-off H [kN], maximum grounded reach and margin [m]. Evaluated.",
    ),
    "MooringDesigner.calculate_environmental_loads": (
        "EnvironmentalConditions (Hs [m], speeds [m/s], headings [deg]); vessel beam, length, draft [m], windage [m²]; reflection R [-].",
        "EnvironmentalLoads [kN] and resultant heading [deg]. Wave-drift term evaluated with current and wind set to zero.",
    ),
    "MooringDesigner.surge_restoring": (
        "Offset (surge [m], sway [m], yaw [deg]).",
        "SurgeState: surge force [kN], tangent stiffness [kN/m] at fixed sway and yaw, fairlead tension per line [kN]. Not evaluated here.",
    ),
    "MooringDesigner.resolve_analysis_method": (
        "Dynamic factor [-]; optional method name.",
        "quasi_static or dynamic, which selects the strength factor; a dynamic method with a unit factor is refused. Evaluated for the unit factor.",
    ),
    "MooringDesigner.analyze_line_tension": (
        "MooringLine (uniform submerged weight, anchor on the bed); offset (surge [m], sway [m], yaw [deg]); dynamic factor [-].",
        "Fairlead tension [kN] times the supplied factor, from a reach solve of the grounded catenary. Evaluated.",
    ),
    "MooringDesigner.analyze_intact_condition": (
        "DesignLoadCase; offset; dynamic factor [-].",
        "MooringDesignResult per line: tension, MBL, ratio MBL/T and utilisation, pass flag against the implemented intact factor. Evaluated.",
    ),
    "MooringDesigner.analyze_damaged_condition": (
        "DesignLoadCase with damaged_line_id; offset; dynamic factor [-].",
        "Results for the remaining lines with tension scaled by n/(n-1), against the implemented damaged factor. Evaluated; the scaling is not an equilibrium solve.",
    ),
    "MooringDesigner.analyze_all_conditions": (
        "List of intact and damaged cases; transient cases are refused.",
        "Concatenated results. Dispatch only.",
    ),
    "MooringDesigner.generate_design_summary": (
        "List of MooringDesignResult.",
        "Dict of rounded extremes and pass status. Not separately evaluated.",
    ),
    "MooringLine.total_length": ("Segments [m].", "Sum of segment lengths [m]. Existing tests."),
    "MooringLine.min_mbl": ("Segments [kN].", "Smallest segment MBL [kN]. Existing tests."),
    "MooringLine.axial_stiffness": ("Segment length [m] and EA [kN].", "Series axial stiffness [kN/m]. Existing tests."),
    "MooringSystem.n_lines": ("Lines.", "Count. Not evaluated."),
    "DesignLoadCase.safety_factor_required": (
        "Condition.", "Implemented scalar factor [-] (intact, damaged, unsupported transient). Quoted as implemented only.",
    ),
    "get_material": (
        "Catalog key.", "The shared catalog record (length 0 m means unspecified). Catalog values are [S] data, not qualified.",
    ),
    "cli": ("Command group.", "Click entry point. Exercised through subcommands."),
    "catenary_analysis": (
        "--water-depth [m], --line-length [m], --line-weight [kg/m], --line-ea [kN], --horizontal-tension or --fairlead-tension [kN].",
        "Printed and JSON catenary and stiffness values; fairlead at the surface. Not separately evaluated.",
    ),
    "default_line_length": ("Reach and rise [m].", "Mean of chord and reach + rise [m]. Hand-checked in the CLI regression test."),
    "design_verification": (
        "System type, depth, radii [m], material key, optional length [m], pretension [kN], Hs [m], speeds [m/s].",
        "Prescribed zero-offset line check on a fixed synthetic tanker. Defect F1 fixed; values not evaluated.",
    ),
    "generate_orcaflex_model": ("Config and output paths.", "Prints that the command is not implemented. NOT_EVALUATED."),
    "list_materials": ("None.", "Prints the catalog. Not evaluated."),
    "main": ("None.", "Runs the command group."),
}


def _sig(value, digits):
    """Round to significant digits so platform libm and roundoff noise cannot reach the bytes."""
    return float(f"{value:.{digits - 1}e}")


def factor_text(value, required):
    """Four decimals; beside the required factor, the digits that separate the two (PRO-122)."""
    from digitalmodel.common.limits import display_round
    shown = display_round(value, 4, required)
    return f"{shown:.4f}" if round(shown, 4) == shown else f"{shown:.12g}"


def json_text(value):
    """Use stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate(scratch):
    """Call the public APIs with explicitly synthetic inputs [H]."""
    from digitalmodel.subsea.mooring_analysis import (
        AnchorProperties, CatenaryAnalyzer, ConditionType, DesignLoadCase,
        EnvironmentalConditions, LineType, MooringDesigner, MooringLine,
        MooringLineProperties, MooringSystem, MooringType, VesselParticulars,
    )

    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    # [H] Synthetic arithmetic fixture chosen so that w = 0.981 kN/m with the
    # implemented g = 9.81 m/s2 [S], and a = H/w = 1000 m exactly.
    inputs = {
        "fixture": "synthetic arithmetic values; not a material, site or vessel",
        "span_z_m": 100.0, "line_length_m": 600.0, "submerged_mass_kg_m": 100.0,
        "ea_kn": 500000.0, "horizontal_tension_kn": 981.0,
        "target_fairlead_tension_kn": 1079.1, "touchdown_check_reach_m": 585.0,
        "n_lines": 4, "dynamic_factor": 1.0, "mbl_kn": [3000.0, 1700.0],
        "drift_hs_m": 4.0, "drift_beam_m": 40.0, "drift_reflection": 1.0,
    }
    z, length = inputs["span_z_m"], inputs["line_length_m"]

    def line_props(mbl=3000.0):
        return MooringLineProperties(
            LineType.CHAIN, length, 100.0, mbl, inputs["submerged_mass_kg_m"],
            inputs["ea_kn"], name="synthetic",
        )

    analyzer = CatenaryAnalyzer(z)
    line = line_props()
    result = analyzer.solve_catenary(line, inputs["horizontal_tension_kn"], z)
    stiffness = analyzer.calculate_stiffness(line, result)
    inverse = analyzer.solve_for_horizontal_tension(line, inputs["target_fairlead_tension_kn"], z)
    touchdown = analyzer.check_touchdown(line, inputs["touchdown_check_reach_m"])

    # Finite-difference cross-check of dH/dX from the public geometry solve.
    def reach(h):
        r = analyzer.solve_catenary(line, h, z)
        return r.grounded_length + r.horizontal_distance

    step = 1e-4 * inputs["horizontal_tension_kn"]
    fd_k_geom = 2 * step / (
        reach(inputs["horizontal_tension_kn"] + step) - reach(inputs["horizontal_tension_kn"] - step)
    )
    anchor_reach = reach(inputs["horizontal_tension_kn"])

    # Line-strength screen: n identical radial lines, anchors on the bed at the
    # reach that the H = 981 kN geometry closes, fairleads at the waterline.
    # CALM keeps the factor basis unattributed; no citation lookup is needed.
    screens = []
    for mbl in inputs["mbl_kn"]:
        lines = []
        for i in range(inputs["n_lines"]):
            bearing = math.radians(360.0 * i / inputs["n_lines"])
            lines.append(MooringLine(
                f"L{i + 1}", [line_props(mbl)],
                AnchorProperties("synthetic", 1.0e4, (
                    anchor_reach * math.cos(bearing), anchor_reach * math.sin(bearing), -z)),
                (0.0, 0.0, 0.0),
            ))
        vessel = VesselParticulars("synthetic", 100.0, inputs["drift_beam_m"], 10.0, 1.0, 1.0)
        system = MooringSystem(MooringType.CALM, z, lines, vessel)
        designer = MooringDesigner(system)
        env = EnvironmentalConditions(0.0, 10.0, 0.0, 0.0, 0.0, 0.0, 0.0)
        intact = designer.analyze_intact_condition(
            DesignLoadCase("intact", ConditionType.INTACT, env),
            dynamic_factor=inputs["dynamic_factor"])
        damaged = designer.analyze_damaged_condition(
            DesignLoadCase("damaged", ConditionType.DAMAGED, env, damaged_line_id="L1"),
            dynamic_factor=inputs["dynamic_factor"])
        for case, rows in (("intact", intact), ("damaged", damaged)):
            first = rows[0]
            screens.append({
                "mbl_kn": mbl, "case": case, "n_results": len(rows),
                "max_tension_kn": _sig(first.max_tension, 12), "safety_factor": _sig(first.safety_factor, 12),
                "utilization": _sig(first.utilization, 12), "passes": first.passes,
                "analysis_method": first.details["analysis_method"],
                "required_factor": first.details["strength_factor"],
                "load_increase_factor": first.details.get("load_increase_factor", 1.0),
                "strength_factor_basis": first.details["strength_factor_basis"],
            })

    drift_designer = MooringDesigner(MooringSystem(
        MooringType.CALM, z, [], VesselParticulars("synthetic", 100.0, inputs["drift_beam_m"], 10.0, 1.0, 1.0)))
    drift = drift_designer.calculate_environmental_loads(
        EnvironmentalConditions(inputs["drift_hs_m"], 10.0, 0.0, 0.0, 0.0, 0.0, 0.0),
        wave_drift_reflection=inputs["drift_reflection"])

    # Finding F2 quantification [H]: elastic compliance with the full length.
    k_el_full = inputs["ea_kn"] / length
    k_series_full = 1 / (1 / stiffness.geometric_stiffness + 1 / k_el_full)
    return {
        "inputs": inputs,
        "implemented_g_m_s2": analyzer.g,
        "catenary": asdict(result),
        "stiffness": {name: _sig(value, 12) if name != "elastic_stiffness" else value
                      for name, value in asdict(stiffness).items()},
        "fd_geometric_stiffness_kn_m": _sig(fd_k_geom, 8),
        "inverse_horizontal_tension_kn": inverse.horizontal_tension,
        "touchdown": {k: v for k, v in touchdown.items() if k != "min_horizontal_tension"},
        "anchor_reach_m": anchor_reach,
        "screens": screens,
        "drift": {"wave_drift_force_kn": drift.wave_drift_force, "total_force_kn": drift.total_force},
        "finding_f2": {"elastic_full_length_kn_m": _sig(k_el_full, 12),
                       "series_full_length_kn_m": _sig(k_series_full, 12),
                       "ratio_reported_to_full": _sig(stiffness.horizontal_stiffness / k_series_full, 12)},
    }


def _public_names(filename):
    tree = ast.parse((ROOT / PACKAGE / filename).read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
            names.append(node.name)
        elif isinstance(node, ast.ClassDef) and not node.name.startswith("_"):
            names.extend(f"{node.name}.{m.name}" for m in node.body
                         if isinstance(m, ast.FunctionDef) and not m.name.startswith("_"))
    return names


def _public_classes(filename):
    tree = ast.parse((ROOT / PACKAGE / filename).read_text(encoding="utf-8"))
    return [n.name for n in tree.body if isinstance(n, ast.ClassDef) and not n.name.startswith("_")]


def inventory_rows():
    """Bind the human inventory to every public callable of the reviewed files."""
    rows, names = [], set()
    for filename in REVIEWED_FILES:
        for name in _public_names(filename):
            names.add(name)
            inputs, outputs = INVENTORY[name]
            rows.append(
                f'<tr><td><code>{html.escape(name)}</code><br>{html.escape(filename)}</td>'
                f'<td>{html.escape(inputs)}</td><td>{html.escape(outputs)} [S]</td></tr>'
            )
    if names != set(INVENTORY):
        raise ValueError("Public function inventory has drifted")
    return "".join(rows)


def other_inventory():
    """List public names of the files outside the review, without evaluation."""
    items = []
    for filename in INVENTORIED_ONLY:
        names = sorted(set(_public_names(filename)) | set(_public_classes(filename)))
        items.append(f'<li><code>{html.escape(filename)}</code>: '
                     f'{html.escape(", ".join(names))}. NOT_EVALUATED.</li>')
    return "".join(items)


def render(data):
    """Render a self-contained report using the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    escape = html.escape
    i, c, k = data["inputs"], data["catenary"], data["stiffness"]
    td, f2 = data["touchdown"], data["finding_f2"]
    w = i["submerged_mass_kg_m"] * data["implemented_g_m_s2"] / 1000
    history = "".join(
        f'<tr><td>{escape(r["revision"])}</td><td>{escape(r["date"])}</td><td>{escape(r["change"])}</td></tr>'
        for r in CHANGES
    )
    provenance = "".join(
        f'<li><code>{escape(path)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>'
        for path in SOURCES
    )
    numbers = [
        ("Submerged weight w", f"{w:.3f}", "kN/m", "100 kg/m × 9.81 m/s² / 1000", "[H, S]"),
        ("Catenary parameter a = H/w", f'{c["catenary_parameter"]:.3f}', "m", "981 / 0.981", "[H, L]"),
        ("Suspended arc s", f'{c["arc_length"]:.3f}', "m", "√(z(z + 2a)) = √210000", "[H, L]"),
        ("Horizontal projection x", f'{c["horizontal_distance"]:.3f}', "m", "a·acosh(1 + z/a) = 1000·acosh(1.1)", "[H, L]"),
        ("Grounded length L − s", f'{c["grounded_length"]:.3f}', "m", "600 − s", "[H]"),
        ("Fairlead tension", f'{c["fairlead_tension"]:.3f}', "kN", "H + wz = 981 + 98.1", "[H, L]"),
        ("Fairlead angle", f'{c["fairlead_angle"]:.3f}', "deg", "atan(ws/H) = atan(s/a)", "[H]"),
        ("H from target fairlead tension", f'{data["inverse_horizontal_tension_kn"]:.3f}', "kN", "1079.1 − 98.1", "[H]"),
        ("Geometric stiffness dH/dX", f'{k["geometric_stiffness"]:.3f}', "kN/m", "w / (acosh(1.1) − 2z/s)", "[H]"),
        ("Same, finite difference of reach", f'{data["fd_geometric_stiffness_kn_m"]:.3f}', "kN/m", "central difference, ΔH = ±0.0981 kN", "[T]"),
        ("Elastic stiffness (implemented)", f'{k["elastic_stiffness"]:.3f}', "kN/m", "EA/L = 500000 / L", "[H, S]"),
        ("Series horizontal stiffness", f'{k["horizontal_stiffness"]:.3f}', "kN/m", "1/(1/k_g + 1/k_e)", "[H, S]"),
        ("Vertical stiffness", f'{k["vertical_stiffness"]:.3f}', "kN/m", "w(z + a)/s + k_g(z/s)²", "[H]"),
        ("Lift-off H", f'{td["liftoff_horizontal_tension"]:.3f}', "kN", "w(L² − z²)/(2z)", "[H]"),
        ("Maximum grounded reach", f'{td["max_horizontal_reach"]:.3f}', "m", "a_c·acosh(1 + z/a_c), a_c = 1750 m", "[H]"),
        ("Anchor reach for H = 981 kN", f'{data["anchor_reach_m"]:.3f}', "m", "L − s + x", "[H]"),
        ("Wave-drift force, R = 1", f'{data["drift"]["wave_drift_force_kn"]:.3f}', "kN", "1025 × 9.81 × 4² × 40 / 16 / 1000", "[H, S]"),
    ]
    number_rows = "".join(
        f"<tr><td>{escape(a)}</td><td>{b}</td><td>{escape(u)}</td><td>{escape(m)}</td><td>{s}</td></tr>"
        for a, b, u, m, s in numbers
    )
    screen_rows = "".join(
        f'<tr><td>{r["mbl_kn"]:.0f}</td><td>{escape(r["case"])}</td><td>{r["n_results"]}</td>'
        f'<td>{r["load_increase_factor"]:.4f}</td><td>{r["max_tension_kn"]:.3f}</td>'
        f'<td>{factor_text(r["safety_factor"], r["required_factor"])}</td><td>{r["required_factor"]:.2f}</td><td>{r["passes"]}</td>'
        f'<td>{escape(r["strength_factor_basis"])}</td></tr>'
        for r in data["screens"]
    )
    # Diagram: scaled profile of the computed catenary, presentation only.
    scale = 600 / data["anchor_reach_m"]
    pts = []
    for n in range(41):
        xx = c["horizontal_distance"] * n / 40
        yy = c["catenary_parameter"] * (math.cosh(xx / c["catenary_parameter"]) - 1)
        pts.append(f"{60 + (c['grounded_length'] + xx) * scale:.1f},{170 - yy * scale:.1f}")
    figure = f'''<svg viewBox="0 0 720 210" role="img" aria-label="Computed grounded catenary profile">
<line x1="40" y1="170" x2="690" y2="170" stroke="currentColor" stroke-dasharray="4 3"/>
<polyline points="60,170 {60 + c['grounded_length'] * scale:.1f},170" fill="none" stroke="var(--brand)" stroke-width="3"/>
<polyline points="{' '.join(pts)}" fill="none" stroke="var(--brand)" stroke-width="3"/>
<text x="45" y="192">Anchor</text><text x="560" y="{170 - i['span_z_m'] * scale - 8:.1f}">Fairlead</text>
<text x="200" y="192">Grounded {c['grounded_length']:.1f} m; suspended arc {c['arc_length']:.1f} m [H, S]</text></svg>'''
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Mooring analysis module: grounded catenary and line-strength screen</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Mooring analysis module: grounded catenary and line-strength screen</h1>
<p>Inextensible grounded catenary, stiffness, scalar line-strength screen and command line; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Calculation</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic line with w = {w:.3f} kN/m, span 100 m, length 600 m and H = 981 kN, the public catenary solver returns a fairlead tension of {c["fairlead_tension"]:.3f} kN, a suspended arc of {c["arc_length"]:.3f} m and a geometric stiffness of {k["geometric_stiffness"]:.3f} kN/m. Each value matches the closed-form hand derivation in section 5 [H, L, S]; the geometric stiffness also matches a finite difference of the solver's own reach to {abs(data["fd_geometric_stiffness_kn_m"] / k["geometric_stiffness"] - 1):.1e} relative [T].</p>
<p>One correctness defect was fixed: the <code>design</code> command assigned its line length onto the shared material catalog record, so later in-process callers saw a length they never set (F1). The frictionless model now includes the grounded section in the elastic compliance (F2). The module does not implement DNV-OS-E301; the scalar factors are quoted only as implemented [S], and no standards conformance is claimed. The DYNMOOR port is inventoried, not evaluated.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<h2 id="s2">2. Context and scope</h2>
<p>The package covers a closed-form grounded catenary (<code>catenary.py</code>), a prescribed-offset line-strength screen with simplified environmental loads (<code>designer.py</code>), data models and a small material catalog (<code>models.py</code>), and the <code>mooring-analysis</code> command line (<code>cli.py</code>). The reviewed source revision <code>{REVIEWED_REVISION}</code> [S] includes the catalog fix (F1), the full-length stiffness correction (F2) and the tension option check (F4). The wind loading caution came later: {since_review()}. The manifest binds the exact current file bytes and the reviewed digests.</p>
<p>Scope: the four reviewed files above. The legacy DYNMOOR port (<code>dynmoor.py</code>) and the OrcaFlex, MoorPy, endpoint-geometry and FPSO workflow files are listed by public name in section 4 and are NOT_EVALUATED here. All inputs are synthetic arithmetic fixtures, not a material, site, vessel or design basis.</p>
<h2 id="s3">3. Input basis</h2>
<p>[H] defines every numerical input below as a synthetic arithmetic value. The mass 100 kg/m with the implemented g = {data["implemented_g_m_s2"]} m/s² [S] gives w = 0.981 kN/m, so H = 981 kN gives a = 1000 m exactly. The implemented g is a code convention, not standard gravity.</p>
<table><thead><tr><th>Input</th><th>Unit</th><th>Basis</th></tr></thead><tbody>
<tr><td>Span z; line length L</td><td>m</td><td>100 and 600; anchor on the bed, fairlead at the waterline [H]</td></tr>
<tr><td>Submerged mass; EA</td><td>kg/m; kN</td><td>100 and 500000; uniform single segment [H]</td></tr>
<tr><td>H; target fairlead tension</td><td>kN</td><td>981 and 1079.1 (the forward result) [H]</td></tr>
<tr><td>Lines; dynamic factor; MBL</td><td>-; -; kN</td><td>4 radial lines; unity; 3000 and 1700 to show both screen outcomes [H]</td></tr>
<tr><td>Hs; beam; reflection R</td><td>m; m; -</td><td>4, 40, 1; current and wind zero [H]</td></tr>
</tbody></table>
<p>Exact input values follow; suffixes give the units.</p>
<pre>{escape(json_text(i))}</pre>
<h2 id="s4">4. Method and public function inventory</h2>
<p>[L] gives the catenary y = a(cosh(x/a) − 1) with a = H/w and arc length s = a·sinh(x/a), measured from the horizontal tangent. Eliminating x: (y + a)² − a² = a² sinh² = s², so s² = z² + 2az at the fairlead height z, and x = a·acosh(1 + z/a). The vertical force at the fairlead is the weight of the suspended arc, V = ws, so T = √(H² + V²) and, since cosh = 1 + z/a, T = H cosh(x/a) = H + wz [H]. The grounded model places the tangent point on the seabed; the reach from the anchor is X = L − s + x, valid while s ≤ L [S].</p>
<p>Stiffness [H]: at fixed z and L, dX/da = acosh(1 + z/a) − 2z/s, and with H = wa the geometric stiffness is k_g = dH/dX = w/(acosh(1 + z/a) − 2z/s). The implementation adds an elastic stiffness k_e = EA/L in series, and gives the inextensible vertical stiffness dV/dz = w(z + a)/s + k_g(z/s)² at fixed X. Lift-off occurs when s = L, giving a_c = (L² − z²)/(2z) [H, S].</p>
<p>Line-strength screen [S]: tension T_max = T_fairlead × dynamic factor (damaged case: × n/(n − 1) for the remaining lines); ratio MBL/T_max is compared with an implemented scalar factor ({data["screens"][0]["required_factor"]:.2f} intact, {data["screens"][1]["required_factor"]:.2f} damaged, as implemented [S]). The unit dynamic factor of this fixture selects the quasi-static row; a larger factor selects the lower dynamic factors 1.67 and 1.25, and the module does not check that such a factor covers the line dynamics [S]. The source attributes these values to an ABS guide row for spread and turret systems and leaves CALM/SALM unattributed; this report reproduces no standard text and makes no conformance claim. Wave drift: F = ρgHs²BR²/16 with ρ = 1025 kg/m³ and g = 9.81 m/s² as implemented [S].</p>
<table><thead><tr><th>Public callable / source</th><th>Inputs and units</th><th>Output and evaluated scope</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p>Files outside the review (public names only):</p><ul>{other_inventory()}</ul>
<h2 id="s5">5. Worked calculation</h2>
<p>[H] w = 100 × 9.81/1000 = 0.981 kN/m; a = 981/0.981 = 1000 m. s = √(100 × 2100) = √210000 = 458.258 m. x = 1000 × acosh(1.1) = 1000 × ln(1.1 + √0.21) = 443.568 m. T = 981 + 0.981 × 100 = 1079.100 kN; angle = atan(458.258/1000) = 24.620°. Grounded length = 600 − 458.258 = 141.742 m; reach X = 141.742 + 443.568 = 585.311 m.</p>
<p>[H] k_g = 0.981/(0.443568 − 200/458.258) = 0.981/0.007132 = 137.54 kN/m. k_e = 500000/600 = 833.33 kN/m and series stiffness 118.06 kN/m. Vertical: 0.981 × 1100/458.258 + 137.54 × (100/458.258)² = 2.355 + 6.549 = 8.904 kN/m. Lift-off: a_c = (360000 − 10000)/200 = 1750 m, H = 1716.750 kN, reach 1750 × acosh(1.0571429) = 588.826 m, so the 585 m check reach keeps touchdown with a 3.826 m margin.</p>
<p>[H] Screen with four lines at the 585.311 m reach and unit dynamic factor: intact T = 1079.1 kN; damaged T = 1079.1 × 4/3 = 1438.8 kN. MBL 3000 kN gives 2.780 and 2.085 against 2.00 and 1.43 [S]: both pass. MBL 1700 kN gives 1.575 and 1.182: both fail. Drift: 1025 × 9.81 × 16 × 40/16/1000 = 402.210 kN.</p>
<figure>{figure}<figcaption>Generated profile of the computed grounded catenary, to scale; anchor at left, fairlead at right [H, S].</figcaption></figure>
<h2 id="s6">6. Checks</h2>
<p>The dedicated report test recomputes every value in section 5 from the closed forms with Python's math module, without importing implementation constants other than the documented g. Two checks are independent of the closed forms: the geometric stiffness equals a central finite difference of the public reach X(H), and the arc length equals a Simpson quadrature of √(1 + sinh²(t/a)) over the returned projection, which also lands on the span z. Tolerances are roundoff (relative 1e-12) for closed forms and 1e-6 for the numerical cross-checks [T].</p>
<p>F1 regression: <code>tests/subsea/mooring_analysis/test_cli_catalog_isolation.py</code> runs the design command in process and asserts the catalog length stays 0 m and a later solve on the catalog record gives zero grounded length; before the fix the catalog length became 430.256 m [T]. Rebuild, manifest and tamper checks are as in the capping-stack template.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Quantity</th><th>Value</th><th>Unit</th><th>Method</th><th>Source</th></tr></thead><tbody>{number_rows}</tbody></table>
<p>Table 7.1 Numbers and sources. Values are rounded for display; <a href="results.json">results.json</a> holds the unrounded API outputs.</p>
<table><thead><tr><th>MBL [kN]</th><th>Case</th><th>Lines checked</th><th>Load factor n/(n−1)</th><th>T_max [kN]</th><th>MBL/T_max</th><th>Factor as implemented</th><th>passes</th><th>Basis string returned</th></tr></thead><tbody>{screen_rows}</tbody></table>
<p>Table 7.2 Scalar line-strength screen on the synthetic four-line system [H, S]. The pass flag is the API comparison only; it does not establish design adequacy.</p>
<h2 id="s8">8. Limits / NOT_EVALUATED</h2>
<ul><li>F1 (fixed): <code>design</code> wrote <code>length</code> onto the shared catalog object returned by <code>get_material</code>. The command now copies the record. <code>get_material</code> itself still returns the shared object; callers that assign fields on it share the change (the README example does this) [S].</li>
<li>F2 (fixed). On a frictionless bed the grounded section carries H. The elastic compliance is L/EA and the series stiffness is {f2["series_full_length_kn_m"]:.3f} kN/m [H].</li>
<li>F3: the damaged case scales intact tensions by n/(n − 1); it does not re-solve vessel equilibrium after line loss. The design command checks lines at zero offset, so the environmental resultant is reported but does not load the lines [S].</li>
<li>F4. The catenary command rejects simultaneous <code>--fairlead-tension</code> and <code>--horizontal-tension</code> options. It treats the water depth as the fairlead span; the design command builds bearings with π ≈ 3.14159 (anchor and fairlead share each bearing, so the reach is unaffected) [S].</li>
<li>The catenary is inextensible, single-segment and uniform-weight, with no current drag on the line, no seabed friction and no anchor uplift. Two-point suspended lines and multi-segment lines are outside the solver [S].</li>
<li>Environmental loads use fixed drag coefficients, lateral area L × T for current from any heading, and the full-reflection drift bound; no diffraction or wind coefficients are qualified. Catalog MBL, mass and EA values are not traced to a source here.</li>
<li>DNV-OS-E301 conformance, line strength qualification, fatigue, dynamic response and the DYNMOOR, OrcaFlex, MoorPy and FPSO workflow routes are NOT_EVALUATED. No licensed clause text or table is reproduced.</li></ul>
<h2 id="s9">9. Way forward</h2>
<p>A copy-returning <code>get_material</code> is recommended so that the README pattern stops mutating the catalog. A damaged-case equilibrium solve and a source trace for the catalog values are required before any design use. Independent review of the strength-factor basis is required before any standards claim.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{escape(CHANGES[-1]["change"])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[H] Hand derivations in sections 4 and 5; every synthetic input is in section 3 and is pinned in the report test.</li>
<li>[L] <a href="{LIBRETEXTS}">LibreTexts, General Physics I: Classical Mechanics, section 19.3 The Catenary</a>: y = a cosh(x/a) − a with a = H/w, and s = a sinh(x/a); consulted 2026-12-18.</li>
<li>[S] Package source reviewed at <code>{REVIEWED_REVISION}</code>; {since_review()}. The digests below identify the current files. Docstrings describe the implementation. Standards qualification remains unverified.</li>
<li>[T] <code>tests/reporting/test_mooring_analysis_module_report.py</code> and <code>tests/subsea/mooring_analysis/test_cli_catalog_isolation.py</code>. Running the builder does not assert a passing test run.</li></ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest; digests are SHA-256 over exact UTF-8 bytes with LF line endings. No timestamps, absolute paths or environment identities enter the evidence.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Mooring analysis module report

The [module report](index.html) covers the grounded catenary, its stiffness,
the scalar line-strength screen and the command line in
`src/digitalmodel/subsea/mooring_analysis`, with a synthetic worked example and
hand derivations. The DYNMOOR port and the export workflows are inventoried
only. Standards conformance remains `NOT_EVALUATED`.

Rebuild with normal source imports and caller-selected external scratch:

```sh
PYTHONPATH=src uv run --no-project --with pytest python scripts/reports/build_mooring_analysis_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/mooring_analysis
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required. Only the five delivery files are written to the output
directory.

The [results](results.json) hold unrounded inputs and public API outputs.
The [manifest](manifest.json) binds the other delivery files and the exact
source, builder, styles and tests; it excludes itself.
The [change history](changes.json) matches the report revision table.

`tests/reporting/test_mooring_analysis_module_report.py` holds the independent
hand calculation, numerical cross-checks, rebuild and manifest checks.
"""


def digest(path):
    return hashlib.sha256((ROOT / path).read_bytes()).hexdigest()


def changed_since_review():
    """Reviewed package files whose current bytes differ from REVIEWED_REVISION."""
    return sorted(path for path, reviewed in REVIEWED_SOURCES.items() if digest(path) != reviewed)


def added_since_review():
    """Bound package files that did not exist at REVIEWED_REVISION."""
    return sorted(path for path in SOURCES if path.startswith("src/") and path not in REVIEWED_SOURCES)


def since_review():
    def names(paths):
        return ", ".join(f"<code>{path}</code>" for path in paths) or "none"
    return f"changed since that review {names(changed_since_review())}; added {names(added_since_review())}"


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
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {path: digest(path) for path in SOURCES},
        "reviewed_sources": dict(REVIEWED_SOURCES),
        "changed_since_review": changed_since_review(),
        "added_since_review": added_since_review(),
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
