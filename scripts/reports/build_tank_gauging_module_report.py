# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the tank gauging module report (#7998)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/naval_architecture/tank_gauging"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: public API inventory, one synthetic box tank "
        "worked by hand from sounding to GM loss, a sounding and an ullage "
        "calibration of the same tank, a qualified trim/list correction table, "
        "a breadth sweep of the free-surface moment and the recorded refusals. "
        "The code review found no defect that changes a result; one open "
        "finding (numeric strings accepted at the public API) is recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Separate level and offset gauge masses. Preserve zero depth under "
              "decimal corrections and protect existing output files.",
}, {
    "revision": "C", "date": "2026-12-27",
    "change": "Read padded YAML 1.2 integers as decimal. Refuse ambiguous padded integers, "
              "NumPy boolean quantities and temperatures below absolute zero.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "calibration.py", "contents.py", "free_surface.py",
        "docs/agent-pack.md",
    )
] + [
    "scripts/reports/build_tank_gauging_module_report.py",
    "tests/reporting/test_tank_gauging_module_report.py",
    "tests/naval_architecture/test_tank_calibration.py",
    "tests/naval_architecture/test_tank_corrections.py",
    "tests/naval_architecture/test_tank_contents.py",
    "tests/naval_architecture/test_tank_free_surface.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "CalibrationTable": (
        "Rows (depth [m], volume [m³]); reading kind sounding or ullage; reference height [m]; optional signed trim and list correction columns [m] at one attitude [deg].",
        "Immutable table: volume_at, depth_at_volume, corrected_depth_at, volume_at_gauge, from_csv, from_yaml. Piecewise-linear; extrapolation refused.",
    ),
    "sounding_to_ullage": ("Sounding and reference height [m].", "Ullage u = H − h [m]."),
    "ullage_to_sounding": ("Ullage and reference height [m].", "Sounding h = H − u [m]."),
    "centre_sounding": (
        "Gauge sounding and height [m]; gauge offsets x, y [m]; surface slopes trim, list [deg].",
        "Centre sounding h_c = h_g − x tan(trim) − y tan(list) [m].",
    ),
    "density_at_temperature": (
        "Reference density [kg/m³]; reference and measured temperatures ≥ −273.15 °C; volumetric coefficient β [1/°C].",
        "ρ = ρ_ref / (1 + β (T − T_ref)) [kg/m³].",
    ),
    "liquid_mass_kg": ("Volume [m³]; density at the same condition [kg/m³].", "Mass m = ρ V [kg]."),
    "gm_loss_m": ("Free-surface mass moment [kg m]; displacement mass [kg].", "GM loss FSM / Δ [m]."),
    "rectangular_free_surface_moment_kg_m": (
        "Length and transverse breadth [m]; density [kg/m³]; fill state slack, empty or pressed_full.",
        "ρ L B³ / 12 [kg m] when slack; 0 when empty or pressed full.",
    ),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a vessel, tank or liquid.
INPUTS = {
    "length_m": 10.0, "breadth_m": 8.0, "height_m": 5.0,
    "table_depths_m": [0.0, 1.0, 2.0, 3.0, 4.0, 5.0],
    "sounding_m": 2.35,
    "gauge_x_m": 4.0, "gauge_y_m": 3.0, "trim_deg": 0.5, "list_deg": 1.0,
    "trim_correction_m": -0.05, "list_correction_m": -0.0375,
    "reference_density_kg_m3": 850.0, "reference_temperature_c": 15.0,
    "temperature_c": 35.0, "expansion_coefficient_per_c": 9.0e-4,
    "displacement_kg": 20.0e6,
    "sweep_breadth_m": [2.0, 4.0, 6.0, 8.0, 10.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def refusal(label, call):
    """Record which exception a refused input raises, without its message."""
    try:
        call()
    except Exception as exc:  # noqa: BLE001 - the class is the recorded result
        return {"case": label, "raised": type(exc).__name__}
    return {"case": label, "raised": None}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.naval_architecture import tank_gauging as tg

    i = INPUTS
    plan = i["length_m"] * i["breadth_m"]
    height = i["height_m"]
    rows = [(d, plan * d) for d in i["table_depths_m"]]
    sounding_table = tg.CalibrationTable(tuple(rows), "sounding", height)
    ullage_table = tg.CalibrationTable(
        tuple((d, plan * (height - d)) for d in i["table_depths_m"]), "ullage", height)
    attitude = (i["trim_deg"], i["list_deg"])
    corrected_table = tg.CalibrationTable(
        tuple(rows), "sounding", height,
        trim_corrections_m=tuple(i["trim_correction_m"] for _ in rows),
        list_corrections_m=tuple(i["list_correction_m"] for _ in rows),
        correction_attitude_deg=attitude,
    )
    h = i["sounding_m"]
    ullage = tg.sounding_to_ullage(h, height)
    volume = sounding_table.volume_at(h)
    centre = tg.centre_sounding(
        h, height, x_gauge_m=i["gauge_x_m"], y_gauge_m=i["gauge_y_m"],
        trim_deg=i["trim_deg"], list_deg=i["list_deg"])
    centre_volume = sounding_table.volume_at(centre)
    density = tg.density_at_temperature(
        i["reference_density_kg_m3"], i["reference_temperature_c"],
        i["temperature_c"], i["expansion_coefficient_per_c"])
    fsm = tg.rectangular_free_surface_moment_kg_m(
        i["length_m"], i["breadth_m"], density, fill_state="slack")
    worked = {
        "ullage_m": ullage,
        "sounding_from_ullage_m": tg.ullage_to_sounding(ullage, height),
        "volume_m3": volume,
        "ullage_table_volume_m3": ullage_table.volume_at(ullage),
        "inverse_sounding_m": sounding_table.depth_at_volume(volume),
        "inverse_ullage_m": ullage_table.depth_at_volume(volume),
        "centre_sounding_m": centre,
        "centre_volume_m3": centre_volume,
        "attitude_mass_kg": tg.liquid_mass_kg(centre_volume, density),
        "corrected_depth_m": corrected_table.corrected_depth_at(
            h, trim_deg=i["trim_deg"], list_deg=i["list_deg"]),
        "corrected_volume_m3": corrected_table.volume_at_gauge(
            h, trim_deg=i["trim_deg"], list_deg=i["list_deg"]),
        "density_kg_m3": density,
        "mass_kg": tg.liquid_mass_kg(volume, density),
        "free_surface_moment_kg_m": fsm,
        "gm_loss_m": tg.gm_loss_m(fsm, i["displacement_kg"]),
        "empty_fsm_kg_m": tg.rectangular_free_surface_moment_kg_m(
            i["length_m"], i["breadth_m"], density, fill_state="empty"),
        "pressed_full_fsm_kg_m": tg.rectangular_free_surface_moment_kg_m(
            i["length_m"], i["breadth_m"], density, fill_state="pressed_full"),
    }
    sweep = []
    for b in i["sweep_breadth_m"]:
        moment = tg.rectangular_free_surface_moment_kg_m(
            i["length_m"], b, density, fill_state="slack")
        sweep.append({"breadth_m": b, "free_surface_moment_kg_m": moment,
                      "gm_loss_m": tg.gm_loss_m(moment, i["displacement_kg"])})
    refusals = [
        refusal("sounding above the reference height (5.100 m in a 5 m tank)",
                lambda: tg.sounding_to_ullage(5.1, height)),
        refusal("volume query past the last calibration row (401 m³)",
                lambda: sounding_table.depth_at_volume(401.0)),
        refusal("correction at an attitude other than the qualified one (trim 1.0 deg)",
                lambda: corrected_table.corrected_depth_at(h, trim_deg=1.0, list_deg=1.0)),
        refusal("ullage table with volume rising with ullage",
                lambda: tg.CalibrationTable(tuple(rows), "ullage", height)),
        refusal("surface slope of 90 deg",
                lambda: tg.centre_sounding(h, height, x_gauge_m=1.0, trim_deg=90.0)),
        refusal("boolean density", lambda: tg.liquid_mass_kg(1.0, True)),
        refusal("fill state not stated as slack, empty or pressed_full",
                lambda: tg.rectangular_free_surface_moment_kg_m(10.0, 8.0, 850.0, fill_state="full")),
        refusal("negative free-surface moment", lambda: tg.gm_loss_m(-1.0, 1.0)),
    ]
    string_input = tg.liquid_mass_kg("2", 1000.0)
    return {"inputs": i, "worked": worked, "breadth_sweep": sweep,
            "refusals": refusals, "finding_f1_string_volume_mass_kg": string_input}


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


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{s['breadth_m']:.1f}</td><td>{s['free_surface_moment_kg_m']:.1f}</td>"
        f"<td>{s['gm_loss_m']:.6f}</td></tr>" for s in data["breadth_sweep"])
    refusal_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td><code>{esc(str(r['raised']))}</code></td></tr>"
        for r in data["refusals"])
    # Figure: GM loss against breadth, B³ scaling.
    top = max(s["gm_loss_m"] for s in data["breadth_sweep"])

    def xy(b, g):
        return 70 + 560 * (b - 2.0) / 8.0, 170 - 140 * g / top
    pts = [xy(s["breadth_m"], s["gm_loss_m"]) for s in data["breadth_sweep"]]
    poly = " ".join(f"{x:.1f},{y:.1f}" for x, y in pts)
    dots = "".join(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4" fill="var(--brand)"/>' for x, y in pts)
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="GM loss against tank breadth">'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="195">B = 2 m</text><text x="590" y="195">B = 10 m</text>'
              f'<text x="5" y="34">{top:.4f} m</text><text x="30" y="174">0</text></svg>')
    plan = i["length_m"] * i["breadth_m"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Tank gauging module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Tank gauging module report</h1>
<p>Sounding and ullage to volume, mass and a small-angle free-surface GM loss; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic prismatic box tank 10 m long, 8 m wide and 5 m high, a level reference sounding of 2.35 m gives an ullage of {w['ullage_m']:.2f} m and a volume of {w['volume_m3']:.3f} m³ from a six-row sounding table; an ullage table of the same tank gives the same volume, and both inverses return the reading [H, S]. At 35 °C a liquid of 850 kg/m³ at 15 °C with β = 9.0 × 10⁻⁴ /°C has a density of {w['density_kg_m3']:.4f} kg/m³ and a level reference mass of {w['mass_kg']:.2f} kg. At 0.5° trim and 1° list the same reading at the offset gauge gives {w['centre_volume_m3']:.6f} m³ and {w['attitude_mass_kg']:.2f} kg [H, S]. The slack-tank free-surface moment is {w['free_surface_moment_kg_m']:.1f} kg m, a GM loss of {w['gm_loss_m']:.6f} m on a displacement of 20 000 t [H, S]. Every value agrees with the closed forms of section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The eight refused inputs in Table 6 each raise ValueError. One open finding is recorded: the public functions accept numeric strings (F1). The module computes geometry, mass and a textbook GM loss only; no stability criterion, custody-transfer correction or real calibration is supplied.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> converts a tank-axis sounding or ullage into volume through a bounded piecewise-linear calibration, corrects a gauge reading for a planar sloped surface or by qualified correction columns, converts volume to mass at a stated density and returns the small-angle free-surface loss of a rectangular slack tank [S]. This report covers every public name in the package <code>__all__</code>, one worked example, one sweep and the refused inputs. The package <a href="../../../../src/digitalmodel/naval_architecture/tank_gauging/docs/agent-pack.md">agent pack</a> lists the same entry points [S].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a vessel, a tank calibration or a liquid specification; β = 9.0 × 10⁻⁴ /°C is an arithmetic input, not a property of a named liquid. The module supplies no default density or coefficient.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Tank length L, breadth B, reference height H</td><td>{i['length_m']:.1f}; {i['breadth_m']:.1f}; {i['height_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Calibration rows (depth)</td><td>{', '.join(f'{d:.1f}' for d in i['table_depths_m'])}</td><td>m</td><td>[H]; volume = L B d</td></tr>
<tr><td>Sounding h</td><td>{i['sounding_m']:.2f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Gauge offsets x, y from the tank centre</td><td>{i['gauge_x_m']:.1f}; {i['gauge_y_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Surface slopes trim, list</td><td>{i['trim_deg']:.1f}; {i['list_deg']:.1f}</td><td>deg</td><td>[H]</td></tr>
<tr><td>Correction columns, trim and list (every row)</td><td>{i['trim_correction_m']:.4f}; {i['list_correction_m']:.4f}</td><td>m</td><td>[H]; qualified at trim 0.5, list 1.0 deg</td></tr>
<tr><td>Reference density and temperature</td><td>{i['reference_density_kg_m3']:.0f}; {i['reference_temperature_c']:.0f}</td><td>kg/m³; °C</td><td>[H]</td></tr>
<tr><td>Measured temperature; β</td><td>{i['temperature_c']:.0f}; 9.0e-4</td><td>°C; 1/°C</td><td>[H]</td></tr>
<tr><td>Displacement mass Δ</td><td>{i['displacement_kg']:.0f}</td><td>kg</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Ullage and sounding are complements on a common datum: u = H − h. Calibration lookup is the two-point line between bracketing rows, V = V₀ + (d − d₀)(V₁ − V₀)/(d₁ − d₀); depths and volumes must be strictly monotonic, so the inverse is unique; queries outside the measured rows raise ValueError [S]. The module cites OpenStax Precalculus 2e (2021) §2.1 for the line [S].</p>
<p>A planar surface rising towards +x and +y by the trim and list slopes gives h_g = h_c + x tan(trim) + y tan(list), so the centre sounding subtracts the two terms [S]. Correction columns are signed additions to the raw reading at exactly one qualified attitude, d_ref = d_g + c_trim(d_g) + c_list(d_g); no interpolation between attitudes is offered [S].</p>
<p>Constant mass under linear volume expansion ΔV = β V ΔT gives ρ = ρ_ref / (1 + β (T − T_ref)); m = ρ V (module cites OpenStax University Physics vols. 1 and 2) [S]. For a rectangular slack surface, the second moment of the surface about its centreline is ∫ y² dA = L B³ / 12, so the free-surface mass moment is ρ L B³ / 12 and the GM loss is that moment divided by the displacement mass (module cites USNA EN400, Summer 2020, §4.8.3 to §4.8.3.1) [S]. The integral is reworked here: ∫ from −B/2 to B/2 of y² L dy = L B³ / 12 [H].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Level reference (zero trim and list). Plan area L B = 10 × 8 = {plan:.0f} m². Sounding table rows V = 80 d. Ullage u = 5 − 2.35 = 2.65 m. Volume at h = 2.35 m, between rows 2 m (160 m³) and 3 m (240 m³): 160 + 0.35 × 80 = 188 m³. The ullage table rows are V = 80 (5 − u); at u = 2.65 m it gives 80 × 2.35 = 188 m³. Inverting 188 m³ returns 2.35 m and 2.65 m [H].</p>
<p>Offset gauge at the stated attitude. tan 0.5° = 0.0087269, tan 1.0° = 0.0174551; h_c = 2.35 − 4 × 0.0087269 − 3 × 0.0174551 = 2.262727 m, a volume of {w['centre_volume_m3']:.4f} m³ [H]. Correction columns: d_ref = 2.35 − 0.05 − 0.0375 = 2.2625 m, a volume of 181.0 m³ [H]. The two corrections are alternatives and are not both applied [S].</p>
<p>Density: 1 + 9.0e-4 × 20 = 1.018; ρ = 850 / 1.018 = 834.9705 kg/m³; level mass = 188 × 850 / 1.018 = 156 974.46 kg. The offset gauge gives {w['centre_volume_m3']:.6f} × 850 / 1.018 = {w['attitude_mass_kg']:.2f} kg. The plane stays inside the tank at all four corners [H]. Free surface: ρ L B³ / 12 = 834.9705 × 10 × 512 / 12 = 356 254.1 kg m; GM loss = 356 254.1 / 20 000 000 = 0.017813 m. Empty and pressed-full states return 0 [H, S].</p>
<table><thead><tr><th>Quantity</th><th>API value</th><th>Unit</th></tr></thead><tbody>
<tr><td>Ullage</td><td>{w['ullage_m']:.6f}</td><td>m</td></tr>
<tr><td>Volume, sounding table; ullage table</td><td>{w['volume_m3']:.6f}; {w['ullage_table_volume_m3']:.6f}</td><td>m³</td></tr>
<tr><td>Inverse sounding; inverse ullage</td><td>{w['inverse_sounding_m']:.6f}; {w['inverse_ullage_m']:.6f}</td><td>m</td></tr>
<tr><td>Centre sounding; its volume</td><td>{w['centre_sounding_m']:.6f}; {w['centre_volume_m3']:.6f}</td><td>m; m³</td></tr>
<tr><td>Column-corrected depth; its volume</td><td>{w['corrected_depth_m']:.6f}; {w['corrected_volume_m3']:.6f}</td><td>m; m³</td></tr>
<tr><td>Density at 35 °C</td><td>{w['density_kg_m3']:.6f}</td><td>kg/m³</td></tr>
<tr><td>Level reference mass</td><td>{w['mass_kg']:.3f}</td><td>kg</td></tr>
<tr><td>Offset gauge mass at 0.5° trim and 1° list</td><td>{w['attitude_mass_kg']:.3f}</td><td>kg</td></tr>
<tr><td>Free-surface moment; GM loss</td><td>{w['free_surface_moment_kg_m']:.3f}; {w['gm_loss_m']:.6f}</td><td>kg m; m</td></tr>
</tbody></table>
<p class="caption">Table 4. Worked-example values from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_tank_gauging_module_report.py</code> recomputes every worked value from the closed forms of section 5, on both the committed <a href="results.json">results.json</a> and a fresh API call, shows that a 0.1 % error in the free-surface moment fails the oracle, rebuilds the report byte for byte and checks the manifest digests [T]. The package tests (<code>tests/naval_architecture/test_tank_calibration.py</code>, <code>test_tank_corrections.py</code>, <code>test_tank_contents.py</code>, <code>test_tank_free_surface.py</code>) cover the same functions with their own hand checks and refusals [T]. The comparator class is closed-form hand calculation; no measured tank table or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Breadth B [m]</th><th>Free-surface moment [kg m]</th><th>GM loss [m]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Breadth sweep at L = 10 m, ρ = 834.9705 kg/m³, Δ = 20 000 t. Doubling B multiplies the moment by 8.</p>
<figure>{figure}<figcaption>Figure 1. GM loss against tank breadth from the public API; the curve follows B³ [H, S].</figcaption></figure>
<table><thead><tr><th>Refused input</th><th>Raised</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 6. Inputs the module refuses, with the exception class raised by the public API.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> The shared <code>finite</code> check converts any value with <code>float()</code>, so the public functions accept numeric strings: <code>liquid_mass_kg("2", 1000.0)</code> returns {data['finding_f1_string_volume_mass_kg']:.1f} kg [S]. <code>from_csv</code> depends on that conversion for CSV cells, so a change needs a separate parse step for files; it is left for a decision.</li>
<li><b>F2, open.</b> The free-surface loss is static and small-angle for one rectangular surface without roof or bottom clipping; sloshing, baffles, subdivided tanks and large angles are NOT_EVALUATED [S].</li>
<li><b>F3, open.</b> The cited textbook sections (OpenStax Precalculus 2e §2.1 and §5.4, University Physics vol. 1 §14.1 and vol. 2 §1.3, USNA EN400 §4.8.3) are named by the module; this report reworks the relations independently in section 4 but did not re-read those pages [S, H].</li>
<li>NOT_EVALUATED: intact or damage stability criteria, custody-transfer volume correction factors, real calibration tables, wedge corrections in clipped tanks, pressure effects on density and any classification acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F1 needs a decision: refuse strings at the public functions and parse CSV cells explicitly in <code>_read_rows</code>. A non-rectangular free-surface moment (from a table of surface breadths) would extend the GM loss beyond box tanks; it is recommended as a separate issue with a published worked example.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[S] Module source and its cited texts; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Tank gauging module report

The [module report](index.html) reviews `src/digitalmodel/naval_architecture/tank_gauging`,
works one synthetic box tank by hand from sounding to volume, mass and
free-surface GM loss, sweeps tank breadth and lists the refused inputs. It
separates the level reference from the offset gauge at 0.5° trim and 1° list.
Numeric strings remain an open finding. It computes geometry and mass only, not a stability verdict.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_tank_gauging_module_report.py --output-dir docs/reports/modules/tank_gauging
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_tank_gauging_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def _check_destination(directory, outputs):
    """Only replace an intact prior delivery from this builder."""
    manifest = directory / "manifest.json"
    paths = [directory / name for name in outputs] + [manifest]
    if not any(path.exists() or path.is_symlink() for path in paths):
        return
    conflict = FileExistsError(f"Refusing to overwrite unrelated or modified files in {directory}")
    if any(path.is_symlink() or not path.is_file() or path.stat().st_nlink != 1 for path in paths):
        raise conflict
    try:
        previous = json.loads(manifest.read_text(encoding="utf-8"))
    except ValueError as exc:
        raise conflict from exc
    digests = {n: hashlib.sha256((directory / n).read_bytes()).hexdigest() for n in outputs}
    if (not isinstance(previous, dict) or previous.get("artifacts") != digests
            or not isinstance(previous.get("sources"), dict)
            or "scripts/reports/build_tank_gauging_module_report.py" not in previous["sources"]):
        raise conflict


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    if isinstance(output_dir, str) and not output_dir.strip():
        raise ValueError("output directory cannot be empty")
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    _check_destination(output_dir, outputs)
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
    parser.add_argument("--output-dir", required=True)
    output_dir = parser.parse_args().output_dir
    if not output_dir.strip():
        parser.error("--output-dir cannot be empty")
    try:
        build(output_dir)
    except FileExistsError as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
