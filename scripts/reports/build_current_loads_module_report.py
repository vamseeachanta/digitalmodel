# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the current_loads module report (#7986)."""

import argparse
import ast
from copy import deepcopy
import hashlib
import html
import json
from pathlib import Path
import re
import warnings

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/current_loads"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, reference-case worked example by hand, "
        "tidal-plus-wind sum against an independent quadrature and two sweeps. "
        "A sum of sums lost the inner kink depths and integrated across them "
        "(relative error 1.4e-7 on the worked sum); kink depths are now collected "
        "through nested sums. spread_summary raised ZeroDivisionError at zero "
        "current; it now raises ValueError."
    ),
}, {
    "revision": "B", "date": "2027-01-01",
    "change": (
        "Check both sweep grids and all load columns. Align the missing lever with "
        "its heading, distinguish the profile and drag clauses from the shared density, "
        "and document sum precision and both power-law overflow outcomes. "
        "Calculated loads are unchanged."
    ),
}, {
    "revision": "C", "date": "2027-01-02",
    "change": (
        "Sample the power-law plot in speed near the bed, take the DNV clause "
        "status text from the register, restate the Re applicability of "
        "DNV-RP-C205 Sec. 6.7.1.5 and refuse nonfinite loads in spread_summary. "
        "Calculated loads are unchanged."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", "codes.py", "loads.py", "lookup.py", "profiles.py", "sources.py",
    "data/current_basis_register.yml",
)] + [
    "src/digitalmodel/common/validate.py",
    "scripts/reports/build_current_loads_module_report.py",
    "tests/reporting/test_current_loads_module_report.py",
    "tests/current_loads/test_current_loads.py",
    "tests/current_loads/test_review_7986.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "PROFILE_RULES": ("-", "Profile rule name to a builder of a profile from surface speed [m/s] and water depth [m]."),
    "REFERENCE_CASE": ("-", "Reference case of #5003: D = 1 m, surface speed 1 m/s, water depth 100 m."),
    "CodeBasis": ("Code, profile rule, surface, Cd and register keys.", "One code basis; statuses() gives the register clause statuses."),
    "PostCriticalReynoldsWarning": ("-", "Warning class: a DNV-RP-C205 Sec. 6.7.1.5 Cd used at Re not above 1e6."),
    "dnv_cd_reynolds_check": ("Diameter [m]; speed [m/s].", "Re, the register limit and below_range."),
    "dnv_cd_steady": ("Roughness ratio k/D [-].", "C_DS from the register end values and the transition formula [-]."),
    "reference_bases": ("Optional API RP 2SK Cd [-].", "Nine code bases; the API RP 2SK row has no Cd unless one is given."),
    "reference_spread": ("Optional API RP 2SK Cd; case overrides.", "One row per basis: member load and drag per metre at the surface [N/m]."),
    "spread_by_step": ("Spread rows.", "Ratio from the profile step and from the Cd step [-]."),
    "spread_summary": ("Spread rows.", "Minimum, maximum and max/min ratio of force [N] and moment about the seabed [N m]."),
    "spread_table_markdown": ("Spread rows.", "Markdown table of the spread."),
    "RHO_SEAWATER": ("-", "Design sea water density 1025 kg/m³ (register entry to verify)."),
    "MemberLoad": ("-", "Force [N], moments about the seabed and lower end [N m], centre depth [m] and inputs."),
    "drag_per_metre": ("Speed [m/s]; D [m]; Cd [-]; rho [kg/m³].", "0.5 rho Cd D V² [N/m]."),
    "member_load": ("Profile; D [m]; Cd [-]; top and bottom depth [m]; rho [kg/m³].", "MemberLoad of the integrated drag."),
    "reynolds_number": ("Speed [m/s]; D [m]; nu [m²/s].", "Re = V D / nu [-]."),
    "CurrentProfile": ("-", "Base class: speed(s) [m/s] and integrals of V² and s V² between two depths."),
    "PowerLawProfile": ("Surface speed [m/s]; water depth [m]; exponent [-].", "V(s) = V_s ((d - s)/d)^alpha, closed-form integrals."),
    "SumProfile": ("Co-directional profiles with one water depth.", "Speeds added before squaring; Gauss-Legendre integrals split at kinks."),
    "TabulatedProfile": ("Depths [m] and speeds [m/s] from 0 to the water depth.", "Linear between points; Simpson integrals, exact per segment."),
    "linear_shear_profile": ("Surface and bottom speed [m/s]; water depth and shear depth [m].", "TabulatedProfile of a linear shear."),
    "slab_profile": ("Speed [m/s]; water depth [m].", "Uniform TabulatedProfile."),
    "CodeValue": ("-", "Register entry: value, unit, document, edition, clause and clause status."),
    "MissingCodeValue": ("-", "Error raised when a needed register value is not held."),
    "load_register": ("Optional path.", "Register entries by key."),
}
# [H] the #5003 reference case, plus synthetic sweep and sum inputs.
SPEEDS_M_S = (0.25, 0.5, 1.0, 1.5, 2.0)
DEPTHS_M = (25.0, 50.0, 100.0, 200.0, 400.0)
INPUTS = {
    "diameter_m": 1.0, "surface_speed_m_s": 1.0, "water_depth_m": 100.0,
    "sum_tidal_m_s": 1.0, "sum_wind_m_s": 0.3, "sum_cd": 0.65,
    "sweep_speed_m_s": list(SPEEDS_M_S),
    "sweep_depth_m": list(DEPTHS_M),
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def _sig12(value):
    return float(f"{float(value):.12g}")


def load_row(load):
    return {"force_N": load.force, "moment_seabed_Nm": load.moment_seabed,
            "centre_depth_m": load.centre_depth, "lever_above_seabed_m": load.lever_above_seabed}


def calculate():
    """Call the public API on the reference case and the synthetic inputs."""
    from digitalmodel.current_loads import (
        PROFILE_RULES, SumProfile, dnv_cd_reynolds_check, load_register, member_load,
        reference_spread, spread_by_step, spread_summary,
    )

    i = INPUTS
    d, vs, dia = i["water_depth_m"], i["surface_speed_m_s"], i["diameter_m"]
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        rows = reference_spread()
    register = load_register()
    spread = [{
        "code": r.basis.code, "profile": r.basis.profile, "surface": r.basis.surface,
        "cd": r.basis.cd, "component_only": r.basis.component_only,
        "statuses": r.basis.statuses(),
        "f_surface_N_m": r.f_surface,
        "load": None if r.load is None else load_row(r.load),
    } for r in rows]
    tidal = PROFILE_RULES["power_1_7"](i["sum_tidal_m_s"], d)
    wind = PROFILE_RULES["dnv_wind_linear_d0"](i["sum_wind_m_s"], d)
    total = SumProfile((tidal, wind))
    i0, i1 = total.integrals(0.0, d)
    sum_load = member_load(total, dia, i["sum_cd"])
    slab = PROFILE_RULES["slab"]
    return {
        "inputs": i,
        "reynolds": dnv_cd_reynolds_check(dia, vs),
        "reynolds_warnings": len(caught),
        "register_cd": {k: register[k].value for k in (
            "dnv.cd.steady_smooth", "dnv.cd.steady_rough", "api2a.cd.smooth", "iso19902.cd.smooth")},
        "spread": spread,
        "summary": spread_summary(rows),
        "by_step": spread_by_step(rows),
        # Gauss-Legendre sums differ in the last bits between NumPy builds; 12 significant
        # figures keep the rebuild byte-identical and stay far below finding F7 (about 3e-8).
        "sum": {k: (_sig12(v) if isinstance(v, float) else {n: _sig12(x) for n, x in v.items()})
                for k, v in {"I0": float(i0), "I1": float(i1), "load": load_row(sum_load),
                             "speed_surface_m_s": total.speed(0.0),
                             "speed_50_m_s": total.speed(50.0)}.items()},
        "speed_sweep": [load_row(member_load(slab(v, d), dia, 0.65)) for v in i["sweep_speed_m_s"]],
        "depth_sweep": [load_row(member_load(PROFILE_RULES["power_1_7"](vs, h), dia, 0.65))
                        for h in i["sweep_depth_m"]],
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


def render(data):
    """Render the fixed reference case and two five-point sweeps from calculate().

    Inputs, coefficients, integrals, Reynolds numbers and ratios are positive
    finite reals. Load columns are finite and nonnegative. The warning count
    is a nonnegative integer. Only the two flags are booleans, and only the
    unevaluated API RP 2SK row has null Cd, surface drag and load.
    """
    from digitalmodel.common import validate
    from digitalmodel.current_loads import RHO_SEAWATER, load_register, reference_bases

    # Normalize NumPy numbers for the embedded JSON without changing the caller's record.
    data = deepcopy(data)
    i, re_chk, s = data["inputs"], data["reynolds"], data["sum"]
    sm, st = data["summary"], data["by_step"]
    for record, fields in (
        (i, ("diameter_m", "surface_speed_m_s", "water_depth_m", "sum_tidal_m_s", "sum_wind_m_s", "sum_cd")),
        (re_chk, ("reynolds", "reynolds_min")),
        (s, ("I0", "I1", "speed_surface_m_s", "speed_50_m_s")),
        (data["register_cd"], ("dnv.cd.steady_smooth", "dnv.cd.steady_rough", "api2a.cd.smooth", "iso19902.cd.smooth")),
        (sm, ("force_min", "force_max", "force_ratio", "moment_min", "moment_max", "moment_ratio")),
        (st["profile"], ("force", "moment")),
        (st["cd"], ("force", "moment")),
    ):
        for key in fields:
            record[key] = validate.positive(key, record.get(key))
    count = validate.non_negative("reynolds_warnings", data.get("reynolds_warnings"))
    if not count.is_integer():
        raise ValueError("reynolds_warnings must be an integer")
    data["reynolds_warnings"] = int(count)
    if not isinstance(re_chk["below_range"], bool):
        raise TypeError("below_range must be boolean")

    loads = [s["load"]]
    for axis, sweep, expected in (
        ("sweep_speed_m_s", "speed_sweep", SPEEDS_M_S),
        ("sweep_depth_m", "depth_sweep", DEPTHS_M),
    ):
        i[axis] = validate.non_negative_values(axis, i.get(axis)).tolist()
        if i[axis] != list(expected) or len(data[sweep]) != len(expected):
            raise ValueError(f"{sweep} requires {axis} = {expected} and one load per point")
        loads.extend(data[sweep])
    for row, basis in zip(data["spread"], reference_bases(), strict=True):
        if (row["code"], row["profile"], row["surface"]) != (basis.code, basis.profile, basis.surface):
            raise ValueError("spread must follow the reference code, profile and surface order")
        if row["statuses"] != basis.statuses() or row["component_only"] is not basis.component_only:
            raise ValueError("spread statuses and component_only must match the reference basis")
        if basis.cd is None:
            for key in ("cd", "f_surface_N_m", "load"):
                if row[key] is not None:
                    raise ValueError(f"API RP 2SK {key} must be absent without a registered Cd")
            continue
        row["cd"] = validate.positive("cd", row.get("cd"))
        row["f_surface_N_m"] = validate.non_negative("f_surface_N_m", row.get("f_surface_N_m"))
        loads.append(row["load"])
    if any(not isinstance(load, dict) for load in loads):
        raise ValueError("each evaluated load must contain all load columns")
    for field in ("force_N", "moment_seabed_Nm", "centre_depth_m", "lever_above_seabed_m"):
        values = validate.non_negative_values(field, [load.get(field) for load in loads])
        if values.ndim != 1:
            raise ValueError(f"{field} must be a column of scalars")
        for load, value in zip(loads, values.tolist(), strict=True):
            load[field] = value

    register = load_register()

    def clause_status(*keys):
        return ", ".join(sorted({register[key].clause_status for key in keys}))

    density = register["fluid.seawater_density"]
    if density.require() != RHO_SEAWATER:
        raise ValueError("shared density differs from the register")
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    by_key = {(r["code"], r["profile"], r["surface"]): r for r in data["spread"]}
    slab_s = by_key[("API RP 2A-WSD", "slab", "smooth")]["load"]
    pow_s = by_key[("DNV-RP-C205", "power_1_7", "smooth")]["load"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    spread_rows = ""
    for r in data["spread"]:
        status = ", ".join(r["statuses"]) or "input"
        L = r["load"]
        if L is None:
            quantities = "<td>not established</td>" * 5
        else:
            quantities = (f"<td>{r['cd']:.2f}</td><td>{r['f_surface_N_m']:.1f}</td><td>{L['force_N'] / 1e3:.3f}</td>"
                          f"<td>{L['moment_seabed_Nm'] / 1e3:.1f}</td><td>{L['lever_above_seabed_m']:.2f}</td>")
        note = " (component only)" if r["component_only"] else ""
        spread_rows += (f"<tr><td>{esc(r['code'])}</td><td>{esc(r['profile'])}{note}</td><td>{esc(r['surface'])}</td>"
                        f"{quantities}<td>{esc(status)}</td></tr>")
    speed_rows = "".join(
        f"<tr><td>{v:.2f}</td><td>{L['force_N'] / 1e3:.3f}</td><td>{L['moment_seabed_Nm'] / 1e3:.1f}</td>"
        f"<td>{L['force_N'] / (512.5 * 0.65 * 100.0 * v * v):.6f}</td></tr>"
        for v, L in zip(i["sweep_speed_m_s"], data["speed_sweep"], strict=True))
    depth_rows = "".join(
        f"<tr><td>{h:.0f}</td><td>{L['force_N'] / 1e3:.3f}</td><td>{L['moment_seabed_Nm'] / 1e3:.1f}</td>"
        f"<td>{L['lever_above_seabed_m'] / h:.6f}</td></tr>"
        for h, L in zip(i["sweep_depth_m"], data["depth_sweep"], strict=True))
    # Figure: the four reference profiles V(s), depth downward.
    def px(v, depth):
        return 80 + 400 * v, 20 + 2.0 * depth
    curves = {
        "slab": [(1.0, z) for z in (0, 100)],
        # Near the bed, sample in speed to resolve the vertical gradient.
        "1/7 power law": [((1 - z / 100) ** (1 / 7), z) for z in range(100)]
                         + [(k / 100, 100 * (1 - (k / 100) ** 7)) for k in range(51, -1, -1)],
        "linear shear": [(1 - z / 100, z) for z in (0, 100)],
        "DNV wind, d0 = 50 m": [(max(1 - z / 50, 0.0), z) for z in (0, 50, 100)],
    }
    dashes = ("", "6 3", "2 3", "8 3 2 3")
    lines = ""
    for (name, pts), dash, k in zip(curves.items(), dashes, range(4)):
        poly = " ".join(f"{px(v, z)[0]:.1f},{px(v, z)[1]:.1f}" for v, z in pts)
        lines += (f'<polyline points="{poly}" fill="none" stroke="currentColor" stroke-width="2"'
                  f'{f" stroke-dasharray={chr(34)}{dash}{chr(34)}" if dash else ""}/>'
                  f'<line x1="520" y1="{40 + 22 * k}" x2="560" y2="{40 + 22 * k}" stroke="currentColor" stroke-width="2"'
                  f'{f" stroke-dasharray={chr(34)}{dash}{chr(34)}" if dash else ""}/>'
                  f'<text x="570" y="{44 + 22 * k}">{esc(name)}</text>')
    figure = (f'<svg viewBox="0 0 760 250" role="img" aria-label="Reference current profiles against depth">'
              f'<line x1="80" y1="20" x2="480" y2="20" stroke="currentColor"/>'
              f'<line x1="80" y1="20" x2="80" y2="220" stroke="currentColor"/>{lines}'
              f'<text x="70" y="15" text-anchor="end">0 m</text><text x="70" y="224" text-anchor="end">100 m</text>'
              f'<text x="80" y="240">V = 0</text><text x="460" y="240">V = 1 m/s</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Current loads module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Current loads module report</h1>
<p>Steady current drag on a vertical circular member over depth-varying profiles, and the spread between code bases; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the #5003 reference case (vertical cylinder D = 1 m, surface current 1 m/s, water depth 100 m, member from surface to seabed, sea water 1025 kg/m³), the public API gives a total drag of {slab_s['force_N'] / 1e3:.3f} kN for a slab profile with Cd = 0.65 and {pow_s['force_N'] / 1e3:.3f} kN for the 1/7 power law with the same Cd [S]. Both equal the closed forms of section 5 to a relative tolerance of 1e-12 [H, T]. Over the total-current code rows the force ranges from {sm['force_min'] / 1e3:.3f} kN to {sm['force_max'] / 1e3:.3f} kN, a ratio of {sm['force_ratio']:.4f}; the profile step alone gives {st['profile']['force']:.4f} and the Cd step alone {st['cd']['force']:.4f} [S].</p>
<p>The reference case has Re = {re_chk['reynolds']:.0f}, outside the Re &gt; 1e6 range for Cd in DNV-RP-C205 (October 2010) Sec. 6.7.1.5. The module warns and applies the coefficients [S, R]. The code review found two defects, now fixed (F1 nested sums lost kink depths; F2 a zero-current spread raised ZeroDivisionError). Five findings are open in section 8. The module computes mean current drag only; no wave, stretching, shielding, blockage, VIV or code acceptance check is made.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> builds unidirectional current profiles (slab, power law, linear shear, tabulated, sums), integrates Morison drag over a vertical member and evaluates the reference case under DNV-RP-C205, API RP 2A-WSD, ISO 19902 and API RP 2SK bases from a clause register [S]. This report covers every public name in the package <code>__all__</code>, the reference case, one tidal-plus-wind sum and two single-variable sweeps. The <a href="../../../domains/current/README.md">current domain page</a> holds the method notes and the <a href="../../../domains/current/current-unit-member-lookup.csv">unit-member lookup table</a> [S].</p>
<h2 id="s3">3. Input basis</h2>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Member diameter D</td><td>{i['diameter_m']:.3f}</td><td>m</td><td>[H] #5003 reference case</td></tr>
<tr><td>Surface current V<sub>s</sub></td><td>{i['surface_speed_m_s']:.2f}</td><td>m/s</td><td>[H] #5003 reference case</td></tr>
<tr><td>Water depth d</td><td>{i['water_depth_m']:.0f}</td><td>m</td><td>[H] #5003 reference case</td></tr>
<tr><td>Sea water density</td><td>{RHO_SEAWATER:g}</td><td>kg/m³</td><td>[S] register <code>fluid.seawater_density</code>, module design value, {esc(density.clause_status)}</td></tr>
<tr><td>Kinematic viscosity</td><td>1.19e-6</td><td>m²/s</td><td>[R] DNV-RP-C205 (Oct. 2010) App. F, Table F-1, 15 °C, {clause_status('fluid.seawater_kinematic_viscosity')}</td></tr>
<tr><td>Cd smooth; rough (DNV)</td><td>{data['register_cd']['dnv.cd.steady_smooth']:.2f}; {data['register_cd']['dnv.cd.steady_rough']:.2f}</td><td>-</td><td>[R] DNV-RP-C205 Sec. 6.7.1.5, {clause_status('dnv.cd.steady_smooth', 'dnv.cd.steady_rough')}</td></tr>
<tr><td>Cd smooth (API RP 2A-WSD; ISO 19902)</td><td>{data['register_cd']['api2a.cd.smooth']:.2f}; {data['register_cd']['iso19902.cd.smooth']:.2f}</td><td>-</td><td>[R] register, clause status to verify</td></tr>
<tr><td>Power-law exponent; wind reference depth d0</td><td>1/7; 50</td><td>-; m</td><td>[R] DNV-RP-C205 Sec. 4.1.4.1 and 4.1.4.2-4.1.4.3, {clause_status('dnv.profile.tidal_exponent', 'dnv.profile.wind_current_reference_depth')}</td></tr>
<tr><td>Sum case: tidal and wind surface speeds; Cd</td><td>{i['sum_tidal_m_s']:.2f} and {i['sum_wind_m_s']:.2f}; {i['sum_cd']:.2f}</td><td>m/s; -</td><td>[H] synthetic</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources. Register values are code numbers only; no clause text is reproduced.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Depth s runs downward from still water (s = 0) to the seabed (s = d). Drag per metre f(s) = ½ ρ C<sub>d</sub> D V(s)². With k = ½ ρ C<sub>d</sub> D, force F = k I<sub>0</sub> and moment about the seabed M = k (d I<sub>0</sub> − I<sub>1</sub>), where I<sub>0</sub> = ∫ V² ds and I<sub>1</sub> = ∫ s V² ds over the member [S]. Power-law integrals are closed form; piecewise-linear profiles use Simpson's rule per segment, exact for the quadratic V² and cubic s V²; sums use 64-point Gauss-Legendre on 16 sub-intervals per segment between kink depths [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>k = ½ × 1025 × 0.65 × 1 = 333.125 N s²/m³ [H].</p>
<p><b>Slab.</b> I<sub>0</sub> = V<sub>s</sub>² d = 100 m³/s². F = 333.125 × 100 = 33 312.5 N. M = F d / 2 = 1 665 625 N m; lever 50 m above the seabed [H].</p>
<p><b>1/7 power law.</b> With h = d − s, V² = V<sub>s</sub>² (h/d)<sup>2/7</sup>. I<sub>0</sub> = V<sub>s</sub>² d / (1 + 2/7) = 700/9 = 77.778 m³/s². M about the seabed = k ∫ h V² dh = k V<sub>s</sub>² d² / (2 + 2/7) = 333.125 × 10 000 × 7/16 = 1 457 421.875 N m. F = 333.125 × 700/9 = 25 909.722 N; lever = M / F = 56.25 m [H].</p>
<p><b>DNV wind-generated current, d0 = 50 m.</b> V = V<sub>s</sub> (1 − s/d0) to d0, zero below. I<sub>0</sub> = V<sub>s</sub>² d0 / 3 = 16.667 m³/s²; F = 5552.083 N. M = k V<sub>s</sub>² (d d0/3 − d0²/12) = 333.125 × (1666.667 − 208.333) = 485 807.292 N m; lever 87.5 m [H].</p>
<p><b>Sum, tidal 1.0 m/s 1/7 power law plus wind 0.3 m/s to d0.</b> The speeds add before squaring. I<sub>0</sub> = 700/9 + 0.3² × 50/3 + 2 × 0.3 ∫₀⁵⁰ (1 − s/100)<sup>1/7</sup> (1 − s/50) ds; with h = 100 − s the cross integral is 100<sup>−1/7</sup>/50 × [7/15 (100<sup>15/7</sup> − 50<sup>15/7</sup>) − 50 × 7/8 (100<sup>8/7</sup> − 50<sup>8/7</sup>)], so I<sub>0</sub> = 93.872893 m³/s² [H]. I<sub>1</sub> is compared with an adaptive quadrature (SciPy <code>quad</code>, split at 50 m) that does not call the module [T]. API: I<sub>0</sub> = {s['I0']:.6f} m³/s², I<sub>1</sub> = {s['I1']:.4f} m⁴/s², F = {s['load']['force_N']:.3f} N, surface speed {s['speed_surface_m_s']:.3f} m/s; the API is {(s['I0'] / 93.87289266501063 - 1):.1e} above the closed-form I<sub>0</sub> (finding F7) [S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_current_loads_module_report.py</code> asserts the slab, power-law and wind-current values from the closed forms written out in section 5, compares the sum integrals with the closed form and an independent quadrature to 1e-7 (finding F7), checks F ∝ V² over the speed sweep and the 9/16 d lever of the power law over the depth sweep, rebuilds the report byte for byte and checks the manifest digests. <code>tests/current_loads/test_review_7986.py</code> pins the two fixes; <code>tests/current_loads/test_current_loads.py</code> holds the existing hand and register checks [T]. Comparators are closed-form hand calculation and an independent numerical integral; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Code</th><th>Profile</th><th>Surface</th><th>Cd</th><th>f at surface [N/m]</th><th>Force [kN]</th><th>Moment about seabed [kN m]</th><th>Lever above seabed [m]</th><th>Profile and Cd clause status</th></tr></thead><tbody>{spread_rows}</tbody></table>
<p class="caption">Table 4. Reference-case spread from <code>reference_spread()</code>. All calculated loads assume a sea water density of {RHO_SEAWATER:g} kg/m³ ({esc(density.clause_status)}) [R]. The API RP 2SK row has no Cd in the register and gives no load. The component-only rows are left out of the spread summary.</p>
<figure>{figure}<figcaption>Figure 1. The four reference profile rules at V<sub>s</sub> = 1 m/s, d = 100 m, depth downward [S].</figcaption></figure>
<table><thead><tr><th>Surface speed [m/s]</th><th>Force [kN]</th><th>Moment about seabed [kN m]</th><th>F / (k V² d) [-]</th></tr></thead><tbody>{speed_rows}</tbody></table>
<p class="caption">Table 5. Speed sweep, slab profile, Cd = 0.65, d = 100 m. The last column is 1 when F = k V² d holds.</p>
<table><thead><tr><th>Water depth [m]</th><th>Force [kN]</th><th>Moment about seabed [kN m]</th><th>Lever / d [-]</th></tr></thead><tbody>{depth_rows}</tbody></table>
<p class="caption">Table 6. Water-depth sweep, 1/7 power law, V<sub>s</sub> = 1 m/s, Cd = 0.65. The lever is (9/7)/(16/7) d = 0.5625 d at every depth [H].</p>
<p>The tables show rounded values. <a href="results.json">results.json</a> stores the tidal-plus-wind sum to 12 significant figures and preserves the other API outputs at full precision.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>SumProfile</code> split its quadrature only at the depths of direct <code>TabulatedProfile</code> components. A sum that contained a sum integrated across the inner kink: for slab 0.5 m/s plus linear shear 0.5 m/s to 30 m in 100 m water, I<sub>0</sub> came out 35.000005 against the hand value 35 m³/s². Kink depths are now collected through nested sums [S, T].</li>
<li><b>F2, fixed.</b> <code>spread_summary</code> divided by the smallest force; at zero current it raised ZeroDivisionError. It now raises ValueError naming the zero load [S, T].</li>
<li><b>F3, open.</b> The reference case is at Re = {re_chk['reynolds']:.0f} using ν = 1.19e-6 m²/s. The register gives Re &gt; 1e6 for DNV-RP-C205 Sec. 6.7.1.5 ({clause_status('dnv.cd.steady_reynolds_min')}). The comparison alone does not establish the flow regime [S, R].</li>
<li><b>F4, open.</b> Table 4 reports the status of the profile and Cd clauses only. The register marks the API RP 2A-WSD and ISO 19902 drag coefficients "to verify". The shared sea water density is also "{esc(density.clause_status)}", even for DNV rows marked "confirmed" [R].</li>
<li><b>F5, open.</b> <code>SumProfile</code> does not check that its components are profiles; a number raises AttributeError instead of ValueError [S].</li>
<li><b>F6, open.</b> For the 1/7 power law in 100 m of water with D = 1 m and Cd = 0.65, <code>member_load</code> at 1e154 m/s returns infinite force and NaN moments. Squaring the surface speed at 1.4e154 m/s raises OverflowError. <code>drag_per_metre</code> raises ValueError at both speeds [S, T].</li>
<li><b>F7, open.</b> <code>SumProfile</code> integrates with fixed Gauss-Legendre panels. A power-law component has an unbounded derivative of V² at the seabed, so the sum in section 5 is {(s['I0'] / 93.87289266501063 - 1):.1e} above the closed-form I<sub>0</sub>; the module comment states the panels keep the seabed end accurate, which holds to about 1e-7, not to the 1e-12 of the other profiles [S, T].</li>
<li>NOT_EVALUATED: wave and current combination, current stretching to the wave surface, blockage and shielding, inclined members, marine growth thickness, VIV and drag amplification, current direction variation and any code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>For F3, obtain a cited Cd applicable at this Re and check the cited clauses against the project edition. F4 closes when each "to verify" entry is read against its edition. F5 and F6 are recommended as small input-validation changes; F7 is recommended as panels graded toward the seabed when a component is a power law. Wave-plus-current loads are in <code>wave_loads</code>, which composes this package.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] The #5003 reference case, synthetic sum and sweep inputs, and the derivations in sections 4 and 5.</li>
<li>[R] Register <code>{PACKAGE}/data/current_basis_register.yml</code>: document, edition, clause and clause status per value; DNV-RP-C205 (October 2010) Sec. 4.1.4, Sec. 6.7.1.5 and App. F Table F-1.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p><a href="results.json">Results</a> include the tidal-plus-wind sum to 12 significant figures. See the <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Future checks should cover overflow across profile types and compare seabed integration errors as the quadrature panels are refined.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Current loads module report

The [module report](index.html) reviews `src/digitalmodel/current_loads`, works
the #5003 reference case by hand for the slab, 1/7 power-law and DNV
wind-generated profiles, checks a tidal-plus-wind sum against an independent
quadrature and sweeps surface speed and water depth. It records two fixed
defects (nested sums lost kink depths; zero-current spread raised
ZeroDivisionError) and five open findings. It computes mean current drag only.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_current_loads_module_report.py --output-dir docs/reports/modules/current_loads
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_current_loads_module_report.py` checks the hand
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
